{-# LANGUAGE OverloadedStrings #-}

module Handlers.Cold (
    coldFilesFor,
    coldStatusFor,
    isOffloadingFile,
    mapColdProvider,
    offloadedEnclosing,
    onloadable,
    requireColdFiles,
    refuseColdFile,
    refuseOffloadedIn,
    clearRefusalsAndBroadcast,
    recordAndBroadcastColdStatus,
    coldStatusHandler,
    statusUnavailable,
    onloadHandler,
    startOnload,
) where

import ColdProvider (ColdFile (..), ColdFileState (..), ColdStatus (..), ColdStatusReport (..), parseColdStatus)
import ColdRefusal (clearColdRefusalsForPath)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Control.Monad (forM_, unless, void)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.Trans.Class (lift)
import qualified Data.ByteString.Lazy as LBS
import Data.List (find)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import EffectRunner (runAppEffects)
import Effectful (Eff, IOE, Limit (Unlimited), Persistence (Persistent), UnliftStrategy (ConcUnlift, SeqUnlift), liftIO, withEffToIO, (:>))
import Effects (AppM, ColdStorage, coldStorageConfigured, coldStorageOnload, coldStorageStatus)
import Handlers.Statuses (broadcastStatusForStepProjects)
import Handlers.StepOutput (resolveStepOutPath)
import Servant (NoContent (..), ServerError (..), err400, err409, err502, err503, throwError)
import SingleFlightCache (SingleFlightCache, cachedSuccess, newSingleFlightCache)
import StorageBus (clearOffloadError, recheckCold, recordColdStatus)
import System.FilePath (joinPath, normalise, splitDirectories)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE coldOutPaths #-}
coldOutPaths :: SingleFlightCache (Int, Text) Text
coldOutPaths = unsafePerformIO (newSingleFlightCache 256)

coldOutPath :: Int -> Maybe Text -> AppM Text
coldOutPath stepId mCommit = case mCommit of
    Nothing -> resolveStepOutPath stepId Nothing
    Just commit ->
        ExceptT $
            withEffToIO SeqUnlift $ \unlift ->
                cachedSuccess coldOutPaths (stepId, commit) (unlift (runExceptT (resolveStepOutPath stepId (Just commit))))

isOffloadingFile :: ColdFile -> Bool
isOffloadingFile file = case coldFileState file of
    Offloading _ _ -> True
    _ -> False

coldFilesFor :: (ColdStorage :> es, IOE :> es) => Text -> Eff es (Either Text (Set Text))
coldFilesFor outPath = fmap notLocalPaths <$> coldStatusFor outPath
  where
    notLocalPaths = Set.fromList . map (T.pack . normalise . T.unpack . coldFilePath) . filter (not . isOffloadingFile) . coldStatusFiles

coldStatusFor :: (ColdStorage :> es, IOE :> es) => Text -> Eff es (Either Text ColdStatus)
coldStatusFor outPath = do
    configured <- coldStorageConfigured
    if not configured
        then pure (Right (ColdStatus [] Nothing Nothing))
        else do
            raw <- coldStorageStatus outPath
            case raw >>= maybe (Left "cold storage returned an unreadable status") Right . parseColdStatus of
                Right (ColdStatusReport cold dataset) -> do
                    liftIO $ recordAndBroadcastColdStatus outPath dataset (Just cold) False
                    pure (Right cold)
                Left failure -> do
                    let reason = T.strip failure
                    liftIO $ do
                        putStrLn ("Cold storage status of " ++ T.unpack outPath ++ " is unavailable: " ++ T.unpack reason)
                        recordAndBroadcastColdStatus outPath Nothing Nothing False
                    pure (Left reason)

statusUnavailable :: Text -> Text -> LBS.ByteString
statusUnavailable what reason = LBS.fromStrict (TE.encodeUtf8 (what <> " (" <> reason <> "). Try again when storage status is available."))

recordAndBroadcastColdStatus :: Text -> Maybe Text -> Maybe ColdStatus -> Bool -> IO ()
recordAndBroadcastColdStatus outPath dataset status localChanged = do
    recordColdStatus outPath dataset status
    case status of
        Just cold
            | null (coldStatusFiles cold) || localChanged -> clearRefusalsAndBroadcast outPath
        _ -> pure ()

clearRefusalsAndBroadcast :: Text -> IO ()
clearRefusalsAndBroadcast outPath = do
    cleared <- clearColdRefusalsForPath outPath
    unless (null cleared) $
        void $
            forkIO $
                forM_ cleared $ \(stepId, commit) ->
                    runAppEffects (broadcastStatusForStepProjects stepId commit Nothing)

startOnload :: (ColdStorage :> es, IOE :> es) => Text -> FilePath -> Eff es (Either Text ())
startOnload outPath rel = do
    liftIO (clearOffloadError outPath)
    result <- coldStorageOnload outPath rel
    liftIO (recheckCold outPath)
    pure result

onloadable :: ColdFile -> Bool
onloadable file = case coldFileState file of
    Offloading _ _ -> False
    Onloading _ _ -> False
    _ -> True

{-# NOINLINE coldProviderSemaphore #-}
coldProviderSemaphore :: QSem
coldProviderSemaphore = unsafePerformIO (newQSem 8)

mapColdProvider :: (IOE :> es) => (a -> Eff es b) -> [a] -> Eff es [b]
mapColdProvider action items =
    withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift ->
        mapConcurrently (bracket_ (waitQSem coldProviderSemaphore) (signalQSem coldProviderSemaphore) . unlift . action) items

offloadedEnclosing :: Set Text -> FilePath -> Maybe Text
offloadedEnclosing coldFiles rel = find (`Set.member` coldFiles) enclosing
  where
    components = dropWhile (== "/") (splitDirectories (normalise rel))
    enclosing = [T.pack (joinPath (take n components)) | n <- [1 .. length components]]

requireColdFiles :: Either Text (Set Text) -> AppM (Set Text)
requireColdFiles =
    either (\reason -> throwError err503{errBody = statusUnavailable "Cannot check whether this file is frozen in cold storage" reason}) pure

refuseColdFile :: Text -> FilePath -> AppM ()
refuseColdFile storePath rel = do
    coldFiles <- requireColdFiles =<< lift (coldFilesFor storePath)
    refuseOffloadedIn coldFiles rel

refuseOffloadedIn :: Set Text -> FilePath -> AppM ()
refuseOffloadedIn coldFiles rel =
    forM_ (offloadedEnclosing coldFiles rel) $ \_ ->
        throwError err409{errBody = "This file is frozen in cold storage. Rewarm it, then try again."}

coldStatusHandler :: Int -> Maybe Text -> AppM ColdStatus
coldStatusHandler stepId mCommit = do
    configured <- lift coldStorageConfigured
    if not configured
        then pure (ColdStatus [] Nothing Nothing)
        else do
            outPath <- coldOutPath stepId mCommit
            either
                (\reason -> throwError err503{errBody = statusUnavailable "Cannot read the cold storage status" reason})
                pure
                =<< lift (coldStatusFor outPath)

onloadHandler :: Int -> Maybe Text -> FilePath -> AppM NoContent
onloadHandler stepId mCommit rel = do
    configured <- lift coldStorageConfigured
    if not configured
        then throwError err400{errBody = "Cold storage is not configured."}
        else do
            outPath <- coldOutPath stepId mCommit
            result <- lift (startOnload outPath rel)
            either (\message -> throwError err502{errBody = LBS.fromStrict (TE.encodeUtf8 message)}) (const (pure NoContent)) result
