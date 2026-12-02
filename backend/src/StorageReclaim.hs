{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module StorageReclaim (
    StoreDeletion (..),
    scheduleReclaims,
    pendingReclaims,
    reclaimPending,
    runReclaimer,
    deleteDeadStorePaths,
    keptOutputMessage,
) where

import BuildLog (validPaths)
import ColdProvider (ColdStatus (..))
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Concurrent.STM (TVar, atomically, check, newTVarIO, orElse, readTVar, registerDelay, writeTVar)
import Control.Exception (IOException, SomeException, displayException, try)
import Control.Monad (filterM, forM, forM_, forever, unless, when)
import qualified Data.ByteString as BS
import Data.List (partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import EffectRunner (runAppEffects)
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effects (ColdStorage, Nix, StoreRelease, coldStorageConfigured, coldStorageDelete, releaseDeletedStorePaths, rootStorePath, runNixCli, runNixStoreCli, storePathRooted, storeReleaseConfigured, unrootStorePath)
import Handlers.Cold (coldStatusFor, isOffloadingFile, mapColdProvider)
import qualified Released
import StorageBus (Invalidation (..), clearOffloadError, invalidate, recheckCold, recordDeletionRefusals)
import System.Directory (createDirectoryIfMissing, getHomeDirectory, listDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO.Unsafe (unsafePerformIO)

data StoreDeletion = StoreDeletion
    { deletionRemoved :: [Text]
    , deletionAlive :: [Text]
    , deletionUnsettled :: [Text]
    }
    deriving (Eq, Show)

instance Semigroup StoreDeletion where
    StoreDeletion removedA aliveA unsettledA <> StoreDeletion removedB aliveB unsettledB =
        StoreDeletion (removedA ++ removedB) (aliveA ++ aliveB) (unsettledA ++ unsettledB)

instance Monoid StoreDeletion where
    mempty = StoreDeletion [] [] []

{-# NOINLINE pendingRef #-}
pendingRef :: MVar (Maybe (Map Text Text))
pendingRef = unsafePerformIO (newMVar Nothing)

{-# NOINLINE wakeVar #-}
wakeVar :: TVar Bool
wakeVar = unsafePerformIO (newTVarIO True)

reclaimRetrySeconds :: Int
reclaimRetrySeconds = 60

deleteChunkSize :: Int
deleteChunkSize = 500

keptOutputMessage :: Text
keptOutputMessage = "This revision's files are still in use, for example by a running build or an agent session, so they were kept. Try deleting it again once that work has finished."

journalDirectory :: IO FilePath
journalDirectory = do
    home <- getHomeDirectory
    let directory = home </> ".local" </> "state" </> "pointy" </> "storage" </> "reclaims"
    createDirectoryIfMissing True directory
    pure directory

journalEntry :: FilePath -> Text -> FilePath
journalEntry directory path = directory </> takeFileName (T.unpack path)

withPending :: (Map Text Text -> IO (Map Text Text, a)) -> IO a
withPending action = modifyMVar pendingRef $ \loaded -> do
    pending <- maybe loadJournal pure loaded
    (updated, result) <- action pending
    pure (Just updated, result)

loadJournal :: IO (Map Text Text)
loadJournal = do
    directory <- journalDirectory
    names <- listDirectory directory
    fmap Map.fromList $ forM names $ \name -> do
        let path = "/nix/store/" <> T.pack name
        owner <- either (const "") (T.strip . TE.decodeUtf8Lenient) <$> try @IOException (BS.readFile (directory </> name))
        pure (path, if "/nix/store/" `T.isPrefixOf` owner then owner else path)

pendingReclaims :: IO (Map Text Text)
pendingReclaims = withPending (\pending -> pure (pending, pending))

scheduleReclaims :: Map Text Text -> IO ()
scheduleReclaims entries = unless (Map.null entries) $ do
    withPending $ \pending -> do
        directory <- journalDirectory
        forM_ (Map.toList entries) $ \(path, owner) ->
            BS.writeFile (journalEntry directory path) (TE.encodeUtf8 owner)
        runEff (mapM_ (unrootStorePath . T.unpack) (Map.keys entries))
        pure (Map.union entries pending, ())
    atomically (writeTVar wakeVar True)

forgetReclaims :: [Text] -> IO ()
forgetReclaims [] = pure ()
forgetReclaims paths = withPending $ \pending -> do
    directory <- journalDirectory
    forM_ paths $ \path -> try @IOException (removeFile (journalEntry directory path))
    pure (Map.withoutKeys pending (Set.fromList paths), ())

runReclaimer :: IO ()
runReclaimer = forever $ do
    retryTimer <- registerDelay (reclaimRetrySeconds * 1000000)
    atomically $ do
        (readTVar wakeVar >>= check) `orElse` (readTVar retryTimer >>= check)
        writeTVar wakeVar False
    outcome <- try @SomeException (runAppEffects reclaimPending)
    either (\err -> putStrLn ("Storage reclaim failed: " ++ displayException err)) pure outcome

reclaimPending :: (Nix :> es, ColdStorage :> es, StoreRelease :> es, IOE :> es) => Eff es ()
reclaimPending = do
    pending <- liftIO pendingReclaims
    unless (Map.null pending) $ do
        rerooted <- liftIO (filterM (storePathRooted . T.unpack) (Map.keys pending))
        liftIO (forgetReclaims rerooted)
        let candidates = Map.withoutKeys pending (Set.fromList rerooted)
        valid <- validPaths (map T.unpack (Map.keys candidates))
        case valid of
            Nothing -> liftIO (putStrLn "Storage reclaim postponed: cannot read which store paths are valid.")
            Just present -> do
                let (existing, gone) = Map.partitionWithKey (\path _ -> Set.member (T.unpack path) present) candidates
                liftIO (forgetReclaims (Map.keys gone))
                reclaimExisting existing

reclaimExisting :: (Nix :> es, ColdStorage :> es, StoreRelease :> es, IOE :> es) => Map Text Text -> Eff es ()
reclaimExisting existing = unless (Map.null existing) $ do
    shared <- storeReleaseConfigured
    coldConfigured <- coldStorageConfigured
    (deletable, coldKept) <-
        if shared || not coldConfigured
            then pure (existing, Map.empty)
            else removeColdCopies existing
    deletion <- deleteDeadStorePaths (Map.keys deletable)
    let removed = deletionRemoved deletion
        storeKept = Map.restrictKeys deletable (Set.fromList (deletionAlive deletion))
        kept = Map.union (Map.map (const keptOutputMessage) storeKept) (Map.map snd coldKept)
        owners = Map.union storeKept (Map.map fst coldKept)
    when (shared && not (null removed)) $ do
        liftIO (Released.markReleased (map T.unpack removed))
        releaseDeletedStorePaths removed
    liftIO $ forM_ removed $ \path -> clearOffloadError path >> recheckCold path
    restoreRoots (Map.keys kept)
    liftIO $ do
        recordDeletionRefusals (Map.fromList [(path, message) | (path, message) <- Map.toList kept, Map.lookup path owners == Just path])
        forgetReclaims (removed ++ Map.keys kept)
        unless (null (deletionUnsettled deletion)) $
            putStrLn ("Storage reclaim postponed for " ++ show (length (deletionUnsettled deletion)) ++ " path(s): nix store delete failed.")
        invalidate mempty{invalidOutputs = True}

restoreRoots :: (Nix :> es, StoreRelease :> es, IOE :> es) => [Text] -> Eff es ()
restoreRoots paths = forM_ paths $ \path -> do
    rooted <- liftIO (storePathRooted (T.unpack path))
    unless rooted $ do
        result <- rootStorePath (T.unpack path)
        either (\message -> liftIO (putStrLn ("Could not restore the GC root of " ++ T.unpack path ++ ": " ++ message))) pure result

removeColdCopies :: (ColdStorage :> es, IOE :> es) => Map Text Text -> Eff es (Map Text Text, Map Text (Text, Text))
removeColdCopies existing = do
    let (outputs, secondaries) = Map.partitionWithKey (==) existing
    outputOutcomes <- mapColdProvider (\path -> (,) path <$> removeColdCopy path) (Map.keys outputs)
    let refusedOutputs = Map.fromList [(path, message) | (path, Left message) <- outputOutcomes]
        (orphaned, eligible) = Map.partition (`Map.member` refusedOutputs) secondaries
    secondaryOutcomes <- mapColdProvider (\path -> (,) path <$> removeColdCopy path) (Map.keys eligible)
    let kept =
            Map.unions
                [ Map.mapWithKey (\path message -> (path, message)) refusedOutputs
                , Map.map (\owner -> (owner, Map.findWithDefault "" owner refusedOutputs)) orphaned
                , Map.fromList [(path, (Map.findWithDefault path path existing, message)) | (path, Left message) <- secondaryOutcomes]
                ]
    pure (Map.withoutKeys existing (Map.keysSet kept), kept)

removeColdCopy :: (ColdStorage :> es, IOE :> es) => Text -> Eff es (Either Text ())
removeColdCopy path = do
    status <- coldStatusFor path
    case status of
        Nothing -> pure (Left "Cannot check whether this output has files in cold storage, so it was not deleted. Try again when storage status is available.")
        Just cold
            | any isOffloadingFile (coldStatusFiles cold) -> pure (Left "This output is freezing to cold storage, so it was not deleted. Wait for it to finish, then try again.")
            | otherwise -> do
                deleted <- coldStorageDelete path
                case deleted of
                    Left message -> pure (Left ("Could not delete the output from cold storage: " <> message))
                    Right () -> do
                        liftIO (recheckCold path)
                        pure (Right ())

deleteDeadStorePaths :: (Nix :> es) => [Text] -> Eff es StoreDeletion
deleteDeadStorePaths paths = foldChunks mempty (chunksOf deleteChunkSize paths)
  where
    foldChunks deletion [] = pure deletion
    foldChunks deletion (chunk : rest) = do
        let alreadyRemoved = Set.fromList (deletionRemoved deletion)
        next <- deleteWithReferrers (filter (`Set.notMember` alreadyRemoved) chunk)
        foldChunks (deletion <> next) rest

deleteWithReferrers :: (Nix :> es) => [Text] -> Eff es StoreDeletion
deleteWithReferrers [] = pure mempty
deleteWithReferrers requested = do
    (code, out, _) <- runNixStoreCli ("--query" : "--referrers-closure" : map T.unpack requested)
    case code of
        ExitFailure _ -> pure (StoreDeletion [] [] requested)
        ExitSuccess -> do
            -- nix-store prints the closure topologically sorted with references first:
            -- https://github.com/NixOS/nix/blob/master/src/nix/nix-store/nix-store.cc (opQuery, qReferrersClosure)
            let referrersFirst = reverse (filter (not . T.null) (T.lines (TE.decodeUtf8Lenient out)))
            deletion <- deleteInOrder (chunksOf deleteChunkSize referrersFirst)
            let requestedSet = Set.fromList requested
                onlyRequested = filter (`Set.member` requestedSet)
            pure deletion{deletionAlive = onlyRequested (deletionAlive deletion), deletionUnsettled = onlyRequested (deletionUnsettled deletion)}

deleteInOrder :: (Nix :> es) => [[Text]] -> Eff es StoreDeletion
deleteInOrder [] = pure mempty
deleteInOrder (chunk : rest) = do
    deletion <- deleteChunk chunk
    if null (deletionUnsettled deletion)
        then (deletion <>) <$> deleteInOrder rest
        else pure (deletion <> StoreDeletion [] [] (concat rest))

deleteChunk :: (Nix :> es) => [Text] -> Eff es StoreDeletion
deleteChunk chunk = do
    (code, _, err) <- runNixCli ("store" : "delete" : "--skip-alive" : map T.unpack chunk)
    let reported = Set.fromList (mapMaybe deletedPathLine (T.lines (TE.decodeUtf8Lenient err)))
        (removed, remaining) = partition (`Set.member` reported) chunk
    pure $ case code of
        ExitSuccess -> StoreDeletion removed remaining []
        ExitFailure _ -> StoreDeletion removed [] remaining
  where
    deletedPathLine line = T.stripPrefix "deleting '" (T.strip line) >>= T.stripSuffix "'"

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf size items = let (chunk, rest) = splitAt size items in chunk : chunksOf size rest
