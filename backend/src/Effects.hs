{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Effects (
    AppEffects,
    App,
    AppM,
    Eval (..),
    Nix (..),
    LogStamp (..),
    Slurm (..),
    ColdStorage (..),
    StoreRelease (..),
    Inference (..),
    SubmitRequest (..),
    SlurmQuery (..),
    toHandler,
    evalJson,
    evalRaw,
    evalJsonApply,
    evalHistoryJsonApply,
    evalExpr,
    runNixCli,
    runNixStoreCli,
    localLogStamp,
    pathPresent,
    pathPresentValidity,
    pathValid,
    pathValidity,
    registerGcRoot,
    rootStorePath,
    registerStoreRoot,
    sendHolds,
    unrootStorePath,
    storePathRooted,
    rootDerivationForJob,
    unrootDerivationRoot,
    unrootDerivationRootsForJob,
    listDerivationRootJobs,
    currentGcRootTargets,
    derivationRootTargets,
    uniquePath,
    ingestDirectory,
    probeMimeType,
    submitJob,
    querySlurm,
    cancelJob,
    coldStorageConfigured,
    coldStorageStatus,
    coldStorageOnload,
    coldStorageOffload,
    coldStorageDelete,
    storeReleaseConfigured,
    holdExistingGcRoots,
    releaseDeletedStorePaths,
    releaseStorePaths,
    retryPendingReleases,
    retryPendingSettles,
    publishDerivations,
    settleJobs,
    settleUpload,
    embedTexts,
    judgeCandidates,
) where

import ColdProvider (OffloadProgress)
import Control.Exception (IOException, displayException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Control.Monad.Except (ExceptT, mapExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import qualified Data.Vector.Unboxed as VU
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesPathExist, getHomeDirectory, getSymbolicLinkTarget, listDirectory, removeFile, removePathForcibly)
import System.Exit (ExitCode)
import System.FilePath (isRelative, takeFileName, (</>))
import System.IO (hClose, openTempFile)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, type (:>))
import Effectful.Dispatch.Dynamic (send)
import Ingest (IngestResult)
import NixEvaluator (EvalFailure, HistoryEvaluator, RepoSource)
import ProviderHttp (JudgeTask)
import qualified Released
import Servant.Server (ServerError)
import StoreReleaseSignal (requestStoreReleaseRetry)
import Servant.Server.Internal.Handler (Handler (..))

type AppEffects = '[Eval, Nix, Slurm, ColdStorage, StoreRelease, Inference, IOE]

type App es = (Eval :> es, Nix :> es, Slurm :> es, ColdStorage :> es, StoreRelease :> es, Inference :> es, IOE :> es)

type AppM = ExceptT ServerError (Eff AppEffects)

toHandler :: (forall x. Eff AppEffects x -> IO x) -> AppM a -> Handler a
toHandler runEffects = Handler . mapExceptT runEffects

data Eval :: Effect where
    EvalJson :: RepoSource -> String -> Eval m (Either String ByteString)
    EvalRaw :: RepoSource -> String -> Eval m (Either String ByteString)
    EvalJsonApply :: RepoSource -> String -> String -> Eval m (Either String ByteString)
    EvalHistoryJsonApply :: HistoryEvaluator -> RepoSource -> String -> String -> Eval m (Either EvalFailure ByteString)
    EvalExpr :: String -> Eval m (Either String ByteString)

type instance DispatchOf Eval = Dynamic

data Nix :: Effect where
    RunNixCli :: [String] -> Nix m (ExitCode, ByteString, ByteString)
    RunNixStoreCli :: [String] -> Nix m (ExitCode, ByteString, ByteString)
    PathValid :: FilePath -> Nix m (Either LBS.ByteString Bool)
    RegisterGcRoot :: FilePath -> FilePath -> Nix m (Either String ())
    RegisterDerivationRoot :: FilePath -> FilePath -> Nix m (Either String ())
    IngestDirectory :: FilePath -> String -> (Integer -> Integer -> IO ()) -> Nix m (Either String IngestResult)
    ProbeMimeType :: FilePath -> Nix m (Maybe Text)
    LocalLogStamp :: FilePath -> Nix m (Maybe LogStamp)

type instance DispatchOf Nix = Dynamic

data LogStamp = LogStamp
    { logStampModified :: UTCTime
    , logStampSize :: Integer
    }
    deriving (Eq, Show)

data Slurm :: Effect where
    SubmitJob :: SubmitRequest -> Slurm m (Either String String)
    QuerySlurm :: SlurmQuery -> Slurm m (Either String String)
    CancelJob :: String -> Slurm m ()

type instance DispatchOf Slurm = Dynamic

data ColdStorage :: Effect where
    ColdStorageConfigured :: ColdStorage m Bool
    ColdStorageStatus :: Text -> ColdStorage m (Either Text ByteString)
    ColdStorageOnload :: Text -> FilePath -> ColdStorage m (Either Text ())
    ColdStorageOffload :: Text -> (OffloadProgress -> IO ()) -> ColdStorage m (Either Text ())
    ColdStorageDelete :: Text -> ColdStorage m (Either Text ())

type instance DispatchOf ColdStorage = Dynamic

data StoreRelease :: Effect where
    StoreReleaseConfigured :: StoreRelease m Bool
    StoreReleasePaths :: [Text] -> StoreRelease m (Either Text ())
    StoreReleaseHold :: [Text] -> StoreRelease m (Either Text ())
    StoreReleaseHoldStream :: [Text] -> StoreRelease m (Either Text ())
    StoreReleaseSettleJobs :: [String] -> StoreRelease m (Either Text ())
    StoreReleaseSettleUpload :: Text -> StoreRelease m (Either Text ())
    StoreReleasePublish :: [Text] -> StoreRelease m (Either Text ())

type instance DispatchOf StoreRelease = Dynamic

data Inference :: Effect where
    Embed :: [Text] -> Inference m (Either String [VU.Vector Float])
    JudgeCandidates :: JudgeTask -> Inference m (Either String (Map Int Double))

type instance DispatchOf Inference = Dynamic

data SubmitRequest = SubmitRequest
    { submitJobName :: String
    , submitComment :: String
    , submitOptions :: [String]
    , submitCommand :: [String]
    , submitDerivationPublished :: Bool
    }

data SlurmQuery
    = JobStatesByName String
    | JobIdsByName String
    | JobsByNames [String]
    | AllJobs
    | AllAccountingJobs

evalJson :: (Eval :> es) => RepoSource -> String -> Eff es (Either String ByteString)
evalJson source attr = send (EvalJson source attr)

evalRaw :: (Eval :> es) => RepoSource -> String -> Eff es (Either String ByteString)
evalRaw source attr = send (EvalRaw source attr)

evalJsonApply :: (Eval :> es) => RepoSource -> String -> String -> Eff es (Either String ByteString)
evalJsonApply source applyExpr attr = send (EvalJsonApply source applyExpr attr)

evalHistoryJsonApply :: (Eval :> es) => HistoryEvaluator -> RepoSource -> String -> String -> Eff es (Either EvalFailure ByteString)
evalHistoryJsonApply evaluator source applyExpr attr = send (EvalHistoryJsonApply evaluator source applyExpr attr)

evalExpr :: (Eval :> es) => String -> Eff es (Either String ByteString)
evalExpr = send . EvalExpr

runNixCli :: (Nix :> es) => [String] -> Eff es (ExitCode, ByteString, ByteString)
runNixCli = send . RunNixCli

runNixStoreCli :: (Nix :> es) => [String] -> Eff es (ExitCode, ByteString, ByteString)
runNixStoreCli = send . RunNixStoreCli

localLogStamp :: (Nix :> es) => FilePath -> Eff es (Maybe LogStamp)
localLogStamp = send . LocalLogStamp

pathValid :: (Nix :> es) => FilePath -> Eff es Bool
pathValid path = send (PathValid path) >>= either (const (pure False)) pure

pathValidity :: (Nix :> es) => FilePath -> Eff es (Either LBS.ByteString Bool)
pathValidity = send . PathValid

pathPresent :: (Nix :> es, IOE :> es) => FilePath -> Eff es Bool
pathPresent path = do
    released <- liftIO (Released.isReleased path)
    if released then pure False else pathValid path

pathPresentValidity :: (Nix :> es, IOE :> es) => FilePath -> Eff es (Either LBS.ByteString Bool)
pathPresentValidity path = do
    released <- liftIO (Released.isReleased path)
    if released then pure (Right False) else pathValidity path

registerGcRoot :: (Nix :> es) => FilePath -> FilePath -> Eff es (Either String ())
registerGcRoot gcRootPath outPath = send (RegisterGcRoot gcRootPath outPath)

rootStorePath :: (Nix :> es, StoreRelease :> es, IOE :> es) => FilePath -> Eff es (Either String ())
rootStorePath path = do
    result <- registerStoreRoot path
    case result of
        Right True -> sendHolds [path]
        _ -> pure ()
    pure (() <$ result)

registerStoreRoot :: (Nix :> es, StoreRelease :> es, IOE :> es) => FilePath -> Eff es (Either String Bool)
registerStoreRoot path = do
    gcRootPath <- liftIO $ gcRootPathFor path
    wasRooted <- liftIO $ rootTargets gcRootPath path
    liveRoot <- liftIO $ if wasRooted then doesPathExist path else pure False
    result <- if liveRoot then pure (Right ()) else registerGcRoot gcRootPath path
    configured <- storeReleaseConfigured
    case result of
        Left err -> pure (Left err)
        Right () -> liftIO $ do
            released <- Released.isReleased path
            pendingRelease <- Released.isPendingRelease path
            pendingHold <- Released.isPendingHold path
            let needsHold = configured && (not wasRooted || released || pendingRelease || pendingHold)
            when needsHold (Released.rememberHolds [path])
            Released.clearReleased [path]
            Released.forgetPendingReleases [path]
            pure (Right needsHold)

sendHolds :: (StoreRelease :> es, IOE :> es) => [FilePath] -> Eff es ()
sendHolds paths = unless (null paths) (runHolds paths)

runHolds :: (StoreRelease :> es, IOE :> es) => [FilePath] -> Eff es ()
runHolds paths = do
    result <-
        if length paths > 64
            then send (StoreReleaseHoldStream (map T.pack paths))
            else send (StoreReleaseHold (map T.pack paths))
    case result of
        Right () -> liftIO $ do
            Released.forgetHolds paths
            requestStoreReleaseRetry
        Left message -> liftIO $ putStrLn $ "Could not hold " ++ unwords paths ++ ": " ++ T.unpack message

holdExistingGcRoots :: (StoreRelease :> es, IOE :> es) => Eff es Bool
holdExistingGcRoots = do
    configured <- storeReleaseConfigured
    if not configured
        then pure True
        else do
            targets <- liftIO currentGcRootTargets
            if null targets
                then pure True
                else do
                    liftIO (Released.rememberHolds targets)
                    result <- send (StoreReleaseHoldStream (map T.pack targets))
                    case result of
                        Right () -> do
                            liftIO $ do
                                Released.forgetHolds targets
                                requestStoreReleaseRetry
                            pure True
                        Left message -> do
                            liftIO $ putStrLn $ "Could not hold existing GC roots: " ++ T.unpack message
                            pure False

currentGcRootTargets :: IO [FilePath]
currentGcRootTargets = do
    directory <- gcRootDir
    exists <- doesDirectoryExist directory
    if not exists
        then pure []
        else do
            entries <- listDirectory directory
            targets <- concat <$> forM entries (targetOf directory)
            pure (Set.toList (Set.fromList targets))
  where
    targetOf directory entry
        | entry == "derivations" = pure []
        | otherwise = do
            linked <- try @IOException (getSymbolicLinkTarget (directory </> entry))
            case linked of
                Left _ -> pure []
                Right target -> do
                    let resolved = if isRelative target then directory </> target else target
                    pure [resolved]

derivationRootTargets :: String -> IO [FilePath]
derivationRootTargets jobName = do
    directory <- (</> jobName) <$> derivationGcRootDirectory
    exists <- doesDirectoryExist directory
    if not exists
        then pure []
        else do
            entries <- listDirectory directory
            targets <- forM entries $ \entry -> do
                target <- getSymbolicLinkTarget (directory </> entry)
                pure $ if isRelative target then directory </> target else target
            pure (Set.toList (Set.fromList targets))

unrootStorePath :: (IOE :> es) => FilePath -> Eff es ()
unrootStorePath path = do
    gcRootPath <- liftIO $ gcRootPathFor path
    liftIO $ ignoreMissing $ removeFile gcRootPath

storePathRooted :: FilePath -> IO Bool
storePathRooted path = do
    gcRootPath <- gcRootPathFor path
    rootTargets gcRootPath path

rootTargets :: FilePath -> FilePath -> IO Bool
rootTargets root path = either (const False) (== path) <$> try @IOException (getSymbolicLinkTarget root)

rootDerivationForJob :: (Nix :> es, IOE :> es) => String -> FilePath -> Eff es (Either String FilePath)
rootDerivationForJob jobName drvPath = do
    created <- liftIO $ try @IOException $ newDerivationGcRootPath jobName
    case created of
        Left err ->
            return $ Left ("Could not create a GC root for " ++ drvPath ++ ": " ++ displayException err)
        Right gcRootPath -> do
            result <- registerDerivationRoot gcRootPath drvPath
            case result of
                Left err -> do
                    liftIO $ ignoreMissing $ removeFile gcRootPath
                    return (Left err)
                Right () -> return (Right gcRootPath)

unrootDerivationRoot :: (IOE :> es) => FilePath -> Eff es ()
unrootDerivationRoot gcRootPath = liftIO $ ignoreMissing $ removeFile gcRootPath

unrootDerivationRootsForJob :: (IOE :> es) => String -> Eff es ()
unrootDerivationRootsForJob jobName = liftIO $ do
    directory <- (</> jobName) <$> derivationGcRootDirectory
    ignoreMissing $ removePathForcibly directory

listDerivationRootJobs :: IO [String]
listDerivationRootJobs = do
    directory <- derivationGcRootDirectory
    exists <- doesDirectoryExist directory
    if exists then listDirectory directory else return []

registerDerivationRoot :: (Nix :> es) => FilePath -> FilePath -> Eff es (Either String ())
registerDerivationRoot gcRootPath drvPath = send (RegisterDerivationRoot gcRootPath drvPath)

gcRootDir :: IO FilePath
gcRootDir = (</> ".local" </> "state" </> "pointy" </> "gc-roots") <$> getHomeDirectory

gcRootPathFor :: FilePath -> IO FilePath
gcRootPathFor path = do
    directory <- gcRootDir
    createDirectoryIfMissing True directory
    return $ directory </> takeFileName path

derivationGcRootDirectory :: IO FilePath
derivationGcRootDirectory = (</> "derivations") <$> gcRootDir

newDerivationGcRootPath :: String -> IO FilePath
newDerivationGcRootPath jobName = do
    directory <- (</> jobName) <$> derivationGcRootDirectory
    createDirectoryIfMissing True directory
    uniquePath directory "root-"

uniquePath :: FilePath -> String -> IO FilePath
uniquePath directory template = do
    (path, handle) <- openTempFile directory template
    hClose handle
    removeFile path
    return path

ignoreMissing :: IO () -> IO ()
ignoreMissing action = do
    outcome <- try action :: IO (Either IOException ())
    case outcome of
        Left _ -> return ()
        Right () -> return ()

ingestDirectory :: (Nix :> es) => FilePath -> String -> (Integer -> Integer -> IO ()) -> Eff es (Either String IngestResult)
ingestDirectory directory name reportProgress = send (IngestDirectory directory name reportProgress)

probeMimeType :: (Nix :> es) => FilePath -> Eff es (Maybe Text)
probeMimeType = send . ProbeMimeType

submitJob :: (Slurm :> es) => SubmitRequest -> Eff es (Either String String)
submitJob = send . SubmitJob

querySlurm :: (Slurm :> es) => SlurmQuery -> Eff es (Either String String)
querySlurm = send . QuerySlurm

cancelJob :: (Slurm :> es) => String -> Eff es ()
cancelJob = send . CancelJob

coldStorageConfigured :: (ColdStorage :> es) => Eff es Bool
coldStorageConfigured = send ColdStorageConfigured

coldStorageStatus :: (ColdStorage :> es) => Text -> Eff es (Either Text ByteString)
coldStorageStatus = send . ColdStorageStatus

coldStorageOnload :: (ColdStorage :> es) => Text -> FilePath -> Eff es (Either Text ())
coldStorageOnload outPath = send . ColdStorageOnload outPath

coldStorageOffload :: (ColdStorage :> es) => Text -> (OffloadProgress -> IO ()) -> Eff es (Either Text ())
coldStorageOffload outPath = send . ColdStorageOffload outPath

coldStorageDelete :: (ColdStorage :> es) => Text -> Eff es (Either Text ())
coldStorageDelete = send . ColdStorageDelete

storeReleaseConfigured :: (StoreRelease :> es) => Eff es Bool
storeReleaseConfigured = send StoreReleaseConfigured

releaseStorePaths :: (StoreRelease :> es) => [Text] -> Eff es (Either Text ())
releaseStorePaths = send . StoreReleasePaths

publishDerivations :: (StoreRelease :> es, IOE :> es) => [FilePath] -> Eff es Bool
publishDerivations [] = pure False
publishDerivations derivations = do
    configured <- storeReleaseConfigured
    if not configured
        then pure False
        else do
            result <- send (StoreReleasePublish (map T.pack derivations))
            case result of
                Right () -> pure True
                Left message -> do
                    liftIO $ putStrLn $ "Could not publish " ++ show (length derivations) ++ " build recipe(s); each job publishes its own: " ++ T.unpack message
                    pure False

settleJobs :: (StoreRelease :> es, IOE :> es) => [String] -> Eff es ()
settleJobs ids = do
    configured <- storeReleaseConfigured
    when (configured && not (null ids)) $ do
        liftIO (Released.rememberSettleJobs ids)
        runSettleJobs ids

settleUpload :: (StoreRelease :> es, IOE :> es) => Text -> Eff es ()
settleUpload path = do
    configured <- storeReleaseConfigured
    when configured $ do
        liftIO (Released.rememberSettleUpload (T.unpack path))
        runSettleUpload path

runSettleJobs :: (StoreRelease :> es, IOE :> es) => [String] -> Eff es ()
runSettleJobs ids = do
    result <- send (StoreReleaseSettleJobs ids)
    case result of
        Right () -> liftIO $ do
            Released.forgetSettleJobs ids
            requestStoreReleaseRetry
        Left message -> liftIO $ putStrLn $ "Could not settle Slurm job(s) " ++ unwords ids ++ ": " ++ T.unpack message

runSettleUpload :: (StoreRelease :> es, IOE :> es) => Text -> Eff es ()
runSettleUpload path = do
    result <- send (StoreReleaseSettleUpload path)
    case result of
        Right () -> liftIO $ do
            Released.forgetSettleUpload (T.unpack path)
            requestStoreReleaseRetry
        Left message -> liftIO $ putStrLn $ "Could not settle the upload " ++ T.unpack path ++ ": " ++ T.unpack message

retryPendingSettles :: (StoreRelease :> es, IOE :> es) => Eff es ()
retryPendingSettles = do
    configured <- storeReleaseConfigured
    when configured $ do
        jobs <- liftIO Released.pendingSettleJobs
        unless (null jobs) (runSettleJobs jobs)
        uploads <- liftIO Released.pendingSettleUploads
        forM_ uploads $ \path -> runSettleUpload (T.pack path)
        holds <- liftIO Released.pendingHolds
        unless (null holds) (runHolds holds)

releaseDeletedStorePaths :: (StoreRelease :> es, IOE :> es) => [Text] -> Eff es ()
releaseDeletedStorePaths paths = do
    configured <- storeReleaseConfigured
    when configured $ do
        let names = map T.unpack paths
        liftIO (Released.rememberPendingReleases names)
        result <- deliverReleases names
        case result of
            Right () -> pure ()
            Left message -> liftIO $ putStrLn ("Could not release the output from the shared store: " ++ T.unpack message)

retryPendingReleases :: (StoreRelease :> es, IOE :> es) => Eff es ()
retryPendingReleases = do
    configured <- storeReleaseConfigured
    when configured $ do
        paths <- liftIO Released.pendingReleases
        unless (null paths) $ do
            result <- deliverReleases paths
            case result of
                Right () -> pure ()
                Left message -> liftIO $ putStrLn ("Could not re-send the released store paths: " ++ T.unpack message)

deliverReleases :: (StoreRelease :> es, IOE :> es) => [FilePath] -> Eff es (Either Text ())
deliverReleases paths = do
    result <- releaseStorePaths (map T.pack paths)
    case result of
        Right () -> do
            liftIO (Released.forgetPendingReleases paths)
            rerooted <- liftIO (filterM storePathRooted paths)
            unless (null rerooted) $ do
                liftIO (Released.rememberHolds rerooted)
                runHolds rerooted
            liftIO requestStoreReleaseRetry
        Left _ -> pure ()
    pure result

embedTexts :: (Inference :> es) => [Text] -> Eff es (Either String [VU.Vector Float])
embedTexts = send . Embed

judgeCandidates :: (Inference :> es) => JudgeTask -> Eff es (Either String (Map Int Double))
judgeCandidates task = send (JudgeCandidates task)
