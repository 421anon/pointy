{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Handlers.Storage (
    deleteColdCopy,
    deleteRevisionHandler,
    deleteRevisionPaths,
    deleteStorePaths,
    deletableRevisionPaths,
    HeadUpload (..),
    offloadHandler,
    offloadStepHandler,
    onloadRevisionHandler,
    onloadStepHandler,
    pathInfos,
    revisionColdSummary,
    HeadStep (..),
    RunningJob (..),
    runningRefusal,
    runningStepStates,
    stepInputClosures,
    runStorageCenter,
    storageHandler,
    uploadPathsStillUsed,
    validDeletionPaths,
    withPathMutationLock,
    withStorageMutationLockEff,
) where

import Bisect (bisectBatch)
import BuildLog (DrvSpec (..), decodeDrvSpecs, validPaths)
import BuildRunner (BuildKey (..), JobComment (..), SlurmJob (..), buildKeyForOutPath, decodeJobComment, isRunningState, parseSlurmJobLine, unBuildKey)
import ClusterBus (latestSlurmJobs)
import ColdProvider (ColdFile (..), ColdStatus (..), OffloadProgress (..))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (replicateConcurrently_)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, retry, writeTVar)
import Control.Exception (IOException, SomeException, bracket_, displayException, try)
import Control.Monad (forM, join, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.List (foldl', nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import EffectRunner (runAppEffects)
import Effectful (Eff, IOE, UnliftStrategy (SeqUnlift), liftIO, withEffToIO, (:>))
import EvalOutput (evalOutputText)
import Effects (AppEffects, AppM, ColdStorage, Eval, Nix, SlurmQuery (..), StoreRelease, coldStorageConfigured, coldStorageDelete, coldStorageOffload, currentGcRootTargets, derivationRootTargets, pathPresentValidity, pathValid, pathValidity, querySlurm, releaseDeletedStorePaths, rootStorePath, runNixCli, runNixStoreCli, storeReleaseConfigured, unrootStorePath)
import Handlers.Cold (clearRefusalsAndBroadcast, coldStatusFor, isOffloadingFile, mapColdProvider, onloadable, startOnload)
import Handlers.RunStep (ExtrasTarget (..), getExtrasTarget)
import Handlers.StepOutput (resolveStepOutPath)
import Ingest (storeRefName)
import NixEvaluator (EvalFailure (..), historyEvaluatorWorkers)
import NixStore (rootedPath)
import Processes (cli)
import qualified Released
import Servant (NoContent (..), ServerError (..), err400, err409, err500, err502, err503)
import StepEvaluations (CachedStep (..), RevisionKind (..), StepEvaluations, appendEvaluationRecords, evaluatedCommit, kindLabel, loadStepEvaluations, recordEvaluation)
import StorageBus (ColdRecheck (..), Invalidation (..), OffloadState (..), StorageBlocker (..), StorageCapacity (..), StorageRevision (..), StorageView (..), beginOffload, clearOffloadError, currentView, endOffload, invalidate, knownColdCapacity, knownColdDatasets, knownColdStatuses, offloadStates, parseStorageCapacity, publishView, recordOffloadProgress, recheckCold, revisionMovable, takeInvalidation, trackPaths, viewInputsChanged)
import StorageGraph (PathInfo (..), RevisionAccount (..), StoreAccounting (..), accountStore)
import StorageHistory (ColdSummary (..), RevisionSeed (..), combineCold, parseHistory, revisionsFromHistory, summarizeCold)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import UserRepo (commitContext, commitContextEff, runGitIn, runHistoryEvalJsonApplyInRepo, runNixEvalJsonApplyInRepo, runNixEvalRawInRepo, userRepoPath)

data HeadStep = HeadStep
    { headStepName :: Text
    , headStepOutput :: Text
    , headStepCertificate :: Text
    }
    deriving (Eq, Show)

instance FromJSON HeadStep where
    parseJSON = withObject "head step" $ \fields ->
        HeadStep
            <$> fields .:? "name" .!= ""
            <*> fields .: "output"
            <*> fields .: "certificate"

newtype PathInfos = PathInfos (Map Text PathInfo)

instance FromJSON PathInfos where
    parseJSON = withObject "store path infos" $ \fields ->
        PathInfos . Map.fromList
            <$> forM (KeyMap.toList fields) (\(key, value) -> (,) (Key.toText key) <$> parseJSON value)

instance FromJSON PathInfo where
    parseJSON = withObject "store path info" $ \fields ->
        PathInfo
            <$> fields .: "narSize"
            <*> fields .:? "references" .!= []

newtype EvalEntry = EvalEntry (Int, CachedStep)

instance FromJSON EvalEntry where
    parseJSON = withObject "step evaluation" $ \fields -> do
        stepId <- fields .: "id"
        name <- fields .:? "name" .!= ""
        path <- fields .:? "path"
        kind <- fields .: "kind"
        pure (EvalEntry (stepId, CachedStep name path kind))

data StoreSnapshot = StoreSnapshot
    { snapshotInfos :: Map Text PathInfo
    , snapshotRoots :: Set Text
    , snapshotOutputs :: Set Text
    , snapshotAccounting :: StoreAccounting
    }

emptyAccounting :: StoreAccounting
emptyAccounting = StoreAccounting 0 Map.empty

data Caches = Caches
    { cachedHead :: Maybe Text
    , cachedRelevant :: [(Text, UTCTime)]
    , cachedHeadSteps :: Either Text (Map Int HeadStep)
    , cachedStore :: Maybe StoreSnapshot
    , cachedHistoryError :: Maybe Text
    }

scanRetryDelaySeconds :: Int
scanRetryDelaySeconds = 60

pathInfoChunkSize :: Int
pathInfoChunkSize = 200

coalesceMicros :: Int
coalesceMicros = 500000

capacityCacheSeconds :: NominalDiffTime
capacityCacheSeconds = 30

capacityCommandTimeout :: Int
capacityCommandTimeout = 5000000

{-# NOINLINE cachesVar #-}
cachesVar :: TVar Caches
cachesVar = unsafePerformIO (newTVarIO (Caches Nothing [] (Left "The repository has not been read yet.") Nothing Nothing))

{-# NOINLINE evaluationsRef #-}
evaluationsRef :: MVar (Maybe StepEvaluations)
evaluationsRef = unsafePerformIO (newMVar Nothing)

{-# NOINLINE movablePathsVar #-}
movablePathsVar :: TVar (Map Int (Set Text))
movablePathsVar = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE rewarmablePathsVar #-}
rewarmablePathsVar :: TVar (Map Int (Set Text))
rewarmablePathsVar = unsafePerformIO (newTVarIO Map.empty)

data ScanState = ScanState
    { scanRunning :: Bool
    , scanUnavailable :: Maybe (UTCTime, Text)
    }

data ScanQueue = ScanQueue
    { queuePending :: [Text]
    , queueFailure :: Maybe (UTCTime, Text)
    }

{-# NOINLINE scanStateRef #-}
scanStateRef :: MVar ScanState
scanStateRef = unsafePerformIO (newMVar (ScanState False Nothing))

{-# NOINLINE capacityCacheRef #-}
capacityCacheRef :: MVar (Maybe (UTCTime, Maybe StorageCapacity))
capacityCacheRef = unsafePerformIO (newMVar Nothing)

storageHandler :: AppM StorageView
storageHandler = liftIO $ do
    invalidate mempty{invalidOutputs = True, invalidView = True, invalidBroadcast = True}
    atomically (currentView >>= maybe retry pure)

offloadHandler :: Int -> Maybe Text -> AppM NoContent
offloadHandler stepId mCommit = do
    configured <- lift coldStorageConfigured
    unless configured $ throwError err400{errBody = "Cold storage is not configured."}
    outPath <- resolveStepOutPath stepId mCommit
    withStorageMutationLock $ do
        paths <- rootedPathsFor outPath
        mapM_ refusePathBusy paths
        unless (null paths) $
            liftIO $ void $ forkIO $ mapM_ offloadPath paths
        pure NoContent
  where
    offloadPath outPath = do
        outcome <- runAppEffects (runExceptT (withStorageMutationLock $ do
            refusePathBusy outPath
            liftIO (beginOffload outPath)))
        case outcome of
            Left _ -> pure ()
            Right started -> when started $ do
                result <- try (runAppEffects (coldStorageOffload outPath (recordOffloadProgress outPath)))
                endOffload outPath (either (\(err :: SomeException) -> Left (T.pack (displayException err))) id result)

offloadStepHandler :: Int -> AppM NoContent
offloadStepHandler stepId = do
    configured <- lift coldStorageConfigured
    unless configured $ throwError err400{errBody = "Cold storage is not configured."}
    withStorageMutationLock $ do
        paths <- liftIO (Map.findWithDefault Set.empty stepId <$> readTVarIO movablePathsVar)
        mapM_ refusePathBusy (Set.toList paths)
        unless (Set.null paths) $
            liftIO $ void $ forkIO $ mapM_ offloadPath (Set.toList paths)
        pure NoContent
  where
    offloadPath outPath = do
        outcome <- runAppEffects (runExceptT (withStorageMutationLock $ do
            refusePathBusy outPath
            liftIO (beginOffload outPath)))
        case outcome of
            Left _ -> pure ()
            Right started -> when started $ do
                result <- try (runAppEffects (coldStorageOffload outPath (recordOffloadProgress outPath)))
                endOffload outPath (either (\(err :: SomeException) -> Left (T.pack (displayException err))) id result)

onloadRevisionHandler :: Int -> Maybe Text -> AppM NoContent
onloadRevisionHandler stepId mCommit = do
    configured <- lift coldStorageConfigured
    unless configured $ throwError err400{errBody = "Cold storage is not configured."}
    outPath <- resolveStepOutPath stepId mCommit
    onloadOutPaths =<< rootedPathsFor outPath

onloadStepHandler :: Int -> AppM NoContent
onloadStepHandler stepId = do
    configured <- lift coldStorageConfigured
    unless configured $ throwError err400{errBody = "Cold storage is not configured."}
    paths <- liftIO (Set.toList . Map.findWithDefault Set.empty stepId <$> readTVarIO rewarmablePathsVar)
    onloadOutPaths paths

onloadOutPaths :: [Text] -> AppM NoContent
onloadOutPaths paths = do
    withStorageMutationLock $ do
        mapM_ refusePathBusy paths
        mapM_ refuseOffloadRunning paths
    statuses <- lift $ mapColdProvider (\outPath -> fmap ((,) outPath) (coldStatusFor outPath)) paths
    when (any (isNothing . snd) statuses) $
        throwError err503{errBody = "Cannot read the cold storage status. Try again when storage status is available."}
    when (any (maybe False (any isOffloadingFile . coldStatusFiles) . snd) statuses) $
        throwError err409{errBody = "This output is freezing to cold storage. Wait for it to finish, then try again."}
    let requests =
            [ (outPath, file)
            | (outPath, Just cold) <- statuses
            , file <- filter onloadable (coldStatusFiles cold)
            ]
    outcomes <- lift $ mapColdProvider (\(outPath, file) -> startOnload outPath (T.unpack (coldFilePath file))) requests
    let failures =
            [ coldFilePath file <> ": " <> message
            | ((_, file), Left message) <- zip requests outcomes
            ]
    unless (null failures) $
        throwError err502{errBody = LBS.fromStrict (TE.encodeUtf8 ("Could not start rewarming: " <> T.intercalate "; " failures))}
    pure NoContent

rootedPathsFor :: Text -> AppM [Text]
rootedPathsFor outPath = do
    snapshot <- currentStore
    case snapshot of
        Left message -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 message)}
        Right store -> pure $ case Map.lookup outPath (accountingRevisions (snapshotAccounting store)) of
            Just account -> accountRooted account
            Nothing -> [outPath]

deleteRevisionHandler :: Int -> Maybe Text -> AppM NoContent
deleteRevisionHandler stepId mCommit = do
    withStorageMutationLock $ do
        targetCommit <- case mCommit of
            Just commit -> pure commit
            Nothing -> do
                repoPath <- liftIO userRepoPath
                headResult <- liftIO (repoHead repoPath)
                case headResult of
                    Left message -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 ("Cannot read the user repository's HEAD: " <> message))}
                    Right headCommit -> pure headCommit
        outPath <- resolveStepOutPath stepId (Just targetCommit)
        mExtrasPath <- extrasPathAtRevision stepId (Just targetCommit)
        snapshot <- currentStore
        store <- case snapshot of
            Left message -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 message)}
            Right store -> pure store
        certificate <- certificateForPath stepId (Just targetCommit) outPath
        let accounting = snapshotAccounting store
            rooted = case Map.lookup outPath (accountingRevisions accounting) of
                Just account -> map T.unpack (accountRooted account)
                Nothing -> []
            baseRoots = [T.unpack outPath, T.unpack certificate] ++ maybe [] pure mExtrasPath
            candidates = nub (rooted ++ baseRoots)
        valid <- validDeletionPaths candidates
        let outputPath = T.unpack outPath
            paths = case filter (== outputPath) valid of
                [] -> []
                _ -> outputPath : filter (/= outputPath) valid
        case paths of
            [] -> pure ()
            _ -> do
                protected <- protectedUploadPaths stepId targetCommit outPath paths
                when (outputPath `Set.member` protected) $
                    throwError err409{errBody = "This output is still needed by another step at the branch head. It has been kept."}
                let deletion = deletableRevisionPaths paths protected
                mapM_ refusePathBusy (map T.pack deletion)
                mapM_ refuseOffloadRunning (map T.pack deletion)
                shared <- lift storeReleaseConfigured
                deleteRevisionPaths shared deletion
        liftIO $ do
            clearRefusalsAndBroadcast outPath
            recheckCold outPath
            invalidate mempty{invalidOutputs = True}
        pure NoContent

validDeletionPaths :: (Nix :> es) => [FilePath] -> ExceptT ServerError (Eff es) [FilePath]
validDeletionPaths candidates = do
    outcomes <- lift $ forM (nub candidates) $ \path -> (,) path <$> pathValidity path
    case [T.strip (TE.decodeUtf8Lenient (LBS.toStrict message)) | (_, Left message) <- outcomes] of
        message : _ ->
            throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 ("Cannot check whether the output exists: " <> message))}
        [] -> pure [path | (path, Right True) <- outcomes]

deleteRevisionPaths :: (Nix :> es, ColdStorage :> es, StoreRelease :> es, IOE :> es) => Bool -> [FilePath] -> ExceptT ServerError (Eff es) ()
deleteRevisionPaths shared paths = case nub paths of
    [] -> pure ()
    output : rest -> do
        unless shared (deleteColdCopy (T.pack output))
        lift (removeStoreRoots (output : rest))
        (deletedOutput, outputFailure) <- lift (deleteStorePathsBestEffort [output])
        case deletedOutput of
            [] -> do
                restoreStoreRoots (output : rest)
                throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 (refusalMessage output outputFailure))}
            _ -> do
                (deletedRest, keptRest) <- deleteSecondaryPaths shared rest
                let deleted = output : deletedRest
                when shared $ do
                    liftIO (Released.markReleased deleted)
                    lift (releaseDeletedStorePaths (map T.pack deleted))
                restoreStoreRoots keptRest
                liftIO (mapM_ (clearOffloadError . T.pack) deleted)

deleteSecondaryPaths :: (Nix :> es, ColdStorage :> es, IOE :> es) => Bool -> [FilePath] -> ExceptT ServerError (Eff es) ([FilePath], [FilePath])
deleteSecondaryPaths shared = go [] []
  where
    go deleted kept [] = pure (reverse deleted, reverse kept)
    go deleted kept (path : rest) = do
        removable <- if shared then pure True else secondaryColdCopyRemoved path
        if not removable
            then go deleted (path : kept) rest
            else do
                (outcome, _) <- lift (deleteStorePathsBestEffort [path])
                case outcome of
                    [] -> go deleted (path : kept) rest
                    _ -> go (path : deleted) kept rest

secondaryColdCopyRemoved :: (ColdStorage :> es, IOE :> es) => FilePath -> ExceptT ServerError (Eff es) Bool
secondaryColdCopyRemoved path = do
    configured <- lift coldStorageConfigured
    if not configured
        then pure True
        else do
            cold <- lift (coldStatusFor (T.pack path))
            case cold of
                Nothing -> pure False
                Just status
                    | any isOffloadingFile (coldStatusFiles status) -> pure False
                    | otherwise -> do
                        deleted <- lift (coldStorageDelete (T.pack path))
                        case deleted of
                            Left _ -> pure False
                            Right () -> do
                                liftIO (recheckCold (T.pack path))
                                pure True

deletableRevisionPaths :: [FilePath] -> Set FilePath -> [FilePath]
deletableRevisionPaths paths protected = filter (`Set.notMember` protected) (nub paths)

isUploadPath :: FilePath -> Bool
isUploadPath path =
    let (hash, suffix) = span (/= '-') (takeFileName path)
    in length hash == 32 && suffix == '-' : storeRefName

data HeadUpload = HeadUpload
    { headUploadKnown :: Bool
    , headUploadHash :: Maybe Text
    }
    deriving (Eq, Show)

instance FromJSON HeadUpload where
    parseJSON = withObject "head upload" $ \fields ->
        HeadUpload <$> fields .: "known" <*> fields .:? "hash"

uploadPathsStillUsed :: Maybe Int -> Map Int HeadUpload -> Map FilePath Text -> [FilePath] -> Set FilePath
uploadPathsStillUsed ignoredStep uploads hashes paths =
    if any unusable relevant || any unknownHash uploadPaths
        then Set.fromList uploadPaths
        else Set.fromList
            [ path
            | path <- uploadPaths
            , Just hash <- [Map.lookup path hashes]
            , hash `Set.member` referenced
            ]
  where
    unknownHash path = maybe True (not . isSriHash) (Map.lookup path hashes)
    relevant = maybe uploads (\stepId -> Map.delete stepId uploads) ignoredStep
    uploadPaths = filter isUploadPath paths
    unusable upload =
        not (headUploadKnown upload)
            || maybe False (not . isSriHash) (headUploadHash upload)
    isSriHash = T.isPrefixOf "sha256-" . T.strip
    referenced =
        Set.fromList
            [ T.strip hash
            | upload <- Map.elems relevant
            , headUploadKnown upload
            , Just hash <- [headUploadHash upload]
            ]

protectedUploadPaths :: Int -> Text -> Text -> [FilePath] -> AppM (Set FilePath)
protectedUploadPaths stepId targetCommit outPath candidates = do
    let uploads = filter isUploadPath candidates
    if null uploads
        then pure Set.empty
        else do
            repoPath <- liftIO userRepoPath
            headResult <- liftIO (repoHead repoPath)
            let keepAll = Set.fromList uploads
            case headResult of
                Left _ -> pure keepAll
                Right headCommit -> do
                    uploadsAtHead <- evalHeadUploadHashes headCommit
                    case uploadsAtHead of
                        Left _ -> pure keepAll
                        Right knownUploads -> do
                            hashes <- lift (pathNarHashes uploads)
                            case hashes of
                                Left _ -> pure keepAll
                                Right pathHashes -> do
                                    sameOutput <- if targetCommit == headCommit
                                        then pure True
                                        else do
                                            atHead <- lift $ runExceptT $ do
                                                ctx <- commitContextEff repoPath headCommit
                                                runNixEvalRawInRepo ctx ("#pointy.steps." ++ show stepId ++ ".outPath")
                                            pure (fmap evalOutputText atHead == Right outPath)
                                    pure $ uploadPathsStillUsed (if sameOutput then Just stepId else Nothing) knownUploads pathHashes uploads

evalHeadUploadHashes :: Text -> AppM (Either Text (Map Int HeadUpload))
evalHeadUploadHashes commit = do
    repoPath <- liftIO userRepoPath
    resolved <- lift $ runExceptT $ do
        ctx <- commitContextEff repoPath commit
        output <- runNixEvalJsonApplyInRepo ctx headUploadHashesExpression "#pointy.steps"
        case eitherDecodeStrict' output :: Either String (Map Int HeadUpload) of
            Left message -> throwError ("Cannot decode upload references: " ++ message)
            Right uploads -> pure uploads
    pure (first T.pack resolved)

headUploadHashesExpression :: String
headUploadHashesExpression =
    unlines
        [ "steps:"
        , "builtins.mapAttrs (id: s:"
        , "  let reference = builtins.tryEval ("
        , "    let uploaded = s.def.args.uploaded or null;"
        , "    in if uploaded == null then null else uploaded.hash or null);"
        , "  in { known = reference.success; hash = if reference.success && builtins.isString reference.value then reference.value else null; }) steps"
        ]

newtype NarHashInfos = NarHashInfos (Map Text (Maybe NarHashInfo))

instance FromJSON NarHashInfos where
    parseJSON = withObject "store path hashes" $ \fields ->
        NarHashInfos . Map.fromList
            <$> forM (KeyMap.toList fields) (\(key, value) -> (,) (Key.toText key) <$> parseJSON value)

newtype NarHashInfo = NarHashInfo {narHashValue :: Text}

instance FromJSON NarHashInfo where
    parseJSON = withObject "store path hash" $ \fields -> NarHashInfo <$> fields .: "narHash"

pathNarHashes :: (Nix :> es) => [FilePath] -> Eff es (Either Text (Map FilePath Text))
pathNarHashes [] = pure (Right Map.empty)
pathNarHashes paths = do
    (code, output, err) <- runNixCli (["--offline", "path-info", "--json", "--json-format", "1"] ++ paths)
    pure $ case code of
        ExitFailure _ -> Left ("Cannot read store hashes: " <> T.strip (TE.decodeUtf8Lenient err))
        ExitSuccess ->
            case eitherDecodeStrict' output :: Either String NarHashInfos of
                Left message -> Left ("Cannot decode store hashes: " <> T.pack message)
                Right (NarHashInfos infos) ->
                    Right (Map.fromList [(T.unpack path, narHashValue info) | (path, Just info) <- Map.toList infos])

refusalMessage :: FilePath -> Maybe Text -> Text
refusalMessage _ (Just message) = "The store refused to delete this output: " <> message
refusalMessage _ Nothing = "This output could not be deleted because it is still shared elsewhere. It has been kept."

extrasPathAtRevision :: Int -> Maybe Text -> AppM (Maybe FilePath)
extrasPathAtRevision stepId mCommit = do
    commit <- case mCommit of
        Just revision -> pure (Just revision)
        Nothing -> cachedHead <$> liftIO (readTVarIO cachesVar)
    case commit of
        Nothing -> pure Nothing
        Just revision -> do
            repoPath <- liftIO userRepoPath
            resolved <- lift $ runExceptT $ do
                ctx <- commitContextEff repoPath revision
                target <- getExtrasTarget ctx stepId
                pure (extrasTargetPath <$> target)
            case resolved of
                Left _ -> pure Nothing
                Right Nothing -> pure Nothing
                Right (Just path) -> pure (Just path)

deleteColdCopy :: (ColdStorage :> es, IOE :> es) => Text -> ExceptT ServerError (Eff es) ()
deleteColdCopy outPath = do
    configured <- lift coldStorageConfigured
    when configured $ do
        cold <- lift (coldStatusFor outPath)
        case cold of
            Nothing -> throwError err503{errBody = "Cannot check whether this output has files in cold storage. Try again when storage status is available."}
            Just status
                | any isOffloadingFile (coldStatusFiles status) ->
                    throwError err409{errBody = "This output is freezing to cold storage. Wait for it to finish, then try again."}
                | otherwise -> do
                    deleted <- lift (coldStorageDelete outPath)
                    case deleted of
                        Left message -> throwError err502{errBody = LBS.fromStrict (TE.encodeUtf8 ("Could not delete the output from cold storage: " <> message))}
                        Right () -> liftIO (recheckCold outPath)

restoreStoreRoots :: (Nix :> es, StoreRelease :> es, IOE :> es) => [FilePath] -> ExceptT ServerError (Eff es) ()
restoreStoreRoots roots = do
    failures <- lift $ fmap catMaybes $ forM roots $ \path -> do
        result <- rootStorePath path
        case result of
            Right () -> pure Nothing
            Left message -> do
                valid <- pathValid path
                pure $ if valid then Just (path ++ ": " ++ message) else Nothing
    case failures of
        message : _ ->
            throwError err500{errBody = LBS.fromStrict (TE.encodeUtf8 ("The output was kept, but its GC root could not be restored: " <> T.pack message))}
        [] -> pure ()

deleteStorePaths :: Nix :> es => [FilePath] -> Eff es (Either Text ())
deleteStorePaths paths = do
    (_, failure) <- deleteStorePathsBestEffort paths
    pure (maybe (Right ()) Left failure)

deleteStorePathsBestEffort :: Nix :> es => [FilePath] -> Eff es ([FilePath], Maybe Text)
deleteStorePathsBestEffort = go [] Nothing
  where
    go deleted failure [] = pure (reverse deleted, failure)
    go deleted failure (path : rest) = do
        (code, _, err) <- runNixStoreCli ["--delete", path]
        case code of
            ExitSuccess -> go (path : deleted) failure rest
            ExitFailure _ -> go deleted (maybe (Just (storeErrorLine (TE.decodeUtf8Lenient err))) Just failure) rest

{-# NOINLINE pathMutationSemaphore #-}
pathMutationSemaphore :: QSem
pathMutationSemaphore = unsafePerformIO (newQSem 1)

withStorageMutationLock :: (IOE :> es) => ExceptT ServerError (Eff es) a -> ExceptT ServerError (Eff es) a
withStorageMutationLock action = ExceptT (withStorageMutationLockEff (runExceptT action))

withStorageMutationLockEff :: (IOE :> es) => Eff es a -> Eff es a
withStorageMutationLockEff action = withEffToIO SeqUnlift $ \unlift ->
    withPathMutationLock (unlift action)

withPathMutationLock :: IO a -> IO a
withPathMutationLock = bracket_ (waitQSem pathMutationSemaphore) (signalQSem pathMutationSemaphore)

storeErrorLine :: Text -> Text
storeErrorLine stderr =
    case [T.strip line | line <- T.lines stderr, "error:" `T.isInfixOf` line] of
        [] -> T.strip stderr
        errors -> last errors

removeStoreRoots :: IOE :> es => [FilePath] -> Eff es ()
removeStoreRoots = mapM_ unrootStorePath

certificatePreparationError :: String -> ServerError
certificatePreparationError reason = err500{errBody = LBS.fromStrict (TE.encodeUtf8 ("Cannot prepare the output's certificate revision: " <> T.pack reason))}

certificateForPath :: Int -> Maybe Text -> Text -> AppM Text
certificateForPath stepId mCommit outPath = case mCommit of
    Just commit -> do
        repoPath <- liftIO userRepoPath
        ctx <- ExceptT $ either (Left . certificatePreparationError) Right <$> runExceptT (commitContextEff repoPath commit)
        result <- lift $ runExceptT $ runNixEvalRawInRepo ctx ("#pointy.steps." ++ show stepId ++ ".certificate.outPath")
        either (const (pure outPath)) (pure . evalOutputText) result
    Nothing -> do
        caches <- liftIO (readTVarIO cachesVar)
        case cachedHeadSteps caches of
            Left err -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 err)}
            Right steps -> case headStepCertificate <$> Map.lookup stepId steps of
                Just certificate -> pure certificate
                Nothing -> throwError err503{errBody = "Cannot resolve the output's certificate."}

refusePathBusy :: Text -> AppM ()
refusePathBusy outPath = do
    caches <- liftIO (readTVarIO cachesVar)
    running <- runningSteps
    case (cachedHeadSteps caches, running) of
        (Left err, _) -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 err)}
        (_, Left err) -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 err)}
        (Right steps, Right states) -> do
            closures <- lift (stepInputClosures states)
            case runningRefusal steps states closures outPath of
                Just blocker -> throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 (storageBlockerMessage blocker))}
                Nothing -> pure ()

refuseOffloadRunning :: Text -> AppM ()
refuseOffloadRunning outPath = do
    offloads <- liftIO offloadStates
    case Map.lookup outPath offloads of
        Just (OffloadRunning _) ->
            throwError err409{errBody = "This output is freezing to cold storage. Wait for it to finish, then try again."}
        _ -> pure ()

data RunningJob = RunningJob
    { runningJobState :: Text
    , runningJobKind :: String
    , runningJobStep :: Int
    , runningJobOutPath :: String
    }
    deriving (Eq, Show)

runningJobQueued :: RunningJob -> Bool
runningJobQueued job = runningJobState job `elem` ["PENDING", "CONFIGURING"]

type RunningJobKey = (Int, String)

runningSteps :: AppM (Either Text (Map RunningJobKey RunningJob))
runningSteps = do
    result <- lift (querySlurm AllJobs)
    pure $ case result of
        Left err -> Left (T.pack err)
        Right output -> Right (runningStepStates (mapMaybe parseSlurmJobLine (lines output)))

runningStepStates :: [SlurmJob] -> Map RunningJobKey RunningJob
runningStepStates jobs =
    Map.fromListWith preferActive
        [ ( (jobCommentStep comment, jobCommentOutPath comment)
          , RunningJob (T.pack (slurmJobState job)) (jobCommentKind comment) (jobCommentStep comment) (jobCommentOutPath comment)
          )
        | job <- jobs
        , isRunningState (slurmJobState job)
        , Just comment <- [decodeJobComment =<< slurmJobComment job]
        , jobCommentKind comment == "step" || jobCommentKind comment == "extras"
        ]
  where
    preferActive new old
        | runningJobQueued new = old
        | runningJobQueued old = new
        | otherwise = new

stepInputClosures :: (Nix :> es, IOE :> es) => Map RunningJobKey RunningJob -> Eff es (Map RunningJobKey (Maybe (Set Text)))
stepInputClosures states
    | Map.null states = pure Map.empty
    | otherwise = do
        jobTargets <- fmap Map.fromList $ forM (Map.toList states) $ \(key, job) -> do
            roots <- liftIO $ try @IOException (derivationRootTargets (unBuildKey (buildKeyForOutPath (runningJobOutPath job))))
            pure (key, either (const Nothing) nonEmptyTargets roots)
        let allTargets = Set.toList (Set.fromList [target | Just targets <- Map.elems jobTargets, target <- targets])
        if null allTargets
            then pure (Map.map (const Nothing) jobTargets)
            else resolveJobInputSets states jobTargets allTargets
  where
    nonEmptyTargets [] = Nothing
    nonEmptyTargets targets = Just targets

resolveJobInputSets :: (Nix :> es, IOE :> es) => Map RunningJobKey RunningJob -> Map RunningJobKey (Maybe [FilePath]) -> [FilePath] -> Eff es (Map RunningJobKey (Maybe (Set Text)))
resolveJobInputSets states jobTargets allTargets = do
    initialDrvs <- fetchDrvSpecs allTargets
    let initialMissing = Set.fromList allTargets `Set.difference` Map.keysSet initialDrvs
        initialFrontier = Map.keysSet initialDrvs
    graphOutcome <- collectBuildGraph initialDrvs initialMissing Set.empty Set.empty initialFrontier initialFrontier
    pure $ case graphOutcome of
        Nothing -> Map.map (const Nothing) jobTargets
        Just (drvCache, missing, validSet) ->
            Map.mapWithKey (jobInputs drvCache missing validSet) jobTargets
  where
    jobInputs _ _ _ _ Nothing = Nothing
    jobInputs drvCache missing validSet key (Just targets) =
        case Map.lookup key states of
            Nothing -> Nothing
            Just job -> collectJobInputSet drvCache missing validSet states jobTargets key job targets

collectBuildGraph ::
    (Nix :> es, IOE :> es) =>
    Map FilePath DrvSpec ->
    Set FilePath ->
    Set FilePath ->
    Set FilePath ->
    Set FilePath ->
    Set FilePath ->
    Eff es (Maybe (Map FilePath DrvSpec, Set FilePath, Set FilePath))
collectBuildGraph drvCache missing checked validSet inspected frontier
    | Set.null frontier = pure (Just (drvCache, missing, validSet))
    | otherwise = do
        let depPairs =
                [ (depDrv, reqNames)
                | drv <- Set.toList frontier
                , Just spec <- [Map.lookup drv drvCache]
                , (depDrv, reqNames) <- Map.toList (drvInputDrvs spec)
                ]
            neededSpecs = Set.toList (Set.fromList (map fst depPairs) `Set.difference` Map.keysSet drvCache `Set.difference` missing)
        freshSpecs <- if null neededSpecs then pure Map.empty else fetchDrvSpecs neededSpecs
        let drvCache' = Map.union drvCache freshSpecs
            missing' = Set.union missing (Set.fromList neededSpecs `Set.difference` Map.keysSet freshSpecs)
            candidateOutPaths =
                Set.toList $
                    Set.fromList
                        [ path
                        | (depDrv, reqNames) <- depPairs
                        , Just depSpec <- [Map.lookup depDrv drvCache']
                        , Just reqOutPaths <- [requestedOutputs depSpec reqNames]
                        , path <- reqOutPaths
                        ]
                        `Set.difference` checked
        mFreshValid <- if null candidateOutPaths then pure (Just Set.empty) else validPathsChunked candidateOutPaths
        case mFreshValid of
            Nothing -> pure Nothing
            Just freshValid ->
                let validSet' = Set.union validSet freshValid
                    checked' = Set.union checked (Set.fromList candidateOutPaths)
                    nextTargets =
                        Set.fromList
                            [ depDrv
                            | (depDrv, reqNames) <- depPairs
                            , Map.member depDrv drvCache'
                            , not (isBuiltDep drvCache' validSet' depDrv reqNames)
                            ]
                    newFrontier = nextTargets `Set.difference` inspected
                    inspected' = Set.union inspected newFrontier
                 in collectBuildGraph drvCache' missing' checked' validSet' inspected' newFrontier

collectJobInputSet ::
    Map FilePath DrvSpec ->
    Set FilePath ->
    Set FilePath ->
    Map RunningJobKey RunningJob ->
    Map RunningJobKey (Maybe [FilePath]) ->
    RunningJobKey ->
    RunningJob ->
    [FilePath] ->
    Maybe (Set Text)
collectJobInputSet drvCache missing validSet states jobTargets key job targets = go Set.empty Set.empty targets
  where
    directInputsOf ts =
        Set.fromList
            [ dep
            | target <- ts
            , Just spec <- [Map.lookup target drvCache]
            , dep <- Map.keys (drvInputDrvs spec)
            ]
    ownDirectInputs = directInputsOf targets
    otherClaims =
        [ (otherJob, otherTargets, directInputsOf otherTargets)
        | (otherKey, Just otherTargets) <- Map.toList jobTargets
        , otherKey /= key
        , Just otherJob <- [Map.lookup otherKey states]
        ]
    ownedByOther depDrv =
        depDrv `notElem` targets
            && any (claims depDrv) otherClaims
    claims depDrv (otherJob, otherTargets, otherDirectInputs) =
        depDrv `elem` otherTargets
            || ( runningJobKind otherJob == "step"
                    && Set.member depDrv otherDirectInputs
                    && not (runningJobKind job == "step" && Set.member depDrv ownDirectInputs)
               )
    go _ acc [] = Just acc
    go seen acc (drv : rest)
        | Set.member drv seen = go seen acc rest
        | Set.member drv missing = Nothing
        | otherwise = case Map.lookup drv drvCache of
            Nothing -> Nothing
            Just spec ->
                let ownOutputs = [T.pack path | Just path <- Map.elems (drvOutputs spec)]
                    ownSrcs = map T.pack (drvInputSrcs spec)
                 in case resolveDeps (Map.toList (drvInputDrvs spec)) of
                        Nothing -> Nothing
                        Just (depPaths, toRecurse) ->
                            let acc' = Set.unions [acc, Set.singleton (T.pack drv), Set.fromList ownOutputs, Set.fromList ownSrcs, Set.fromList depPaths]
                             in go (Set.insert drv seen) acc' (toRecurse ++ rest)
    resolveDeps [] = Just ([], [])
    resolveDeps ((depDrv, reqNames) : deps)
        | Set.member depDrv missing = Nothing
        | otherwise = case Map.lookup depDrv drvCache of
            Nothing -> Nothing
            Just depSpec -> do
                let reqOutPaths = requestedOutputs depSpec reqNames
                    outTexts = maybe [] (map T.pack) reqOutPaths
                    alreadyBuilt = isBuiltDep drvCache validSet depDrv reqNames
                    recurse = not alreadyBuilt && not (ownedByOther depDrv)
                (restPaths, restRecurse) <- resolveDeps deps
                pure (outTexts ++ restPaths, if recurse then depDrv : restRecurse else restRecurse)

requestedOutputs :: DrvSpec -> [Text] -> Maybe [FilePath]
requestedOutputs _ [] = Nothing
requestedOutputs spec reqNames =
    let resolved = [path | name <- reqNames, Just (Just path) <- [Map.lookup name (drvOutputs spec)]]
     in if length resolved == length reqNames then Just resolved else Nothing

isBuiltDep :: Map FilePath DrvSpec -> Set FilePath -> FilePath -> [Text] -> Bool
isBuiltDep drvCache validSet depDrv reqNames =
    case Map.lookup depDrv drvCache >>= (`requestedOutputs` reqNames) of
        Just reqOutPaths -> all (`Set.member` validSet) reqOutPaths
        Nothing -> False

fetchDrvSpecs :: (Nix :> es) => [FilePath] -> Eff es (Map FilePath DrvSpec)
fetchDrvSpecs paths = fmap Map.unions $ forM (chunksOf pathInfoChunkSize paths) $ \chunk ->
    bisectBatch showDrvs (\_ _ -> pure Map.empty) chunk
  where
    showDrvs batch = do
        (code, output, _) <- runNixCli ("derivation" : "show" : batch)
        pure $ case code of
            ExitSuccess -> maybe (Left ()) Right (decodeDrvSpecs output)
            ExitFailure _ -> Left ()

validPathsChunked :: (Nix :> es, IOE :> es) => [FilePath] -> Eff es (Maybe (Set FilePath))
validPathsChunked [] = pure (Just Set.empty)
validPathsChunked paths =
    fmap (fmap Set.unions . sequence) $
        forM (chunksOf pathInfoChunkSize (Set.toList (Set.fromList paths))) validPaths

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf size xs =
    let (chunk, rest) = splitAt size xs
     in chunk : chunksOf size rest

runningRefusal :: Map Int HeadStep -> Map RunningJobKey RunningJob -> Map RunningJobKey (Maybe (Set Text)) -> Text -> Maybe StorageBlocker
runningRefusal headSteps running closures outPath =
    case sortOn blockerOrder blockers of
        (stepId, job) : _ -> Just (blockerFor stepId job)
        [] -> case unknown of
            (_, job) : _ -> Just (StorageBlockerError (unknownInputsMessage job))
            [] -> Nothing
  where
    blockers =
        [ (stepId, job)
        | ((stepId, jobOutPath), job) <- Map.toList running
        , let reads = T.unpack outPath == jobOutPath || maybe False (Set.member outPath) (knownClosure (stepId, jobOutPath))
        , reads
        ]
    unknown =
        [ (stepId, job)
        | ((stepId, jobOutPath), job) <- Map.toList running
        , T.unpack outPath /= jobOutPath
        , isNothing (knownClosure (stepId, jobOutPath))
        ]
    knownClosure key = case Map.lookup key closures of
        Just (Just closure) | not (Set.null closure) -> Just closure
        _ -> Nothing
    blockerOrder (stepId, job) = (stepId, if runningJobQueued job then (1 :: Int) else 0)
    blockerFor blockerId job =
        StorageBlockerStep
            { blockerStep = blockerId
            , blockerName = stepName blockerId
            , blockerState = if runningJobQueued job then "queued" else "running"
            }
    stepName blockerId = case Map.lookup blockerId headSteps of
        Just step | not (T.null (headStepName step)) -> headStepName step
        _ -> "step " <> T.pack (show blockerId)
    stepLabel blockerId = case Map.lookup blockerId headSteps of
        Just step | not (T.null (headStepName step)) -> "step " <> T.pack (show blockerId) <> " (" <> headStepName step <> ")"
        _ -> "step " <> T.pack (show blockerId)
    unknownInputsMessage job =
        "Cannot tell which inputs " <> stepLabel (runningJobStep job) <> " reads. Try again when its job roots are readable."

storageBlockerMessage :: StorageBlocker -> Text
storageBlockerMessage blocker = case blocker of
    StorageBlockerStep step name state
        | T.null name || name == "step " <> T.pack (show step) -> "Step " <> T.pack (show step) <> " is " <> state <> " and reads this output."
        | otherwise -> "Step " <> T.pack (show step) <> " (" <> name <> ") is " <> state <> " and reads this output."
    StorageBlockerError message -> message

runStorageCenter :: IO ()
runStorageCenter = do
    invalidate mempty{invalidHead = True}
    loop Map.empty
  where
    loop previousRunning = do
        (work, running) <- atomically $ do
            work <- takeInvalidation
            running <- runningStepStates <$> latestSlurmJobs
            when (work == mempty && running == previousRunning) retry
            pure (work, running)
        outcome <- try (runAppEffects (refresh work running))
        either reportFailure pure outcome
        threadDelay coalesceMicros
        loop running
    reportFailure (err :: SomeException) = do
        putStrLn ("Storage refresh failed: " ++ displayException err)
        now <- getCurrentTime
        published <- atomically currentView
        when (isNothing published) $
            publishView
                False
                ( StorageView
                    { storageColdConfigured = False
                    , storageLocal = 0
                    , storageCold = 0
                    , storageCapacity = Nothing
                    , storageColdCapacity = Nothing
                    , storageScanning = False
                    , storageScanned = 0
                    , storageHistory = 0
                    , storageRevisionCount = 0
                    , storageRevisions = []
                    , storageError = Just "Storage usage is unavailable. The server could not read it."
                    , storageUpdatedAt = now
                    }
                )

refresh :: Invalidation -> Map RunningJobKey RunningJob -> Eff AppEffects ()
refresh work running = do
    repoPath <- liftIO userRepoPath
    previous <- liftIO (readTVarIO cachesVar)
    caches <-
        if invalidHead work || isNothing (cachedHead previous)
            then refreshHistory repoPath previous
            else pure previous
    liftIO $ atomically $ writeTVar cachesVar caches
    evaluations <- liftIO readEvaluations
    released <- liftIO Released.releasedPaths
    let relevant = cachedRelevant caches
        seeds = revisionsFromHistory evaluations relevant
        scannedCount = length [() | (commit, _) <- relevant, evaluatedCommit commit evaluations]
        pending = [commit | (commit, _) <- relevant, not (evaluatedCommit commit evaluations)]
        seedPaths = Set.fromList (map seedPath seeds) `Set.difference` Set.map T.pack released
    liftIO (startScan repoPath pending)
    storeOutcome <- storeSnapshot
    let accounting = either (const emptyAccounting) snapshotAccounting storeOutcome
        infos = either (const Map.empty) snapshotInfos storeOutcome
        tracked =
            Set.union seedPaths
                (Set.fromList [path | account <- Map.elems (accountingRevisions accounting), path <- accountRooted account])
    liftIO (trackPaths tracked)
    coldConfigured <- coldStorageConfigured
    known <- liftIO knownColdStatuses
    let recheck = case invalidCold work of
            RecheckAll -> tracked
            RecheckPaths paths -> Set.intersection paths tracked
            RecheckNone -> Set.empty
        toCheck = Set.union recheck (Set.difference tracked (Map.keysSet known))
    when coldConfigured $ void $ mapColdProvider coldStatusFor (Set.toList toCheck)
    colds <- liftIO knownColdStatuses
    datasets <- liftIO knownColdDatasets
    coldCapacityBytes <- liftIO knownColdCapacity
    offloads <- liftIO offloadStates
    capacity <- liftIO (capacityUsage (invalidBroadcast work))
    closures <- stepInputClosures running
    now <- liftIO getCurrentTime
    scanFailure <- liftIO (fmap (fmap snd . scanUnavailable) (readMVar scanStateRef))
    let blockedFor paths = listToMaybe
            [ blocker
            | path <- paths
            , Just blocker <- [runningRefusal steps running closures path]
            ]
        steps = either (const Map.empty) id (cachedHeadSteps caches)
        revisionsWithSeeds =
            [ ( seed
              , accountRooted account
              , storageRevision
                    coldConfigured
                    colds
                    datasets
                    offloads
                    (blockedFor (accountRooted account))
                    (headStepName <$> Map.lookup (seedStep seed) steps)
                    ((headStepOutput <$> Map.lookup (seedStep seed) steps) == Just (seedPath seed))
                    seed
                    infos
                    account
              )
            | seed <- seeds
            , Just account <- [Map.lookup (seedPath seed) (accountingRevisions accounting)]
            ]
        revisions =
            sortOn
                (\revision -> (negate (revisionLocal revision), negate (revisionCold revision)))
                [ revision
                | (_, _, revision) <- revisionsWithSeeds
                ]
        movablePaths =
            Map.fromListWith Set.union
                [ (seedStep seed, Set.fromList paths)
                | (seed, paths, revision) <- revisionsWithSeeds
                , revisionMovable revision
                ]
        rewarmablePaths =
            Map.fromListWith Set.union
                [ (seedStep seed, Set.fromList paths)
                | (seed, paths, revision) <- revisionsWithSeeds
                , revisionCold revision > 0
                , revisionState revision `elem` ["cold", "failed"]
                ]
        coldBytes = sum (map revisionCold revisions)
        keptBytes = accountingKeptBytes accounting
        localBytes = max 0 (keptBytes - coldBytes)
    liftIO $ atomically $ do
        writeTVar movablePathsVar movablePaths
        writeTVar rewarmablePathsVar rewarmablePaths
    liftIO $
        publishView
            (invalidBroadcast work)
            StorageView
                { storageColdConfigured = coldConfigured
                , storageLocal = localBytes
                , storageCold = coldBytes
                , storageCapacity = stepOutputCapacity localBytes capacity
                , storageColdCapacity = if coldConfigured then coldCapacityBytes else Nothing
                , storageScanning = not (null pending)
                , storageScanned = scannedCount
                , storageHistory = length relevant
                , storageRevisionCount = length revisions
                , storageRevisions = revisions
                , storageError =
                    firstError
                        [ cachedHistoryError caches
                        , either Just (const Nothing) storeOutcome
                        , either Just (const Nothing) (cachedHeadSteps caches)
                        , if null pending
                            then Nothing
                            else fmap (\reason -> "Some revisions could not be evaluated yet and will be retried: " <> reason) scanFailure
                        ]
                , storageUpdatedAt = now
                }
  where
    firstError errors = case [message | Just message <- errors] of
        message : _ -> Just message
        [] -> Nothing

stepOutputCapacity :: Integer -> Maybe StorageCapacity -> Maybe StorageCapacity
stepOutputCapacity used capacity =
    fmap
        ( \reported ->
            if capacityKind reported == "quota"
                then
                    case capacityUsedBytes reported of
                        Just reportedUsed -> reported{capacityAvailableBytes = max 0 (capacityTotalBytes reported - reportedUsed)}
                        Nothing ->
                            reported
                                { capacityUsedBytes = Just used
                                , capacityAvailableBytes = max 0 (capacityTotalBytes reported - used)
                                }
                else reported
        )
        capacity

revisionColdSummary :: Bool -> Map Text (Maybe ColdStatus) -> Map Text Text -> Map Text OffloadState -> Map Text PathInfo -> RevisionAccount -> ColdSummary
revisionColdSummary coldConfigured statuses datasets offloads infos account =
    combineCold (max 0 (accountOwnBytes account - pointerBytes)) (map summarisePart (Map.toList grouped))
  where
    pointerBytes =
        sum
            [ maybe 0 pathInfoSize (Map.lookup path infos)
            | path <- accountRooted account
            , Just dataset <- [Map.lookup path datasets]
            , dataset /= path
            ]
    grouped =
        Map.fromListWith mergePart
            [ (datasetOf path, (size, statusOf path, maybe [] pure (Map.lookup path offloads)))
            | path <- accountRooted account
            , size <- maybe [] (pure . pathInfoSize) (Map.lookup path infos)
            ]
    datasetOf path = maybe (Left path) Right (Map.lookup path datasets)
    statusOf path = join (Map.lookup path statuses)
    mergePart (size, status, states) (oldSize, oldStatus, oldStates) =
        ( size + oldSize
        , mergeStatus status oldStatus
        , states ++ oldStates
        )
    mergeStatus (Just new) (Just old)
        | null (coldStatusFiles new) = Just old
        | otherwise = Just new
    mergeStatus new old = case new of
        Just _ -> new
        Nothing -> old
    summarisePart (dataset, (size, status, states)) =
        let measured = case dataset of
                Right path -> maybe size pathInfoSize (Map.lookup path infos)
                Left _ -> size
         in (measured, applyOffload (summarise measured status) (groupOffload states))
    summarise size status
        | coldConfigured = summarizeCold size status
        | otherwise = ColdSummary "local" size 0 0 0 Nothing
    groupOffload states = case [progress | OffloadRunning progress <- states] of
        progress : rest -> Just (OffloadRunning (foldl' mergeProgress progress rest))
        [] -> listToMaybe [OffloadFailed message | OffloadFailed message <- states]
    mergeProgress progress other =
        OffloadProgress
            { offloadDone = max (offloadDone progress) (offloadDone other)
            , offloadTotal = max (offloadTotal progress) (offloadTotal other)
            }
    applyOffload summary (Just (OffloadRunning (OffloadProgress done total))) =
        summary{coldSummaryState = "offloading", coldSummaryDone = done, coldSummaryTotal = total}
    applyOffload summary (Just (OffloadFailed message)) =
        summary{coldSummaryError = Just ("Freezing failed: " <> message)}
    applyOffload summary Nothing = summary

storageRevision :: Bool -> Map Text (Maybe ColdStatus) -> Map Text Text -> Map Text OffloadState -> Maybe StorageBlocker -> Maybe Text -> Bool -> RevisionSeed -> Map Text PathInfo -> RevisionAccount -> StorageRevision
storageRevision coldConfigured statuses datasets offloads blocked currentName isCurrent seed infos account =
    StorageRevision
        { revisionStep = seedStep seed
        , revisionCurrentName = currentName
        , revisionCurrent = isCurrent
        , revisionName = if T.null (seedName seed) then "Step " <> T.pack (show (seedStep seed)) else seedName seed
        , revisionKind = kindLabel (seedKind seed)
        , revisionCommit = seedCommit seed
        , revisionCommittedAt = seedCommitTime seed
        , revisionLocal = coldSummaryLocal summary
        , revisionCold = coldSummaryCold summary
        , revisionFrees = accountFreedBytes account
        , revisionState = coldSummaryState summary
        , revisionDone = coldSummaryDone summary
        , revisionTotal = coldSummaryTotal summary
        , revisionError = coldSummaryError summary
        , revisionBlocked = blocked
        }
  where
    summary = revisionColdSummary coldConfigured statuses datasets offloads infos account

refreshHistory :: FilePath -> Caches -> Eff AppEffects Caches
refreshHistory repoPath caches = do
    headResult <- liftIO (repoHead repoPath)
    case headResult of
        Left err -> pure caches{cachedHistoryError = Just ("Cannot read the user repository's HEAD: " <> err)}
        Right headHash
            | Just headHash == cachedHead caches -> pure caches{cachedHistoryError = Nothing}
            | otherwise -> do
                history <- liftIO (gitHistory repoPath)
                case history of
                    Left err -> pure caches{cachedHistoryError = Just ("Cannot read the user repository's history: " <> err)}
                    Right entries -> do
                        headSteps <- runExceptT (evalHeadSteps repoPath headHash)
                        let decoded = first T.pack headSteps
                        pure
                            caches
                                { cachedHead = Just headHash
                                , cachedRelevant = entries
                                , cachedHeadSteps = decoded
                                , cachedHistoryError = Nothing
                                }

evalHeadSteps :: (Eval :> es, IOE :> es) => FilePath -> Text -> ExceptT String (Eff es) (Map Int HeadStep)
evalHeadSteps repoPath headHash = do
    ctx <- commitContextEff repoPath headHash
    output <- runNixEvalJsonApplyInRepo ctx headStepsExpression "#pointy.steps"
    either (throwError . ("Cannot decode step information: " ++)) (pure . Map.mapMaybe id) (eitherDecodeStrict' output :: Either String (Map Int (Maybe HeadStep)))

headStepsExpression :: String
headStepsExpression =
    unlines
        [ "steps:"
        , "builtins.mapAttrs (id: s:"
        , "  let name = builtins.tryEval (s.def.name or (s.name or \"\"));"
        , "      output = builtins.tryEval s.outPath;"
        , "      certificate = builtins.tryEval ((s.certificate or s).outPath);"
        , "  in if output.success && certificate.success then {"
        , "    name = if name.success && builtins.isString name.value then name.value else \"\";"
        , "    output = output.value;"
        , "    certificate = certificate.value;"
        , "  } else null) steps"
        ]

currentStore :: AppM (Either Text StoreSnapshot)
currentStore = lift storeSnapshot

storeSnapshot :: Eff AppEffects (Either Text StoreSnapshot)
storeSnapshot = do
    caches <- liftIO (readTVarIO cachesVar)
    evaluations <- liftIO readEvaluations
    released <- liftIO Released.releasedPaths
    let seeds = revisionsFromHistory evaluations (cachedRelevant caches)
        outputs = Set.fromList (map seedPath seeds) `Set.difference` Set.map T.pack released
    roots <- liftIO (Set.fromList . map T.pack <$> currentGcRootTargets)
    outcome <- loadStore (cachedStore caches) roots outputs
    case outcome of
        Left message -> pure (Left message)
        Right snapshot -> do
            liftIO $ atomically $ writeTVar cachesVar caches{cachedStore = Just snapshot}
            pure (Right snapshot)

loadStore :: (Nix :> es) => Maybe StoreSnapshot -> Set Text -> Set Text -> Eff es (Either Text StoreSnapshot)
loadStore cached roots outputs = case cached of
    Just snapshot
        | snapshotRoots snapshot == roots && snapshotOutputs snapshot == outputs -> pure (Right snapshot)
    _ -> do
        let known = maybe Map.empty snapshotInfos cached
            wanted = filter (`Map.notMember` known) (Set.toList (Set.union roots outputs))
        fetched <- pathInfos wanted
        pure $ do
            fresh <- fetched
            let infos = Map.union fresh known
            pure
                StoreSnapshot
                    { snapshotInfos = infos
                    , snapshotRoots = roots
                    , snapshotOutputs = outputs
                    , snapshotAccounting = accountStore infos roots outputs
                    }

pathInfos :: (Nix :> es) => [Text] -> Eff es (Either Text (Map Text PathInfo))
pathInfos = go False
  where
    go _ [] = pure (Right Map.empty)
    go filtered remaining = do
        let (chunk, rest) = splitAt pathInfoChunkSize remaining
        (code, output, err) <- query chunk
        case code of
            ExitSuccess -> do
                restOutcome <- go filtered rest
                pure $ Map.union <$> decodePathInfos output <*> restOutcome
            ExitFailure _
                | filtered -> pure (Left ("Cannot read store sizes: " <> T.strip (TE.decodeUtf8Lenient err)))
                | otherwise -> do
                    valid <- allValidPaths
                    case valid of
                        Left message -> pure (Left message)
                        Right paths -> go True (filter (`Set.member` paths) remaining)
    query chunk = runNixCli (["--offline", "path-info", "--json", "--json-format", "1", "-r"] ++ map T.unpack chunk)

allValidPaths :: (Nix :> es) => Eff es (Either Text (Set Text))
allValidPaths = do
    (code, output, err) <- runNixCli ["--offline", "path-info", "--all"]
    pure $ case code of
        ExitSuccess -> Right (Set.fromList (T.lines (TE.decodeUtf8Lenient output)))
        ExitFailure _ -> Left ("Cannot list valid store paths: " <> T.strip (TE.decodeUtf8Lenient err))

decodePathInfos :: ByteString -> Either Text (Map Text PathInfo)
decodePathInfos output =
    case eitherDecodeStrict' output of
        Left message -> Left ("Cannot decode store sizes: " <> T.pack message)
        Right (PathInfos infos) -> Right infos

capacityUsage :: Bool -> IO (Maybe StorageCapacity)
capacityUsage force = do
    command <- lookupEnv "POINTY_STORAGE_CAPACITY_COMMAND"
    case command of
        Just executable -> cachedCommandCapacity executable force
        Nothing -> filesystemCapacity

cachedCommandCapacity :: FilePath -> Bool -> IO (Maybe StorageCapacity)
cachedCommandCapacity executable force = do
    now <- getCurrentTime
    modifyMVar capacityCacheRef $ \cached ->
        case cached of
            Just (measuredAt, capacity)
                | not force && diffUTCTime now measuredAt < capacityCacheSeconds -> pure (cached, capacity)
            _ -> do
                capacity <- commandCapacity executable
                pure (Just (now, capacity), capacity)

commandCapacity :: FilePath -> IO (Maybe StorageCapacity)
commandCapacity executable = do
    outcome <- timeout capacityCommandTimeout (cli executable [])
    pure $ case outcome of
        Nothing -> Nothing
        Just (ExitSuccess, output, _) -> either (const Nothing) Just (parseStorageCapacity (LBS.fromStrict (TE.encodeUtf8 (T.pack output))))
        Just (ExitFailure _, _, _) -> Nothing

filesystemCapacity :: IO (Maybe StorageCapacity)
filesystemCapacity = do
    diskPath <- fromMaybe (rootedPath "/nix/store") <$> lookupEnv "POINTY_STORAGE_DISK_PATH"
    outcome <- timeout capacityCommandTimeout (cli "df" ["-B1", "--output=avail,size", diskPath])
    pure $ case outcome of
        Nothing -> Nothing
        Just (ExitFailure _, _, _) -> Nothing
        Just (ExitSuccess, output, _) -> case reverse (lines output) of
            line : _ -> case words line of
                [available, total]
                    | Just totalBytes <- readInteger total
                    , Just availableBytes <- readInteger available
                    , totalBytes > 0 ->
                        let clamped = max 0 (min totalBytes availableBytes)
                         in Just
                                StorageCapacity
                                    { capacityKind = "filesystem"
                                    , capacityLabel = "disk"
                                    , capacityTotalBytes = totalBytes
                                    , capacityUsedBytes = Just (totalBytes - clamped)
                                    , capacityAvailableBytes = clamped
                                    }
                _ -> Nothing
            [] -> Nothing
  where
    readInteger text = case reads text of
        [(value, "")] -> Just value
        _ -> Nothing

repoHead :: FilePath -> IO (Either Text Text)
repoHead repoPath = do
    (code, output, err) <- runGitIn repoPath ["rev-parse", "--verify", "HEAD"]
    pure $ case code of
        ExitSuccess -> Right (T.strip (T.pack output))
        ExitFailure _ -> Left (T.pack err)

gitHistory :: FilePath -> IO (Either Text [(Text, UTCTime)])
gitHistory repoPath = do
    (code, output, err) <- runGitIn repoPath ["log", "--format=%H %ct"]
    pure $ case code of
        ExitSuccess -> Right (parseHistory output)
        ExitFailure _ -> Left (T.pack err)

startScan :: FilePath -> [Text] -> IO ()
startScan _ [] = pure ()
startScan repoPath pending = do
    now <- getCurrentTime
    shouldStart <- modifyMVar scanStateRef $ \state ->
        let retryBlocked = case scanUnavailable state of
                Just (failedAt, _) -> diffUTCTime now failedAt < fromIntegral scanRetryDelaySeconds
                Nothing -> False
         in if scanRunning state || retryBlocked
                then pure (state, False)
                else pure (state{scanRunning = True}, True)
    when shouldStart $
        void $
            forkIO $ do
                outcome <- try (scanCommits repoPath pending)
                unavailable <- case outcome of
                    Right unavailable -> pure unavailable
                    Left (err :: SomeException) -> do
                        failedAt <- getCurrentTime
                        pure (Just (failedAt, T.pack (displayException err)))
                modifyMVar_ scanStateRef $ \state -> pure state{scanRunning = False, scanUnavailable = unavailable}
                mapM_
                    ( \(_, reason) -> do
                        putStrLn ("Storage history scan paused: " ++ T.unpack reason)
                        void $ forkIO (threadDelay (scanRetryDelaySeconds * 1000000) >> viewInputsChanged)
                    )
                    unavailable
                viewInputsChanged

scanCommits :: FilePath -> [Text] -> IO (Maybe (UTCTime, Text))
scanCommits repoPath pending = do
    queue <- newMVar (ScanQueue pending Nothing)
    replicateConcurrently_ historyEvaluatorWorkers (scanWorker queue)
    queueFailure <$> readMVar queue
  where
    scanWorker queue = do
        next <- takeScanCommit queue
        case next of
            Nothing -> pure ()
            Just commit -> do
                outcome <- try @SomeException (evaluateCommit repoPath commit)
                case outcome of
                    Left err -> stopScanQueue queue (T.pack (displayException err))
                    Right (Left failure) -> stopScanQueue queue (evalFailureMessage failure)
                    Right (Right steps) -> do
                        insertEvaluation commit steps
                        viewInputsChanged
                        scanWorker queue

takeScanCommit :: MVar ScanQueue -> IO (Maybe Text)
takeScanCommit queue =
    modifyMVar queue $ \state ->
        case (queueFailure state, queuePending state) of
            (Nothing, commit : rest) -> pure (state{queuePending = rest}, Just commit)
            _ -> pure (state, Nothing)

stopScanQueue :: MVar ScanQueue -> Text -> IO ()
stopScanQueue queue reason = do
    now <- getCurrentTime
    modifyMVar_ queue $ \state -> pure state{queueFailure = Just (now, reason)}

insertEvaluation :: Text -> Map Int CachedStep -> IO ()
insertEvaluation commit steps =
    modifyMVar_ evaluationsRef $ \cached -> do
        current <- maybe loadStepEvaluations pure cached
        let (updated, records) = recordEvaluation commit steps current
        appendEvaluationRecords records
        pure (Just updated)

evalFailureMessage :: EvalFailure -> Text
evalFailureMessage failure = case failure of
    EvalError message -> "Evaluation error: " <> T.pack message
    EvalUnavailable message -> T.pack message

evaluateCommit :: FilePath -> Text -> IO (Either EvalFailure (Map Int CachedStep))
evaluateCommit repoPath commit = do
    context <- runExceptT (commitContext repoPath commit)
    case context of
        Left message -> pure (Left (EvalUnavailable message))
        Right ctx -> do
            outcome <- applyHistoryEval ctx stepEvaluationsExpression
            case outcome of
                Left (EvalUnavailable message) -> pure (Left (EvalUnavailable message))
                Left (EvalError _) -> evaluateFallback ctx
                Right output -> pure (decodeStepEvaluations output)
  where
    applyHistoryEval ctx expression = runAppEffects (runHistoryEvalJsonApplyInRepo ctx expression "#pointy.steps")
    evaluateFallback ctx = do
        names <- applyHistoryEval ctx stepNamesExpression
        case names of
            Left (EvalUnavailable message) -> pure (Left (EvalUnavailable message))
            Left (EvalError _) -> pure (Right Map.empty)
            Right output ->
                case decodeStepNames output of
                    Left failure -> pure (Left failure)
                    Right stepIds -> evaluateStepIds ctx stepIds Map.empty
    evaluateStepIds _ [] steps = pure (Right steps)
    evaluateStepIds ctx (stepId : rest) steps = do
        outcome <- applyHistoryEval ctx (stepEvaluationExpression [stepId])
        case outcome of
            Left (EvalUnavailable message) -> pure (Left (EvalUnavailable message))
            Left (EvalError _) -> evaluateStepIds ctx rest (Map.insert stepId (CachedStep "" Nothing Derived) steps)
            Right output ->
                case decodeStepEvaluations output of
                    Left failure -> pure (Left failure)
                    Right evaluated ->
                        let step = Map.findWithDefault (CachedStep "" Nothing Derived) stepId evaluated
                         in evaluateStepIds ctx rest (Map.insert stepId step steps)

decodeStepEvaluations :: ByteString -> Either EvalFailure (Map Int CachedStep)
decodeStepEvaluations output =
    case eitherDecodeStrict' output :: Either String [EvalEntry] of
        Left message -> Left (EvalUnavailable ("Cannot decode step evaluations: " ++ message))
        Right entries -> Right (Map.fromList (map (\(EvalEntry entry) -> entry) entries))

decodeStepNames :: ByteString -> Either EvalFailure [Int]
decodeStepNames output =
    case eitherDecodeStrict' output :: Either String [Text] of
        Left message -> Left (EvalUnavailable ("Cannot decode step identifiers: " ++ message))
        Right names -> Right (mapMaybe (readMaybe . T.unpack) names)

stepEvaluationsExpression :: String
stepEvaluationsExpression =
    "steps: map " ++ stepEvaluationMapper ++ " (builtins.attrNames steps)"

stepNamesExpression :: String
stepNamesExpression = "steps: builtins.attrNames steps"

stepEvaluationExpression :: [Int] -> String
stepEvaluationExpression stepIds =
    "steps: map "
        ++ stepEvaluationMapper
        ++ " [ "
        ++ unwords (map (show . show) stepIds)
        ++ " ]"

stepEvaluationMapper :: String
stepEvaluationMapper =
    "(id:"
        ++ " let s = steps.${id};"
        ++ " path = builtins.tryEval (toString s.outPath);"
        ++ " name = builtins.tryEval (s.def.name or (s.name or \"\"));"
        ++ " uploaded = builtins.tryEval (s.def.args.uploaded.hash or null);"
        ++ " downloaded = builtins.tryEval (s.def.args.downloaded.hash or null);"
        ++ " kind = if uploaded.success && uploaded.value != null then \"upload\" else if downloaded.success && downloaded.value != null then \"download\" else \"derived\";"
        ++ " in { id = builtins.fromJSON id;"
        ++ " name = if name.success && builtins.isString name.value then name.value else \"\";"
        ++ " kind = kind;"
        ++ " path = if path.success then path.value else null; })"

readEvaluations :: IO StepEvaluations
readEvaluations = modifyMVar evaluationsRef $ \cached -> do
    evaluations <- maybe loadStepEvaluations pure cached
    pure (Just evaluations, evaluations)
