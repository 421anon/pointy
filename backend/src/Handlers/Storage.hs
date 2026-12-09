{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Handlers.Storage (
    deleteRevisionHandler,
    deleteRevisionsHandler,
    RevisionDeletion (..),
    withoutLiveOutputs,
    HeadUpload (..),
    offloadHandler,
    offloadStepHandler,
    offloadRevisionsHandler,
    onloadRevisionHandler,
    onloadStepHandler,
    pathInfos,
    orphanedOffloads,
    revisionColdSummary,
    HeadStep (..),
    RunningJob (..),
    runningRefusal,
    runningStepStates,
    stepInputClosures,
    runStorageCenter,
    storageHandler,
    uploadPathsStillUsed,
    withPathMutationLock,
    withStorageMutationLockEff,
) where

import Bisect (bisectBatch)
import BuildLog (DrvSpec (..), decodeDrvSpecs, validPaths)
import BuildRunner (BuildKey (..), JobComment (..), SlurmJob (..), buildKeyForOutPath, decodeJobComment, isRunningState, parseSlurmJobLine, unBuildKey)
import ClusterBus (latestSlurmJobs)
import ColdProvider (ColdFile (..), ColdStatus (..), OffloadProgress (..))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (IOException, SomeException, bracket_, displayException, try)
import Control.Monad (forM, forM_, join, unless, void, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Data.List (foldl', nub, partition, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import EffectRunner (runAppEffects)
import Effectful (Eff, IOE, UnliftStrategy (SeqUnlift), liftIO, withEffToIO, (:>))
import EvalOutput (evalOutputText)
import Effects (AppEffects, AppM, Eval, Nix, Slurm, SlurmQuery (..), coldStorageConfigured, coldStorageOffload, currentGcRootTargets, derivationRootTargets, querySlurm, runNixCli)
import Handlers.Cold (clearRefusalsAndBroadcast, coldStatusFor, isOffloadingFile, mapColdProvider, onloadable, startOnload)
import Handlers.StepOutput (resolveStepOutPath)
import Ingest (storeRefName)
import NixEvaluator (EvalFailure (..), HistoryEvaluator, historyEvaluators)
import NixStore (rootedPath)
import Processes (cli)
import qualified Released
import Servant (NoContent (..), ServerError (..), err400, err409, err502, err503)
import StepEvaluations (CachedStep (..), KeyedSteps, RevisionKind (..), StepEvaluations, appendEvaluationRecords, evaluateKeyedSteps, evaluatedCommit, kindLabel, loadStepEvaluations, recordEvaluation, stepAtCommit, stepRevisionRoots)
import StorageBus (ColdRecheck (..), Invalidation (..), OffloadState (..), RevisionBatch (..), RevisionRefusal (..), StorageBlocker (..), StorageCapacity (..), StorageRevision (..), StorageView (..), beginOffload, clearDeletionRefusals, currentView, deletionRefusals, endOffload, invalidate, knownColdCapacity, knownColdDatasets, knownColdStatuses, offloadStates, parseStorageCapacity, publishView, recordOffloadProgress, revisionMovable, takeInvalidation, trackPaths, viewInputsChanged)
import StorageGraph (PathInfo (..), RevisionAccount (..), StoreAccounting (..), accountStore, storeClosure)
import StorageHistory (ColdSummary (..), RevisionSeed (..), combineCold, parseHistory, revisionsFromHistory, summarizeCold)
import StorageReclaim (pendingReclaims, scheduleReclaims)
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
        certificate <- fields .:? "certificate"
        extras <- fields .:? "extras"
        pure (EvalEntry (stepId, CachedStep name path kind certificate extras))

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
    requireColdStorage
    paths <- withStorageMutationLock (offloadableRevisionPaths stepId mCommit)
    liftIO (startOffloads paths)
    pure NoContent

offloadRevisionsHandler :: Int -> [Text] -> AppM RevisionBatch
offloadRevisionsHandler stepId commits = do
    requireColdStorage
    (paths, batch) <- withStorageMutationLock (revisionBatch commits (offloadableRevisionPaths stepId . Just))
    liftIO (startOffloads (concat paths))
    pure batch

offloadStepHandler :: Int -> AppM NoContent
offloadStepHandler stepId = do
    requireColdStorage
    paths <- withStorageMutationLock $ do
        paths <- liftIO (Set.toList . Map.findWithDefault Set.empty stepId <$> readTVarIO movablePathsVar)
        refusePathsBusy paths
        pure paths
    liftIO (startOffloads paths)
    pure NoContent

offloadableRevisionPaths :: Int -> Maybe Text -> AppM [Text]
offloadableRevisionPaths stepId mCommit = do
    paths <- rootedPathsFor =<< resolveStepOutPath stepId mCommit
    refusePathsBusy paths
    pure paths

startOffloads :: [Text] -> IO ()
startOffloads paths = unless (null paths) $ void $ forkIO $ mapM_ offloadPath (nub paths)
  where
    offloadPath outPath = do
        outcome <- runAppEffects (runExceptT (withStorageMutationLock $ do
            refusePathsBusy [outPath]
            liftIO (beginOffload outPath)))
        case outcome of
            Left _ -> pure ()
            Right started -> when started (runOffload outPath)

{-# NOINLINE resumedOffloadsVar #-}
resumedOffloadsVar :: TVar (Set Text)
resumedOffloadsVar = unsafePerformIO (newTVarIO Set.empty)

resumeOffloads :: [Text] -> IO ()
resumeOffloads paths = forM_ paths $ \outPath -> do
    firstResume <- atomically $ do
        resumed <- readTVar resumedOffloadsVar
        writeTVar resumedOffloadsVar (Set.insert outPath resumed)
        pure (Set.notMember outPath resumed)
    started <- if firstResume then beginOffload outPath else pure False
    when started $ void $ forkIO (runOffload outPath)

runOffload :: Text -> IO ()
runOffload outPath = do
    result <- try (runAppEffects (coldStorageOffload outPath (recordOffloadProgress outPath)))
    endOffload outPath (either (\(err :: SomeException) -> Left (T.pack (displayException err))) id result)

orphanedOffloads :: Map Text (Maybe ColdStatus) -> Map Text OffloadState -> [Text]
orphanedOffloads colds offloads =
    [ path
    | (path, Just cold) <- Map.toList colds
    , any isOffloadingFile (coldStatusFiles cold)
    , Map.notMember path offloads
    ]

onloadRevisionHandler :: Int -> Maybe Text -> AppM NoContent
onloadRevisionHandler stepId mCommit = do
    requireColdStorage
    outPath <- resolveStepOutPath stepId mCommit
    onloadOutPaths =<< rootedPathsFor outPath

onloadStepHandler :: Int -> AppM NoContent
onloadStepHandler stepId = do
    requireColdStorage
    paths <- liftIO (Set.toList . Map.findWithDefault Set.empty stepId <$> readTVarIO rewarmablePathsVar)
    onloadOutPaths paths

requireColdStorage :: AppM ()
requireColdStorage = do
    configured <- lift coldStorageConfigured
    unless configured $ throwError err400{errBody = "Cold storage is not configured."}

onloadOutPaths :: [Text] -> AppM NoContent
onloadOutPaths paths = do
    withStorageMutationLock $ do
        refusePathsBusy paths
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

revisionBatch :: [Text] -> (Text -> AppM a) -> AppM ([a], RevisionBatch)
revisionBatch commits action = do
    outcomes <- forM (nub commits) $ \commit -> (,) commit <$> lift (runExceptT (action commit))
    pure
        ( [result | (_, Right result) <- outcomes]
        , RevisionBatch
            { batchApplied = [commit | (commit, Right _) <- outcomes]
            , batchRefused = [RevisionRefusal commit (serverErrorMessage err) | (commit, Left err) <- outcomes]
            }
        )

serverErrorMessage :: ServerError -> Text
serverErrorMessage err = case T.strip (TE.decodeUtf8Lenient (LBS.toStrict (errBody err))) of
    "" -> T.pack (errReasonPhrase err)
    message -> message

rootedPathsFor :: Text -> AppM [Text]
rootedPathsFor outPath = do
    store <- requireStore
    pure $ case Map.lookup outPath (accountingRevisions (snapshotAccounting store)) of
        Just account -> accountRooted account
        Nothing -> [outPath]

requireStore :: AppM StoreSnapshot
requireStore = currentStore >>= either (\message -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 message)}) pure

deleteRevisionHandler :: Int -> Maybe Text -> AppM NoContent
deleteRevisionHandler stepId mCommit = do
    commit <- maybe headCommit pure mCommit
    batch <- deleteRevisionsHandler stepId [commit]
    case batchRefused batch of
        refusal : _ -> throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 (refusedReason refusal))}
        [] -> pure NoContent
  where
    headCommit = do
        repoPath <- liftIO userRepoPath
        headResult <- liftIO (repoHead repoPath)
        case headResult of
            Left message -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 ("Cannot read the user repository's HEAD: " <> message))}
            Right commit -> pure commit

data RevisionDeletion = RevisionDeletion
    { deletionOutput :: Text
    , deletionPaths :: [Text]
    }
    deriving (Eq, Show)

deleteRevisionsHandler :: Int -> [Text] -> AppM RevisionBatch
deleteRevisionsHandler stepId commits = withStorageMutationLock $ do
    store <- requireStore
    evaluations <- liftIO readEvaluations
    let resolved = resolveRevisionDeletions stepId evaluations (snapshotAccounting store) (nub commits)
        plans = [plan | (_, Right plan) <- resolved]
    blockerFor <- if null plans then pure (const Nothing) else busyBlockers
    offloads <- liftIO offloadStates
    protectedFor <- uploadProtection stepId plans
    let screened = [(commit, outcome >>= screenRevisionDeletion blockerFor offloads protectedFor) | (commit, outcome) <- resolved]
        (deletable, live) = withoutLiveOutputs (snapshotInfos store) (snapshotRoots store) [(commit, plan) | (commit, Right plan) <- screened]
        refusals = Map.fromList ([(commit, message) | (commit, Left message) <- screened] ++ [(commit, liveOutputMessage) | commit <- live])
    pending <- liftIO pendingReclaims
    let outputs = map (deletionOutput . snd) deletable
        entries =
            Map.fromList
                [ (path, deletionOutput plan)
                | (_, plan) <- deletable
                , path <- deletionPaths plan
                , path `Map.notMember` pending
                ]
    liftIO $ do
        clearDeletionRefusals (Set.fromList outputs)
        scheduleReclaims entries
        mapM_ clearRefusalsAndBroadcast outputs
        invalidate mempty{invalidOutputs = True}
    pure
        RevisionBatch
            { batchApplied = map fst deletable
            , batchRefused = [RevisionRefusal commit message | (commit, _) <- resolved, Just message <- [Map.lookup commit refusals]]
            }

resolveRevisionDeletions :: Int -> StepEvaluations -> StoreAccounting -> [Text] -> [(Text, Either Text RevisionDeletion)]
resolveRevisionDeletions stepId evaluations accounting commits =
    [(commit, resolve commit) | commit <- commits]
  where
    secondaryRoots = stepRevisionRoots stepId evaluations
    resolve commit = case stepAtCommit commit stepId evaluations of
        Nothing
            | evaluatedCommit commit evaluations -> Left ("Step " <> T.pack (show stepId) <> " does not exist at this revision.")
            | otherwise -> Left "The storage scan has not evaluated this revision yet. Try again once it has."
        Just step -> case cachedStepPath step of
            Nothing -> Left "This revision has no output to delete."
            Just output ->
                Right
                    RevisionDeletion
                        { deletionOutput = output
                        , deletionPaths =
                            nub
                                ( output
                                    : maybe [] accountRooted (Map.lookup output (accountingRevisions accounting))
                                    ++ Set.toList (Map.findWithDefault Set.empty output secondaryRoots)
                                )
                        }

screenRevisionDeletion :: (Text -> Maybe StorageBlocker) -> Map Text OffloadState -> (RevisionDeletion -> Set Text) -> RevisionDeletion -> Either Text RevisionDeletion
screenRevisionDeletion blockerFor offloads protectedFor plan
    | blocker : _ <- mapMaybe blockerFor (deletionPaths plan) = Left (storageBlockerMessage blocker)
    | any freezing (deletionPaths plan) = Left "This output is freezing to cold storage. Wait for it to finish, then try again."
    | deletionOutput plan `Set.member` protected = Left "This output is still needed by another step at the branch head. It has been kept."
    | otherwise = Right plan{deletionPaths = filter (`Set.notMember` protected) (deletionPaths plan)}
  where
    protected = protectedFor plan
    freezing path = case Map.lookup path offloads of
        Just (OffloadRunning _) -> True
        _ -> False

withoutLiveOutputs :: Map Text PathInfo -> Set Text -> [(Text, RevisionDeletion)] -> ([(Text, RevisionDeletion)], [Text])
withoutLiveOutputs infos roots = go []
  where
    go live candidates =
        let unrooted = Set.fromList (concatMap (deletionPaths . snd) candidates)
            reachable = storeClosure infos (roots `Set.difference` unrooted)
            (stillLive, deletable) = partition ((`Set.member` reachable) . deletionOutput . snd) candidates
         in if null stillLive
                then ([(commit, plan{deletionPaths = filter (`Set.notMember` reachable) (deletionPaths plan)}) | (commit, plan) <- deletable], live)
                else go (live ++ map fst stillLive) deletable

liveOutputMessage :: Text
liveOutputMessage = "Another output that is kept still references this one, for example a later revision of a step built from it. It has been kept."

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

uploadProtection :: Int -> [RevisionDeletion] -> AppM (RevisionDeletion -> Set Text)
uploadProtection stepId plans
    | null uploads = pure (const Set.empty)
    | otherwise = do
        repoPath <- liftIO userRepoPath
        headResult <- liftIO (repoHead repoPath)
        case headResult of
            Left _ -> pure keepAll
            Right headCommit -> do
                uploadsAtHead <- evalHeadUploadHashes headCommit
                hashes <- lift (pathNarHashes (map T.unpack uploads))
                headOutput <- lift $ runExceptT $ do
                    ctx <- commitContextEff repoPath headCommit
                    runNixEvalRawInRepo ctx ("#pointy.steps." ++ show stepId ++ ".outPath")
                pure $ case (uploadsAtHead, hashes) of
                    (Right knownUploads, Right pathHashes) -> \plan ->
                        let ignoredStep = if fmap evalOutputText headOutput == Right (deletionOutput plan) then Just stepId else Nothing
                         in Set.map T.pack (uploadPathsStillUsed ignoredStep knownUploads pathHashes (map T.unpack (deletionPaths plan)))
                    _ -> keepAll
  where
    uploads = nub (concatMap planUploads plans)
    planUploads = filter (isUploadPath . T.unpack) . deletionPaths
    keepAll = Set.fromList . planUploads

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

refusePathsBusy :: [Text] -> AppM ()
refusePathsBusy [] = pure ()
refusePathsBusy outPaths = do
    pending <- liftIO pendingReclaims
    when (any (`Map.member` pending) outPaths) $
        throwError err409{errBody = "This output is being deleted."}
    blockerFor <- busyBlockers
    case mapMaybe blockerFor outPaths of
        blocker : _ -> throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 (storageBlockerMessage blocker))}
        [] -> pure ()

busyBlockers :: AppM (Text -> Maybe StorageBlocker)
busyBlockers = do
    caches <- liftIO (readTVarIO cachesVar)
    running <- runningSteps
    case (cachedHeadSteps caches, running) of
        (Left err, _) -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 err)}
        (_, Left err) -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 err)}
        (Right steps, Right states) -> do
            (liveStates, closures) <- lift (resolveActiveClosures states)
            pure (runningRefusal steps liveStates closures)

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
runningSteps = lift runningStepsEff

runningStepsEff :: (Slurm :> es) => Eff es (Either Text (Map RunningJobKey RunningJob))
runningStepsEff = do
    result <- querySlurm AllJobs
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

-- | Resolve active job input closures; if any job in @states@ lacks derivation
-- roots (e.g. a completed job unrooted before 'latestSlurmJobs' updated),
-- re-query live Slurm state so finished jobs cannot taint storage blockers.
resolveActiveClosures ::
    (Slurm :> es, Nix :> es, IOE :> es) =>
    Map RunningJobKey RunningJob ->
    Eff es (Map RunningJobKey RunningJob, Map RunningJobKey (Maybe (Set Text)))
resolveActiveClosures states
    | Map.null states = pure (Map.empty, Map.empty)
    | otherwise = do
        jobTargets <- readJobTargets states
        if any isNothing (Map.elems jobTargets)
            then do
                fresh <- runningStepsEff
                case fresh of
                    Right liveStates -> do
                        liveTargets <- readJobTargets liveStates
                        closures <- closuresFromTargets liveStates liveTargets
                        pure (liveStates, closures)
                    Left _ -> do
                        closures <- closuresFromTargets states jobTargets
                        pure (states, closures)
            else do
                closures <- closuresFromTargets states jobTargets
                pure (states, closures)

stepInputClosures :: (Nix :> es, IOE :> es) => Map RunningJobKey RunningJob -> Eff es (Map RunningJobKey (Maybe (Set Text)))
stepInputClosures states
    | Map.null states = pure Map.empty
    | otherwise = readJobTargets states >>= closuresFromTargets states

readJobTargets :: (IOE :> es) => Map RunningJobKey RunningJob -> Eff es (Map RunningJobKey (Maybe [FilePath]))
readJobTargets states =
    fmap Map.fromList $ forM (Map.toList states) $ \(key, job) -> do
        roots <- liftIO $ try @IOException (derivationRootTargets (unBuildKey (buildKeyForOutPath (runningJobOutPath job))))
        pure (key, either (const Nothing) nonEmptyTargets roots)
  where
    nonEmptyTargets [] = Nothing
    nonEmptyTargets targets = Just targets

closuresFromTargets ::
    (Nix :> es, IOE :> es) =>
    Map RunningJobKey RunningJob ->
    Map RunningJobKey (Maybe [FilePath]) ->
    Eff es (Map RunningJobKey (Maybe (Set Text)))
closuresFromTargets states jobTargets =
    let allTargets = Set.toList (Set.fromList [target | Just targets <- Map.elems jobTargets, target <- targets])
     in if null allTargets
            then pure (Map.map (const Nothing) jobTargets)
            else resolveJobInputSets states jobTargets allTargets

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
    keyedSteps <- newIORef Map.empty
    invalidate mempty{invalidHead = True}
    loop keyedSteps Map.empty
  where
    loop keyedSteps previousRunning = do
        (work, running) <- atomically $ do
            work <- takeInvalidation
            running <- runningStepStates <$> latestSlurmJobs
            when (work == mempty && running == previousRunning) retry
            pure (work, running)
        outcome <- try (runAppEffects (refresh keyedSteps work running))
        either reportFailure pure outcome
        threadDelay coalesceMicros
        loop keyedSteps running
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

refresh :: IORef KeyedSteps -> Invalidation -> Map RunningJobKey RunningJob -> Eff AppEffects ()
refresh keyedSteps work running = do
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
    liftIO (startScan keyedSteps repoPath pending)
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
    when coldConfigured $ liftIO (resumeOffloads (orphanedOffloads colds offloads))
    refusedDeletions <- liftIO deletionRefusals
    capacity <- liftIO (capacityUsage (invalidBroadcast work))
    (liveRunning, closures) <- resolveActiveClosures running
    now <- liftIO getCurrentTime
    scanFailure <- liftIO (fmap (fmap snd . scanUnavailable) (readMVar scanStateRef))
    let blockedFor paths = listToMaybe
            [ blocker
            | path <- paths
            , Just blocker <- [runningRefusal steps liveRunning closures path]
            ]
        steps = either (const Map.empty) id (cachedHeadSteps caches)
        revisionsWithSeeds =
            [ ( seed
              , accountRooted account
              , withDeletionRefusal (Map.lookup (seedPath seed) refusedDeletions) $ storageRevision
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

withDeletionRefusal :: Maybe Text -> StorageRevision -> StorageRevision
withDeletionRefusal refusal revision = maybe revision (\message -> revision{revisionError = Just message}) refusal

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
pathInfos paths = fmap Map.unions . sequence <$> mapM chunkInfos (chunksOf pathInfoChunkSize paths)
  where
    chunkInfos chunk = do
        (code, output, _) <- closureQuery chunk
        case code of
            ExitSuccess -> pure (decodePathInfos output)
            ExitFailure _ -> do
                present <- presentPaths chunk
                case present of
                    Left message -> pure (Left message)
                    Right [] -> pure (Right Map.empty)
                    Right valid -> do
                        (retryCode, retryOutput, retryErr) <- closureQuery valid
                        pure $ case retryCode of
                            ExitSuccess -> decodePathInfos retryOutput
                            ExitFailure _ -> Left ("Cannot read store sizes: " <> T.strip (TE.decodeUtf8Lenient retryErr))
    closureQuery chunk = runNixCli (["--offline", "path-info", "--json", "--json-format", "1", "-r"] ++ map T.unpack chunk)

presentPaths :: (Nix :> es) => [Text] -> Eff es (Either Text [Text])
presentPaths chunk = do
    (code, output, err) <- runNixCli (["path-info", "--offline", "--json"] ++ map T.unpack chunk)
    pure $ case code of
        ExitFailure _ -> Left ("Cannot check which store paths are valid: " <> T.strip (TE.decodeUtf8Lenient err))
        ExitSuccess -> case eitherDecodeStrict' output :: Either String (Map Text Value) of
            Left message -> Left ("Cannot decode store validity: " <> T.pack message)
            Right entries -> Right (Map.keys (Map.filter (/= Null) entries))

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

startScan :: IORef KeyedSteps -> FilePath -> [Text] -> IO ()
startScan _ _ [] = pure ()
startScan keyedSteps repoPath pending = do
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
                outcome <- try (scanCommits keyedSteps repoPath pending)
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

scanCommits :: IORef KeyedSteps -> FilePath -> [Text] -> IO (Maybe (UTCTime, Text))
scanCommits keyedSteps repoPath pending = do
    queue <- newMVar (ScanQueue pending Nothing)
    forConcurrently_ historyEvaluators (scanWorker queue)
    queueFailure <$> readMVar queue
  where
    scanWorker queue evaluator = do
        next <- takeScanCommit queue
        case next of
            Nothing -> pure ()
            Just commit -> do
                outcome <- try @SomeException (evaluateCommit evaluator repoPath commit keyedSteps)
                case outcome of
                    Left err -> stopScanQueue queue (T.pack (displayException err))
                    Right (Left failure) -> stopScanQueue queue (evalFailureMessage failure)
                    Right (Right steps) -> do
                        insertEvaluation commit steps
                        viewInputsChanged
                        scanWorker queue evaluator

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

evaluateCommit :: HistoryEvaluator -> FilePath -> Text -> IORef KeyedSteps -> IO (Either EvalFailure (Map Int CachedStep))
evaluateCommit evaluator repoPath commit keyedSteps = runExceptT $ do
    ctx <- withExceptT EvalUnavailable (commitContext repoPath commit)
    let query attr expression = do
            result <- liftIO $ runAppEffects (runHistoryEvalJsonApplyInRepo evaluator ctx expression attr)
            case result of
                Left failure@(EvalUnavailable _) -> throwError failure
                Left (EvalError message) -> pure (Left message)
                Right output -> pure (Right output)
        stepsQuery expression = traverse (liftEither . decodeStepEvaluations) =<< query "#pointy.steps" expression
        evaluateIds = bisectBatch (stepsQuery . stepEvaluationExpression) (\_ sid -> pure (Map.singleton sid unevaluableStep))
        evaluateAll = do
            result <- stepsQuery stepEvaluationsExpression
            case result of
                Right steps -> pure steps
                Left _ -> do
                    names <- query "#pointy.steps" stepNamesExpression
                    case names of
                        Left _ -> pure Map.empty
                        Right output -> liftEither (decodeStepNames output) >>= evaluateIds
    survey <- query "#pointy" historyStepKeysExpression
    case survey of
        Right output | Right (Just keys) <- eitherDecodeStrict' output -> do
            previous <- liftIO (readIORef keyedSteps)
            (steps, next) <- evaluateKeyedSteps previous keys evaluateIds
            liftIO $ atomicWriteIORef keyedSteps $! next
            pure steps
        _ -> evaluateAll

historyStepKeysExpression :: String
historyStepKeysExpression =
    "pointy: if (pointy.schemaVersion or 0) != 1 then null else "
        ++ "builtins.mapAttrs (id: s: assert toString (builtins.fromJSON id) == id; "
        ++ "let k = builtins.tryEval (s.key or null); "
        ++ "in if k.success && builtins.isString k.value && k.value != \"\" then k.value else null) pointy.steps"

unevaluableStep :: CachedStep
unevaluableStep = CachedStep "" Nothing Derived Nothing Nothing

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
        ++ " certificate = builtins.tryEval (toString (s.certificate or s).outPath);"
        ++ " extras = builtins.tryEval (let e = s.meta.pointy.extras or null; in if e == null then null else toString e.outPath);"
        ++ " name = builtins.tryEval (s.def.name or (s.name or \"\"));"
        ++ " uploaded = builtins.tryEval (s.def.args.uploaded.hash or null);"
        ++ " downloaded = builtins.tryEval (s.def.args.downloaded.hash or null);"
        ++ " kind = if uploaded.success && uploaded.value != null then \"upload\" else if downloaded.success && downloaded.value != null then \"download\" else \"derived\";"
        ++ " in { id = builtins.fromJSON id;"
        ++ " name = if name.success && builtins.isString name.value then name.value else \"\";"
        ++ " kind = kind;"
        ++ " path = if path.success then path.value else null;"
        ++ " certificate = if certificate.success then certificate.value else null;"
        ++ " extras = if extras.success then extras.value else null; })"

readEvaluations :: IO StepEvaluations
readEvaluations = modifyMVar evaluationsRef $ \cached -> do
    evaluations <- maybe loadStepEvaluations pure cached
    pure (Just evaluations, evaluations)
