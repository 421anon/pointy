{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Handlers.Storage (
    deleteColdCopy,
    deleteRevisionHandler,
    deleteSharedLocalPaths,
    deleteStorePaths,
    deletionPaths,
    headUploadPaths,
    offloadHandler,
    offloadStepHandler,
    onloadRevisionHandler,
    onloadStepHandler,
    pathOwners,
    HeadStep (..),
    RunningJob (..),
    runningRefusal,
    runningStepStates,
    runStorageCenter,
    storageHandler,
    withPathMutationLock,
    uploadedPathUsedByOtherStep,
) where

import BuildRunner (JobComment (..), SlurmJob (..), decodeJobComment, isRunningState, parseSlurmJobLine)
import ClusterBus (latestSlurmJobs)
import ColdProvider (ColdFile (..), ColdStatus (..), OffloadProgress (..))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (replicateConcurrently_)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, retry, writeTVar)
import Control.Exception (SomeException, bracket_, displayException, try)
import Control.Monad (filterM, forM, join, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.List (nub, sortOn)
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
import Effects (AppEffects, AppM, ColdStorage, Eval, Nix, SlurmQuery (..), StoreRelease, coldStorageConfigured, coldStorageDelete, coldStorageOffload, pathPresent, pathPresentValidity, pathValid, pathValidity, querySlurm, releaseDeletedStorePaths, rootStorePath, runNixCli, runNixStoreCli, storeReleaseConfigured, unrootStorePath)
import Handlers.Cold (clearRefusalsAndBroadcast, coldStatusFor, isOffloadingFile, mapColdProvider, onloadable, startOnload)
import Handlers.RunStep (ExtrasTarget (..), getExtrasTarget, stepInputsNixDefs)
import Handlers.StepOutput (resolveStepOutPath)
import NixEvaluator (EvalFailure (..), historyEvaluatorWorkers)
import NixStore (rootedPath)
import Processes (cli)
import qualified Released
import Servant (NoContent (..), ServerError (..), err400, err409, err500, err502, err503)
import StepEvaluations (CachedStep (..), StepEvaluations, appendEvaluationRecords, evaluatedCommit, loadStepEvaluations, recordEvaluation)
import StorageBus (ColdRecheck (..), Invalidation (..), OffloadState (..), StorageBlocker (..), StorageCapacity (..), StorageRevision (..), StorageView (..), beginOffload, clearOffloadError, currentView, endOffload, invalidate, knownColdCapacity, knownColdStatuses, offloadStates, parseStorageCapacity, publishView, recordOffloadProgress, recheckCold, revisionMovable, takeInvalidation, trackPaths, viewInputsChanged)
import StorageHistory (ColdSummary (..), RevisionSeed (..), directReadersOf, parseHistory, revisionsFromHistory, summarizeCold)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import UserRepo (commitContext, commitContextEff, runGitIn, runHistoryEvalJsonApplyInRepo, runNixEvalJsonApplyInRepo, runNixEvalRawInRepo, userRepoPath)

data HeadStep = HeadStep
    { headStepName :: Text
    , headStepInputs :: Set Int
    , headStepOutput :: Text
    , headStepCertificate :: Text
    , headStepUpload :: Maybe Text
    }
    deriving (Eq, Show)

instance FromJSON HeadStep where
    parseJSON = withObject "head step" $ \fields ->
        HeadStep
            <$> fields .:? "name" .!= ""
            <*> (Set.fromList <$> fields .:? "inputs" .!= [])
            <*> fields .: "output"
            <*> fields .: "certificate"
            <*> fields .:? "upload"

newtype PathInfo = PathInfo {pathNarSize :: Integer}

instance FromJSON PathInfo where
    parseJSON = withObject "path info" $ \fields -> PathInfo <$> fields .: "narSize"

newtype EvalEntry = EvalEntry (Int, CachedStep)

instance FromJSON EvalEntry where
    parseJSON = withObject "step evaluation" $ \fields -> do
        stepId <- fields .: "id"
        name <- fields .:? "name" .!= ""
        path <- fields .:? "path"
        kind <- fields .: "kind"
        pure (EvalEntry (stepId, CachedStep name path kind))

data Caches = Caches
    { cachedHead :: Maybe Text
    , cachedRelevant :: [(Text, UTCTime)]
    , cachedHeadSteps :: Either Text (Map Int HeadStep)
    , cachedSizes :: Map Text (Maybe Integer)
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
cachesVar = unsafePerformIO (newTVarIO (Caches Nothing [] (Left "The repository has not been read yet.") Map.empty Nothing))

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
        refusePathBusy outPath
        started <- liftIO (beginOffload outPath)
        when started $ liftIO $ void $ forkIO $ do
            outcome <- try (runAppEffects (coldStorageOffload outPath (recordOffloadProgress outPath)))
            endOffload outPath (either (\(err :: SomeException) -> Left (T.pack (displayException err))) id outcome)
        pure NoContent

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
    onloadOutPaths [outPath]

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

deleteRevisionHandler :: Int -> Maybe Text -> AppM NoContent
deleteRevisionHandler stepId mCommit = do
    outPath <- resolveStepOutPath stepId mCommit
    mExtrasPath <- extrasPathAtRevision stepId mCommit
    withStorageMutationLock $ do
        refusePathBusy outPath
        refuseOffloadRunning outPath
        certificate <- certificateForPath stepId mCommit outPath
        let path = T.unpack outPath
            certificatePath = T.unpack certificate
        validity <- lift (pathPresentValidity path)
        case validity of
            Left err -> throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 ("Cannot check whether the output exists: " <> TE.decodeUtf8Lenient (LBS.toStrict err)))}
            Right False -> pure ()
            Right True -> do
                shared <- lift storeReleaseConfigured
                if shared
                    then deleteSharedRevision stepId mCommit path certificatePath mExtrasPath
                    else do
                        localExtrasPath <- case mExtrasPath of
                            Nothing -> pure Nothing
                            Just extrasPath -> do
                                valid <- lift (pathValid extrasPath)
                                pure (if valid then Just extrasPath else Nothing)
                        deleteLocalRevision path certificatePath localExtrasPath
        liftIO $ do
            clearRefusalsAndBroadcast outPath
            recheckCold outPath
            invalidate mempty{invalidOutputs = True}
        pure NoContent

deleteLocalRevision :: FilePath -> FilePath -> Maybe FilePath -> AppM ()
deleteLocalRevision path certificatePath mExtrasPath = do
    deleteColdCopy (T.pack path)
    liftIO (clearOffloadError (T.pack path))
    let roots = deletionPaths certificatePath mExtrasPath path Nothing
    lift (removeStoreRoots roots)
    (code, _, err) <- lift (runNixStoreCli ["--delete", path])
    case code of
        ExitSuccess -> confirmStoreDeletion path roots
        ExitFailure _ -> do
            restoreStoreRoots roots
            let message = "The store refused to delete this output: " <> storeErrorLine (TE.decodeUtf8Lenient err)
            throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 message)}

deleteSharedRevision :: Int -> Maybe Text -> FilePath -> FilePath -> Maybe FilePath -> AppM ()
deleteSharedRevision stepId mCommit path certificatePath mExtrasPath = do
    liftIO (clearOffloadError (T.pack path))
    uploadPath <- uploadPathAtRevision stepId mCommit
    let roots = deletionPaths certificatePath mExtrasPath path uploadPath
        baseRoots = deletionPaths certificatePath mExtrasPath path Nothing
    lift (removeStoreRoots roots)
    deleted <- lift (deleteSharedLocalPaths baseRoots uploadPath)
    case deleted of
        Left message -> do
            restoreStoreRoots roots
            throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 ("The store refused to delete this output: " <> message))}
        Right releaseRoots -> do
            case uploadPath of
                Just upload
                    | upload `notElem` releaseRoots -> restoreUploadRoot upload
                _ -> pure ()
            liftIO (Released.markReleased releaseRoots)
            lift (releaseDeletedStorePaths (map T.pack (nub releaseRoots)))

deleteSharedLocalPaths :: Nix :> es => [FilePath] -> Maybe FilePath -> Eff es (Either Text [FilePath])
deleteSharedLocalPaths baseRoots uploadPath = do
    deleted <- deleteStorePaths baseRoots
    case deleted of
        Left message -> pure (Left message)
        Right () -> case uploadPath of
            Nothing -> pure (Right baseRoots)
            Just upload
                | upload `elem` baseRoots -> pure (Right baseRoots)
                | otherwise -> do
                    uploadDeleted <- deleteStorePaths [upload]
                    pure $ case uploadDeleted of
                        Left _ -> Right baseRoots
                        Right () -> Right (baseRoots ++ [upload])

restoreUploadRoot :: FilePath -> AppM ()
restoreUploadRoot upload = do
    restored <- lift (rootStorePath upload)
    case restored of
        Right () -> pure ()
        Left message -> liftIO $ putStrLn ("Could not restore the upload's GC root for " ++ upload ++ ": " ++ message)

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

uploadPathAtRevision :: Int -> Maybe Text -> AppM (Maybe FilePath)
uploadPathAtRevision stepId mCommit = do
    caches <- liftIO (readTVarIO cachesVar)
    let headSteps = either (const Map.empty) id (cachedHeadSteps caches)
        headKnown = either (const False) (const True) (cachedHeadSteps caches)
    uploaded <- case mCommit of
        Nothing -> pure (headStepUpload =<< Map.lookup stepId headSteps)
        Just revision -> do
            repoPath <- liftIO userRepoPath
            resolved <- lift $ runExceptT $ do
                ctx <- commitContextEff repoPath revision
                runNixEvalRawInRepo ctx (uploadedPathExpression stepId)
            pure (either (const Nothing) (Just . evalOutputText) resolved)
    pure $ case uploaded of
        Just upload
            | headKnown
            , not (uploadedPathUsedByOtherStep stepId upload headSteps) -> Just (T.unpack upload)
        _ -> Nothing

uploadedPathExpression :: Int -> String
uploadedPathExpression stepId = "#pointy.steps." ++ show stepId ++ ".meta.pointy.args.uploaded.outPath"

deletionPaths :: FilePath -> Maybe FilePath -> FilePath -> Maybe FilePath -> [FilePath]
deletionPaths certificate mExtrasPath output mUpload =
    nub ([certificate] ++ maybe [] pure mExtrasPath ++ [output] ++ maybe [] pure mUpload)

headUploadPaths :: Map Int HeadStep -> [Text]
headUploadPaths = Set.toList . Set.fromList . mapMaybe headStepUpload . Map.elems

uploadedPathUsedByOtherStep :: Int -> Text -> Map Int HeadStep -> Bool
uploadedPathUsedByOtherStep stepId uploaded steps =
    any ((== Just uploaded) . headStepUpload) [step | (otherId, step) <- Map.toList steps, otherId /= stepId]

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

confirmStoreDeletion :: FilePath -> [FilePath] -> AppM ()
confirmStoreDeletion path roots = do
    remaining <- lift (pathValidity path)
    case remaining of
        Right False -> pure ()
        Right True -> do
            restoreStoreRoots roots
            liftIO (putStrLn ("Storage delete left " ++ path ++ " valid after nix-store --delete; another store path or a lower store still holds it"))
            throwError err409{errBody = "This output could not be deleted because it is still shared elsewhere. It has been kept."}
        Left err ->
            throwError err503{errBody = LBS.fromStrict (TE.encodeUtf8 ("Cannot check whether the store deleted the output: " <> TE.decodeUtf8Lenient (LBS.toStrict err)))}

restoreStoreRoots :: [FilePath] -> AppM ()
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
deleteStorePaths [] = pure (Right ())
deleteStorePaths (path : rest) = do
    (code, _, err) <- runNixStoreCli ["--delete", path]
    case code of
        ExitSuccess -> deleteStorePaths rest
        ExitFailure _ -> pure (Left (storeErrorLine (TE.decodeUtf8Lenient err)))

{-# NOINLINE pathMutationSemaphore #-}
pathMutationSemaphore :: QSem
pathMutationSemaphore = unsafePerformIO (newQSem 1)

withStorageMutationLock :: AppM a -> AppM a
withStorageMutationLock action = ExceptT $ withEffToIO SeqUnlift $ \unlift ->
    withPathMutationLock (unlift (runExceptT action))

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
        (Right steps, Right states) ->
            case [(owner, blocker) | owner <- pathOwners steps outPath, Just blocker <- [runningRefusal steps states owner]] of
                (owner, blocker) : _ -> throwError err409{errBody = LBS.fromStrict (TE.encodeUtf8 (storageBlockerMessage owner blocker))}
                [] -> pure ()

pathOwners :: Map Int HeadStep -> Text -> [Int]
pathOwners steps outPath = Map.keys (Map.filter ((== outPath) . headStepOutput) steps)

refuseOffloadRunning :: Text -> AppM ()
refuseOffloadRunning outPath = do
    offloads <- liftIO offloadStates
    case Map.lookup outPath offloads of
        Just (OffloadRunning _) ->
            throwError err409{errBody = "This output is freezing to cold storage. Wait for it to finish, then try again."}
        _ -> pure ()

runningSteps :: AppM (Either Text (Map Int RunningJob))
runningSteps = do
    result <- lift (querySlurm AllJobs)
    pure $ case result of
        Left err -> Left (T.pack err)
        Right output -> Right (runningStepStates (mapMaybe parseSlurmJobLine (lines output)))

data RunningJob = RunningJob
    { runningJobState :: Text
    , runningJobKind :: String
    , runningJobOutPath :: String
    }
    deriving (Eq, Show)

runningStepStates :: [SlurmJob] -> Map Int RunningJob
runningStepStates jobs =
    Map.fromList
        [ (jobCommentStep comment, RunningJob (T.pack (slurmJobState job)) (jobCommentKind comment) (jobCommentOutPath comment))
        | job <- jobs
        , isRunningState (slurmJobState job)
        , Just comment <- [decodeJobComment =<< slurmJobComment job]
        , jobCommentKind comment == "step" || jobCommentKind comment == "extras"
        ]

runningRefusal :: Map Int HeadStep -> Map Int RunningJob -> Int -> Maybe StorageBlocker
runningRefusal headSteps running stepId =
    case Map.lookup stepId running of
        Just job -> Just (blockerFor stepId job)
        Nothing ->
            case sortOn fst [(reader, job) | reader <- Set.toList readers, Just job <- [Map.lookup reader running], buildsOwnOutput reader job] of
                [] -> Nothing
                (reader, job) : _ -> Just (blockerFor reader job)
  where
    readers = directReadersOf (Map.map headStepInputs headSteps) stepId
    buildsOwnOutput reader job = case Map.lookup reader headSteps of
        Just step -> runningJobKind job /= "step" || runningJobOutPath job == T.unpack (headStepOutput step)
        Nothing -> True
    blockerFor blockerId job =
        StorageBlockerStep
            { blockerStep = blockerId
            , blockerName = stepName blockerId
            , blockerState = if runningJobState job `elem` ["PENDING", "CONFIGURING"] then "queued" else "running"
            }
    stepName blockerId = case Map.lookup blockerId headSteps of
        Just step | not (T.null (headStepName step)) -> headStepName step
        _ -> "step " <> T.pack (show blockerId)

storageBlockerMessage :: Int -> StorageBlocker -> Text
storageBlockerMessage owner blocker = case blocker of
    StorageBlockerStep step name state
        | step == owner -> "This step is " <> state <> "."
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

refresh :: Invalidation -> Map Int RunningJob -> Eff AppEffects ()
refresh work running = do
    repoPath <- liftIO userRepoPath
    previous <- liftIO (readTVarIO cachesVar)
    caches <-
        if invalidHead work || isNothing (cachedHead previous)
            then refreshHistory repoPath previous
            else pure previous
    evaluations <- liftIO readEvaluations
    released <- liftIO Released.releasedPaths
    let relevant = cachedRelevant caches
        seeds = revisionsFromHistory evaluations relevant
        scannedCount = length [() | (commit, _) <- relevant, evaluatedCommit commit evaluations]
        pending = [commit | (commit, _) <- relevant, not (evaluatedCommit commit evaluations)]
        seedPaths = Set.fromList (map seedPath seeds) `Set.difference` Set.map T.pack released
        unknown = Set.filter (unknownSize (invalidOutputs work) (cachedSizes caches)) seedPaths
    liftIO (startScan repoPath pending)
    sizeOutcome <- pathSizes (Set.toList unknown)
    let sizes = Map.restrictKeys (either (const (cachedSizes caches)) (\found -> Map.union (Map.fromSet (`Map.lookup` found) unknown) (cachedSizes caches)) sizeOutcome) seedPaths
        present = Map.mapMaybe id sizes
    liftIO $ atomically $ writeTVar cachesVar caches{cachedSizes = sizes}
    liftIO (trackPaths (Map.keysSet present))
    coldConfigured <- coldStorageConfigured
    known <- liftIO knownColdStatuses
    let recheck = case invalidCold work of
            RecheckAll -> Map.keysSet present
            RecheckPaths paths -> Set.intersection paths (Map.keysSet present)
            RecheckNone -> Set.empty
        toCheck = Set.union recheck (Map.keysSet (Map.difference present known))
    when coldConfigured $ void $ mapColdProvider coldStatusFor (Set.toList toCheck)
    colds <- liftIO knownColdStatuses
    coldCapacityBytes <- liftIO knownColdCapacity
    offloads <- liftIO offloadStates
    capacity <- liftIO (capacityUsage (invalidBroadcast work))
    now <- liftIO getCurrentTime
    scanFailure <- liftIO (fmap (fmap snd . scanUnavailable) (readMVar scanStateRef))
    let blockedFor seed = case cachedHeadSteps caches of
            Right headSteps ->
                listToMaybe
                    [ blocker
                    | owner <- pathOwners headSteps (seedPath seed)
                    , Just blocker <- [runningRefusal headSteps running owner]
                    ]
            Left _ -> Just (StorageBlockerError "Cannot tell which steps read this output until the current revision evaluates.")
        revisionsWithSeeds =
            [ (seed, storageRevision coldConfigured (Map.lookup (seedPath seed) colds) (Map.lookup (seedPath seed) offloads) (blockedFor seed) (headStepName <$> either (const Nothing) (Map.lookup (seedStep seed)) (cachedHeadSteps caches)) seed narSize)
            | seed <- seeds
            , Just narSize <- [Map.lookup (seedPath seed) present]
            ]
        revisions =
            sortOn
                (\revision -> (negate (revisionLocal revision), negate (revisionCold revision)))
                (map snd revisionsWithSeeds)
        movablePaths =
            Map.fromListWith Set.union
                [ (seedStep seed, Set.singleton (seedPath seed))
                | (seed, revision) <- revisionsWithSeeds
                , revisionMovable revision
                ]
        rewarmablePaths =
            Map.fromListWith Set.union
                [ (seedStep seed, Set.singleton (seedPath seed))
                | (seed, revision) <- revisionsWithSeeds
                , revisionCold revision > 0
                , revisionState revision `elem` ["cold", "failed"]
                ]
        localBytes = sum (map revisionLocal revisions)
        coldBytes = sum (map revisionCold revisions)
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
                        , either Just (const Nothing) sizeOutcome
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

unknownSize :: Bool -> Map Text (Maybe Integer) -> Text -> Bool
unknownSize recheckAll sizes path = recheckAll || Map.notMember path sizes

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

storageRevision :: Bool -> Maybe (Maybe ColdStatus) -> Maybe OffloadState -> Maybe StorageBlocker -> Maybe Text -> RevisionSeed -> Integer -> StorageRevision
storageRevision coldConfigured status offload blocked currentName seed narSize =
    StorageRevision
        { revisionStep = seedStep seed
        , revisionCurrentName = currentName
        , revisionName = if T.null (seedName seed) then "Step " <> T.pack (show (seedStep seed)) else seedName seed
        , revisionKind = seedKind seed
        , revisionCommit = seedCommit seed
        , revisionCommittedAt = seedCommitTime seed
        , revisionLocal = coldSummaryLocal summary
        , revisionCold = coldSummaryCold summary
        , revisionState = coldSummaryState summary
        , revisionDone = coldSummaryDone summary
        , revisionTotal = coldSummaryTotal summary
        , revisionError = coldSummaryError summary
        , revisionBlocked = blocked
        }
  where
    provided
        | coldConfigured = summarizeCold narSize (join status)
        | otherwise = ColdSummary "local" narSize 0 0 0 Nothing
    summary = case offload of
        Just (OffloadRunning (OffloadProgress done total)) -> provided{coldSummaryState = "offloading", coldSummaryDone = done, coldSummaryTotal = total}
        Just (OffloadFailed message) -> provided{coldSummaryError = Just ("Freezing failed: " <> message)}
        Nothing -> provided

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
                        releaseConfigured <- storeReleaseConfigured
                        when (releaseConfigured && isNothing (cachedHead caches)) $
                            either (const (pure ())) backfillUploadRoots decoded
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

backfillUploadRoots :: (Nix :> es, StoreRelease :> es, IOE :> es) => Map Int HeadStep -> Eff es ()
backfillUploadRoots steps = do
    valid <- filterM (pathPresent . T.unpack) (headUploadPaths steps)
    mapM_ (rootUpload . T.unpack) valid
  where
    rootUpload path = do
        result <- rootStorePath path
        case result of
            Left err -> liftIO $ putStrLn ("Could not register a GC root for " ++ path ++ ": " ++ err)
            Right () -> pure ()

headStepsExpression :: String
headStepsExpression =
    unlines $
        [ "steps:"
        , "let"
        ]
            ++ stepInputsNixDefs
            ++ [ "in builtins.mapAttrs (id: s:"
               , "  let name = builtins.tryEval (s.def.name or (s.name or \"\"));"
               , "      output = builtins.tryEval s.outPath;"
               , "      certificate = builtins.tryEval ((s.certificate or s).outPath);"
               , "      upload = builtins.tryEval (toString (s.meta.pointy.args.uploaded.outPath or \"\"));"
               , "  in if output.success && certificate.success then {"
               , "    name = if name.success && builtins.isString name.value then name.value else \"\";"
               , "    inputs = builtins.map builtins.fromJSON (inputsOf id);"
               , "    output = output.value;"
               , "    certificate = certificate.value;"
               , "    upload = if upload.success && upload.value != \"\" then upload.value else null;"
               , "  } else null) steps"
               ]

pathSizes :: (Nix :> es) => [Text] -> Eff es (Either Text (Map Text Integer))
pathSizes paths = go paths
  where
    go [] = pure (Right Map.empty)
    go remaining = do
        let (chunk, rest) = splitAt pathInfoChunkSize remaining
        (code, output, err) <- runNixCli (["--offline", "path-info", "--json"] ++ map T.unpack chunk)
        case code of
            ExitFailure _ -> pure (Left ("Cannot read store sizes: " <> T.strip (TE.decodeUtf8Lenient err)))
            ExitSuccess -> case eitherDecodeStrict' output of
                Left message -> pure (Left ("Cannot decode store sizes: " <> T.pack message))
                Right infos -> do
                    restSizes <- go rest
                    pure $ Map.union (Map.mapMaybe (fmap pathNarSize) (infos :: Map Text (Maybe PathInfo))) <$> restSizes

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
            Left (EvalError _) -> evaluateStepIds ctx rest (Map.insert stepId (CachedStep "" Nothing "derived") steps)
            Right output ->
                case decodeStepEvaluations output of
                    Left failure -> pure (Left failure)
                    Right evaluated ->
                        let step = Map.findWithDefault (CachedStep "" Nothing "derived") stepId evaluated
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
