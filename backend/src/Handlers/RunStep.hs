{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Handlers.RunStep (
    ExtrasTarget (..),
    StepTarget (..),
    buildExtras,
    getExtrasTarget,
    getInputGraph,
    resolveStepTargets,
    startScheduler,
    startSchedulerLoop,
    runStepHandler,
    stepInputsNixDefs,
    stepLogHandler,
    stopStepHandler,
) where

import Bisect (bisectBatch)
import BuildLog (LogAccess (..), ResolvedLog (..), lastMeaningfulLine, mirrorBuildLog, resolveBuildLog, validPaths)
import BuildRunner (BuildKey (..), JobComment (..), JobId (..), SlurmJob (..), StepRequirements (..), buildKeyForOutPath, cancel, decodeJobComment, defaultStepRequirements, encodeJobComment, isDerivationPath, isRunningState, querySlurmJobs, realiseCommand, runningJobNames, submitJob, watchCompletion)
import Certificates (friendlyEvalError, renderIdList)
import ClusterBus (beginBuild, buildingSteps, clearBuildRequest, endBuild, markQueued, requestBuild, requestStop, stopRequested, takeStopRequest)
import ColdRefusal (clearColdRefusals, recordColdRefusal)
import Compat (legacyInputGraphStepClosureNixExpr, legacyStepKindNixExpr)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, tryPutMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO, stateTVar, swapTVar, writeTVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, SomeException, bracket_, catch, displayException, throwIO, try)
import Control.Monad (filterM, foldM, forM_, forever, unless, void, when)

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), decodeStrict', eitherDecodeStrict', encode, withObject, (.:))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import EvalOutput (evalOutputText)
import Data.Function (on)
import Data.List (intercalate, isPrefixOf, nub, nubBy, partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Config (Config (..), SlurmConfig (..), loadConfig, resolveConfigPath)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import EffectRunner (runAppEffects)
import Effects (App, AppM, Eval, Nix, StoreRelease, coldStorageConfigured, listDerivationRootJobs, pathPresent, pathValid, publishDerivations, registerStoreRoot, rootDerivationForJob, rootStorePath, sendHolds, settleJobs, unrootDerivationRoot, unrootDerivationRootsForJob)
import JobOutcome (JobOutcome (..), jobOutcome, jobTerminalState, latestJobIdFor, outcomeDomain, outcomeMessage)
import JobWatch (JobEnded, jobHasEnded, unwatchJob)
import Effectful (Eff, IOE, (:>))
import Effectful.Exception (finally, onException)
import Handlers.Cold (coldFilesFor, mapColdProvider)
import Handlers.Statuses (broadcastCertifiedSteps, broadcastFailedStepForProjects, broadcastKnownStepStatus, broadcastSingleStepForProjects, broadcastStatusForStepProjects, broadcastStepCertificateAtMovedHead, forkReporting, trackBuild)
import RunLedger (AttemptState (..), FailureDomain (..), FailureKind (..), RunAttempt (..), failureDomainName, failureKindName, lookupAttemptByCertDrv, lookupAttemptByCertOut, lookupAttemptByStepId, platformFailureSummary, platformStoppedSummary, recordRunColdBlocked, recordRunEnqueued, recordRunFailed, recordRunSubmissionFailure, recordRunSucceeded, stepLogFromAttempt)
import Servant (NoContent (..), err404, err500, errBody)
import StepLog (BuildRef (..), BuildStage (..), StepBuild, StepLogView (..), stepLogView, stepLogWithoutLog)
import System.Directory (createDirectoryIfMissing, getHomeDirectory, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO.Unsafe (unsafePerformIO)
import UserRepo (ReadRepoContext (..), ensureRepoCommit, runNixEvalJsonApplyInRepo, runNixEvalJsonInRepo, runNixEvalRawInRepo, withReadRepoTransaction)
import StorageBus (outputsBuilt)

runStepHandler :: Int -> Maybe T.Text -> AppM NoContent
runStepHandler eid commit = do
    liftIO $ startRun eid commit
    return NoContent

startRun :: Int -> Maybe T.Text -> IO ()
startRun eid commit = do
    requestBuild eid
    void $ forkIO $ runAppEffects $ runStepSync eid commit `finally` liftIO (clearBuildRequest eid)

stopStepHandler :: Int -> Maybe T.Text -> AppM NoContent
stopStepHandler eid commit = do
    lift $ stopStepSync eid commit
    return NoContent

runStepSync :: App es => Int -> Maybe T.Text -> Eff es ()
runStepSync eid commit = do
    result <- runExceptT $ do
        (repoPath, targetCommit) <-
            ExceptT $
                withReadRepoTransaction $ \(ReadRepoContext repoPath commitHash) ->
                    return (repoPath, maybe commitHash T.unpack commit)

        let ctx = ReadRepoContext repoPath targetCommit
            halted = stopRequested eid
        ExceptT $ withSavedRequest (eid, targetCommit) $ runExceptT $ do
            scheduled <- lift $ trackBuild eid (T.pack targetCommit) $ runExceptT $ do
                _ <- liftIO $ takeStopRequest eid
                graph <- getInputGraph halted ctx eid
                stepIds <- liftEither $ topoOrder graph
                liftIO $ clearColdRefusals (T.pack targetCommit) stepIds
                targets <- lift $ resolveStepTargets ctx stepIds
                stopped <- liftIO $ takeStopRequest eid
                if stopped || null stepIds
                    then return Nothing
                    else Just <$> liftIO (scheduleRun (eid, targetCommit) (ScheduledRun ctx graph stepIds targets Map.empty))
            case scheduled of
                Left err -> do
                    let friendly = friendlyEvalError "" err
                    lift $ broadcastKnownStepStatus eid (T.pack targetCommit) ("failure", Just (T.pack friendly))
                    throwError friendly
                Right Nothing -> lift $ broadcastStatusForStepProjects eid (T.pack targetCommit) Nothing
                Right (Just finished) -> liftIO $ readMVar finished

    case result of
        Left err -> liftIO $ putStrLn $ "runStepAsync error: " ++ err
        Right _ -> return ()

stepLogHandler :: Int -> Maybe T.Text -> AppM StepLogView
stepLogHandler eid commit = do
    result <- lift $ runExceptT $ do
        (repoPath, targetCommit) <-
            ExceptT $
                withReadRepoTransaction $ \(ReadRepoContext repoPath commitHash) ->
                    return (repoPath, maybe commitHash T.unpack commit)

        let ctx = ReadRepoContext repoPath targetCommit
            targetCommitText = T.pack targetCommit
        eTarget <- lift $ runExceptT (resolveStepTarget ctx eid)
        builds <- either (const []) id <$> lift (runExceptT (stepBuildsUpstreamOf ctx eid))
        case eTarget of
            Right target -> do
                let certDrv = stepTargetDrv target
                    certOut = stepTargetPath target
                    buildKey = unBuildKey (buildKeyForOutPath certOut)
                mDrvAttempt <- liftIO $ lookupAttemptByCertDrv certDrv
                mOutAttempt <- case mDrvAttempt of
                    Just _ -> pure mDrvAttempt
                    Nothing -> liftIO $ lookupAttemptByCertOut certOut
                mOutcome <- liftIO $ jobOutcome buildKey
                mJobId <- liftIO $ latestJobIdFor buildKey
                resolved <- lift $ resolveBuildLog RemoteLogs certDrv
                let reason = outcomeMessage <$> mOutcome
                    inferredFromView view = case mOutcome of
                        Just _ -> (InfraFailure, ClusterKilled)
                        Nothing -> classifyBuildRef eid (viewFailed view)
                    enrichWithAttempt mAtt baseView =
                        let (dom, knd) = inferredFromView baseView
                         in baseView
                                { viewDomain = (failureDomainName <$> (mAtt >>= attemptDomain)) <|> Just (failureDomainName dom)
                                , viewKind = (failureKindName <$> (mAtt >>= attemptKind)) <|> Just (failureKindName knd)
                                , viewCommit = (attemptCommit <$> mAtt) <|> Just targetCommitText
                                , viewJobId = (mAtt >>= attemptJobId) <|> fmap T.pack mJobId
                                , viewOccurredAt = mAtt >>= (\a -> attemptFinishedAt a <|> Just (attemptStartedAt a))
                                }
                case (resolved, mOutAttempt) of
                    (Just rLog, _) ->
                        return $ Just (enrichWithAttempt mOutAttempt (stepLogView eid builds reason rLog))
                    (Nothing, Just attempt) | isFailureAttempt attempt ->
                        Just <$> liftIO (stepLogFromAttempt builds False attempt)
                    (Nothing, _) -> case reason of
                        Just msg ->
                            return $
                                Just
                                    (stepLogWithoutLog eid builds msg)
                                        { viewDomain = Just (failureDomainName InfraFailure)
                                        , viewKind = Just (failureKindName ClusterKilled)
                                        , viewCommit = Just targetCommitText
                                        , viewJobId = fmap T.pack mJobId
                                        }
                        Nothing -> do
                            mStepAttempt <- liftIO $ lookupAttemptByStepId eid
                            case mStepAttempt of
                                Just attempt | isFailureAttempt attempt ->
                                    Just <$> liftIO (stepLogFromAttempt builds (attemptCommit attempt /= targetCommitText) attempt)
                                _ -> return Nothing
            Left targetErr -> do
                mStepAttempt <- liftIO $ lookupAttemptByStepId eid
                case mStepAttempt of
                    Just attempt | isFailureAttempt attempt ->
                        Just <$> liftIO (stepLogFromAttempt builds (attemptCommit attempt /= targetCommitText) attempt)
                    _ -> throwError targetErr

    case result of
        Left err -> throwError $ err500{errBody = TLE.encodeUtf8 (TL.pack err)}
        Right Nothing ->
            throwError $
                err404
                    { errBody =
                        TLE.encodeUtf8 (TL.pack ("No build log available for step " ++ show eid))
                    }
        Right (Just view) -> return view
  where
    isFailureAttempt attempt =
        attemptState attempt == AttemptFailed || attemptState attempt == AttemptColdBlocked

stepBuildsUpstreamOf :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) [StepBuild]
stepBuildsUpstreamOf ctx eid = do
    output <- runNixEvalJsonApplyInRepo ctx expression "#pointy.steps"
    either (throwError . (("Failed to decode the builds upstream of step " ++ show eid ++ ": ") ++)) pure $
        eitherDecodeStrict' output
  where
    expression =
        unlines
            [ "steps:"
            , "let"
            , "  closure = builtins.genericClosure {"
            , "    startSet = [ { key = \"" ++ show eid ++ "\"; } ];"
            , "    operator = entry: map (id: { key = id; }) (steps.${entry.key}.dependencies or [ ]);"
            , "  };"
            , "  stdlibPhases = [ \"unpackPhase\" ];"
            , "  templatePhases = step: builtins.filter (attr: builtins.match \".*Phase\" attr != null && !(builtins.elem attr stdlibPhases)) (builtins.attrNames step.drvAttrs);"
            , "  describe = entry:"
            , "    let step = steps.${entry.key}; in {"
            , "      id = entry.key;"
            , "      name = step.def.name or \"\";"
            , "      build = step.drvPath;"
            , "      check = if step ? certificate then step.certificate.drvPath else null;"
            , "      phases = templatePhases step;"
            , "    };"
            , "in map describe closure"
            ]

stepAttr :: Int -> String
stepAttr eid = "pointy.steps." ++ show eid

data StepTarget = StepTarget
    { stepTargetPath :: FilePath
    , stepTargetDrv :: FilePath
    , stepTargetOutput :: FilePath
    , stepTargetOutputDrv :: FilePath
    }

instance FromJSON StepTarget where
    parseJSON = withObject "StepTarget" $ \o -> StepTarget <$> o .: "path" <*> o .: "drv" <*> o .: "output" <*> o .: "outputDrv"

resolveStepTarget :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) StepTarget
resolveStepTarget ctx eid = do
    output <- runNixEvalJsonApplyInRepo ctx certificateOrLegacyStep ('#' : stepAttr eid)
    either (throwError . (("Failed to decode the build target of step " ++ show eid ++ ": ") ++)) pure $
        eitherDecodeStrict' output

resolveStepTargets :: (Eval :> es) => ReadRepoContext -> [Int] -> Eff es (Map.Map Int (Either String StepTarget))
resolveStepTargets ctx = bisectBatch evaluateTargets (\_ single -> Map.singleton single <$> runExceptT (resolveStepTarget ctx single))
  where
    evaluateTargets ids = do
        outcome <- runExceptT $ runNixEvalJsonApplyInRepo ctx (certificatesOrLegacySteps ids) "#pointy.steps"
        pure $ case fmap eitherDecodeStrict' outcome of
            Right (Right targets) | length targets == length ids -> Right (Map.fromList (zip ids (map Right targets)))
            _ -> Left ()
    certificatesOrLegacySteps ids = "steps: map (id: (" ++ certificateOrLegacyStep ++ ") steps.${id}) " ++ renderIdList ids

certificateOrLegacyStep :: String
certificateOrLegacyStep = "step: { path = (step.certificate or step).outPath; drv = (step.certificate or step).drvPath; output = step.outPath; outputDrv = step.drvPath; }"

data StepOutcome
    = Certified
    | BuildFailed FailureDomain
    | NotSubmitted (Maybe StepTarget) Rejection
    | NotSubmittedCold (Maybe StepTarget) [Int] (Set.Set T.Text) String

data Rejection = Rejection
    { rejectionDomain :: FailureDomain
    , rejectionKind :: FailureKind
    , rejectionUpstream :: Maybe Int
    , rejectionSummary :: T.Text
    , rejectionDetail :: String
    }

platformRejection :: String -> Rejection
platformRejection = Rejection InfraFailure SubmissionFailed Nothing platformFailureSummary

evaluationRejection :: String -> Rejection
evaluationRejection err = Rejection UserFailure StepBuildFailed Nothing (T.pack (friendlyEvalError "" err)) err

upstreamRejection :: [(Int, (FailureDomain, String))] -> Rejection
upstreamRejection failed =
    Rejection
        (if InfraFailure `elem` map (fst . snd) failed then InfraFailure else UserFailure)
        UpstreamFailed
        (fst <$> listToMaybe failed)
        (T.pack ("Upstream " ++ stepList ids ++ " did not build, so this step was not run."))
        (intercalate "\n" (("dependency step(s) " ++ show ids ++ " did not build") : ["step " ++ show sid ++ ": " ++ reason | (sid, (_, reason)) <- failed]))
  where
    ids = map fst failed

data ColdCheck = FilesLocal | FilesCold (Set.Set T.Text) String

type RunRequest = (Int, String)

data ScheduledRun = ScheduledRun
    { runContext :: ReadRepoContext
    , runGraph :: Map.Map Int [Int]
    , runOrder :: [Int]
    , runTargets :: Map.Map Int (Either String StepTarget)
    , runOutcomes :: Map.Map Int StepOutcome
    , runFinished :: MVar ()
    }

data FlightJob
    = StepJob ReadRepoContext Int FilePath FilePath Bool
    | ExtrasJob FilePath

data Flight = Flight
    { flightJob :: FlightJob
    , flightJobId :: JobId
    , flightRoot :: Maybe FilePath
    , flightEnded :: JobEnded
    }

data Candidate
    = StepCandidate ReadRepoContext Int StepTarget Bool
    | ExtrasCandidate ReadRepoContext Int ExtrasTarget StepRequirements

data Prepared = Prepared
    { preparedCandidate :: Candidate
    , preparedJob :: FlightJob
    , preparedComment :: JobComment
    , preparedRequirements :: StepRequirements
    , preparedDrv :: FilePath
    , preparedRoot :: FilePath
    }

data Progress = Waiting | Ready Candidate | FoundCertified FilePath | Decided StepOutcome

{-# NOINLINE scheduledRuns #-}
scheduledRuns :: TVar (Map.Map RunRequest ScheduledRun)
scheduledRuns = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE flights #-}
flights :: TVar (Map.Map BuildKey Flight)
flights = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE extrasRequests #-}
extrasRequests :: TVar [Candidate]
extrasRequests = unsafePerformIO (newTVarIO [])

{-# NOINLINE cancelledExtras #-}
cancelledExtras :: TVar (Set.Set BuildKey)
cancelledExtras = unsafePerformIO (newTVarIO Set.empty)

{-# NOINLINE extrasStopLock #-}
extrasStopLock :: MVar ()
extrasStopLock = unsafePerformIO (newMVar ())

{-# NOINLINE submitRetries #-}
submitRetries :: TVar (Map.Map BuildKey (Int, UTCTime))
submitRetries = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE schedulerWake #-}
schedulerWake :: TVar Bool
schedulerWake = unsafePerformIO (newTVarIO True)

scheduleRun :: RunRequest -> (MVar () -> ScheduledRun) -> IO (MVar ())
scheduleRun request pendingRun = do
    fresh <- newEmptyMVar
    atomically $ do
        existing <- Map.lookup request <$> readTVar scheduledRuns
        let run = maybe (pendingRun fresh) (\current -> current{runOutcomes = Map.filter succeeded (runOutcomes current)}) existing
        modifyTVar' scheduledRuns (Map.insert request run)
        writeTVar schedulerWake True
        return (runFinished run)

cancelRuns :: Int -> IO ()
cancelRuns eid = do
    cancelled <- atomically $ stateTVar scheduledRuns (Map.partitionWithKey (\(step, _) _ -> step == eid))
    mapM_ (\run -> tryPutMVar (runFinished run) ()) cancelled

startSchedulerLoop :: IO ()
startSchedulerLoop = void $ forkIO runScheduler

runScheduler :: IO ()
runScheduler = forever $ do
    awaitSchedulerWork
    outcome <- try (runAppEffects schedulePass)
    case outcome of
        Left (err :: SomeException) -> do
            putStrLn $ "Build scheduler pass failed: " ++ displayException err
            threadDelay schedulerRetryDelay
            atomically $ writeTVar schedulerWake True
        Right () -> return ()

schedulerRetryDelay :: Int
schedulerRetryDelay = 5000000

awaitSchedulerWork :: IO ()
awaitSchedulerWork = atomically $ do
    woken <- readTVar schedulerWake
    current <- readTVar flights
    ended <- or <$> mapM (jobHasEnded . flightEnded) (Map.elems current)
    check (woken || ended)
    writeTVar schedulerWake False

schedulePass :: App es => Eff es ()
schedulePass = do
    settleEndedFlights
    extras <- liftIO $ atomically $ do
        pending <- swapTVar extrasRequests []
        cancelled <- readTVar cancelledExtras
        pure [candidate | candidate <- pending, not (extrasCandidateCancelled cancelled candidate)]
    runs <- liftIO $ readTVarIO scheduledRuns
    submitted <- liftIO newEmptyMVar
    let submit = do
            stepCandidates <- concat <$> mapM (advanceRun submitted) (Map.elems runs)
            submitCandidates (stepCandidates ++ reverse extras)
    submit `finally` liftIO (void $ tryPutMVar submitted ())

settleEndedFlights :: App es => Eff es ()
settleEndedFlights = do
    ended <- liftIO $ atomically $ filterM (jobHasEnded . flightEnded . snd) . Map.toList =<< readTVar flights
    slots <- liftIO $ newQSem settleConcurrency
    results <- liftIO $ mapConcurrently (bracket_ (waitQSem slots) (signalQSem slots) . try . runAppEffects . settleFlight) ended
    let settled = [result | Right result <- results]
    liftIO $ atomically $ do
        modifyTVar' scheduledRuns (Map.map (\run -> foldr (uncurry settleRunStep) run [(buildKey, outcome) | (buildKey, Just outcome) <- settled]))
        modifyTVar' flights (`Map.withoutKeys` Set.fromList (map fst settled))
    case [err | Left err <- results] of
        err : _ -> liftIO $ throwIO (err :: SomeException)
        [] -> return ()

settleConcurrency :: Int
settleConcurrency = 4

settleFlight :: App es => (BuildKey, Flight) -> Eff es (BuildKey, Maybe StepOutcome)
settleFlight (buildKey, flight) = do
    liftIO $ unwatchJob (unBuildKey buildKey) (flightEnded flight)
    maybe (unrootDerivationRootsForJob (unBuildKey buildKey)) unrootDerivationRoot (flightRoot flight)
    let jobId = unJobId (flightJobId flight)
    case flightJob flight of
        StepJob ctx sid certDrv certificate notifyOutputs -> do
            let commitText = T.pack (readCommitHash ctx)
            liftIO $ endBuild sid commitText
            outcome <- settleCompletedBuild ctx sid commitText certDrv certificate buildKey [jobId] notifyOutputs
            return (buildKey, Just outcome)
        ExtrasJob extrasPath -> do
            built <- pathValid extrasPath
            when built $ rootStorePathReporting extrasPath
            settleJobs [jobId]
            return (buildKey, Nothing)

succeeded :: StepOutcome -> Bool
succeeded Certified = True
succeeded _ = False

settleRunStep :: BuildKey -> StepOutcome -> ScheduledRun -> ScheduledRun
settleRunStep buildKey outcome run =
    run{runOutcomes = Map.union (runOutcomes run) (Map.fromList [(sid, outcome) | (sid, Right target) <- Map.toList (runTargets run), buildKeyForOutPath (stepTargetPath target) == buildKey])}

trackFlight :: App es => BuildKey -> FlightJob -> JobId -> Maybe FilePath -> Eff es ()
trackFlight buildKey job jobId root = do
    case job of
        StepJob ctx sid _ _ _ -> liftIO $ beginBuild sid (T.pack (readCommitHash ctx))
        ExtrasJob _ -> return ()
    ended <- watchCompletion buildKey [jobId]
    liftIO $ atomically $ modifyTVar' flights (Map.insert buildKey (Flight job jobId root ended))

candidateKey :: Candidate -> BuildKey
candidateKey (StepCandidate _ _ target _) = buildKeyForOutPath (stepTargetPath target)
candidateKey (ExtrasCandidate _ _ target _) = buildKeyForOutPath (extrasTargetPath target)

extrasCandidateCancelled :: Set.Set BuildKey -> Candidate -> Bool
extrasCandidateCancelled cancelled candidate = case candidate of
    ExtrasCandidate{} -> Set.member (candidateKey candidate) cancelled
    StepCandidate{} -> False

isExtrasCandidateCancelled :: Candidate -> IO Bool
isExtrasCandidateCancelled candidate = case candidate of
    ExtrasCandidate{} -> Set.member (candidateKey candidate) <$> readTVarIO cancelledExtras
    StepCandidate{} -> pure False

submitCandidates :: App es => [Candidate] -> Eff es ()
submitCandidates candidates = do
    limit <- liftIO $ max 1 . slurmMaxRunningBuilds . configSlurm <$> (resolveConfigPath >>= loadConfig)
    now <- liftIO getCurrentTime
    running <- liftIO $ readTVarIO flights
    retries <- liftIO $ readTVarIO submitRetries
    cancelled <- liftIO $ readTVarIO cancelledExtras
    let due candidate = maybe True ((<= now) . snd) (Map.lookup (candidateKey candidate) retries)
        waiting =
            [ candidate
            | candidate <- nubBy ((==) `on` candidateKey) candidates
            , not (extrasCandidateCancelled cancelled candidate)
            , Map.notMember (candidateKey candidate) running
            ]
        (eligible, delayed) = partition due waiting
        (selected, overflow) = splitAt (limit - Map.size running) eligible
        deferred = [candidate | candidate@ExtrasCandidate{} <- overflow ++ delayed]
    unless (null deferred) $
        liftIO $
            atomically $ do
                cancelledNow <- readTVar cancelledExtras
                let pending = [candidate | candidate <- deferred, not (extrasCandidateCancelled cancelledNow candidate)]
                unless (null pending) $ modifyTVar' extrasRequests (++ reverse pending)
    prepared <- catMaybes <$> mapM prepareCandidate selected
    activePrepared <- catMaybes <$> mapM keepPrepared prepared
    published <- publishDerivations (map preparedDrv activePrepared)
    mapM_ (submitPrepared published) activePrepared
  where
    keepPrepared prepared = do
        cancelled <- liftIO $ isExtrasCandidateCancelled (preparedCandidate prepared)
        if cancelled
            then unrootDerivationRoot (preparedRoot prepared) >> return Nothing
            else return (Just prepared)

prepareCandidate :: App es => Candidate -> Eff es (Maybe Prepared)
prepareCandidate candidate = do
    cancelled <- liftIO $ isExtrasCandidateCancelled candidate
    if cancelled
        then return Nothing
        else do
            result <- runExceptT $ case candidate of
                StepCandidate ctx sid target certificateBuilt -> do
                    requirements <- getStepRequirements ctx sid
                    (rootedTarget, root) <- ExceptT $ ensureRooted ctx sid certificateBuilt target
                    let certificate = stepTargetPath target
                        certDrv = stepTargetDrv rootedTarget
                    return (Prepared candidate (StepJob ctx sid certDrv certificate True) (JobComment "step" sid (readCommitHash ctx) certificate) requirements certDrv root)
                ExtrasCandidate ctx eid target requirements -> do
                    root <- ExceptT $ rootDerivationForJob (unBuildKey (candidateKey candidate)) (extrasTargetDrv target)
                    return (Prepared candidate (ExtrasJob (extrasTargetPath target)) (JobComment "extras" eid (readCommitHash ctx) (extrasTargetPath target)) requirements (extrasTargetDrv target) root)
            either (\err -> Nothing <$ rejectCandidate candidate err) (return . Just) result

submitPrepared :: App es => Bool -> Prepared -> Eff es ()
submitPrepared published prepared = do
    let candidate = preparedCandidate prepared
        buildKey = candidateKey candidate
        root = preparedRoot prepared
    cancelled <- liftIO $ isExtrasCandidateCancelled candidate
    if cancelled
        then unrootDerivationRoot root
        else do
            command <- liftIO realiseCommand
            submitted <-
                submitJob (preparedRequirements prepared) buildKey (encodeJobComment (preparedComment prepared)) published [command, preparedDrv prepared]
                    `onException` unrootDerivationRoot root
            case submitted of
                Right jobId -> do
                    liftIO $ atomically $ modifyTVar' submitRetries (Map.delete buildKey)
                    cancelledNow <- liftIO $ isExtrasCandidateCancelled candidate
                    trackFlight buildKey (preparedJob prepared) jobId (Just root)
                    if cancelledNow
                        then cancel buildKey
                        else announceSubmitted buildKey (preparedJob prepared) jobId
                Left err -> do
                    unrootDerivationRoot root
                    retryOrReject candidate err

announceSubmitted :: App es => BuildKey -> FlightJob -> JobId -> Eff es ()
announceSubmitted buildKey job jobId = case job of
    StepJob ctx sid certDrv certificate _ -> do
        let commitText = T.pack (readCommitHash ctx)
        void $ liftIO $ recordRunEnqueued sid commitText certDrv certificate (T.pack (unBuildKey buildKey)) [T.pack (unJobId jobId)]
        liftIO $ markQueued sid (unJobId jobId)
        broadcastKnownStepStatus sid commitText ("running", Nothing)
    ExtrasJob _ -> return ()

data RetryDecision = RetryLater Int | RetryExhausted | RetryCancelled

retryOrReject :: App es => Candidate -> String -> Eff es ()
retryOrReject candidate err = do
    now <- liftIO getCurrentTime
    let buildKey = candidateKey candidate
    decision <- liftIO $ atomically $ do
        cancelled <- readTVar cancelledExtras
        if extrasCandidateCancelled cancelled candidate
            then do
                modifyTVar' submitRetries (Map.delete buildKey)
                pure RetryCancelled
            else do
                attempt <- stateTVar submitRetries $ \retries ->
                    let attempt = maybe 1 ((+ 1) . fst) (Map.lookup buildKey retries)
                     in (attempt, Map.insert buildKey (attempt, addUTCTime submitRetryDelay now) retries)
                if attempt < submitAttempts
                    then do
                        case candidate of
                            ExtrasCandidate{} -> modifyTVar' extrasRequests (candidate :)
                            StepCandidate{} -> pure ()
                        pure (RetryLater attempt)
                    else do
                        modifyTVar' submitRetries (Map.delete buildKey)
                        pure RetryExhausted
    case decision of
        RetryLater attempt -> liftIO $ do
            putStrLn $ "Submitting " ++ unBuildKey buildKey ++ " failed (attempt " ++ show attempt ++ " of " ++ show submitAttempts ++ "); retrying: " ++ err
            void $ forkIO $ threadDelay (round (submitRetryDelay * 1000000)) >> atomically (writeTVar schedulerWake True)
        RetryExhausted -> rejectCandidate candidate err
        RetryCancelled -> return ()

rejectCandidate :: App es => Candidate -> String -> Eff es ()
rejectCandidate candidate err = case candidate of
    StepCandidate ctx sid target _ -> do
        let outcome = NotSubmitted (Just target) (platformRejection err)
        recordUnscheduled ctx sid outcome
        liftIO $ atomically $ do
            modifyTVar' scheduledRuns (Map.map (settleRunStep (candidateKey candidate) outcome))
            writeTVar schedulerWake True
    ExtrasCandidate _ eid _ _ -> liftIO $ do
        putStrLn $ "buildExtras error for step " ++ show eid ++ ": " ++ err
        atomically $ writeTVar schedulerWake True

submitAttempts :: Int
submitAttempts = 3

submitRetryDelay :: NominalDiffTime
submitRetryDelay = 5

advanceRun :: App es => MVar () -> ScheduledRun -> Eff es [Candidate]
advanceRun submitted run = do
    let ctx = runContext run
        pending =
            [ (sid, Map.findWithDefault (Left ("step " ++ show sid ++ " has no build target")) sid (runTargets run))
            | sid <- runOrder run
            , Map.notMember sid (runOutcomes run)
            ]
    built <- validPaths (Set.toList (Set.fromList [path | (_, Right target) <- pending, path <- [stepTargetPath target, stepTargetOutput target]]))
    let isPathBuilt path = maybe (pathPresent path) (return . Set.member path) built
        advance (outcomes, found, ready) (sid, resolved) = do
            progress <- stepProgress run isPathBuilt outcomes sid resolved
            case progress of
                Waiting -> return (outcomes, found, ready)
                Ready candidate -> return (outcomes, found, candidate : ready)
                FoundCertified certificate -> return (Map.insert sid Certified outcomes, (sid, certificate) : found, ready)
                Decided outcome -> do
                    recordUnscheduled ctx sid outcome
                    return (Map.insert sid outcome outcomes, found, ready)
    (outcomes, found, ready) <- foldM advance (runOutcomes run, [], []) pending
    unless (null found) $ liftIO $ forkReporting "Certified step bookkeeping" $ do
        liftIO $ rootCertificates (map snd found)
        liftIO $ readMVar submitted
        liftIO outputsBuilt
        broadcastCertifiedSteps ctx (Map.fromList found)
        buildCertifiedExtras ctx (map fst found)
    let finished = all (`Map.member` outcomes) (runOrder run)
        sameRun current = runFinished current == runFinished run
        record current
            | sameRun current = current{runOutcomes = Map.union (runOutcomes current) outcomes}
            | otherwise = current
    liftIO $ atomically $ modifyTVar' scheduledRuns (if finished then Map.filter (not . sameRun) else Map.map record)
    when finished $ void $ liftIO $ tryPutMVar (runFinished run) ()
    return (reverse ready)

stepProgress :: App es => ScheduledRun -> (FilePath -> Eff es Bool) -> Map.Map Int StepOutcome -> Int -> Either String StepTarget -> Eff es Progress
stepProgress run isPathBuilt outcomes sid resolved = do
    result <- runExceptT $ do
        target <- withExceptT evaluationRejection (liftEither resolved)
        withExceptT evaluationRejection (liftEither (validateStepTarget sid target))
        let certificate = stepTargetPath target
            buildKey = buildKeyForOutPath certificate
        certificateBuilt <- lift $ isPathBuilt certificate
        outputBuilt <- if stepTargetOutput target == certificate then pure certificateBuilt else lift $ isPathBuilt (stepTargetOutput target)
        inFlight <- liftIO $ Map.member buildKey <$> readTVarIO flights
        if
            | certificateBuilt && outputBuilt -> return (FoundCertified certificate)
            | inFlight -> return Waiting
            | not (null failedOn) -> return (Decided (NotSubmitted (Just target) (upstreamRejection failedOn)))
            | any (`Map.notMember` outcomes) deps -> return Waiting
            | otherwise -> do
                coldCheck <- withExceptT platformRejection $ if outputBuilt then checkOffloadedOutput sid (stepTargetOutput target) else checkOffloadedInputs run sid certifiedDeps
                case (coldCheck, coldRoots) of
                    (FilesLocal, []) -> return (Ready (StepCandidate (runContext run) sid target certificateBuilt))
                    (FilesLocal, _) -> return (Decided (coldRefusal target coldRoots [] Set.empty))
                    (FilesCold ownReads ownMessage, _) -> return (Decided (coldRefusal target (sid : coldRoots) [ownMessage] ownReads))
    return $ either (Decided . NotSubmitted (either (const Nothing) Just resolved)) id result
  where
    deps = Map.findWithDefault [] sid (runGraph run)
    dependencyOutcomes = [(d, Map.lookup d outcomes) | d <- deps]
    failedOn = [(d, failure) | (d, Just outcome) <- dependencyOutcomes, Just failure <- [failureOf outcome]]
    certifiedDeps = [d | (d, Just Certified) <- dependencyOutcomes]
    coldRoots = nub (concat [readers | (_, Just (NotSubmittedCold _ readers _ _)) <- dependencyOutcomes])
    coldRootPaths = Set.unions [paths | (_, Just (NotSubmittedCold _ _ paths _)) <- dependencyOutcomes]
    failureOf (BuildFailed domain) = Just (domain, "its build failed")
    failureOf (NotSubmitted _ rejection) = Just (rejectionDomain rejection, rejectionDetail rejection)
    failureOf _ = Nothing
    coldRefusal target readers ownMessages ownPaths =
        NotSubmittedCold (Just target) readers (Set.union coldRootPaths ownPaths) $
            unwords (ownMessages ++ [dependsOnColdReaders | not (null coldRoots)] ++ ["Rewarm them from the step's status, then run again."])
    dependsOnColdReaders =
        "Step " ++ show sid ++ " depends on " ++ stepList coldRoots ++ ", which " ++ (if length coldRoots == 1 then "reads" else "read") ++ " files frozen in cold storage."

runRequestsFile :: IO FilePath
runRequestsFile = (\home -> home </> ".local" </> "state" </> "pointy" </> "scheduled-runs.json") <$> getHomeDirectory

{-# NOINLINE savedRequests #-}
savedRequests :: MVar (Map.Map RunRequest Int)
savedRequests = unsafePerformIO (newMVar Map.empty)

saveRequests :: (Map.Map RunRequest Int -> Map.Map RunRequest Int) -> IO ()
saveRequests change = modifyMVar_ savedRequests $ \requests -> do
    let updated = change requests
    path <- runRequestsFile
    createDirectoryIfMissing True (takeDirectory path)
    let staged = path ++ ".tmp"
    LBS.writeFile staged (encode (Map.keys updated))
    renameFile staged path
    return updated

withSavedRequest :: App es => RunRequest -> Eff es a -> Eff es a
withSavedRequest request action = do
    liftIO $ saveRequests (Map.insertWith (+) request 1)
    action `finally` liftIO (saveRequests (Map.update (\count -> if count <= 1 then Nothing else Just (count - 1)) request))

resumeRunRequests :: IO ()
resumeRunRequests = do
    path <- runRequestsFile
    saved <- try (BS.readFile path)
    case saved of
        Left (_ :: IOException) -> return ()
        Right bytes -> do
            let requests = fromMaybe [] (decodeStrict' bytes)
            saveRequests (Map.union (Map.fromList [(request, 0) | request <- requests]))
            forM_ requests $ \(stepId, commit) -> startRun stepId (Just (T.pack commit))

checkOffloadedOutput :: App es => Int -> FilePath -> ExceptT String (Eff es) ColdCheck
checkOffloadedOutput sid output = do
    configured <- lift coldStorageConfigured
    if not configured
        then pure FilesLocal
        else do
            coldFiles <- lift $ coldFilesFor (T.pack output)
            case coldFiles of
                Left reason ->
                    throwError $
                        "Cannot check whether the output of step " ++ show sid ++ ", which its certificate reads, has files frozen in cold storage (" ++ T.unpack reason ++ "). Run again when storage status is available."
                Right files
                    | Set.null files -> pure FilesLocal
                    | otherwise ->
                        pure $
                            FilesCold (Set.singleton (T.pack output)) $
                                "Certifying step " ++ show sid ++ " reads its output, which has files frozen in cold storage: " ++ fileList (Set.toList files) ++ "."

checkOffloadedInputs :: App es => ScheduledRun -> Int -> [Int] -> ExceptT String (Eff es) ColdCheck
checkOffloadedInputs run sid builtInputs = do
    configured <- lift coldStorageConfigured
    if not configured
        then pure FilesLocal
        else do
            outPaths <- mapM inputOutput builtInputs
            inputColdFiles <- lift $ zip3 builtInputs outPaths <$> mapColdProvider coldFilesFor outPaths
            let unknown = [(input, reason) | (input, _, Left reason) <- inputColdFiles]
                offloaded = [(input, outPath, Set.toList files) | (input, outPath, Right files) <- inputColdFiles, not (Set.null files)]
            if
                | not (null offloaded) ->
                    pure $
                        FilesCold (Set.fromList [outPath | (_, outPath, _) <- offloaded]) $
                            "Step " ++ show sid ++ " reads files frozen in cold storage: "
                                ++ intercalate "; " [fileList files ++ " of step " ++ show input | (input, _, files) <- offloaded]
                                ++ "."
                | not (null unknown) ->
                    throwError $
                        "Cannot check whether " ++ stepList (map fst unknown) ++ ", read by step " ++ show sid ++ ", " ++ hasOrHave unknown ++ " files frozen in cold storage ("
                            ++ intercalate "; " (nub (map (T.unpack . snd) unknown))
                            ++ "). Run again when storage status is available."
                | otherwise -> pure FilesLocal
  where
    inputOutput input = case Map.lookup input (runTargets run) of
        Just (Right target) -> pure (T.pack (stepTargetOutput target))
        _ -> getStepOutPath (runContext run) input
    hasOrHave inputs = if length inputs == 1 then "has" else "have"

fileList :: [T.Text] -> String
fileList files = case splitAt 3 files of
    (named, []) -> intercalate ", " (map T.unpack named)
    (named, rest) -> intercalate ", " (map T.unpack named) ++ " and " ++ show (length rest) ++ " more"

stepList :: [Int] -> String
stepList steps = "step" ++ (if length steps == 1 then " " else "s ") ++ intercalate ", " (map show steps)

validateStepTarget :: Int -> StepTarget -> Either String ()
validateStepTarget sid = validateTarget ("step " ++ show sid) . stepTargetDrv

validateTarget :: String -> FilePath -> Either String ()
validateTarget label drvPath
    | isDerivationPath drvPath = Right ()
    | otherwise =
        Left $
            label
                ++ " evaluated to an invalid derivation path "
                ++ show drvPath
                ++ "; expected /nix/store/<hash>-<name>.drv"

jobTarget :: Bool -> StepTarget -> StepTarget
jobTarget certificateBuilt target
    | certificateBuilt = target{stepTargetDrv = stepTargetOutputDrv target}
    | otherwise = target

ensureRooted :: App es => ReadRepoContext -> Int -> Bool -> StepTarget -> Eff es (Either String (StepTarget, FilePath))
ensureRooted ctx sid certificateBuilt evaluated =
    case validateStepTarget sid target of
        Left err -> return (Left err)
        Right () -> do
            firstAttempt <- tryRoot target
            case firstAttempt of
                Right root -> return (Right (target, root))
                Left firstError -> do
                    reevaluated <- runExceptT $ jobTarget certificateBuilt <$> resolveStepTarget ctx sid
                    case reevaluated of
                        Left reevaluationError ->
                            return $ Left (firstError ++ "; re-evaluating the step failed: " ++ reevaluationError)
                        Right target' ->
                            case validateStepTarget sid target' of
                                Left invalid -> return $ Left (firstError ++ "; " ++ invalid)
                                Right ()
                                    | stepTargetPath target' /= stepTargetPath target ->
                                        return $
                                            Left
                                                ( firstError
                                                    ++ "; the step now evaluates to "
                                                    ++ stepTargetPath target'
                                                    ++ ", so it must be retried"
                                                )
                                    | otherwise -> do
                                        secondAttempt <- tryRoot target'
                                        case secondAttempt of
                                            Right root -> return (Right (target', root))
                                            Left secondError -> return $ Left (firstError ++ "; " ++ secondError)
  where
    target = jobTarget certificateBuilt evaluated
    tryRoot candidate = do
        let drv = stepTargetDrv candidate
        rooted <- rootDerivationForJob (unBuildKey (buildKeyForOutPath (stepTargetPath candidate))) drv
        case rooted of
            Left err -> return (Left err)
            Right root -> do
                stillValid <- pathValid drv
                if stillValid
                    then return (Right root)
                    else do
                        unrootDerivationRoot root
                        return (Left ("the derivation " ++ drv ++ " disappeared before submission"))

recordUnscheduled :: App es => ReadRepoContext -> Int -> StepOutcome -> Eff es ()
recordUnscheduled ctx sid outcome = case outcome of
    NotSubmitted mTarget rejection -> do
        let certDrv = maybe "" stepTargetDrv mTarget
            certOut = maybe "" stepTargetPath mTarget
        void $ liftIO $ recordRunSubmissionFailure sid targetCommitText certDrv certOut (rejectionDomain rejection) (rejectionKind rejection) (fromMaybe sid (rejectionUpstream rejection)) (rejectionSummary rejection) (T.pack (rejectionDetail rejection))
        liftIO $ putStrLn $ "buildStep error: " ++ rejectionDetail rejection
        broadcastKnownStepStatus sid targetCommitText ("failure", Just (rejectionSummary rejection))
    NotSubmittedCold mTarget _ paths err -> do
        let certDrv = maybe "" stepTargetDrv mTarget
            certOut = maybe "" stepTargetPath mTarget
        void $ liftIO $ recordRunColdBlocked sid targetCommitText certDrv certOut (T.pack err)
        liftIO $ recordColdRefusal sid targetCommitText paths (T.pack err)
        liftIO $ putStrLn $ "buildStep inputs in cold storage: " ++ err
        broadcastKnownStepStatus sid targetCommitText ("inputs-cold", Just (T.pack err))
    _ -> return ()
  where
    targetCommitText = T.pack (readCommitHash ctx)

settleCompletedBuild :: App es => ReadRepoContext -> Int -> T.Text -> FilePath -> FilePath -> BuildKey -> [String] -> Bool -> Eff es StepOutcome
settleCompletedBuild ctx sid commitText certDrv certificate buildKey jobIds notifyOutputs = do
    certValid <- pathValid certificate
    outputValid <- if certValid then restoredOutputValid ctx sid else pure False
    outcome <-
        if certValid && outputValid
            then do
                unless (null certDrv) $ liftIO $ recordRunSucceeded sid commitText certDrv certificate
                registerCertificationRoots ctx sid certificate
                when notifyOutputs $ liftIO outputsBuilt
                broadcastSingleStepForProjects sid commitText certificate
                pure Certified
            else do
                mirrorBuildLog certificate
                domain <- recordEnqueuedFailure ctx sid commitText certDrv certificate buildKey certValid
                broadcastFailedStepForProjects sid commitText
                pure (BuildFailed domain)
    settleJobs jobIds
    broadcastStepCertificateAtMovedHead sid commitText
    when (succeeded outcome) $ buildExtras ctx sid
    return outcome

recordEnqueuedFailure :: App es => ReadRepoContext -> Int -> T.Text -> FilePath -> FilePath -> BuildKey -> Bool -> Eff es FailureDomain
recordEnqueuedFailure ctx sid commitText certDrv certOut buildKey certValid = do
    let keyName = unBuildKey buildKey
    mOutcome <- liftIO $ jobOutcome keyName
    mTermState <- liftIO $ jobTerminalState keyName
    resolved <- if null certDrv then pure Nothing else resolveBuildLog RemoteLogs certDrv
    builds <- either (const []) id <$> runExceptT (stepBuildsUpstreamOf ctx sid)
    let (domain, kind, summary, failedRef, viaRefs, outputText, rawBytes) =
            classifyEnqueuedFailure sid mOutcome mTermState resolved builds certValid
    void $
        liftIO $
            recordRunFailed
                sid
                commitText
                certDrv
                certOut
                domain
                kind
                summary
                failedRef
                viaRefs
                outputText
                rawBytes
    pure domain

classifyEnqueuedFailure ::
    Int ->
    Maybe JobOutcome ->
    Maybe T.Text ->
    Maybe ResolvedLog ->
    [StepBuild] ->
    Bool ->
    (FailureDomain, FailureKind, T.Text, Maybe BuildRef, [BuildRef], Maybe T.Text, Maybe ByteString)
classifyEnqueuedFailure sid mOutcome mTermState mResolved builds certValid = case mOutcome of
    Just PlatformFailed ->
        let msg = outcomeMessage PlatformFailed
         in (InfraFailure, RunnerOrPublishFailed, msg, Just (StepRef sid "" StageBuild), [], Just msg, resolvedLog <$> mResolved)
    Just outcome ->
        let msg = outcomeMessage outcome
            mView = stepLogView sid builds (Just msg) <$> mResolved
         in ( outcomeDomain outcome
            , ClusterKilled
            , msg
            , (viewFailed <$> mView) <|> Just (StepRef sid "" StageBuild)
            , maybe [] viewVia mView
            , viewOutput <$> mView <|> Just msg
            , resolvedLog <$> mResolved
            )
    Nothing -> case mResolved of
        Just rLog ->
            let view = stepLogView sid builds Nothing rLog
                (domain, kind) = classifyBuildRef sid (viewFailed view)
                fallbackSummary = defaultFailureSummary sid (viewFailed view)
                summary =
                    fromMaybe fallbackSummary $
                        lastMeaningfulLine (TE.encodeUtf8 (viewOutput view))
                            <|> lastMeaningfulLine (resolvedLog rLog)
             in ( domain
                , kind
                , summary
                , Just (viewFailed view)
                , viewVia view
                , Just (viewOutput view)
                , Just (resolvedLog rLog)
                )
        Nothing
            | Just st <- mTermState
            , isClusterInterruptState st ->
                let msg = platformStoppedSummary
                 in (InfraFailure, ClusterKilled, msg, Just (StepRef sid "" StageBuild), [], Just msg, Nothing)
            | otherwise ->
                let msg
                        | certValid = "The platform could not produce this step's output. This is not caused by the step itself. Run it again later."
                        | otherwise = platformFailureSummary
                 in (InfraFailure, RunnerOrPublishFailed, msg, Just (StepRef sid "" StageBuild), [], Just msg, Nothing)

isClusterInterruptState :: T.Text -> Bool
isClusterInterruptState st =
    "CANCELLED" `T.isPrefixOf` st || st == "PREEMPTED" || st == "BOOT_FAIL" || st == "DEADLINE"

classifyBuildRef :: Int -> BuildRef -> (FailureDomain, FailureKind)
classifyBuildRef sid (StepRef failedId _ StageTypeCheck) =
    (UserFailure, if failedId == sid then CertificationFailed else UpstreamFailed)
classifyBuildRef sid (StepRef failedId _ StageBuild) =
    (UserFailure, if failedId == sid then StepBuildFailed else UpstreamFailed)
classifyBuildRef _ (PackageRef _) =
    (UserFailure, PackageBuildFailed)

defaultFailureSummary :: Int -> BuildRef -> T.Text
defaultFailureSummary sid (StepRef failedId _ StageTypeCheck)
    | failedId == sid = "Step #" <> T.pack (show sid) <> " failed certification check."
    | otherwise = "Upstream step #" <> T.pack (show failedId) <> " failed certification check."
defaultFailureSummary sid (StepRef failedId _ StageBuild)
    | failedId == sid = "Step #" <> T.pack (show sid) <> " build failed."
    | otherwise = "Upstream step #" <> T.pack (show failedId) <> " build failed."
defaultFailureSummary _ (PackageRef name) =
    "Package " <> name <> " failed to build."

registerCertificationRoots :: App es => ReadRepoContext -> Int -> FilePath -> Eff es ()
registerCertificationRoots ctx sid certificate = do
    certificateHolds <- registerCertificate certificate
    result <- runExceptT $ getStepOutPath ctx sid
    outputHolds <- case result of
        Right outPath
            | T.unpack outPath /= certificate -> registerCertificate (T.unpack outPath)
        _ -> return []
    sendHolds (certificateHolds ++ outputHolds)

rootStorePathReporting :: (Nix :> es, StoreRelease :> es, IOE :> es) => FilePath -> Eff es ()
rootStorePathReporting path = do
    result <- rootStorePath path
    case result of
        Left err -> reportRootFailure path err
        Right () -> return ()

{-# NOINLINE rootSlots #-}
rootSlots :: QSem
rootSlots = unsafePerformIO (newQSem 4)

rootCertificates :: [FilePath] -> IO ()
rootCertificates certificates = do
    let register path = bracket_ (waitQSem rootSlots) (signalQSem rootSlots) (runAppEffects (registerCertificate path))
    unheld <- mapConcurrently register (Set.toList (Set.fromList certificates))
    runAppEffects (sendHolds (concat unheld))

registerCertificate :: (Nix :> es, StoreRelease :> es, IOE :> es) => FilePath -> Eff es [FilePath]
registerCertificate certificate = do
    result <- registerStoreRoot certificate
    case result of
        Left err -> reportRootFailure certificate err >> return []
        Right needsHold -> return [certificate | needsHold]

reportRootFailure :: (IOE :> es) => FilePath -> String -> Eff es ()
reportRootFailure path err = liftIO $ putStrLn $ "Could not register a GC root for " ++ path ++ ": " ++ err

buildExtras :: App es => ReadRepoContext -> Int -> Eff es ()
buildExtras ctx eid = do
    target <- runExceptT $ getExtrasTarget ctx eid
    case target of
        Right (Just extras) -> processExtras ctx Nothing eid extras
        _ -> pure ()

buildCertifiedExtras :: App es => ReadRepoContext -> [Int] -> Eff es ()
buildCertifiedExtras ctx ids = do
    targets <- bisectBatch evaluateExtras singleExtras ids
    built <- validPaths (map (extrasTargetPath . snd) targets)
    mapM_ (uncurry (processExtras ctx built)) targets
  where
    evaluateExtras steps = do
        let expression = "steps: map (id: let e = steps.${id}.meta.pointy.extras or null; in if e == null then null else (" ++ extrasExpression ++ ") e) " ++ renderIdList steps
        result <- runExceptT $ runNixEvalJsonApplyInRepo ctx expression "#pointy.steps"
        pure $ case result >>= eitherDecodeStrict' of
            Right targets | length targets == length steps -> Right [(sid, target) | (sid, Just target) <- zip steps targets]
            _ -> Left ()
    singleExtras _ sid = do
        result <- runExceptT $ getExtrasTarget ctx sid
        pure [(sid, target) | Right (Just target) <- [result]]

processExtras :: App es => ReadRepoContext -> Maybe (Set.Set FilePath) -> Int -> ExtrasTarget -> Eff es ()
processExtras ctx known eid target = do
    result <- runExceptT $ do
        liftEither $ validateTarget ("extras of step " ++ show eid) (extrasTargetDrv target)
        let path = extrasTargetPath target
        built <- lift $ maybe (pathPresent path) (pure . Set.member path) known
        if built
            then lift $ rootStorePathReporting path
            else do
                requirements <- getExtrasRequirements ctx eid
                liftIO $ withMVar extrasStopLock $ \_ ->
                    atomically $ do
                        let key = buildKeyForOutPath path
                        modifyTVar' cancelledExtras (Set.delete key)
                        modifyTVar' extrasRequests (ExtrasCandidate ctx eid target requirements :)
                        writeTVar schedulerWake True
    case result of
        Left err -> liftIO $ putStrLn $ "buildExtras error for step " ++ show eid ++ ": " ++ err
        Right _ -> return ()

getStepOutPath :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) T.Text
getStepOutPath ctx eid = do
    output <- runNixEvalRawInRepo ctx ("#pointy.steps." ++ show eid ++ ".outPath")
    return (evalOutputText output)

data ExtrasTarget = ExtrasTarget
    { extrasTargetPath :: FilePath
    , extrasTargetDrv :: FilePath
    }

instance FromJSON ExtrasTarget where
    parseJSON = withObject "ExtrasTarget" $ \o -> ExtrasTarget <$> o .: "path" <*> o .: "drv"

extrasExpression :: String
extrasExpression = "extras: { path = extras.outPath; drv = extras.drvPath; }"

getExtrasTarget :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) (Maybe ExtrasTarget)
getExtrasTarget ctx eid = do
    result <-
        lift $
            runExceptT $
                runNixEvalJsonApplyInRepo
                    ctx
                    extrasExpression
                    ("#pointy.steps." ++ show eid ++ ".meta.pointy.extras")
    case result of
        Left _ -> return Nothing
        Right output ->
            case eitherDecodeStrict' output of
                Left _ -> return Nothing
                Right target -> return (Just target)

getExtrasRequirements :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) StepRequirements
getExtrasRequirements ctx eid = do
    let attr = "#pointy.steps." ++ show eid ++ ".meta.pointy.extras.requirements"
    result <- lift $ runExceptT $ runNixEvalJsonInRepo ctx attr
    case result of
        Left _ ->
            return StepRequirements{cpu = 1, ram = "1G", ior = "0", iow = "0"}
        Right output ->
            decodeAndValidateRequirements attr output

getStepRequirements :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) StepRequirements
getStepRequirements ctx eid = do
    let stepPath = "#pointy.steps." ++ show eid
        attr = stepPath ++ ".requirements"
    result <- lift $ runExceptT $ runNixEvalJsonInRepo ctx attr
    case result of
        Right output -> decodeAndValidateRequirements attr output
        Left _ -> do
            kindOutput <- runNixEvalJsonApplyInRepo ctx legacyStepKindNixExpr stepPath
            case eitherDecodeStrict' kindOutput of
                Left err -> throwError $ "Failed to infer requirements for " ++ stepPath ++ ": " ++ err
                Right kind -> return (defaultStepRequirements kind)

decodeAndValidateRequirements :: String -> ByteString -> ExceptT String (Eff es) StepRequirements
decodeAndValidateRequirements attr output = do
    requirements <-
        case eitherDecodeStrict' output of
            Left err -> throwError $ "Failed to decode " ++ attr ++ ": " ++ err
            Right decoded -> return decoded
    case validateStepRequirements requirements of
        Left err -> throwError $ "Invalid " ++ attr ++ ": " ++ err
        Right () -> return requirements

validateStepRequirements :: StepRequirements -> Either String ()
validateStepRequirements requirements
    | cpu requirements <= 0 = Left $ "cpu must be positive, got " ++ show (cpu requirements)
    | hasExportDelimiter (ior requirements) = Left "ior must not contain comma, newline, or NUL"
    | hasExportDelimiter (iow requirements) = Left "iow must not contain comma, newline, or NUL"
    | hasExportDelimiter (ram requirements) = Left "ram must not contain comma, newline, or NUL"
    | otherwise = Right ()
  where
    hasExportDelimiter = T.any (\c -> c == ',' || c == '\n' || c == '\r' || c == '\0')

stepInputsNixDefs :: [String]
stepInputsNixDefs =
    [ "  stepRefsOf = value:"
    , "    if builtins.isAttrs value && (value.type or null) != \"derivation\" then"
    , "      (if value ? step && (builtins.isInt value.step || builtins.isString value.step) then [ (toString value.step) ] else [ ])"
    , "      ++ builtins.concatMap stepRefsOf (builtins.attrValues value)"
    , "    else if builtins.isList value then builtins.concatMap stepRefsOf value"
    , "    else [ ];"
    ]

getInputGraph :: (Eval :> es, IOE :> es) => IO Bool -> ReadRepoContext -> Int -> ExceptT String (Eff es) (Map.Map Int [Int])
getInputGraph halted ctx root = do
    stop <- liftIO halted
    if stop
        then return Map.empty
        else do
            output <- runNixEvalJsonApplyInRepo ctx (legacyInputGraphStepClosureNixExpr stepInputsNixDefs root) "#pointy"
            entries <-
                either (throwError . (("Failed to decode the steps upstream of step " ++ show root ++ ": ") ++)) pure $
                    eitherDecodeStrict' output
            return $ Map.fromList [(sid, nub inputs) | (sid, inputs) <- entries :: [(Int, [Int])]]

topoOrder :: Map.Map Int [Int] -> Either String [Int]
topoOrder graph = go Set.empty [] (Map.keys graph)
  where
    go _ ordered [] = Right ordered
    go done ordered pending
        | null ready = Left $ "dependency cycle detected among steps " ++ show pending
        | otherwise = go (foldl' (flip Set.insert) done ready) (ordered ++ ready) blocked
      where
        (ready, blocked) = partition (all (`Set.member` done) . depsOf) pending
        depsOf sid = Map.findWithDefault [] sid graph

stopStepSync :: App es => Int -> Maybe T.Text -> Eff es ()
stopStepSync eid commit = do
    liftIO $ requestStop eid
    liftIO $ cancelRuns eid
    result <- runExceptT $ do
        (repoPath, targetCommit) <-
            ExceptT $
                withReadRepoTransaction $ \(ReadRepoContext repoPath commitHash) ->
                    let targetCommit = fromMaybe (T.pack commitHash) commit
                     in return (repoPath, targetCommit)

        let ctx = ReadRepoContext repoPath (T.unpack targetCommit)

        mExtrasTarget <- getExtrasTarget ctx eid
        lift $ case mExtrasTarget of
            Just extrasTarget -> do
                let key = buildKeyForOutPath (extrasTargetPath extrasTarget)
                liftIO $ takeMVar extrasStopLock
                (liftIO (atomically $ do
                    modifyTVar' cancelledExtras (Set.insert key)
                    modifyTVar' extrasRequests (filter ((/= key) . candidateKey))
                    modifyTVar' submitRetries (Map.delete key)) >> cancel key)
                    `finally` liftIO (putMVar extrasStopLock ())
            Nothing -> return ()

        target <- resolveStepTarget ctx eid
        building <- liftIO $ atomically buildingSteps
        lift $ cancel $ buildKeyForOutPath $ stepTargetPath target
        unless (Set.member eid building) $ lift $ broadcastStatusForStepProjects eid targetCommit Nothing

    case result of
        Left err -> liftIO $ putStrLn $ "stopStep error: " ++ err
        Right _ -> return ()

startScheduler :: App es => Eff es ()
startScheduler = do
    eRepo <- withReadRepoTransaction $ \(ReadRepoContext repoPath _) -> return repoPath
    case eRepo of
        Left err -> liftIO $ putStrLn $ "startScheduler: cannot access repo: " ++ err
        Right repoPath ->
            liftIO $
                runAppEffects (adoptSlurmJobs repoPath)
                    `catch` \e -> putStrLn $ "Adopting Slurm jobs failed: " ++ show (e :: SomeException)
    sweepDerivationRoots
    liftIO $ do
        startSchedulerLoop
        resumeRunRequests

adoptSlurmJobs :: App es => FilePath -> Eff es ()
adoptSlurmJobs repoPath = do
    jobs <- querySlurmJobs
    mapM_ (adoptSlurmJob repoPath) (nubBy ((==) `on` slurmJobName) [job | job <- jobs, isPointyJob (slurmJobName job)])

adoptSlurmJob :: App es => FilePath -> SlurmJob -> Eff es ()
adoptSlurmJob repoPath job = case decodeJobComment =<< slurmJobComment job of
    Nothing -> skip ("no job comment on " ++ jobName) [jobName]
    Just comment
        | jobCommentKind comment == "extras" ->
            trackFlight buildKey (ExtrasJob (jobCommentOutPath comment)) (slurmJobId job) Nothing
        | jobCommentKind comment /= "step" -> skip ("unknown job kind on " ++ jobName) [jobName]
        | buildKeyForOutPath (jobCommentOutPath comment) /= buildKey ->
            skip ("job name mismatch for step " ++ show (jobCommentStep comment)) [jobName, unBuildKey (buildKeyForOutPath (jobCommentOutPath comment))]
        | otherwise -> do
            eReady <- liftIO $ runExceptT $ ensureRepoCommit (jobCommentCommit comment)
            case eReady of
                Left err -> skip ("commit " ++ jobCommentCommit comment ++ " unavailable for step " ++ show (jobCommentStep comment) ++ ": " ++ err) [jobName]
                Right () -> adoptStepJob (ReadRepoContext repoPath (jobCommentCommit comment)) comment job
  where
    jobName = slurmJobName job
    buildKey = BuildKey jobName
    skip reason names = do
        liftIO $ putStrLn $ "adoptSlurmJob: " ++ reason ++ ", skipping"
        mapM_ unrootDerivationRootsForJob names

adoptStepJob :: App es => ReadRepoContext -> JobComment -> SlurmJob -> Eff es ()
adoptStepJob ctx comment job = do
    let stepId = jobCommentStep comment
        commitText = T.pack (jobCommentCommit comment)
        certificate = jobCommentOutPath comment
    mTarget <- either (const Nothing) Just <$> runExceptT (resolveStepTarget ctx stepId)
    let certDrv = maybe "" stepTargetDrv mTarget
    unless (null certDrv) $ do
        existing <- liftIO $ lookupAttemptByCertDrv certDrv
        when (existing == Nothing) $
            void $
                liftIO $
                    recordRunEnqueued stepId commitText certDrv certificate (T.pack (slurmJobName job)) [T.pack (unJobId (slurmJobId job))]
    trackFlight (BuildKey (slurmJobName job)) (StepJob ctx stepId certDrv certificate False) (slurmJobId job) Nothing
    when (isRunningState (slurmJobState job)) $ broadcastKnownStepStatus stepId commitText ("running", Nothing)

sweepDerivationRoots :: App es => Eff es ()
sweepDerivationRoots = do
    running <- runningJobNames
    case running of
        Nothing -> return ()
        Just names -> do
            roots <- liftIO listDerivationRootJobs
            forM_ roots $ \jobName ->
                unless (Set.member jobName names) $ unrootDerivationRootsForJob jobName

restoredOutputValid :: (Eval :> es, Nix :> es, IOE :> es) => ReadRepoContext -> Int -> Eff es Bool
restoredOutputValid ctx stepId = runExceptT (getStepOutPath ctx stepId) >>= either (const (pure False)) (pathValid . T.unpack)

isPointyJob :: String -> Bool
isPointyJob name = "pointy-nix-build-" `isPrefixOf` name
