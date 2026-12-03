{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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
    restoreJobsFromSlurm,
    runStepHandler,
    stepInputsNixDefs,
    stepLogHandler,
    stopStepHandler,
) where

import Bisect (bisectBatch)
import BuildLog (LogAccess (..), ResolvedLog (..), lastMeaningfulLine, mirrorBuildLog, resolveBuildLog, validPaths)
import BuildRunner (BuildKey (..), JobComment (..), JobId (..), SlurmJob (..), StepRequirements (..), buildKeyForOutPath, cancel, decodeJobComment, defaultStepRequirements, encodeJobComment, isDerivationPath, isRunningState, queryJobIds, querySlurmJobs, realiseCommand, runningJobNames, submitAndWait, submitJob, waitForCompletion)
import Certificates (friendlyEvalError, renderIdList)
import ClusterBus (buildingSteps, clearBuildRequest, markQueued, requestBuild, requestStop, stopRequested, takeStopRequest)
import ColdRefusal (clearColdRefusals, recordColdRefusal)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (mapConcurrently, mapConcurrently_)
import Control.Concurrent.STM (atomically)
import Control.Exception (SomeException, catch)
import Control.Monad (foldM, forM_, unless, void, when)

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:))
import Data.ByteString (ByteString)
import EvalOutput (evalOutputText)
import Data.List (intercalate, isPrefixOf, nub, partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import EffectRunner (runAppEffects)
import Effects (App, AppM, Eval, Nix, StoreRelease, coldStorageConfigured, listDerivationRootJobs, pathPresent, pathValid, registerStoreRoot, rootDerivationForJob, rootStorePath, sendHolds, settleJobs, unrootDerivationRoot, unrootDerivationRootsForJob)
import JobOutcome (JobOutcome, jobOutcome, jobTerminalState, latestJobIdFor, outcomeMessage)
import Effectful (Eff, IOE, (:>))
import Effectful.Exception (finally, onException)
import Handlers.Cold (coldFilesFor, mapColdProvider)
import Handlers.Statuses (broadcastFailedStepForProjects, broadcastKnownStepStatus, broadcastSingleStepForProjects, broadcastStatusForStepProjects, broadcastStepCertificateAtMovedHead, trackBuild)
import RunLedger (AttemptState (..), FailureDomain (..), FailureKind (..), RunAttempt (..), failureDomainName, failureKindName, lookupAttemptByCertDrv, lookupAttemptByCertOut, lookupAttemptByStepId, recordRunColdBlocked, recordRunEnqueued, recordRunFailed, recordRunSubmissionFailure, recordRunSucceeded, stepLogFromAttempt)
import Servant (NoContent (..), err404, err500, errBody)
import StepLog (BuildRef (..), BuildStage (..), StepBuild, StepLogView (..), stepLogView, stepLogWithoutLog)
import System.Exit (ExitCode (..))
import UserRepo (ReadRepoContext (..), ensureRepoCommit, runNixEvalJsonApplyInRepo, runNixEvalJsonInRepo, runNixEvalRawInRepo, withReadRepoTransaction)
import StorageBus (outputsBuilt)

runStepHandler :: Int -> Maybe T.Text -> AppM NoContent
runStepHandler eid commit = do
    liftIO $ requestBuild eid
    _ <- liftIO $ forkIO $ runAppEffects $ runStepSync eid commit `finally` liftIO (clearBuildRequest eid)
    return NoContent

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
        outcomeResult <- lift $ trackBuild eid (T.pack targetCommit) $ runExceptT $ do
            _ <- liftIO $ takeStopRequest eid
            graph <- getInputGraph halted ctx eid
            stepIds <- liftEither $ topoOrder graph
            liftIO $ clearColdRefusals (T.pack targetCommit) stepIds
            submitted <- lift $ submitGraph halted ctx graph stepIds
            stopped <- liftIO $ takeStopRequest eid
            when stopped $ lift $ mapM_ cancel [buildKey | Just (Enqueued _ _ buildKey _ _) <- [Map.lookup eid submitted]]
            return submitted
        case outcomeResult of
            Left err -> do
                let friendly = friendlyEvalError "" err
                lift $ broadcastKnownStepStatus eid (T.pack targetCommit) ("failure", Just (T.pack friendly))
                throwError friendly
            Right outcomes -> do
                unless (Map.member eid outcomes) $ lift $ broadcastStatusForStepProjects eid (T.pack targetCommit) Nothing
                liftIO $ rootCertificates [certificate | AlreadyCertified certificate <- Map.elems outcomes]
                liftIO $ mapConcurrently_ (runAppEffects . finishStep ctx) (Map.toList outcomes)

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
    }

instance FromJSON StepTarget where
    parseJSON = withObject "StepTarget" $ \o -> StepTarget <$> o .: "path" <*> o .: "drv" <*> o .: "output"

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
certificateOrLegacyStep = "step: { path = (step.certificate or step).outPath; drv = (step.certificate or step).drvPath; output = step.outPath; }"

data SubmitOutcome
    = AlreadyCertified FilePath
    | Enqueued FilePath FilePath BuildKey [JobId] FilePath
    | NotSubmitted (Maybe StepTarget) String
    | NotSubmittedCold (Maybe StepTarget) [Int] (Set.Set T.Text) String

data ColdCheck = FilesLocal | FilesCold (Set.Set T.Text) String

submitGraph :: App es => IO Bool -> ReadRepoContext -> Map.Map Int [Int] -> [Int] -> Eff es (Map.Map Int SubmitOutcome)
submitGraph halted ctx graph stepIds = do
    targets <- resolveStepTargets ctx stepIds
    built <- validPaths (Set.toList (Set.fromList [path | Right target <- Map.elems targets, path <- [stepTargetPath target, stepTargetOutput target]]))
    let isCertified certificate output = maybe ((&&) <$> isBuilt certificate <*> pathPresent output) (return . Set.isSubsetOf (Set.fromList [certificate, output])) built
        isOutputBuilt output = maybe (pathPresent output) (return . Set.member output) built
        submitOne outcomes (sid, target) = do
            stop <- liftIO halted
            if stop
                then return outcomes
                else do
                    outcome <- submitStep ctx isCertified isOutputBuilt outcomes (Map.findWithDefault [] sid graph) sid target
                    return $ Map.insert sid outcome outcomes
    foldM submitOne Map.empty [(sid, target) | sid <- stepIds, Just target <- [Map.lookup sid targets]]

submitStep :: App es => ReadRepoContext -> (FilePath -> FilePath -> Eff es Bool) -> (FilePath -> Eff es Bool) -> Map.Map Int SubmitOutcome -> [Int] -> Int -> Either String StepTarget -> Eff es SubmitOutcome
submitStep ctx isCertified isOutputBuilt outcomes deps sid resolvedTarget
    | not (null failedOn) =
        return $ NotSubmitted maybeTarget $ "dependency step(s) " ++ show failedOn ++ " could not be scheduled"
    | otherwise = do
        result <- runExceptT $ do
            target <- liftEither resolvedTarget
            liftEither $ validateStepTarget sid target
            let certificate = stepTargetPath target
            certified <- lift $ isCertified certificate (stepTargetOutput target)
            let buildKey = buildKeyForOutPath certificate
            if certified
                then return $ AlreadyCertified certificate
                else do
                    existing <- lift $ queryJobIds buildKey
                    if not (null existing)
                        then do
                            (rootedTarget, root) <- ExceptT $ ensureRooted ctx sid target
                            return $ Enqueued (stepTargetPath rootedTarget) (stepTargetDrv rootedTarget) buildKey existing root
                        else do
                            outputBuilt <- lift $ isOutputBuilt (stepTargetOutput target)
                            check <- if outputBuilt then checkOffloadedOutput sid (stepTargetOutput target) else checkOffloadedInputs ctx sid builtInputs
                            case (check, coldRoots) of
                                (FilesLocal, []) -> submitBuild ctx sid depJobIds certificate target buildKey
                                (FilesLocal, _) -> return (coldRefusal coldRoots [] Set.empty)
                                (FilesCold ownReads ownMessage, _) -> return (coldRefusal (sid : coldRoots) [ownMessage] ownReads)
        return $ either (NotSubmitted maybeTarget) id result
  where
    maybeTarget = either (const Nothing) Just resolvedTarget
    builtInputs = [dep | dep <- deps, Just AlreadyCertified{} <- [Map.lookup dep outcomes]]
    failedOn = [d | d <- deps, depFailed (Map.lookup d outcomes)]
    depFailed (Just NotSubmitted{}) = True
    depFailed Nothing = True
    depFailed _ = False
    coldRoots = nub (concat [readers | d <- deps, Just (NotSubmittedCold _ readers _ _) <- [Map.lookup d outcomes]])
    coldRootPaths = Set.unions [paths | d <- deps, Just (NotSubmittedCold _ _ paths _) <- [Map.lookup d outcomes]]
    coldRefusal readers ownMessages ownPaths =
        NotSubmittedCold maybeTarget readers (Set.union coldRootPaths ownPaths) $
            unwords (ownMessages ++ [dependsOnColdReaders | not (null coldRoots)] ++ ["Rewarm them from the step's status, then run again."])
    dependsOnColdReaders =
        "Step " ++ show sid ++ " depends on " ++ stepList coldRoots ++ ", which " ++ (if length coldRoots == 1 then "reads" else "read") ++ " files frozen in cold storage."
    depJobIds = nub [jobId | d <- deps, Just (Enqueued _ _ _ jobIds _) <- [Map.lookup d outcomes], jobId <- jobIds]

submitBuild :: App es => ReadRepoContext -> Int -> [JobId] -> FilePath -> StepTarget -> BuildKey -> ExceptT String (Eff es) SubmitOutcome
submitBuild ctx sid depJobIds certificate target buildKey = do
    requirements <- getStepRequirements ctx sid
    command <- liftIO realiseCommand
    (rootedTarget, root) <- ExceptT $ ensureRooted ctx sid target
    submitted <-
        lift $
            submitJob
                requirements
                buildKey
                depJobIds
                (encodeJobComment (JobComment "step" sid (readCommitHash ctx) certificate))
                [command, stepTargetDrv rootedTarget]
                `onException` unrootDerivationRoot root
    case submitted of
        Left err -> do
            lift $ unrootDerivationRoot root
            throwError err
        Right jobId -> do
            void $
                liftIO $
                    recordRunEnqueued
                        sid
                        (T.pack (readCommitHash ctx))
                        (stepTargetDrv rootedTarget)
                        certificate
                        (T.pack (unBuildKey buildKey))
                        [T.pack (unJobId jobId)]
            return $ Enqueued certificate (stepTargetDrv rootedTarget) buildKey [jobId] root

checkOffloadedOutput :: App es => Int -> FilePath -> ExceptT String (Eff es) ColdCheck
checkOffloadedOutput sid output = do
    configured <- lift coldStorageConfigured
    if not configured
        then pure FilesLocal
        else do
            coldFiles <- lift $ coldFilesFor (T.pack output)
            case coldFiles of
                Nothing ->
                    throwError $
                        "Cannot check whether the output of step " ++ show sid ++ ", which its certificate reads, has files frozen in cold storage. Run again when storage status is available."
                Just files
                    | Set.null files -> pure FilesLocal
                    | otherwise ->
                        pure $
                            FilesCold (Set.singleton (T.pack output)) $
                                "Certifying step " ++ show sid ++ " reads its output, which has files frozen in cold storage: " ++ fileList (Set.toList files) ++ "."

checkOffloadedInputs :: App es => ReadRepoContext -> Int -> [Int] -> ExceptT String (Eff es) ColdCheck
checkOffloadedInputs ctx sid builtInputs = do
    configured <- lift coldStorageConfigured
    if not configured
        then pure FilesLocal
        else do
            outPaths <- mapM (getStepOutPath ctx) builtInputs
            inputColdFiles <- lift $ zip3 builtInputs outPaths <$> mapColdProvider coldFilesFor outPaths
            let unknown = [input | (input, _, Nothing) <- inputColdFiles]
                offloaded = [(input, outPath, Set.toList files) | (input, outPath, Just files) <- inputColdFiles, not (Set.null files)]
            unless (null unknown) $
                throwError $
                    "Cannot check whether " ++ stepList unknown ++ ", read by step " ++ show sid ++ ", " ++ hasOrHave unknown ++ " files frozen in cold storage. Run again when storage status is available."
            pure $
                if null offloaded
                    then FilesLocal
                    else
                        FilesCold (Set.fromList [outPath | (_, outPath, _) <- offloaded]) $
                            "Step " ++ show sid ++ " reads files frozen in cold storage: "
                                ++ intercalate "; " [fileList files ++ " of step " ++ show input | (input, _, files) <- offloaded]
                                ++ "."
  where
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

ensureRooted :: App es => ReadRepoContext -> Int -> StepTarget -> Eff es (Either String (StepTarget, FilePath))
ensureRooted ctx sid target =
    case validateStepTarget sid target of
        Left err -> return (Left err)
        Right () -> do
            firstAttempt <- tryRoot target
            case firstAttempt of
                Right root -> return (Right (target, root))
                Left firstError -> do
                    reevaluated <- runExceptT $ resolveStepTarget ctx sid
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

finishStep :: App es => ReadRepoContext -> (Int, SubmitOutcome) -> Eff es ()
finishStep ctx (sid, outcome) = case outcome of
    AlreadyCertified certificate -> do
        liftIO outputsBuilt
        broadcastSingleStepForProjects sid targetCommitText certificate
        buildExtras ctx sid
    Enqueued certificate certDrv buildKey jobIds root -> do
        trackBuild sid targetCommitText $ do
            case jobIds of
                jobId : _ -> liftIO $ markQueued sid (unJobId jobId)
                [] -> pure ()
            broadcastKnownStepStatus sid targetCommitText ("running", Nothing)
            finally (waitForCompletion buildKey jobIds) (unrootDerivationRoot root)
        settleCompletedBuild ctx sid targetCommitText certDrv certificate buildKey (map unJobId jobIds) True
    NotSubmitted mTarget err -> do
        let certDrv = maybe "" stepTargetDrv mTarget
            certOut = maybe "" stepTargetPath mTarget
        void $ liftIO $ recordRunSubmissionFailure sid targetCommitText certDrv certOut (T.pack err)
        liftIO $ putStrLn $ "buildStep error: " ++ err
        broadcastKnownStepStatus sid targetCommitText ("failure", Just (T.pack err))
    NotSubmittedCold mTarget _ paths err -> do
        let certDrv = maybe "" stepTargetDrv mTarget
            certOut = maybe "" stepTargetPath mTarget
        void $ liftIO $ recordRunColdBlocked sid targetCommitText certDrv certOut (T.pack err)
        liftIO $ recordColdRefusal sid targetCommitText paths (T.pack err)
        liftIO $ putStrLn $ "buildStep inputs in cold storage: " ++ err
        broadcastKnownStepStatus sid targetCommitText ("inputs-cold", Just (T.pack err))
  where
    targetCommitText = T.pack (readCommitHash ctx)

settleCompletedBuild :: App es => ReadRepoContext -> Int -> T.Text -> FilePath -> FilePath -> BuildKey -> [String] -> Bool -> Eff es ()
settleCompletedBuild ctx sid commitText certDrv certificate buildKey jobIds notifyOutputs = do
    certValid <- pathValid certificate
    outputValid <- if certValid then restoredOutputValid ctx sid else pure False
    let certified = certValid && outputValid
    if certified
        then do
            unless (null certDrv) $ liftIO $ recordRunSucceeded sid commitText certDrv certificate
            registerCertificationRoots ctx sid certificate
            when notifyOutputs $ liftIO outputsBuilt
            broadcastSingleStepForProjects sid commitText certificate
        else do
            mirrorBuildLog certificate
            recordEnqueuedFailure ctx sid commitText certDrv certificate buildKey certValid
            broadcastFailedStepForProjects sid commitText
    settleJobs jobIds
    broadcastStepCertificateAtMovedHead sid commitText
    when certified $ buildExtras ctx sid

recordEnqueuedFailure :: App es => ReadRepoContext -> Int -> T.Text -> FilePath -> FilePath -> BuildKey -> Bool -> Eff es ()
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

classifyEnqueuedFailure ::
    Int ->
    Maybe JobOutcome ->
    Maybe T.Text ->
    Maybe ResolvedLog ->
    [StepBuild] ->
    Bool ->
    (FailureDomain, FailureKind, T.Text, Maybe BuildRef, [BuildRef], Maybe T.Text, Maybe ByteString)
classifyEnqueuedFailure sid mOutcome mTermState mResolved builds certValid = case mOutcome of
    Just outcome ->
        let msg = outcomeMessage outcome
            mView = stepLogView sid builds (Just msg) <$> mResolved
         in ( InfraFailure
            , ClusterKilled
            , msg
            , viewFailed <$> mView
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
                let msg = "Slurm job ended in state " <> st
                 in (InfraFailure, ClusterKilled, msg, Just (StepRef sid "" StageBuild), [], Just msg, Nothing)
            | otherwise ->
                let msg
                        | certValid = "Certificate path exists in the store, but step output path is missing or invalid."
                        | Just st <- mTermState = "Build failed without a Nix build log (Slurm state: " <> st <> ")."
                        | otherwise = "Build failed without a Nix build log or recorded Slurm terminal state."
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
    rootStorePathReporting certificate
    result <- runExceptT $ getStepOutPath ctx sid
    case result of
        Right outPath -> rootStorePathReporting (T.unpack outPath)
        Left _ -> return ()

rootStorePathReporting :: (Nix :> es, StoreRelease :> es, IOE :> es) => FilePath -> Eff es ()
rootStorePathReporting path = do
    result <- rootStorePath path
    case result of
        Left err -> reportRootFailure path err
        Right () -> return ()

rootCertificates :: [FilePath] -> IO ()
rootCertificates certificates = do
    unheld <- mapConcurrently (runAppEffects . registerCertificate) (nub certificates)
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
    result <- runExceptT $ do
        mTarget <- getExtrasTarget ctx eid
        case mTarget of
            Nothing -> return ()
            Just target -> do
                liftEither $ validateTarget ("extras of step " ++ show eid) (extrasTargetDrv target)
                let extrasPath = extrasTargetPath target
                built <- lift $ isBuilt extrasPath
                if built
                    then lift $ rootStorePathReporting extrasPath
                    else do
                        requirements <- getExtrasRequirements ctx eid
                        command <- liftIO realiseCommand
                        let buildKey = buildKeyForOutPath extrasPath
                        root <-
                            lift $
                                rootDerivationForJob
                                    (unBuildKey buildKey)
                                    (extrasTargetDrv target)
                        rootPath <- liftEither root
                        exitCode <-
                            lift $
                                finally
                                    ( submitAndWait
                                        requirements
                                        buildKey
                                        (encodeJobComment (JobComment "extras" eid (readCommitHash ctx) extrasPath))
                                        [command, extrasTargetDrv target]
                                    )
                                    (unrootDerivationRoot rootPath)
                        case exitCode of
                            ExitSuccess -> do
                                nowBuilt <- lift $ pathValid extrasPath
                                if nowBuilt then lift $ rootStorePathReporting extrasPath else return ()
                            ExitFailure _ -> return ()
                        jobId <- liftIO $ latestJobIdFor (unBuildKey buildKey)
                        forM_ jobId $ \jid -> lift $ settleJobs [jid]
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

getExtrasTarget :: (Eval :> es) => ReadRepoContext -> Int -> ExceptT String (Eff es) (Maybe ExtrasTarget)
getExtrasTarget ctx eid = do
    result <-
        lift $
            runExceptT $
                runNixEvalJsonApplyInRepo
                    ctx
                    "extras: { path = extras.outPath; drv = extras.drvPath; }"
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
            kindOutput <- runNixEvalJsonApplyInRepo ctx stepKindExpression stepPath
            case eitherDecodeStrict' kindOutput of
                Left err -> throwError $ "Failed to infer requirements for " ++ stepPath ++ ": " ++ err
                Right kind -> return (defaultStepRequirements kind)
  where
    stepKindExpression =
        "s: let cfg = s.config.pointy or s.config.trotter or { }; ks = builtins.attrNames cfg; in s.def.type or (if ks == [ ] then \"\" else builtins.head ks)"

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
            output <- runNixEvalJsonApplyInRepo ctx expression "#pointy"
            entries <-
                either (throwError . (("Failed to decode the steps upstream of step " ++ show root ++ ": ") ++)) pure $
                    eitherDecodeStrict' output
            return $ Map.fromList [(sid, nub inputs) | (sid, inputs) <- entries :: [(Int, [Int])]]
  where
    expression =
        unlines $
            [ "pointy:"
            , "let"
            , "  steps = pointy.steps;"
            , "  stepDefs = pointy.stepDefs or { };"
            , "  stepDeps = pointy.dependencies or { };"
            ]
                ++ stepInputsNixDefs
                ++ [ "  inputsOf = id:"
                   , "    let"
                   , "      def = steps.${id}.def or stepDefs.${id} or { };"
                   , "      refs = stepRefsOf (def.args or { });"
                   , "      upstream ="
                   , "        if steps.${id} ? dependencies then steps.${id}.dependencies"
                   , "        else if stepDeps ? ${id} then map toString stepDeps.${id}"
                   , "        else builtins.filter (ref: steps ? ${ref}) refs;"
                   , "    in builtins.filter (ref: builtins.elem ref upstream) refs;"
                   , "  closure = builtins.genericClosure {"
                   , "    startSet = [ { key = \"" ++ show root ++ "\"; } ];"
                   , "    operator = entry: map (id: { key = id; }) (inputsOf entry.key);"
                   , "  };"
                   , "in map (entry: [ (builtins.fromJSON entry.key) (map builtins.fromJSON (inputsOf entry.key)) ]) closure"
                   ]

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

isBuilt :: (Nix :> es, IOE :> es) => FilePath -> Eff es Bool
isBuilt = pathPresent

stopStepSync :: App es => Int -> Maybe T.Text -> Eff es ()
stopStepSync eid commit = do
    liftIO $ requestStop eid
    result <- runExceptT $ do
        (repoPath, targetCommit) <-
            ExceptT $
                withReadRepoTransaction $ \(ReadRepoContext repoPath commitHash) ->
                    let targetCommit = fromMaybe (T.pack commitHash) commit
                     in return (repoPath, targetCommit)

        let ctx = ReadRepoContext repoPath (T.unpack targetCommit)

        mExtrasTarget <- getExtrasTarget ctx eid
        lift $ case mExtrasTarget of
            Just extrasTarget -> cancel (buildKeyForOutPath (extrasTargetPath extrasTarget))
            Nothing -> return ()

        target <- resolveStepTarget ctx eid
        building <- liftIO $ atomically buildingSteps
        lift $ cancel $ buildKeyForOutPath $ stepTargetPath target
        unless (Set.member eid building) $ lift $ broadcastStatusForStepProjects eid targetCommit Nothing

    case result of
        Left err -> liftIO $ putStrLn $ "stopStep error: " ++ err
        Right _ -> return ()

restoreJobsFromSlurm :: App es => Eff es ()
restoreJobsFromSlurm = do
    eRepo <- withReadRepoTransaction $ \(ReadRepoContext repoPath _) -> return repoPath
    case eRepo of
        Left err -> liftIO $ putStrLn $ "restoreJobsFromSlurm: cannot access repo: " ++ err
        Right repoPath -> do
            liftIO $
                scanJobs repoPath
                    `catch` \e -> putStrLn $ "restoreJobsFromSlurm failed: " ++ show (e :: SomeException)
            sweepDerivationRoots
  where
    scanJobs :: FilePath -> IO ()
    scanJobs repoPath = do
        jobs <- runAppEffects querySlurmJobs
        let pointyJobs = [job | job <- jobs, isPointyJob (slurmJobName job)]
        attachWatchers repoPath pointyJobs

    attachWatchers :: FilePath -> [SlurmJob] -> IO ()
    attachWatchers repoPath = go Set.empty
      where
        go _ [] = return ()
        go seen (job : rest)
            | Set.member (slurmJobName job) seen = go seen rest
            | otherwise = do
                attachOne repoPath job
                go (Set.insert (slurmJobName job) seen) rest

    attachOne :: FilePath -> SlurmJob -> IO ()
    attachOne repoPath job = case decodeJobComment =<< slurmJobComment job of
        Nothing -> do
            putStrLn $ "restoreJobsFromSlurm: no job comment on " ++ slurmJobName job ++ ", skipping"
            runAppEffects $ unrootDerivationRootsForJob (slurmJobName job)
        Just comment
            | jobCommentKind comment == "extras" ->
                void $
                    forkIO $
                        runAppEffects $
                            watchRestoredExtrasJob (slurmJobName job) (slurmJobState job) (slurmJobId job)
            | jobCommentKind comment /= "step" -> do
                putStrLn $
                    "restoreJobsFromSlurm: unknown job kind on "
                        ++ slurmJobName job
                        ++ ", skipping"
                runAppEffects $ unrootDerivationRootsForJob (slurmJobName job)
            | buildKeyForOutPath (jobCommentOutPath comment) /= BuildKey (slurmJobName job) -> do
                putStrLn $
                    "restoreJobsFromSlurm: job name mismatch for step "
                        ++ show (jobCommentStep comment)
                        ++ ", skipping"
                runAppEffects $ do
                    unrootDerivationRootsForJob (slurmJobName job)
                    unrootDerivationRootsForJob (unBuildKey (buildKeyForOutPath (jobCommentOutPath comment)))
            | otherwise -> do
                eReady <- runExceptT $ ensureRepoCommit (jobCommentCommit comment)
                case eReady of
                    Left err -> do
                        putStrLn $
                            "restoreJobsFromSlurm: commit "
                                ++ jobCommentCommit comment
                                ++ " unavailable for step "
                                ++ show (jobCommentStep comment)
                                ++ ": "
                                ++ err
                        runAppEffects $ unrootDerivationRootsForJob (slurmJobName job)
                    Right () -> do
                        let ctx = ReadRepoContext repoPath (jobCommentCommit comment)
                        void $ forkIO $ runAppEffects $ watchRestoredJob ctx comment job

sweepDerivationRoots :: App es => Eff es ()
sweepDerivationRoots = do
    running <- runningJobNames
    case running of
        Nothing -> return ()
        Just names -> do
            roots <- liftIO listDerivationRootJobs
            forM_ roots $ \jobName ->
                unless (Set.member jobName names) $ unrootDerivationRootsForJob jobName

watchRestoredExtrasJob :: App es => String -> String -> JobId -> Eff es ()
watchRestoredExtrasJob jobName state jobId = do
    when (isRunningState state) $ waitForCompletion (BuildKey jobName) [jobId]
    unrootDerivationRootsForJob jobName
    settleJobs [unJobId jobId]

watchRestoredJob :: App es => ReadRepoContext -> JobComment -> SlurmJob -> Eff es ()
watchRestoredJob ctx comment job = do
    let stepId = jobCommentStep comment
        commitText = T.pack (jobCommentCommit comment)
        certificate = jobCommentOutPath comment
        buildKey = buildKeyForOutPath certificate
        jobName = unBuildKey buildKey
    mTarget <- either (const Nothing) Just <$> runExceptT (resolveStepTarget ctx stepId)
    let certDrv = maybe "" stepTargetDrv mTarget
    unless (null certDrv) $ do
        existing <- liftIO $ lookupAttemptByCertDrv certDrv
        when (existing == Nothing) $
            void $
                liftIO $
                    recordRunEnqueued
                        stepId
                        commitText
                        certDrv
                        certificate
                        (T.pack jobName)
                        [T.pack (unJobId (slurmJobId job))]
    if isRunningState (slurmJobState job)
        then trackBuild stepId commitText $ do
            broadcastKnownStepStatus stepId commitText ("running", Nothing)
            finally (waitForCompletion buildKey [slurmJobId job]) (unrootDerivationRootsForJob jobName)
        else unrootDerivationRootsForJob jobName
    settleCompletedBuild ctx stepId commitText certDrv certificate buildKey [unJobId (slurmJobId job)] False

restoredOutputValid :: (Eval :> es, Nix :> es, IOE :> es) => ReadRepoContext -> Int -> Eff es Bool
restoredOutputValid ctx stepId = runExceptT (getStepOutPath ctx stepId) >>= either (const (pure False)) (pathValid . T.unpack)

isPointyJob :: String -> Bool
isPointyJob name = "pointy-nix-build-" `isPrefixOf` name
