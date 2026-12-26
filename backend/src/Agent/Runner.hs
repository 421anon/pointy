{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Agent.Runner (
    startAgentTurn,
    applySessionChanges,
    setRunningAutoApply,
    stopAgentTurn,
    steerAgentTurn,
    turnLogStreamHandler,
    compactAgentSession,
    streamLoop,
    RunnerInput,
    SteerOutcome (..),
    handleDialog,
    handleRpcEventSafely,
    newRunnerInput,
    streamHandle,
    planSteer,
    watchTurnBudget,
    resetAgentSessions,
    beginDrainingRunners,
    isDrainingRunners,
    awaitRunnersDrain,
) where

import Agent.Git (AgentSessionView, ApplyOrigin (..), applyAgentChanges, commitAgentTurnOutputs, discardStaleApplyConflict, finalizeApplyResolution, findReviewedSteps, loadAgentSessionView, nameUnnamedAgentSession, refreshSessionBase, refreshSessionBaseWithoutFetch, requireEditableSession, sessionHasActiveRunner)
import Agent.Model (AgentRole (..), agentRoleName, chatModelArgs, prepareChatModel)
import Agent.Policy (answererRules, automaticFixPrompt, promptWithApplyConflict, promptWithEvaluationFailure, renderAreaCapture, renderCurrentProject, renderEmbeddedRules, userMessage)
import Agent.Router (JudgedMessage (..), Route (..), routeTurn)
import Agent.Sandbox (agentMemoryMax, bindPath, bindPathReadOnly, expandSandboxArg, nixDaemonBindArgs, piAgentConfigDir, piIsolationFlags, runnerConfigArgs, runnerEnvironment, sandboxHome, sandboxPiHome, sandboxProcess, seedPiConfig, sessionPaths, toolEnvironment)
import Agent.Session (
    AgentSession (..),
    AgentTurn (..),
    AreaCapture (..),
    CapturedArtifact (..),
    PreparedApply (..),
    StoredAreaCapture (..),
    TurnImage (..),
    ViewedArtifact (..),
    acquireSessionCompaction,
    agentSessionsRoot,
    applyConflictsPending,
    findTurn,
    forgetSessionTurns,
    listTurns,
    loadSessionById,
    loadTurn,
    newTurnId,
    normalizeSessionName,
    releaseSessionCompaction,
    saveSession,
    saveTurn,
    sessionCompacting,
    touchSession,
    storeShownImage,
    turnImageFilePath,
    turnIsUnfinished,
    turnLogFilePath,
    turnLogHasFinalizationFailure,
    turnMetadataPath,
 )
import Agent.Title (generateSessionTitle)
import Agent.TurnLog (appendLogLine, createTurnLog, readTurnLogFile)
import Agent.TurnSignal (registerTurnSignal, unregisterTurnSignal)
import Config (AgentConfig (..), ChatModelConfig (..), Config (..), loadConfig, resolveConfigPath)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (async, wait, withAsync)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Control.Concurrent.STM (STM, TChan, TMVar, TVar, atomically, check, modifyTVar', newEmptyTMVarIO, newTVarIO, orElse, readTChan, readTVar, registerDelay, retry, stateTVar, takeTMVar, tryPutTMVar, writeTVar)
import Control.Exception (IOException, SomeException, bracket, catch, displayException, finally, fromException, try)
import Control.Lens (failing, filtered, (^.), (^..), (^?))
import Control.Monad (filterM, forM_, guard, mfilter, unless, void, when)
import Control.Monad.Except (ExceptT (..))
import qualified Control.Monad.Except as Except
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import Data.Aeson.Lens (key, values, _Bool, _Integer, _String)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Time.Clock (NominalDiffTime, diffUTCTime, getCurrentTime)
import RunLedger (runLedgerDirectory)
import Servant (Handler, err404, errBody, throwError)
import qualified Servant.Types.SourceT as S
import Sse (SseResponse, sseEvent, sseEventWithId, sseResponse)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removePathForcibly, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeBaseName, takeDirectory, (</>))
import System.IO (BufferMode (..), Handle, hClose, hFlush, hIsEOF, hSetBuffering)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), callProcess, createPipe, createProcess, getPid, getProcessExitCode, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import UserRepo (runGitIn, userRepoPath, withUserRepoExclusiveIO)

{-# NOINLINE activeRunners #-}
activeRunners :: TVar (Map.Map Text (Text, Maybe ProcessHandle))
activeRunners = unsafePerformIO $ newTVarIO Map.empty

{-# NOINLINE drainingRunners #-}
drainingRunners :: TVar Bool
drainingRunners = unsafePerformIO $ newTVarIO False

beginDrainingRunners :: IO ()
beginDrainingRunners = atomically $ writeTVar drainingRunners True

isDrainingRunners :: IO Bool
isDrainingRunners = atomically $ readTVar drainingRunners

{-# NOINLINE openQuestionSessions #-}
openQuestionSessions :: TVar (Set.Set Text)
openQuestionSessions = unsafePerformIO $ newTVarIO Set.empty

awaitRunnersDrain :: IO ()
awaitRunnersDrain = atomically $ do
    runners <- readTVar activeRunners
    asking <- readTVar openQuestionSessions
    check (Map.null runners || all (`Set.member` asking) (Map.keys runners))

{-# NOINLINE stopRequestedTurns #-}
stopRequestedTurns :: TVar (Set.Set Text)
stopRequestedTurns = unsafePerformIO $ newTVarIO Set.empty

data RunnerInput = RunnerInput
    { inputHandle :: Handle
    , inputPending :: Maybe (Text, TMVar Bool)
    , inputWaiting :: [Text]
    , inputPromptSeen :: Bool
    , inputRetrying :: Bool
    , inputQuestion :: Maybe PendingQuestion
    }

newRunnerInput :: Handle -> IO (MVar (Maybe RunnerInput))
newRunnerInput handle =
    newMVar $
        Just
            RunnerInput
                { inputHandle = handle
                , inputPending = Nothing
                , inputWaiting = []
                , inputPromptSeen = False
                , inputRetrying = False
                , inputQuestion = Nothing
                }

{-# NOINLINE runnerInputs #-}
runnerInputs :: TVar (Map.Map Text (MVar (Maybe RunnerInput)))
runnerInputs = unsafePerformIO $ newTVarIO Map.empty

{-# NOINLINE waitingSteers #-}
waitingSteers :: TVar (Map.Map Text [Text])
waitingSteers = unsafePerformIO $ newTVarIO Map.empty

holdSteer :: Text -> Text -> IO ()
holdSteer sid prompt = do
    atomically $ modifyTVar' waitingSteers $ Map.insertWith (flip (++)) sid [prompt]
    mInput <- atomically $ Map.lookup sid <$> readTVar runnerInputs
    forM_ mInput (takeWaitingSteers sid)

takeWaitingSteers :: Text -> MVar (Maybe RunnerInput) -> IO ()
takeWaitingSteers sid input = do
    waiting <- atomically $ do
        held <- fromMaybe [] . Map.lookup sid <$> readTVar waitingSteers
        modifyTVar' waitingSteers $ Map.delete sid
        return held
    modifyMVar_ input $ traverse $ \control -> flushWaiting control{inputWaiting = inputWaiting control ++ waiting}

retireTurn :: Text -> Text -> STM ()
retireTurn sid tid = do
    owner <- fmap fst . Map.lookup sid <$> readTVar activeRunners
    when (owner == Just tid) $ do
        modifyTVar' activeRunners $ Map.delete sid
        modifyTVar' waitingSteers $ Map.delete sid
        modifyTVar' openQuestionSessions $ Set.delete sid

takeStopRequest :: Text -> STM Bool
takeStopRequest tid = stateTVar stopRequestedTurns (\pending -> (Set.member tid pending, Set.delete tid pending))

resetAgentSessions :: IO ()
resetAgentSessions = do
    (runners, inputs) <- atomically $ do
        currentRunners <- readTVar activeRunners
        currentInputs <- readTVar runnerInputs
        writeTVar activeRunners Map.empty
        writeTVar runnerInputs Map.empty
        writeTVar waitingSteers Map.empty
        writeTVar stopRequestedTurns Set.empty
        writeTVar openQuestionSessions Set.empty
        return (currentRunners, currentInputs)
    forM_ (Map.toList inputs) (uncurry closeRunnerInput)
    forM_ (Map.elems runners) $ \(_, mProcess) ->
        forM_ mProcess $ \ph -> do
            void (try (terminateProcess ph) :: IO (Either SomeException ()))
            void (timeout 2000000 (waitForProcess ph))
    root <- agentSessionsRoot
    exists <- doesDirectoryExist root
    when exists $ do
        names <- listDirectory root
        forM_ (map T.pack names) forgetSessionTurns
        removePathForcibly root

budgetPollMicros :: Int
budgetPollMicros = 1000000

budgetAbortGraceMicros :: Int
budgetAbortGraceMicros = 10 * 1000000

steerAckTimeoutMicros :: Int
steerAckTimeoutMicros = 10 * 1000000

data SteerOutcome = SteerFailed | SteerAnsweredQuestion Text | SteerSentToAgent | SteerQueued

planSteer :: Text -> Text -> TMVar Bool -> RunnerInput -> Maybe (Aeson.Value, RunnerInput, SteerOutcome)
planSteer prompt requestId reply control = case inputQuestion control of
    Just question ->
        let (response, carriedQuestion, answerText) = answerQuestion question prompt
         in Just (response, control{inputQuestion = carriedQuestion}, SteerAnsweredQuestion answerText)
    Nothing
        | inputPromptSeen control && isNothing (inputPending control) ->
            Just (command, control{inputPending = Just (requestId, reply)}, SteerSentToAgent)
        | otherwise ->
            Just (command, control{inputWaiting = inputWaiting control ++ [prompt]}, SteerQueued)
      where
        command = steerCommand requestId prompt

steerCommand :: Text -> Text -> Aeson.Value
steerCommand requestId prompt =
    Aeson.object ["id" Aeson..= requestId, "type" Aeson..= ("prompt" :: Text), "message" Aeson..= prompt, "streamingBehavior" Aeson..= ("steer" :: Text)]

flushWaiting :: RunnerInput -> IO RunnerInput
flushWaiting control
    | not (inputPromptSeen control) || isJust (inputPending control) = return control
    | otherwise = case inputWaiting control of
        [] -> return control
        prompt : rest -> do
            requestId <- newTurnId
            reply <- newEmptyTMVarIO
            (try (writeToRunner control (steerCommand requestId prompt)) :: IO (Either IOException ()))
                >>= return . either (const control) (const control{inputWaiting = rest, inputPending = Just (requestId, reply)})

jsonLine :: (Aeson.ToJSON a) => a -> Text
jsonLine = TE.decodeUtf8 . LBS.toStrict . Aeson.encode

steerAgentTurn :: Text -> Text -> ExceptT String IO ()
steerAgentTurn sid rawPrompt = do
    let prompt = T.strip rawPrompt
    when (T.null prompt) $ Except.throwError "empty_prompt"
    (tid, _) <- lookupForSession "runner_not_active" activeRunners
    stopped <- liftIO $ turnStopRequested tid
    when stopped $ Except.throwError "runner_stopping"
    mInput <- liftIO $ atomically $ Map.lookup sid <$> readTVar runnerInputs
    case mInput of
        Nothing -> liftIO $ holdSteer sid prompt
        Just input -> do
            (requestId, reply) <- liftIO $ (,) <$> newTurnId <*> newEmptyTMVarIO
            outcome <- liftIO $ modifyMVar input (steerStep prompt requestId reply)
            case outcome of
                SteerFailed -> Except.throwError "steering_failed"
                SteerAnsweredQuestion answer -> logAnsweredSteer tid answer
                SteerSentToAgent -> awaitSteerAck reply
                SteerQueued -> return ()
  where
    lookupForSession err var =
        liftIO (atomically (Map.lookup sid <$> readTVar var))
            >>= maybe (Except.throwError err) return
    steerStep prompt requestId reply current =
        case current >>= planSteer prompt requestId reply of
            Just (_, updated, SteerQueued) -> return (Just updated, SteerQueued)
            Just plan | Just control <- current -> sendSteerPlan control plan
            _ -> return (current, SteerFailed)
    sendSteerPlan :: RunnerInput -> (Aeson.Value, RunnerInput, SteerOutcome) -> IO (Maybe RunnerInput, SteerOutcome)
    sendSteerPlan control (message, updatedControl, outcome) = do
        sent <- try (writeToRunner control message) :: IO (Either IOException ())
        case sent of
            Left _ -> return (Just control, SteerFailed)
            Right _ -> do
                markQuestionState sid (Just updatedControl)
                return (Just updatedControl, outcome)
    logAnsweredSteer tid answer = liftIO $ do
        cfg <- configAgent <$> (resolveConfigPath >>= loadConfig)
        logPath <- turnLogFilePath sid tid
        appendLogLine cfg logPath "steering" (jsonLine answer)
    awaitSteerAck reply = do
        accepted <- liftIO $ timeout steerAckTimeoutMicros (atomically $ takeTMVar reply)
        unless (fromMaybe False accepted) $ Except.throwError "steering_failed"

writeToRunner :: RunnerInput -> Aeson.Value -> IO ()
writeToRunner = writeRpc . inputHandle

writeRpc :: Handle -> Aeson.Value -> IO ()
writeRpc handle message = do
    LBS.hPut handle (Aeson.encode message <> "\n")
    hFlush handle

closeRunnerInput :: Text -> MVar (Maybe RunnerInput) -> IO ()
closeRunnerInput sid input = do
    modifyMVar_ input $ \current -> do
        forM_ current $ \control -> do
            forM_ (inputPending control) $ \(_, reply) ->
                atomically $ void $ tryPutTMVar reply False
            void (try (hClose (inputHandle control)) :: IO (Either IOException ()))
        return Nothing
    atomically $ modifyTVar' openQuestionSessions $ Set.delete sid

startAgentTurn :: Text -> Text -> [TurnImage] -> [AreaCapture] -> Maybe (ViewedArtifact, Text) -> Maybe Int -> Bool -> Maybe Text -> ExceptT String IO AgentTurn
startAgentTurn sid prompt images areaCaptures viewedArtifact mCurrentProjectId enabled client = do
    draining <- liftIO isDrainingRunners
    when draining $ Except.throwError "server_restarting"
    session_ <- ExceptT $ loadSessionById sid
    when (status session_ == "applied") $ Except.throwError "session_applied"
    when (status session_ == "discarded") $ Except.throwError "session_discarded"
    when (status session_ == "archived") $ Except.throwError "session_archived"
    hasRunner <- sessionHasActiveRunner session_
    when hasRunner $ Except.throwError "runner_active"
    beginAgentTurn session_{autoApply = enabled, autoApplyClient = client} prompt mCurrentProjectId (UserTurn images areaCaptures viewedArtifact)

data TurnOrigin = UserTurn [TurnImage] [AreaCapture] (Maybe (ViewedArtifact, Text)) | AutomaticFix (Maybe Text)

freshSessionFetchWindow :: NominalDiffTime
freshSessionFetchWindow = 5

beginAgentTurn :: AgentSession -> Text -> Maybe Int -> TurnOrigin -> ExceptT String IO AgentTurn
beginAgentTurn session_ prompt mCurrentProjectId origin = do
    draining <- liftIO isDrainingRunners
    when draining $ Except.throwError "server_restarting"
    cfg <- liftIO $ resolveConfigPath >>= loadConfig
    let sid = sessionId session_
    requestedAt <- liftIO getCurrentTime
    existingTurns <- liftIO $ listTurns sid
    let isFirstTurn = null existingTurns
        sessionAge = diffUTCTime requestedAt (createdAt session_)
        sessionCreatedJustNow = sessionAge >= 0 && sessionAge <= freshSessionFetchWindow
        refreshBase = if isFirstTurn && sessionCreatedJustNow then refreshSessionBaseWithoutFetch else refreshSessionBase
    (refreshedSession, syncNotes, upstreamContext) <- refreshBase session_
    reviewedSteps <- findReviewedSteps refreshedSession
    freshSession <- discardStaleApplyConflict refreshedSession
    let changedCurrentProjectId = mfilter ((/= agentCurrentProjectId freshSession) . Just) mCurrentProjectId
    tid <- liftIO newTurnId
    logPath <- liftIO $ turnLogFilePath sid tid
    now <- liftIO getCurrentTime
    let turn =
            AgentTurn
                { turnId = tid
                , turnSessionId = sid
                , turnPrompt = prompt
                , turnImages = map turnImageMimeType images
                , turnAreaCaptures = storedAreaCaptures
                , turnAutomatic = automatic
                , turnStatus = "running"
                , turnExitCode = Nothing
                , turnStartedAt = now
                , turnFinishedAt = Nothing
                , turnLogPath = logPath
                , turnLog = ""
                }
    liftIO $ do
        createDirectoryIfMissing True (takeDirectory logPath)
        createTurnLog logPath ""
        forM_ (zip [0 ..] images) $ \(index, image) ->
            turnImageFilePath sid tid index >>= \path -> BS.writeFile path (turnImageBytes image)
        mapM_ (appendLogLine (configAgent cfg) logPath "system") syncNotes
        noteDiscardedConflict (configAgent cfg) logPath refreshedSession freshSession
        saveTurn turn
        let pendingApply =
                case preparedApply freshSession of
                    Just p | applyConflictsPending p -> Just p
                    _ -> Nothing
            nextStatus =
                if pendingApply /= Nothing
                    then "prepare_conflict"
                    else "open"
            nextError =
                if pendingApply /= Nothing
                    then lastError freshSession
                    else Nothing
        touched <- touchSession freshSession{status = nextStatus, activeTurnId = Nothing, preparedApply = pendingApply, lastError = nextError, agentCurrentProjectId = mCurrentProjectId <|> agentCurrentProjectId freshSession}
        startSaveResult <- try (saveSession touched) :: IO (Either SomeException ())
        case startSaveResult of
            Left ex -> appendLogLine (configAgent cfg) logPath "system" ("Session start metadata warning: " <> T.pack (show ex))
            Right _ -> return ()
        let evaluationFailure =
                if status freshSession == "evaluation_failed"
                    then lastError freshSession
                    else Nothing
            withConflict pending =
                promptWithApplyConflict (targetBranch freshSession) (candidateWorktree pending) (fromMaybe "" nextError)
            withContext context text = context <> "\n\n" <> text
            withAreaCaptures text = foldr withContext text areaCaptureContexts
            request = if automatic then prompt else userMessage prompt
            refusal = (withConflict <$> pendingApply) <|> (promptWithEvaluationFailure <$> evaluationFailure)
            agentPrompt =
                maybe id (withContext . renderCurrentProject) changedCurrentProjectId $
                    maybe id (withContext . snd) viewedArtifact $
                        withAreaCaptures $
                            maybe id withContext upstreamContext $
                                maybe prompt ($ request) refusal
        forM_ upstreamContext $ \context ->
            appendLogLine (configAgent cfg) logPath "system" ("Sent the upstream step changes to the agent with this message:\n" <> context)
        when (isJust evaluationFailure) $
            appendLogLine (configAgent cfg) logPath "system" "The reason the last apply was refused was sent to the agent with this message."
        when (isJust pendingApply) $
            appendLogLine (configAgent cfg) logPath "system" "The apply conflict was sent to the agent with this message; it resolves it in the apply worktree."
        atomically $ do
            stopInherited <- maybe (return False) takeStopRequest inheritedStop
            modifyTVar' activeRunners $ Map.insert sid (tid, Nothing)
            modifyTVar' waitingSteers $ Map.delete sid
            when stopInherited $ modifyTVar' stopRequestedTurns (Set.insert tid)
        let unnamed = isNothing (sessionName freshSession >>= normalizeSessionName)
            titling = not (T.null (T.strip (agentTitlePrompt (configAgent cfg))))
        when (unnamed && titling && not automatic && not (T.null (T.strip prompt))) $
            void $
                forkIO $
                    nameChat (configAgent cfg) freshSession logPath prompt
        let routedRequest = if automatic || isJust refusal then Nothing else Just (JudgedMessage prompt (length plainImages) (length areaCaptures) artifactInView)
        void $ forkIO $ runTurnProcess (configAgent cfg) touched turn agentPrompt images isFirstTurn (isJust changedCurrentProjectId) reviewedSteps routedRequest
    return turn
  where
    (automatic, inheritedStop, plainImages, areaCaptures, viewedArtifact) = case origin of
        UserTurn sent captured viewed -> (False, Nothing, sent, captured, viewed)
        AutomaticFix fixedTurnId -> (True, fixedTurnId, [], [], Nothing)
    images = plainImages ++ concatMap (\capture -> [areaCaptureOverview capture, areaCaptureSelection capture]) areaCaptures
    firstCaptureImages = [length plainImages, length plainImages + 2 ..]
    storedAreaCaptures = zipWith storeAreaCapture firstCaptureImages areaCaptures
    storeAreaCapture firstImage capture = StoredAreaCapture firstImage (firstImage + 1) (areaCaptureDocumentSize capture) (areaCaptureSelectionRect capture) (Just (areaCaptureArtifact capture))
    areaCaptureContexts = zipWith describeAreaCapture firstCaptureImages areaCaptures
    describeAreaCapture firstImage capture =
        renderAreaCapture (firstImage + 1) (firstImage + 2) (areaCaptureDocumentSize capture) (areaCaptureSelectionRect capture)
            <> maybe "" (("\nartifact selection context: " <>) . jsonLine) (areaCaptureContext capture)
    artifactInView = (fst <$> viewedArtifact) <|> listToMaybe [ViewedArtifact (capturedStepId captured) (capturedCommit captured) (capturedPath captured) | captured <- map areaCaptureArtifact areaCaptures]

setRunningAutoApply :: Text -> Bool -> ExceptT String IO ()
setRunningAutoApply client enabled = do
    running <- liftIO $ Map.keys <$> atomically (readTVar activeRunners)
    forM_ running $ \sid -> do
        session_ <- ExceptT $ loadSessionById sid
        when (autoApplyClient session_ == Just client) $
            liftIO $
                saveSession session_{autoApply = enabled}

stopAgentTurn :: Text -> ExceptT String IO AgentSessionView
stopAgentTurn sid = do
    mRunner <- liftIO $ atomically $ do
        runners <- readTVar activeRunners
        case Map.lookup sid runners of
            Nothing -> return Nothing
            runner@(Just (tid, _)) -> do
                modifyTVar' stopRequestedTurns (Set.insert tid)
                return runner
    case mRunner of
        Nothing -> return ()
        Just (tid, mProcess) -> liftIO $ do
            forM_ mProcess $ \ph ->
                void (try (terminateProcess ph) :: IO (Either SomeException ()))
            terminated <- awaitRunnerCleanup sid 4
            unless terminated $ do
                latestRunner <- atomically $ Map.lookup sid <$> readTVar activeRunners
                let latestProcess = do
                        (latestTid, process) <- latestRunner
                        if latestTid == tid then process else Nothing
                case latestProcess of
                    Nothing -> return ()
                    Just ph -> do
                        void (try (killRunner ph) :: IO (Either SomeException ()))
                        void $ awaitRunnerCleanup sid 6
    loadAgentSessionView sid

awaitRunnerCleanup :: Text -> Int -> IO Bool
awaitRunnerCleanup sid timeoutSeconds =
    isJust <$> timeout (timeoutSeconds * 1000000) (atomically waitUntilGone)
  where
    waitUntilGone = do
        live <- Map.member sid <$> readTVar activeRunners
        when live retry

turnStopRequested :: Text -> IO Bool
turnStopRequested tid = atomically $ Set.member tid <$> readTVar stopRequestedTurns

attachRunnerProcess :: Text -> Text -> ProcessHandle -> IO Bool
attachRunnerProcess sid tid ph = do
    stopped <- atomically $ do
        modifyTVar' activeRunners $ Map.insert sid (tid, Just ph)
        Set.member tid <$> readTVar stopRequestedTurns
    when stopped $ terminateProcess ph
    return stopped

killRunner :: ProcessHandle -> IO ()
killRunner ph = do
    mPid <- getPid ph
    mapM_ (signalProcess sigKILL) mPid

turnLogStreamHandler :: Text -> Maybe Int -> Maybe Int -> Handler SseResponse
turnLogStreamHandler tid lastEventId offsetParam = do
    mTurn <- liftIO $ findTurn tid
    turn <- case mTurn of
        Nothing -> throwError err404{errBody = "turn not found"}
        Just t -> return t
    signal <- liftIO $ registerTurnSignal (turnLogPath turn)
    let resumeOffset = fromMaybe 0 (lastEventId <|> offsetParam)
    pure $ sseResponse (S.Effect (streamLoop turn resumeOffset signal))

nameChat :: AgentConfig -> AgentSession -> FilePath -> Text -> IO ()
nameChat cfg session_ logPath prompt =
    generateSessionTitle cfg session_ prompt
        >>= either (note "Could not name this chat: ") store
  where
    store title =
        withUserRepoExclusiveIO (nameUnnamedAgentSession (sessionId session_) title)
            >>= either (note "Could not store this chat's name: ") return
    note prefix = appendLogLine cfg logPath "system" . (prefix <>) . T.pack

runTurnProcess :: AgentConfig -> AgentSession -> AgentTurn -> Text -> [TurnImage] -> Bool -> Bool -> [Int] -> Maybe JudgedMessage -> IO ()
runTurnProcess cfg session_ turn prompt images isFirstTurn sentCurrentProject reviewedSteps routedRequest =
    continueUnlessStopped run
        `finally` atomically (retireTurn sid tid)
  where
    sid = sessionId session_
    tid = turnId turn
    continueUnlessStopped action = do
        stopped <- turnStopRequested tid
        if stopped
            then finishTurn cfg session_ turn sentCurrentProject (ExitFailure (-15))
            else action
    run = do
        appendLogLine cfg (turnLogPath turn) "system" ("Starting agent turn " <> tid)
        route <- routeTurn turn routedRequest
        role <- case route of
            SoleCoder -> return Coder
            Routed chosen context failure -> do
                mapM_ (appendLogLine cfg (turnLogPath turn) "judge-context" . jsonLine) context
                appendLogLine cfg (turnLogPath turn) "agent" (agentRoleName chosen)
                mapM_ (appendLogLine cfg (turnLogPath turn) "system") failure
                return chosen
        result <- try (runConfiguredProcess cfg session_ turn role prompt images isFirstTurn reviewedSteps) :: IO (Either SomeException ExitCode)
        exitCode <- case result of
            Left err -> do
                appendLogLine cfg (turnLogPath turn) "system" ("Runner failed: " <> T.pack (displayException err))
                return $ ExitFailure 1
            Right code -> return code
        finishTurn cfg session_ turn sentCurrentProject exitCode

withConfiguredRunner :: AgentConfig -> AgentSession -> AgentRole -> FilePath -> [String] -> Text -> [Int] -> (Handle -> Handle -> Maybe Handle -> ProcessHandle -> IO a) -> IO a
withConfiguredRunner cfg session_ role logPath sessionFlag outputMarker reviewedSteps action = do
    repoPath <- userRepoPath
    nixBind <- nixDaemonBindArgs
    ledgerDir <- runLedgerDirectory
    createDirectoryIfMissing True ledgerDir
    chat <- prepareChatModel role
    memoryMax <- agentMemoryMax
    extensionsDir <- (</> "extensions") <$> piAgentConfigDir
    extensions <- sort <$> listDirectoryIfExists extensionsDir
    let conflictWorktrees = [candidateWorktree pending | Just pending <- [preparedApply session_], applyConflictsPending pending]
    readOnlySteps <- filterM doesPathExist [root </> path | root <- worktreePath session_ : conflictWorktrees, stepId <- reviewedSteps, path <- ["steps" </> show stepId ++ ".nix", "srcFiles" </> show stepId]]
    let paths = sessionPaths session_
        worktree = worktreePath session_
        toolHome = sandboxHome paths
        piHome = sandboxPiHome paths
        sessionRoot = takeDirectory worktree
        socketDir = sessionRoot </> "tool-socket"
        socketPath = socketDir </> "socket"
        instructionsDir = sessionRoot </> "instructions"
        piTmpDir = sessionRoot </> "pi-tmp"
        skillsDir = instructionsDir </> ".pi" </> "skills"
        worktreeMask = piHome </> "worktree-mask"
        systemPromptFile = piHome </> "system-prompt.md"
        expand = expandSandboxArg paths
    agentsMd <- snapshotInstructions repoPath (baseCommit session_) instructionsDir
    skills <- map (skillsDir </>) . sort <$> listDirectoryIfExists skillsDir
    seedPiConfig piHome
    movePiSessions toolHome piHome
    createDirectoryIfMissing True worktreeMask
    TIO.writeFile systemPromptFile (renderEmbeddedRules memoryMax <> maybe "" ("\n# AGENTS.md\n\n" <>) agentsMd <> (if role == Answerer then answererRules else ""))
    let toolTmpDir = toolHome </> "tmp"
    createDirectoryIfMissing True toolTmpDir
    forM_ [socketDir, piTmpDir] $ \dir -> removePathForcibly dir >> createDirectoryIfMissing True dir
    let toolArgs =
            map expand (agentSboxArgs cfg)
                ++ bindPath worktree
                ++ bindPathReadOnly repoPath
                ++ bindPathReadOnly ledgerDir
                ++ concatMap bindPath conflictWorktrees
                ++ concatMap bindPathReadOnly readOnlySteps
                ++ nixBind
                ++ bindPath socketDir
                ++ bindPathReadOnly instructionsDir
                ++ bindPathReadOnly piTmpDir
                ++ ["--", "pi-glovebox-server", socketPath]
        runnerArgs =
            agentRunnerCommand cfg
                : ["--mode", "rpc"]
                ++ sessionFlag
                ++ chatModelArgs chat
                ++ piIsolationFlags
                ++ ["--no-builtin-tools"]
                ++ concatMap (\name -> ["-e", extensionsDir </> name]) extensions
                ++ concatMap (\skill -> ["--skill", skill]) skills
                ++ ["--append-system-prompt", systemPromptFile]
                ++ runnerConfigArgs expand (agentRunnerArgs cfg)
        wrapperScript =
            "set -e; cd \"$POINTY_AGENT_WORKTREE\"; printf '%s\\n' \"$POINTY_AGENT_OUTPUT_MARKER\"; printf '%s\\n' \"$POINTY_AGENT_OUTPUT_MARKER\" >&2; exec \"$@\""
        args =
            bindPath piHome
                ++ ["--ro-bind", worktreeMask, worktree]
                ++ bindPath socketDir
                ++ bindPathReadOnly instructionsDir
                ++ bindPath piTmpDir
                ++ bindPathReadOnly extensionsDir
                ++ ["--", "bash", "-lc", wrapperScript, "pointy-agent-runner"]
                ++ runnerArgs
    toolEnv <-
        toolEnvironment
            [ ("HOME", toolHome)
            , ("TMPDIR", toolTmpDir)
            , ("POINTY_AGENT_WORKTREE", worktree)
            , ("POINTY_AGENT_SESSION_ID", T.unpack (sessionId session_))
            , ("POINTY_RUN_LEDGER_DIR", ledgerDir)
            ]
    runnerEnv <-
        runnerEnvironment
            [ ("HOME", piHome)
            , ("POINTY_TOOL_HOME", toolHome)
            , ("POINTY_INSTRUCTIONS_DIR", instructionsDir)
            , ("POINTY_AGENT_SESSION_ID", T.unpack (sessionId session_))
            , ("POINTY_AGENT_WORKTREE", worktree)
            , ("POINTY_HOSTED_TOOLS", T.unpack (T.intercalate "," (foldMap chatHostedTools chat)))
            , ("POINTY_AGENT_OUTPUT_MARKER", T.unpack outputMarker)
            , ("PI_GLOVEBOX_SOCKET", socketPath)
            , ("TMPDIR", piTmpDir)
            ]
    toolSandbox <- sandboxProcess cfg toolArgs
    sandbox <- sandboxProcess cfg args
    let process =
            sandbox
                { cwd = Just piHome
                , env = Just runnerEnv
                , std_in = CreatePipe
                , std_out = CreatePipe
                , std_err = CreatePipe
                }
    appendLogLine cfg logPath "system" ("Running tools: " <> T.pack (agentSboxCommand cfg) <> " " <> T.pack (unwords toolArgs))
    withToolSandbox toolSandbox{cwd = Just toolHome, env = Just toolEnv} socketPath $ do
        appendLogLine cfg logPath "system" ("Running: " <> T.pack (agentSboxCommand cfg) <> " " <> T.pack (unwords args))
        (Just hin, Just hout, mErr, ph) <- createProcess process
        action hin hout mErr ph

data AttemptObservation = AttemptObservation
    { attemptSawAgentWork :: IORef Bool
    , attemptSawTransientProviderFailure :: IORef Bool
    }

newAttemptObservation :: IO AttemptObservation
newAttemptObservation =
    AttemptObservation <$> newIORef False <*> newIORef False

recordAttemptEvent :: AttemptObservation -> Aeson.Value -> IO ()
recordAttemptEvent observation event =
    case event ^? key "type" . _String of
        Just "message_end" -> do
            let role = event ^. key "message" . key "role" . _String
                stopReason = event ^. key "message" . key "stopReason" . _String
                errorMessage = event ^. key "message" . key "errorMessage" . _String
                prose = event ^. key "message" . key "content" . values . filtered isTextContent . key "text" . _String
            when (role == "assistant" && not (T.null (T.strip prose))) $
                writeIORef (attemptSawAgentWork observation) True
            when (role == "assistant" && stopReason `elem` ["error", "aborted"] && isTransientProviderFailure errorMessage) $
                writeIORef (attemptSawTransientProviderFailure observation) True
        Just "tool_execution_start" -> writeIORef (attemptSawAgentWork observation) True
        Just "tool_execution_end" -> writeIORef (attemptSawAgentWork observation) True
        Just "response"
            | event ^? key "command" . _String == Just "prompt"
            , event ^? key "success" . _Bool == Just False
            , Just message <- event ^? key "error" . _String
            , isTransientProviderFailure message ->
                writeIORef (attemptSawTransientProviderFailure observation) True
        Just "auto_retry_end"
            | event ^? key "success" . _Bool == Just False
            , Just message <- event ^? key "finalError" . _String
            , isTransientProviderFailure message ->
                writeIORef (attemptSawTransientProviderFailure observation) True
        _ -> return ()
  where
    isTextContent part = part ^. key "type" . _String == "text"

isTransientProviderFailure :: Text -> Bool
isTransientProviderFailure message =
    any (`T.isInfixOf` lowered) transientProviderMarkers
  where
    lowered = T.toLower message

transientProviderMarkers :: [Text]
transientProviderMarkers =
    [ "did not begin responding"
    , "timed out"
    , "timeout"
    , "overloaded"
    , "connection reset"
    , "econnreset"
    , "connection refused"
    , "rate limit"
    , "temporarily unavailable"
    , "service unavailable"
    , "502"
    , "503"
    , "504"
    , "429"
    ]

runConfiguredProcess :: AgentConfig -> AgentSession -> AgentTurn -> AgentRole -> Text -> [TurnImage] -> Bool -> [Int] -> IO ExitCode
runConfiguredProcess cfg session_ turn role promptText images isFirstTurn reviewedSteps = runAttempt 1
  where
    maxProviderRetries = 2
    providerRetryDelaysMicros = [2000000, 5000000]

    runAttempt retryNumber = do
        observation <- newAttemptObservation
        exitCode <- runAttemptOnce observation
        sawWork <- readIORef (attemptSawAgentWork observation)
        transient <- readIORef (attemptSawTransientProviderFailure observation)
        stopped <- turnStopRequested (turnId turn)
        draining <- isDrainingRunners
        if exitCode /= ExitSuccess && transient && not sawWork && not stopped && not draining && retryNumber <= maxProviderRetries
            then do
                appendLogLine cfg (turnLogPath turn) "stdout" $
                    "*Temporary provider error; retrying (" <> T.pack (show retryNumber) <> "/" <> T.pack (show maxProviderRetries) <> ")...*"
                threadDelay (providerRetryDelaysMicros !! (retryNumber - 1))
                stoppedAfterDelay <- turnStopRequested (turnId turn)
                if stoppedAfterDelay then return exitCode else runAttempt (retryNumber + 1)
            else return exitCode

    runAttemptOnce observation = do
        let outputMarker = "__POINTY_AGENT_OUTPUT_BEGIN__" <> turnId turn <> "__"
            sessionFlag = if isFirstTurn then [] else ["-c"]
        withConfiguredRunner cfg session_ role (turnLogPath turn) sessionFlag outputMarker reviewedSteps $ \hin hout mErr ph -> do
            input <- newRunnerInput hin
            let cleanup = do
                    atomically $ modifyTVar' runnerInputs (Map.delete (sessionId session_))
                    closeRunnerInput (sessionId session_) input
                observe event = do
                    recordAttemptEvent observation event
                    handleRpcEventSafely (sessionId session_) cfg (turnLogPath turn) input event
                run = do
                    stopped <- attachRunnerProcess (sessionId session_) (turnId turn) ph
                    unless stopped $ do
                        writeRpc hin $ Aeson.object ["id" Aeson..= ("initial" :: Text), "type" Aeson..= ("prompt" :: Text), "message" Aeson..= promptText, "images" Aeson..= map piImageContent images]
                        writeRpc hin $ Aeson.object ["type" Aeson..= ("get_session_stats" :: Text)]
                        atomically $ modifyTVar' runnerInputs (Map.insert (sessionId session_) input)
                        takeWaitingSteers (sessionId session_) input
                    outReader <- async $ streamHandle cfg (turnLogPath turn) outputMarker "stdout" observe hout
                    errReader <- maybe (async (return False)) (async . streamHandle cfg (turnLogPath turn) outputMarker "stderr" (const $ return ())) mErr
                    exitCode <- watchTurnBudget cfg turn input ph (agentTimeoutSeconds cfg * 1000000)
                    modelFailed <- wait outReader
                    _ <- wait errReader
                    return $ if exitCode == ExitSuccess && modelFailed then ExitFailure 1 else exitCode
            run `finally` cleanup

compactAgentSession :: Text -> ExceptT String IO AgentSessionView
compactAgentSession sid = do
    session_ <- requireEditableSession sid
    compacting <- liftIO $ sessionCompacting sid
    when compacting $ Except.throwError "compaction_active"
    hasRunner <- sessionHasActiveRunner session_
    when hasRunner $ Except.throwError "runner_active"
    acquired <- ExceptT $ withUserRepoExclusiveIO $ do
        compactingNow <- liftIO $ sessionCompacting sid
        when compactingNow $ Except.throwError "compaction_active"
        hasRunnerNow <- sessionHasActiveRunner session_
        when hasRunnerNow $ Except.throwError "runner_active"
        liftIO $ acquireSessionCompaction sid
    unless acquired $ Except.throwError "compaction_active"
    ExceptT $ Except.runExceptT (compactSessionWithLease session_) `finally` releaseSessionCompaction sid
    loadAgentSessionView sid
  where
    compactSessionWithLease :: AgentSession -> ExceptT String IO ()
    compactSessionWithLease session_ = do
        turns_ <- liftIO $ listTurns (sessionId session_)
        logPath <- case reverse (sortOn turnStartedAt turns_) of
            turn : _ -> return (turnLogPath turn)
            [] -> Except.throwError "nothing_to_compact"
        cfg <- liftIO $ resolveConfigPath >>= loadConfig
        liftIO $ runCompactionProcess (configAgent cfg) session_ logPath

runCompactionProcess :: AgentConfig -> AgentSession -> FilePath -> IO ()
runCompactionProcess cfg session_ logPath = do
    let outputMarker = "__POINTY_AGENT_COMPACT_BEGIN__" <> sessionId session_ <> "__"
    ended <- newTVarIO False
    withConfiguredRunner cfg session_ Coder logPath ["-c"] outputMarker [] $ \hin hout mErr ph -> do
        input <- newRunnerInput hin
        let cleanup = closeRunnerInput (sessionId session_) input
            run = do
                outReader <- async $ streamHandle cfg logPath outputMarker "stdout" (noteCompactionEvent input ended) hout
                errReader <- maybe (async (return False)) (async . streamHandle cfg logPath outputMarker "stderr" (const $ return ())) mErr
                writeRpc hin compactCommand
                result <- timeout (agentTimeoutSeconds cfg * 1000000) (waitForProcess ph)
                closeRunnerInput (sessionId session_) input
                case result of
                    Nothing -> do
                        void (try (terminateProcess ph) :: IO (Either SomeException ()))
                        void (try (waitForProcess ph) :: IO (Either SomeException ExitCode))
                    Just _ -> return ()
                _ <- wait outReader
                _ <- wait errReader
                completed <- atomically $ readTVar ended
                case result of
                    Nothing -> noteCompactionFailure "Compaction timed out."
                    Just _ | completed -> return ()
                    Just exitCode -> noteCompactionFailure ("Compaction failed with exit code " <> T.pack (show (exitCodeNumber exitCode)) <> ".")
        run `finally` cleanup
  where
    noteCompactionEvent input ended event = do
        handleRpcEventSafely (sessionId session_) cfg logPath input event
        case event ^? key "type" . _String of
            Just "compaction_end" -> atomically $ writeTVar ended True
            Just "response"
                | event ^? key "command" . _String == Just "compact" -> closeRunnerInput (sessionId session_) input
            _ -> return ()
    noteCompactionFailure :: Text -> IO ()
    noteCompactionFailure message =
        appendLogLine cfg logPath "context" (jsonLine (Aeson.object ["state" Aeson..= ("failed" :: Text), "message" Aeson..= message]))

compactCommand :: Aeson.Value
compactCommand = Aeson.object ["type" Aeson..= ("compact" :: Text)]

exitCodeNumber :: ExitCode -> Int
exitCodeNumber ExitSuccess = 0
exitCodeNumber (ExitFailure code) = code

piImageContent :: TurnImage -> Aeson.Value
piImageContent image =
    Aeson.object ["type" Aeson..= ("image" :: Text), "mimeType" Aeson..= turnImageMimeType image, "data" Aeson..= turnImageBase64 image]

withToolSandbox :: CreateProcess -> FilePath -> IO a -> IO a
withToolSandbox process socketPath action =
    bracket createPipe (\(readEnd, writeEnd) -> hClose writeEnd >> hClose readEnd) $ \(readEnd, writeEnd) ->
        bracket (createProcess process{std_in = NoStream, std_out = UseHandle writeEnd, std_err = UseHandle writeEnd}) stop $ \(_, _, _, ph) ->
            withAsync (BS.hGetContents readEnd) $ \output -> awaitSocket ph output (600 :: Int) >> action
  where
    stop (_, _, _, ph) = terminateProcess ph >> void (waitForProcess ph)
    awaitSocket ph output attempts = do
        ready <- doesPathExist socketPath
        unless ready $ do
            exited <- getProcessExitCode ph
            case exited of
                Just code -> do
                    bytes <- timeout 1000000 (wait output)
                    ioError (userError (runnerFailure ("tool sandbox exited with " ++ show code) (maybe "" TE.decodeUtf8Lenient bytes)))
                Nothing
                    | attempts <= 0 -> ioError (userError "tool sandbox did not open its socket")
                    | otherwise -> threadDelay 50000 >> awaitSocket ph output (attempts - 1)

runnerFailure :: String -> Text -> String
runnerFailure headline output = case reverse (take 3 (reverse (filter (not . T.null) (map T.strip (T.lines output))))) of
    [] -> headline
    lines_ -> headline ++ ": " ++ T.unpack (T.intercalate " | " lines_)

snapshotInstructions :: FilePath -> Text -> FilePath -> IO (Maybe Text)
snapshotInstructions repoPath commit dir = do
    removePathForcibly dir
    createDirectoryIfMissing True dir
    (exitCode, listed, stderr) <- runGitIn repoPath ["ls-tree", "--name-only", T.unpack commit, "--", "AGENTS.md", ".pi/skills"]
    unless (exitCode == ExitSuccess) $ ioError (userError ("git ls-tree failed: " ++ stderr))
    let present = lines listed
    unless (null present) $
        callProcess "bash" (["-c", "set -o pipefail; git -C \"$0\" archive \"$1\" -- \"${@:3}\" | tar -x -C \"$2\"", repoPath, T.unpack commit, dir] ++ present)
    let agentsFile = dir </> "AGENTS.md"
    exists <- doesFileExist agentsFile
    if exists then Just <$> TIO.readFile agentsFile else return Nothing

movePiSessions :: FilePath -> FilePath -> IO ()
movePiSessions toolHome piHome = do
    let legacy = toolHome </> ".pi" </> "agent" </> "sessions"
        current = piHome </> ".pi" </> "agent" </> "sessions"
    pending <- (&&) <$> doesDirectoryExist legacy <*> (not <$> doesPathExist current)
    when pending $ renameDirectory legacy current

listDirectoryIfExists :: FilePath -> IO [FilePath]
listDirectoryIfExists dir = do
    exists <- doesDirectoryExist dir
    if exists then listDirectory dir else return []

watchTurnBudget :: AgentConfig -> AgentTurn -> MVar (Maybe RunnerInput) -> ProcessHandle -> Int -> IO ExitCode
watchTurnBudget cfg turn input ph budgetMicros =
    withAsync (charge 0) (const (waitForProcess ph))
  where
    charge spent
        | spent >= budgetMicros = abortTurn
        | otherwise = do
            threadDelay budgetPollMicros
            asking <- questionOpen input
            charge (if asking then spent else spent + budgetPollMicros)
    abortTurn = do
        appendLogLine cfg (turnLogPath turn) "system" "Runner timed out; aborting the turn"
        void (try (withMVar input $ mapM_ (flip writeToRunner abortCommand)) :: IO (Either SomeException ()))
        threadDelay budgetAbortGraceMicros
        closeRunnerInput (turnSessionId turn) input
        void (try (terminateProcess ph) :: IO (Either SomeException ()))
    abortCommand = Aeson.object ["type" Aeson..= ("abort" :: Text)]

questionOpen :: MVar (Maybe RunnerInput) -> IO Bool
questionOpen input = withMVar input (return . maybe False (isJust . inputQuestion))

noteDiscardedConflict :: AgentConfig -> FilePath -> AgentSession -> AgentSession -> IO ()
noteDiscardedConflict cfg logPath before after =
    when (maybe False applyConflictsPending (preparedApply before) && isNothing (preparedApply after)) $
        appendLogLine cfg logPath "system" "The agent branch changed after the apply conflict, so the conflicted apply candidate and its resolution were discarded; the next apply merges the changeset again."

data PendingQuestion = PendingQuestion
    { questionDialogId :: Text
    , questionRows :: [Text]
    , questionMulti :: Bool
    , questionStashedReply :: Maybe Text
    }

dialogMethods :: [Text]
dialogMethods = ["select", "input"]

dialogResponse :: Text -> Text -> Aeson.Value
dialogResponse dialogId value =
    Aeson.object ["type" Aeson..= ("extension_ui_response" :: Text), "id" Aeson..= dialogId, "value" Aeson..= value]

dialogDecline :: Text -> Aeson.Value
dialogDecline dialogId =
    Aeson.object ["type" Aeson..= ("extension_ui_response" :: Text), "id" Aeson..= dialogId, "cancelled" Aeson..= True]

withoutQuestionOf :: Text -> Maybe PendingQuestion -> Maybe PendingQuestion
withoutQuestionOf dialogId = mfilter ((/= dialogId) . questionDialogId)

chosenIndex :: Int -> Text -> Maybe Int
chosenIndex optionCount = mfilter (`elem` [1 .. optionCount]) . readMaybe . T.unpack . T.strip

answerQuestion :: PendingQuestion -> Text -> (Aeson.Value, Maybe PendingQuestion, Text)
answerQuestion question reply = (dialogResponse (questionDialogId question) dialogValue, carried, answerText)
  where
    freeTextRow = questionFreeTextRow question
    pick = pickedRow question reply
    dialogValue = maybe reply (T.pack . show) (fst <$> pick <|> freeTextRow)
    answerText = fromMaybe reply (snd <$> pick <|> pickedMultiRows question reply)
    carried = question{questionStashedReply = Just reply} <$ guard (isJust freeTextRow && isNothing pick)

questionFreeTextRow :: PendingQuestion -> Maybe Int
questionFreeTextRow question
    | questionMulti question = Nothing
    | otherwise = fmap length (NE.nonEmpty (questionRows question))

numberedQuestionRows :: PendingQuestion -> [(Int, Text)]
numberedQuestionRows = zip [1 ..] . questionRows

pickedRow :: PendingQuestion -> Text -> Maybe (Int, Text)
pickedRow question reply = do
    row <- questionFreeTextRow question
    number <- chosenIndex (row - 1) reply
    fmap ((,) number) (lookup number (numberedQuestionRows question))

pickedMultiRows :: PendingQuestion -> Text -> Maybe Text
pickedMultiRows question reply = do
    guard (questionMulti question)
    numbers <- NE.nonEmpty (replyRowNumbers reply)
    labels <- traverse (`lookup` numberedQuestionRows question) numbers
    pure (T.intercalate ", " (NE.toList labels))

replyRowNumbers :: Text -> [Int]
replyRowNumbers = mapMaybe rowNumber . T.words . T.replace "," " "
  where
    rowNumber = readMaybe . T.unpack . T.dropWhileEnd (== '.')

data DialogQuestion = DialogQuestion
    { dialogMulti :: Bool
    , dialogRows :: [Text]
    }

dialogQuestion :: Aeson.Value -> DialogQuestion
dialogQuestion event
    | not (null options) = DialogQuestion False options
    | otherwise = DialogQuestion True (titleRows title)
  where
    options = event ^.. key "options" . values . _String
    title = event ^. key "title" . _String

pendingQuestion :: Text -> DialogQuestion -> PendingQuestion
pendingQuestion dialogId question =
    PendingQuestion dialogId (dialogRows question) (dialogMulti question) Nothing

pickableRows :: DialogQuestion -> [Text]
pickableRows question
    | dialogMulti question = dialogRows question
    | otherwise = maybe [] NE.init (NE.nonEmpty (dialogRows question))

pickablePayload :: DialogQuestion -> Maybe Aeson.Value
pickablePayload question
    | null rows = Nothing
    | otherwise = Just (Aeson.object ["multi" Aeson..= dialogMulti question, "options" Aeson..= rows])
  where
    rows = pickableRows question

questionLines :: DialogQuestion -> [(Text, Text)]
questionLines = foldMap (\payload -> [("question", jsonLine payload)]) . pickablePayload

titleRows :: Text -> [Text]
titleRows title =
    case reverse (filter (not . T.null) (T.splitOn "\n\n" title)) of
        _instructions : block : _ | numberedBlock block -> T.lines block
        _ -> []

numberedBlock :: Text -> Bool
numberedBlock block =
    let rows = T.lines block
        numbers = mapMaybe rowNumber rows
    in numbers == [1 .. length rows]
  where
    rowNumber row = do
        let (digits, rest) = T.span isDigit row
        guard (not (T.null digits) && T.isPrefixOf ". " rest)
        readMaybe (T.unpack digits)

markQuestionState :: Text -> Maybe RunnerInput -> IO ()
markQuestionState sid current =
    atomically $ modifyTVar' openQuestionSessions $ case current of
        Just control
            | isJust (inputQuestion control) -> Set.insert sid
        _ -> Set.delete sid

handleDialog :: Text -> AgentConfig -> FilePath -> MVar (Maybe RunnerInput) -> Aeson.Value -> IO ()
handleDialog sid cfg logPath input event =
    case (event ^? key "id" . _String, event ^? key "method" . _String) of
        (Just dialogId, Just method)
            | method `elem` dialogMethods -> do
                answered <- modifyMVar input $ \current -> do
                    (updated, lines_) <- answerDialog dialogId current
                    markQuestionState sid updated
                    return (updated, lines_)
                mapM_ (uncurry (appendLogLine cfg logPath)) answered
            | otherwise -> withMVar input $ mapM_ (\control -> writeToRunner control (dialogDecline dialogId))
        _ -> return ()
  where
    rows = event ^.. key "options" . values . _String
    title = event ^. key "title" . _String
    asked = dialogQuestion event
    dialogLines =
        [("stdout", line) | line <- "" : T.splitOn "\n" title ++ rows ++ [""]]
            ++ questionLines asked
    answerDialog :: Text -> Maybe RunnerInput -> IO (Maybe RunnerInput, [(Text, Text)])
    answerDialog _ Nothing = return (Nothing, [])
    answerDialog dialogId (Just control) = case inputQuestion control of
        Nothing -> return (Just control{inputQuestion = Just (pendingQuestion dialogId asked)}, dialogLines)
        Just question -> do
            let stashed = questionStashedReply question
            writeToRunner control (maybe (dialogDecline dialogId) (dialogResponse dialogId) stashed)
            return (Just $ maybe control (const control{inputQuestion = Nothing}) stashed, [])

handleRpcEvent :: Text -> AgentConfig -> FilePath -> MVar (Maybe RunnerInput) -> Aeson.Value -> IO ()
handleRpcEvent sid cfg logPath input event =
    case event ^? key "type" . _String of
        Just "message_end" -> send "get_session_stats"
        Just "message_start"
            | event ^. key "message" . key "role" . _String == "user"
            , Just content <- event ^? key "message" . key "content" -> do
                let prompt = content ^. (_String `failing` (values . key "text" . _String))
                modifyMVar_ input $ traverse $ \control -> do
                    when (inputPromptSeen control) $
                        appendLogLine cfg logPath "steering" (TE.decodeUtf8 $ LBS.toStrict $ Aeson.encode prompt)
                    flushWaiting control{inputPromptSeen = True}
        Just "extension_ui_request" -> handleDialog sid cfg logPath input event
        Just "tool_execution_end"
            | event ^. key "toolName" . _String == "show_image"
            , event ^? key "isError" . _Bool /= Just True ->
                forM_ (event ^? key "result" . key "details") showImage
        Just "agent_end" -> send "get_state"
        Just "auto_retry_start" -> setRetrying True
        Just "auto_retry_end" -> do
            setRetrying False
            send "get_state"
        Just "compaction_end"
            | event ^? key "willRetry" . _Bool /= Just True -> do
                send "get_session_stats"
                send "get_state"
        Just "response" -> do
            modifyMVar_ input $ traverse $ \control -> case inputPending control of
                Just (requestId, reply)
                    | event ^? key "id" . _String == Just requestId -> do
                        atomically $ void $ tryPutTMVar reply (event ^? key "success" . _Bool == Just True)
                        return control{inputPending = Nothing}
                _ -> return control
            case event ^? key "command" . _String of
                Just "prompt"
                    | event ^? key "success" . _Bool == Just False
                    , event ^? key "id" . _String == Just "initial" ->
                        closeRunnerInput sid input
                    | otherwise -> send "get_state"
                Just "get_state"
                    | stateFlag "isStreaming" == Just False
                    , stateFlag "isCompacting" /= Just True
                    , event ^? key "data" . key "pendingMessageCount" . _Integer == Just 0 ->
                        modifyMVar_ input $ \current -> case current of
                            Just control
                                | isNothing (inputPending control)
                                , not (inputRetrying control) -> do
                                    hClose (inputHandle control)
                                    markQuestionState sid Nothing
                                    return Nothing
                            _ -> return current
                _ -> return ()
        _ -> return ()
  where
    send command = withMVar input $ mapM_ (\control -> writeToRunner control (Aeson.object ["type" Aeson..= (command :: Text)]))
    setRetrying value = modifyMVar_ input $ return . fmap (\control -> control{inputRetrying = value})
    stateFlag name = event ^? key "data" . key name . _Bool
    showImage details = case Aeson.fromJSON details of
        Aeson.Error err -> appendLogLine cfg logPath "system" ("Could not show an image: " <> T.pack err)
        Aeson.Success image -> do
            fileName <- storeShownImage logPath image
            appendLogLine cfg logPath "image" (jsonLine (Aeson.object ["turnId" Aeson..= takeBaseName logPath, "file" Aeson..= fileName]))

handleRpcEventSafely :: Text -> AgentConfig -> FilePath -> MVar (Maybe RunnerInput) -> Aeson.Value -> IO ()
handleRpcEventSafely sid cfg logPath input event =
    handleRpcEvent sid cfg logPath input event `catch` \(ex :: SomeException) ->
        void (try (noteFailed ex) :: IO (Either SomeException ()))
  where
    noteFailed ex = do
        appendLogLine cfg logPath "system" $
            "Could not handle the runner's " <> eventKind <> " event: " <> T.pack (displayException ex)
        when (event ^. key "type" . _String == "extension_ui_request") $
            forM_ (event ^? key "id" . _String) declineAndForget
    declineAndForget dialogId = do
        void (try (withMVar input $ mapM_ (flip writeToRunner (dialogDecline dialogId))) :: IO (Either IOException ()))
        modifyMVar_ input $ \current -> do
            let updated = fmap (\control -> control{inputQuestion = withoutQuestionOf dialogId (inputQuestion control)}) current
            markQuestionState sid updated
            return updated
    eventKind = fromMaybe "unknown" (event ^? key "type" . _String)

streamHandle :: AgentConfig -> FilePath -> Text -> Text -> (Aeson.Value -> IO ()) -> Handle -> IO Bool
streamHandle cfg logPath outputMarker visibleLabel onEvent handle = do
    hSetBuffering handle LineBuffering
    let loop outputReady failed = do
            eof <- hIsEOF handle
            if eof
                then return failed
                else do
                    lineResult <- try (TIO.hGetLine handle) :: IO (Either IOException Text)
                    case lineResult of
                        Left _ -> return failed
                        Right textLine
                            | textLine == outputMarker -> loop True failed
                            | otherwise -> do
                                let event = if outputReady && visibleLabel == "stdout" then Aeson.decodeStrict (TE.encodeUtf8 textLine) else Nothing
                                    (lines_, failure) = maybe (Just [textLine], Nothing) piEventLines event
                                    label = if outputReady && isJust lines_ then visibleLabel else "runner"
                                forM_ (event >>= contextLogLine) $ appendLogLine cfg logPath "context" . jsonLine
                                mapM_ (appendLogLine cfg logPath label) (fromMaybe [textLine] lines_)
                                mapM_ onEvent event
                                loop outputReady (fromMaybe failed failure)
    loop False False

contextUsage :: Aeson.Value -> Maybe (Integer, Integer)
contextUsage event = do
    tokens <- usage "tokens"
    capacity <- usage "contextWindow"
    guard (capacity > 0)
    return (tokens, capacity)
  where
    usage name = event ^? key "data" . key "contextUsage" . key name . _Integer

contextLogLine :: Aeson.Value -> Maybe Aeson.Value
contextLogLine event =
    case event ^? key "type" . _String of
        Just "compaction_start" ->
            Just (Aeson.object ["state" Aeson..= ("compacting" :: Text)])
        Just "compaction_end"
            | flag "aborted" == Just True ->
                Just (contextFailure "Compaction was stopped.")
            | not (T.null (text "errorMessage")) ->
                Just (contextFailure (text "errorMessage"))
            | otherwise ->
                Just (Aeson.object ["state" Aeson..= ("compacted" :: Text)])
        Just "response"
            | event ^? key "command" . _String == Just "get_session_stats"
            , Just (tokens, capacity) <- contextUsage event ->
                Just (Aeson.object ["tokens" Aeson..= tokens, "capacity" Aeson..= capacity])
        _ -> Nothing
  where
    text name = event ^. key name . _String
    flag name = event ^? key name . _Bool
    contextFailure :: Text -> Aeson.Value
    contextFailure message =
        Aeson.object ["state" Aeson..= ("failed" :: Text), "message" Aeson..= message]

piEventLines :: Aeson.Value -> (Maybe [Text], Maybe Bool)
piEventLines event = maybe (Nothing, Nothing) eventLines (event ^? key "type" . _String)
  where
    visible ls = (Just ls, Nothing)
    text name = event ^. key name . _String
    messageText name = event ^. key "message" . key name . _String
    flag name = event ^? key name . _Bool
    number name = maybe "?" (T.pack . show) (event ^? key name . _Integer)
    assistant = messageText "role" == "assistant"
    eventLines kind = case kind of
        "message_end"
            | assistant ->
                let failed = messageText "stopReason" `elem` ["error", "aborted"]
                    prose = event ^. key "message" . key "content" . values . filtered isText . key "text" . _String
                    lines_ = if T.null prose then [] else "" : T.splitOn "\n" prose ++ [""]
                 in (Just (lines_ ++ ["**Response error:**" <> code (messageText "errorMessage") | failed]), Just failed)
            | otherwise -> visible []
        "compaction_start" -> visible []
        "compaction_end"
            | not (T.null (text "errorMessage")) ->
                (Just [], if flag "willRetry" == Just True then Nothing else Just True)
            | otherwise -> visible []
        "auto_retry_start" -> visible ["*Retrying (" <> number "attempt" <> "/" <> number "maxAttempts" <> ")*"]
        "auto_retry_end"
            | flag "success" == Just False ->
                (Just ["**Retry stopped:**" <> code (text "finalError")], Just True)
            | otherwise -> visible []
        "response"
            | text "command" == "prompt"
            , flag "success" == Just False
            , text "id" == "initial" ->
                (Just ["**Response error:**" <> code (text "error")], Just True)
            | otherwise -> visible []
        _
            | kind `elem` silent -> visible []
            | otherwise -> (Nothing, Nothing)

    isText part = part ^. key "type" . _String == "text"
    silent =
        [ "session"
        , "message_start"
        , "message_update"
        , "agent_start"
        , "agent_end"
        , "agent_settled"
        , "turn_start"
        , "turn_end"
        , "tool_execution_start"
        , "tool_execution_update"
        , "tool_execution_end"
        , "queue_update"
        , "session_info_changed"
        , "thinking_level_changed"
        ]
    code value =
        let cleaned = T.unwords (T.words (T.filter (/= '`') value))
            clipped = if T.length cleaned > 100 then T.take 100 cleaned <> "..." else cleaned
         in if T.null cleaned then "" else " `" <> clipped <> "`"

sessionFinalizationAttempts :: Int
sessionFinalizationAttempts = 3

finishTurn :: AgentConfig -> AgentSession -> AgentTurn -> Bool -> ExitCode -> IO ()
finishTurn cfg _session turn sentCurrentProject exitCode = do
    stopped <- atomically $ takeStopRequest (turnId turn)
    let exitCodeInt = case exitCode of
            ExitSuccess -> 0
            ExitFailure code -> code
        finalStatus
            | stopped = "stopped"
            | exitCode == ExitSuccess = "succeeded"
            | otherwise = "failed"
    when stopped $ appendLogLine cfg (turnLogPath turn) "system" "Stopped by user"
    appendLogLine cfg (turnLogPath turn) "system" ("Agent turn finished with exit code " <> T.pack (show exitCodeInt))
    let attemptFinalization =
            try
                ( withUserRepoExclusiveIO $ do
                    loaded <- ExceptT $ loadSessionById (turnSessionId turn)
                    autoCommitResult <- liftIO $ Except.runExceptT $ commitAgentTurnOutputs loaded turn
                    autoCommitError <- case autoCommitResult of
                        Left err -> do
                            liftIO $ appendLogLine cfg (turnLogPath turn) "system" ("Agent output auto-commit failed: " <> T.pack err)
                            return $ Just ("auto_commit_failed: " <> T.pack err)
                        Right (mCommit, skippedPaths) -> do
                            liftIO $ case mCommit of
                                Just commitSha -> appendLogLine cfg (turnLogPath turn) "system" ("Committed agent outputs " <> T.take 12 commitSha)
                                Nothing -> appendLogLine cfg (turnLogPath turn) "system" "No agent output changes to commit"
                            let skippedError =
                                    if null skippedPaths
                                        then Nothing
                                        else Just ("ignored non-output changes: " <> summarizePaths skippedPaths)
                            case skippedError of
                                Just msg -> liftIO $ appendLogLine cfg (turnLogPath turn) "system" msg
                                Nothing -> return ()
                            return skippedError
                    let nextStatus = if status loaded == "running" then "open" else status loaded
                        nextError = autoCommitError
                        nextCurrentProject = if sentCurrentProject && finalStatus /= "succeeded" then Nothing else agentCurrentProjectId loaded
                        updated = loaded{activeTurnId = Nothing, status = nextStatus, lastError = nextError, agentCurrentProjectId = nextCurrentProject}
                    applyResolution <- liftIO $ Except.runExceptT $ finalizeApplyResolution updated
                    finalized <- case applyResolution of
                        Left err -> do
                            liftIO $
                                appendLogLine cfg (turnLogPath turn) "system" ("Apply resolution finalize failed: " <> T.pack err)
                            return updated
                        Right (resolvedSession, mResolved) -> do
                            forM_ mResolved $ \candidateHead_ ->
                                liftIO $
                                    appendLogLine cfg (turnLogPath turn) "system" ("Committed apply conflict resolution " <> T.take 12 candidateHead_)
                            liftIO $ noteDiscardedConflict cfg (turnLogPath turn) updated resolvedSession
                            return resolvedSession
                    touched <- liftIO $ touchSession finalized
                    nextError <$ liftIO (saveSession touched)
                ) ::
                IO (Either SomeException (Either String (Maybe Text)))
    finishResult <- finalizeWithRetry cfg turn 1 attemptFinalization
    case finishResult of
        Left ex -> appendLogLine cfg (turnLogPath turn) "system" ("Session finalization error: " <> T.pack (show ex))
        Right (Left err) -> appendLogLine cfg (turnLogPath turn) "system" ("Failed to finalize session: " <> T.pack err)
        Right (Right turnWarning) -> when (finalStatus == "succeeded") $ do
            needsAutomaticFix <- applyTurnChanges cfg turn turnWarning
            stoppedWhileApplying <- atomically $ takeStopRequest (turnId turn)
            when (needsAutomaticFix && not stoppedWhileApplying) $ startAutomaticFix cfg turn
    now <- getCurrentTime
    let finalTurn = turn{turnStatus = finalStatus, turnExitCode = Just exitCodeInt, turnFinishedAt = Just now}
    saveResult <- try (saveTurn finalTurn) :: IO (Either SomeException ())
    case saveResult of
        Left ex -> appendLogLine cfg (turnLogPath turn) "system" ("Turn finalization error: " <> T.pack (show ex))
        Right _ -> return ()
    unregisterTurnSignal (turnLogPath turn)

applyTurnChanges :: AgentConfig -> AgentTurn -> Maybe Text -> IO Bool
applyTurnChanges cfg turn turnWarning = do
    result <- try (withUserRepoExclusiveIO applyWhenEnabled) :: IO (Either SomeException (Either String Bool))
    either (\ex -> False <$ logFailure (displayException ex)) (either (\err -> False <$ logFailure err) return) result
  where
    sid = turnSessionId turn
    applyWhenEnabled = do
        session_ <- ExceptT $ loadSessionById sid
        if autoApply session_
            then do
                applyAgentChanges (AutomaticApply announce turnWarning) sid `Except.catchError` (liftIO . logFailure)
                needsAutomaticFix
            else return False
    needsAutomaticFix = do
        reloaded <- liftIO (try (loadSessionById sid) :: IO (Either SomeException (Either String AgentSession)))
        return $ case reloaded of
            Right (Right session_) -> status session_ `elem` automaticFixStatuses
            _ -> True
    logSystem = appendLogLine cfg (turnLogPath turn) "system"
    announce = logSystem . ("changeset-applying " <>) . jsonLine
    logFailure = logSystem . ("Apply failed: " <>) . T.pack

automaticFixLimit :: Int
automaticFixLimit = 2

automaticFixStatuses :: [Text]
automaticFixStatuses = ["evaluation_failed", "prepare_conflict"]

startAutomaticFix :: AgentConfig -> AgentTurn -> IO ()
startAutomaticFix cfg turn = do
    result <- try (withUserRepoExclusiveIO (beginAutomaticFix (turnSessionId turn) (Just (turnId turn)))) :: IO (Either SomeException (Either String ()))
    either (logFailure . displayException) (either logFailure return) result
  where
    logFailure = appendLogLine cfg (turnLogPath turn) "system" . ("Could not start the automatic fix: " <>) . T.pack

beginAutomaticFix :: Text -> Maybe Text -> ExceptT String IO ()
beginAutomaticFix sid fixedTurnId = do
    session_ <- ExceptT $ loadSessionById sid
    turns_ <- liftIO $ listTurns sid
    let automaticInARow = length (takeWhile turnAutomatic (sortOn (Down . turnStartedAt) turns_))
    when (status session_ `elem` automaticFixStatuses && (isNothing fixedTurnId || automaticInARow < automaticFixLimit)) $
        void $
            beginAgentTurn session_ automaticFixPrompt Nothing (AutomaticFix fixedTurnId)

applySessionChanges :: Text -> Bool -> Maybe Text -> ExceptT String IO ()
applySessionChanges sid enabled client = do
    session_ <- requireEditableSession sid
    hasRunner <- sessionHasActiveRunner session_
    when hasRunner $ Except.throwError "runner_active"
    liftIO $ saveSession session_{autoApply = enabled, autoApplyClient = client}
    applyAgentChanges ManualApply sid
    beginAutomaticFix sid Nothing

finalizeWithRetry :: AgentConfig -> AgentTurn -> Int -> IO (Either SomeException a) -> IO (Either SomeException a)
finalizeWithRetry cfg turn attempt runAttempt = do
    result <- runAttempt
    case result of
        Left ex
            | attempt < sessionFinalizationAttempts
            , isJust (fromException ex :: Maybe IOException) -> do
                let note =
                        "Session finalization attempt "
                            <> T.pack (show attempt)
                            <> " of "
                            <> T.pack (show sessionFinalizationAttempts)
                            <> " failed: "
                            <> T.pack (show ex)
                            <> "; retrying"
                void (try (appendLogLine cfg (turnLogPath turn) "system" note) :: IO (Either IOException ()))
                threadDelay (attempt * 1000000)
                finalizeWithRetry cfg turn (attempt + 1) runAttempt
        _ -> return result

summarizePaths :: [Text] -> Text
summarizePaths paths =
    let shown = take 10 paths
        remaining = length paths - length shown
        suffix =
            if remaining > 0
                then " (+" <> T.pack (show remaining) <> " more)"
                else ""
     in T.intercalate ", " shown <> suffix

heartbeatDelayMicros :: Int
heartbeatDelayMicros = 5 * 1000000

streamLoop :: AgentTurn -> Int -> TChan () -> IO (S.StepT IO BS.ByteString)
streamLoop turn offset signal = return $ S.Effect $ do
    heartbeatDue <- registerDelay heartbeatDelayMicros
    _ <-
        atomically $
            (Just <$> readTChan signal)
                `orElse` (readTVar heartbeatDue >>= \b -> if b then pure Nothing else retry)
    content <- fromMaybe "" <$> readTurnLogFile (turnLogPath turn)
    let contentLength = T.length content
        chunk = T.drop offset content
        newOffset = contentLength
    if not (T.null chunk)
        then
            return $
                S.Yield
                    (sseEventWithId (T.pack (show newOffset)) "chunk" (Aeson.encode (Aeson.object ["turnId" Aeson..= turnId turn, "chunk" Aeson..= chunk])))
                    (S.Effect (streamLoop turn newOffset signal))
        else do
            reloaded <- loadTurn =<< turnMetadataPath (turnSessionId turn) (turnId turn)
            let finalizationFailed = turnLogHasFinalizationFailure content
                done =
                    either
                        (const True)
                        (\savedTurn -> not (turnIsUnfinished savedTurn) || finalizationFailed)
                        reloaded
            if done
                then do
                    unregisterTurnSignal (turnLogPath turn)
                    return $
                        S.Yield
                            (sseEvent "done" (Aeson.encode (Aeson.object ["turnId" Aeson..= turnId turn])))
                            S.Stop
                else
                    return $
                        S.Yield
                            (sseEvent "heartbeat" (Aeson.encode (Aeson.object ["turnId" Aeson..= turnId turn])))
                            (S.Effect (streamLoop turn newOffset signal))
