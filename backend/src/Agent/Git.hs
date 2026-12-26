{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

module Agent.Git (
    AgentGitState (..),
    AgentSessionView (..),
    AgentUsage (..),
    createAgentSession,
    listAgentSessions,
    archiveAgentSession,
    purgeAgentSession,
    renameAgentSession,
    nameUnnamedAgentSession,
    loadAgentSessionView,
    sessionDisplayTitle,
    sessionHasActiveRunner,
    commitAgentTurnOutputs,
    attachAgentWorktreeToBranch,
    advanceCleanWorktreeToCommit,
    refreshSessionBase,
    refreshSessionBaseWithoutFetch,
    requireEditableSession,
    ApplyOrigin (..),
    applyAgentChanges,
    discardStaleApplyConflict,
    findReviewedSteps,
    finalizeApplyResolution,
    discardAgentSession,
    getAgentUsage,
    sweepStaleRunningSessions,
) where

import Agent.Policy (StepChange (..), StepChangeKind (..), appliedProjectId, appliedStepId, isAgentOutputPath, renderUpstreamAdvance)
import Agent.Session (
    AgentSession (..),
    AgentSessionSummary (AgentSessionSummary, lastTurnAt),
    AgentTurn (..),
    PreparedApply (..),
    applyChangesetPrompt,
    applyConflictsPending,
    discardChangesetPrompt,
    forgetSessionTurns,
    freshSessionLayout,
    inferTurnExitCode,
    latestUnfinishedTurn,
    listSessions,
    listTurns,
    listTurnsWithLogs,
    loadSessionById,
    newSessionId,
    newTurnId,
    normalizeSessionName,
    saveSession,
    saveTurn,
    sessionCompacting,
    sessionDir,
    touchSession,
    turnIsUnfinished,
    turnLogFilePath,
    turnLogHasFinalizationFailure,
 )
import Agent.TurnLog (createTurnLog)
import Certificates (checkRevision, evalProjectDefinitions)
import Config (Config (..), UserRepoConfig (..), loadConfig, resolveConfigPath)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (filterM, forM_, mfilter, unless, void, when, (<=<))
import Control.Monad.Except (ExceptT (..), catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (ToJSON, Value)
import qualified Data.ByteString as BS
import Data.Char (isControl)
import Data.List (intercalate, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime, getCurrentTime)
import DependencyRefs (decodeStepDefinitions, flakeStepDefinitionsExpression, rewriteDependencyRefs, stepRelocations, stripReferencePaths)
import EffectRunner (runAppEffects)
import FlakeInputs (ensureFlakeInputs)
import GHC.Generics (Generic)
import Handlers.Statuses (broadcastProjectStatus, broadcastStatusForStepProjects)
import Handlers.StepReview (readableStepReviews)
import ProjectFiles (stepDefinitionNix, stepFilePath)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getModificationTime, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import UserRepo (ReadRepoContext (..), fetchRepoStrict, runGitIn, runGitWithSshKey, runNixEvalJsonApplyInRepo, userRepoPath)
import StorageBus (headMoved)

data AgentGitState = AgentGitState
    { headCommit :: Text
    , commitLog :: Text
    , branchDiff :: Text
    , hasAgentCommits :: Bool
    }
    deriving (Show, Eq, Generic, ToJSON)

data AgentSessionView = AgentSessionView
    { session :: AgentSession
    , gitState :: AgentGitState
    , turns :: [AgentTurn]
    }
    deriving (Show, Eq, Generic, ToJSON)

data AgentUsage = AgentUsage
    { totalSessions :: Int
    , openSessions :: Int
    , runningSessions :: Int
    , appliedSessions :: Int
    , discardedSessions :: Int
    }
    deriving (Show, Eq, Generic, ToJSON)

createAgentSession :: ExceptT String IO Text
createAgentSession = do
    cfg <- liftIO $ resolveConfigPath >>= loadConfig
    let target = userRepoBranch (configUserRepo cfg)
        targetBranchName = T.unpack target
    fetchRepoStrict
    now <- liftIO getCurrentTime
    repoPath <- liftIO userRepoPath
    base <- stripOutput <$> runGitChecked repoPath ["rev-parse", targetBranchName]
    sid <- liftIO newSessionId
    (_, worktree, _) <- liftIO $ freshSessionLayout sid
    let agentBranchName = "agent/" <> T.unpack sid
    _ <- runGitChecked repoPath ["branch", agentBranchName, T.unpack base]
    _ <- runGitChecked repoPath ["worktree", "add", worktree, agentBranchName]
    _ <- runGitChecked worktree ["config", "user.email", "agent@invalid.local"]
    _ <- runGitChecked worktree ["config", "user.name", "agent"]
    let session_ =
            AgentSession
                { sessionId = sid
                , sessionName = Nothing
                , targetBranch = target
                , agentBranch = T.pack agentBranchName
                , baseCommit = base
                , worktreePath = worktree
                , status = "open"
                , preparedApply = Nothing
                , activeTurnId = Nothing
                , lastError = Nothing
                , createdAt = now
                , updatedAt = now
                , agentCurrentProjectId = Nothing
                , autoApply = True
                , autoApplyClient = Nothing
                }
    liftIO $ saveSession session_
    return sid

listAgentSessions :: ExceptT String IO [AgentSessionSummary]
listAgentSessions =
    fmap (sortOn (Down . lastTurnAt)) . mapM loadAgentSessionSummary . sortOn (Down . createdAt) =<< liftIO listSessions

loadAgentSessionSummary :: AgentSession -> ExceptT String IO AgentSessionSummary
loadAgentSessionSummary session_ = do
    turns_ <- liftIO $ sortOn turnStartedAtCompat <$> listTurns (sessionId session_)
    AgentSessionSummary (deriveSessionRuntime session_ turns_) (sessionDisplayTitle session_ turns_) (length turns_) (turnStartedAt <$> listToMaybe (reverse turns_))
        <$> sessionHasAgentCommits session_

sessionDisplayTitle :: AgentSession -> [AgentTurn] -> Text
sessionDisplayTitle session_ turns_ =
    fromMaybe "" $ (normalizeSessionName =<< sessionName session_) <|> promptTitle turns_

promptTitle :: [AgentTurn] -> Maybe Text
promptTitle =
    listToMaybe . mapMaybe (normalizeSessionName . turnPrompt)

sessionHasAgentCommits :: AgentSession -> ExceptT String IO Bool
sessionHasAgentCommits session_ = do
    usable <- liftIO $ isWorktreeCheckout worktree
    if usable
        then commitsBeyondBase =<< baseCommitReachable worktree (baseCommit session_)
        else return False
  where
    worktree = worktreePath session_
    commitsBeyondBase reachable
        | reachable = not . T.null . T.strip <$> runGitChecked worktree ["rev-list", "--max-count=1", commitRange session_]
        | otherwise = (/= baseCommit session_) . stripOutput <$> runGitChecked worktree ["rev-parse", "HEAD"]

loadAgentSessionView :: Text -> ExceptT String IO AgentSessionView
loadAgentSessionView sid = do
    session_ <- loadSessionOrThrow sid
    state <- collectGitState session_
    turns_ <- liftIO $ loadRepairedSessionTurns session_
    return $ AgentSessionView (deriveSessionRuntime session_ turns_) state turns_

renameAgentSession :: Text -> Text -> ExceptT String IO Text
renameAgentSession sid rawName = do
    session_ <- loadSessionOrThrow sid
    case normalizeSessionName rawName of
        Nothing -> throwError "empty_session_name"
        Just name -> do
            saveSessionUpdate session_{sessionName = Just name}
            return sid

nameUnnamedAgentSession :: Text -> Text -> ExceptT String IO ()
nameUnnamedAgentSession sid title = do
    session_ <- loadSessionOrThrow sid
    case (sessionName session_ >>= normalizeSessionName, normalizeSessionName title) of
        (Nothing, Just name) -> saveSessionUpdate session_{sessionName = Just name}
        _ -> return ()

commitAgentTurnOutputs :: AgentSession -> AgentTurn -> ExceptT String IO (Maybe Text, [Text])
commitAgentTurnOutputs session_ turn = do
    attached <- attachAgentWorktreeToBranch session_
    case attached of
        Nothing -> return (Nothing, [])
        Just _ -> do
            _ <- runGitChecked (worktreePath session_) ["reset", "-q", "--"]
            changedPaths <- changedWorktreePaths (worktreePath session_)
            let allowedPaths = filter isAgentOutputPath changedPaths
                skippedPaths = filter (not . isAgentOutputPath) changedPaths
            case allowedPaths of
                [] -> return (Nothing, skippedPaths)
                _ -> do
                    _ <- runGitChecked (worktreePath session_) (["add", "-A", "--"] ++ map T.unpack allowedPaths)
                    staged <- hasStagedChanges (worktreePath session_)
                    if not staged
                        then return (Nothing, skippedPaths)
                        else do
                            _ <- runGitChecked (worktreePath session_) ["commit", "-m", turnCommitSubject session_ turn, "-m", "Turn " ++ T.unpack (turnId turn)]
                            head_ <- stripOutput <$> runGitChecked (worktreePath session_) ["rev-parse", "HEAD"]
                            return (Just head_, skippedPaths)

attachAgentWorktreeToBranch :: AgentSession -> ExceptT String IO (Maybe Text)
attachAgentWorktreeToBranch session_ = do
    let worktree = worktreePath session_
        branchName = T.unpack (agentBranch session_)
    exists <- liftIO $ doesDirectoryExist worktree
    if not exists
        then return Nothing
        else do
            (branchCode, branchOutput, _) <- liftIO $ runGitIn worktree ["symbolic-ref", "--quiet", "--short", "HEAD"]
            currentHead <- stripOutput <$> runGitChecked worktree ["rev-parse", "HEAD"]
            if branchCode == ExitSuccess && T.strip (T.pack branchOutput) == agentBranch session_
                then return (Just currentHead)
                else do
                    _ <- runGitChecked worktree ["checkout", "-B", branchName]
                    attachedHead <- stripOutput <$> runGitChecked worktree ["rev-parse", "HEAD"]
                    return (Just attachedHead)

advanceCleanWorktreeToCommit :: AgentSession -> Text -> Text -> ExceptT String IO Bool
advanceCleanWorktreeToCommit session_ expectedHead targetCommit = do
    let worktree = worktreePath session_
    worktreeHead <- stripOutput <$> runGitChecked worktree ["rev-parse", "HEAD"]
    branchHead <- stripOutput <$> runGitChecked worktree ["rev-parse", T.unpack (agentBranch session_)]
    unmerged <- worktreeUnmergedPaths worktree
    dirty <- changedWorktreePaths worktree
    staged <- hasStagedChanges worktree
    if worktreeHead == branchHead && worktreeHead == expectedHead && null unmerged && null dirty && not staged
        then do
            resetWorktree worktree targetCommit
            return True
        else return False

commitSubjectMaxLength :: Int
commitSubjectMaxLength = 72

turnCommitSubject :: AgentSession -> AgentTurn -> String
turnCommitSubject session_ turn =
    agentCommitSubject "Agent" session_ (Just (turnPrompt turn))

applyCommitSubject :: AgentSession -> String
applyCommitSubject session_ =
    agentCommitSubject "Apply" session_ (sessionName session_)

agentCommitSubject :: Text -> AgentSession -> Maybe Text -> String
agentCommitSubject kind session_ rawSummary =
    T.unpack $ maybe base withSummary (rawSummary >>= normalizeCommitSummary)
  where
    base = kind <> " " <> sessionId session_
    prefix = base <> ": "
    withSummary summary =
        prefix <> truncateCommitSummary (commitSubjectMaxLength - T.length prefix) summary

normalizeCommitSummary :: Text -> Maybe Text
normalizeCommitSummary =
    normalizeSessionName . T.map (\char -> if isControl char then ' ' else char)

truncateCommitSummary :: Int -> Text -> Text
truncateCommitSummary available summary
    | T.length summary <= available = summary
    | available <= 1 = T.take (max 0 available) "…"
    | otherwise =
        let window = T.take available summary
            (wholeWords, _) = T.breakOnEnd " " window
            shortened =
                if T.null wholeWords
                    then T.take (available - 1) summary
                    else T.stripEnd wholeWords
         in shortened <> "…"

refreshSessionBase :: AgentSession -> ExceptT String IO (AgentSession, [Text], Maybe Text)
refreshSessionBase = refreshSessionBaseWithFetch fetchRepoStrict

refreshSessionBaseWithoutFetch :: AgentSession -> ExceptT String IO (AgentSession, [Text], Maybe Text)
refreshSessionBaseWithoutFetch = refreshSessionBaseWithFetch (pure ())

refreshSessionBaseWithFetch :: ExceptT String IO () -> AgentSession -> ExceptT String IO (AgentSession, [Text], Maybe Text)
refreshSessionBaseWithFetch fetchLatest session_ = do
    fetchNotes <-
        (fetchLatest >> pure [])
            `catchError` \err ->
                pure ["Warning: could not fetch latest repo state: " <> T.pack err]
    repoPath <- liftIO userRepoPath
    latest <- stripOutput <$> runGitChecked repoPath ["rev-parse", T.unpack (targetBranch session_)]
    liftIO $ ensureFlakeInputs repoPath (T.unpack latest)
    worktreeExists <- liftIO $ doesDirectoryExist (worktreePath session_)
    if latest == baseCommit session_ || not worktreeExists
        then return (session_, fetchNotes, Nothing)
        else do
            (updated, syncNote) <- syncWorktreeToTarget session_ latest
            context <- upstreamAdvanceContext session_ repoPath (baseCommit session_) latest (baseCommit updated == latest)
            return (updated, fetchNotes ++ [syncNote], Just context)

upstreamAdvanceContext :: AgentSession -> FilePath -> Text -> Text -> Bool -> ExceptT String IO Text
upstreamAdvanceContext session_ repoPath fromCommit toCommit worktreeUpdated = do
    changes <- upstreamStepChanges repoPath fromCommit toCommit
    highest <- highestStepId repoPath toCommit
    return $ renderUpstreamAdvance (targetBranch session_) (shortCommit fromCommit) (shortCommit toCommit) worktreeUpdated highest changes

upstreamStepChanges :: FilePath -> Text -> Text -> ExceptT String IO [StepChange]
upstreamStepChanges repoPath fromCommit toCommit = do
    listing <- runGitChecked repoPath ["diff", "--name-status", "--no-renames", T.unpack fromCommit, T.unpack toCommit, "--", "steps"]
    catMaybes <$> mapM change (T.lines listing)
  where
    change line =
        case T.splitOn "\t" line of
            [changeCode, path]
                | Just stepId <- appliedStepId path
                , Just kind <- changeKind changeCode -> do
                    contents <- commitFileContents repoPath (if kind == StepDisappeared then fromCommit else toCommit) path
                    return $ Just $ StepChange stepId kind (stepStringField "name" contents) (stepStringField "type" contents)
            _ -> return Nothing
    changeKind "A" = Just StepAppeared
    changeKind "M" = Just StepChanged
    changeKind "D" = Just StepDisappeared
    changeKind _ = Nothing

commitFileContents :: FilePath -> Text -> Text -> ExceptT String IO Text
commitFileContents repoPath commit path = do
    (code, stdout, _) <- liftIO $ runGitIn repoPath ["show", T.unpack commit <> ":" <> T.unpack path]
    return $ case code of
        ExitSuccess -> T.pack stdout
        ExitFailure _ -> ""

stepStringField :: Text -> Text -> Text
stepStringField key contents =
    fromMaybe "" $
        listToMaybe
            [ T.takeWhile (/= '"') value
            | line <- T.lines contents
            , Just value <- [T.stripPrefix (key <> " = \"") (T.stripStart line)]
            ]

highestStepId :: FilePath -> Text -> ExceptT String IO Int
highestStepId repoPath commit = do
    listing <- runGitChecked repoPath ["ls-tree", "-r", "--name-only", T.unpack commit, "--", "steps"]
    return $ maximum (0 : mapMaybe (appliedStepId . T.strip) (T.lines listing))

syncWorktreeToTarget :: AgentSession -> Text -> ExceptT String IO (AgentSession, Text)
syncWorktreeToTarget session_ latest = do
    head_ <- stripOutput <$> runGitChecked (worktreePath session_) ["rev-parse", "HEAD"]
    if head_ == baseCommit session_
        then do
            _ <- runGitChecked (worktreePath session_) ["clean", "-fd"]
            _ <- runGitChecked (worktreePath session_) ["reset", "--hard", T.unpack latest]
            advanceBase $ "Updated session to latest `" <> targetBranch session_ <> "` state (" <> shortCommit latest <> ")"
        else do
            mergeResult <-
                liftIO $
                    runGitIn
                        (worktreePath session_)
                        ["merge", "-m", "Merge latest " ++ T.unpack (targetBranch session_) ++ " into agent session", T.unpack latest]
            case mergeResult of
                (ExitSuccess, _, _) ->
                    advanceBase $ "Merged latest `" <> targetBranch session_ <> "` state (" <> shortCommit latest <> ") into session"
                (ExitFailure _, mergeOut, mergeErr) -> do
                    _ <- liftIO $ runGitIn (worktreePath session_) ["merge", "--abort"]
                    return
                        ( session_
                        , "Warning: could not merge latest `"
                            <> targetBranch session_
                            <> "` ("
                            <> shortCommit latest
                            <> ") into session; continuing from "
                            <> shortCommit (baseCommit session_)
                            <> "."
                            <> T.pack (formatGitOutput mergeOut mergeErr)
                        )
  where
    advanceBase note = do
        let refreshed = session_{baseCommit = latest}
        saveSessionUpdate refreshed
        return (refreshed, note)

data ApplyOrigin = AutomaticApply (Text -> IO ()) (Maybe Text) | ManualApply

applyAgentChanges :: ApplyOrigin -> Text -> ExceptT String IO ()
applyAgentChanges origin sid =
    applyPendingChanges origin sid `catchError` \err -> do
        session_ <- loadSessionOrThrow sid
        saveSessionUpdate session_{lastError = Just (T.pack err)}
        throwError err

applyPendingChanges :: ApplyOrigin -> Text -> ExceptT String IO ()
applyPendingChanges origin sid = do
    session_ <- requireEditableSession sid
    _ <- attachAgentWorktreeToBranch session_
    branchState <- collectGitState session_
    when (hasAgentCommits branchState) $ do
        unless (T.null (T.strip (branchDiff branchState))) $ liftIO $ announce origin (branchDiff branchState)
        fetchRepoStrict
        repoPath <- liftIO userRepoPath
        targetHead_ <- stripOutput <$> runGitChecked repoPath ["rev-parse", T.unpack (targetBranch session_)]
        dropped <- dropReviewedStepChanges repoPath targetHead_ session_
        agentHead_ <- stripOutput <$> runGitChecked repoPath ["rev-parse", T.unpack (agentBranch session_)]
        current <- maybe (return False) (candidateCurrent targetHead_ agentHead_) (preparedApply session_)
        prepared <-
            if current
                then return (preparedApply session_)
                else mergeCandidate repoPath session_ origin targetHead_ agentHead_
        when (isNothing prepared && not (null dropped)) $
            appendLifecycleTurn sid discardChangesetPrompt (droppedStepsNote dropped <> " No changes were applied to `" <> targetBranch session_ <> "`.") (branchDiff branchState)
        mapM_ (pushCandidate repoPath session_ origin dropped) (mfilter (not . applyConflictsPending) prepared)

announce :: ApplyOrigin -> Text -> IO ()
announce (AutomaticApply announceDiff _) = announceDiff
announce ManualApply = const (return ())

appliedVerb :: ApplyOrigin -> Text
appliedVerb (AutomaticApply _ _) = "Auto-applied"
appliedVerb ManualApply = "Applied"

remainingError :: ApplyOrigin -> Maybe Text
remainingError (AutomaticApply _ turnWarning) = turnWarning
remainingError ManualApply = Nothing

candidateCurrent :: Text -> Text -> PreparedApply -> ExceptT String IO Bool
candidateCurrent targetHead_ agentHead_ candidate
    | targetHead candidate /= targetHead_ || agentHead candidate /= agentHead_ = return False
    | otherwise = do
        worktreeExists <- liftIO $ doesDirectoryExist (candidateWorktree candidate)
        if not worktreeExists
            then return False
            else
                if applyConflictsPending candidate
                    then return True
                    else (== candidateHead candidate) . stripOutput <$> runGitChecked (candidateWorktree candidate) ["rev-parse", "HEAD"]

mergeCandidate :: FilePath -> AgentSession -> ApplyOrigin -> Text -> Text -> ExceptT String IO (Maybe PreparedApply)
mergeCandidate repoPath session_ origin targetHead_ agentHead_ = do
    sessionRoot <- liftIO $ sessionDir (sessionId session_)
    let applyWorktree = sessionRoot </> "apply-worktree"
        candidate = PreparedApply{targetHead = targetHead_, agentHead = agentHead_, candidateHead = "", candidateWorktree = applyWorktree}
    liftIO $ removeWorktreeIfExists repoPath applyWorktree
    _ <- runGitChecked repoPath ["worktree", "add", "--detach", applyWorktree, T.unpack targetHead_]
    _ <- runGitChecked applyWorktree ["config", "user.email", "agent@invalid.local"]
    _ <- runGitChecked applyWorktree ["config", "user.name", "agent"]
    mergeResult <- liftIO $ runGitIn applyWorktree ["merge", "--squash", T.unpack (agentBranch session_)]
    case mergeResult of
        (ExitFailure _, mergeOut, mergeErr) -> do
            conflictSummary <- collectConflictSummary applyWorktree mergeOut mergeErr
            saveSessionUpdate session_{status = "prepare_conflict", preparedApply = Just candidate, lastError = Just conflictSummary}
            return (Just candidate)
        (ExitSuccess, _, _) -> do
            staged <- hasStagedChanges applyWorktree
            if staged
                then do
                    _ <- runGitChecked applyWorktree ["commit", "-m", applyCommitSubject session_]
                    candidateHead_ <- stripOutput <$> runGitChecked applyWorktree ["rev-parse", "HEAD"]
                    let committed = candidate{candidateHead = candidateHead_}
                    saveSessionUpdate session_{status = "open", preparedApply = Just committed, lastError = Nothing}
                    return (Just committed)
                else do
                    liftIO $ removeWorktreeIfExists repoPath applyWorktree
                    advanced <- advanceCleanWorktreeToCommit session_ agentHead_ targetHead_
                    if advanced
                        then do
                            saveSessionUpdate session_{status = "open", baseCommit = targetHead_, preparedApply = Nothing, lastError = remainingError origin}
                            return Nothing
                        else do
                            throwError "The agent worktree has uncommitted or diverged changes; refusing to discard them while applying. Commit or discard those changes first."

verifyCandidate :: FilePath -> PreparedApply -> [Int] -> IO (Either String ())
verifyCandidate repoPath candidate changedSteps =
    runAppEffects $ runExceptT $ checkRevision (atCommit (targetHead candidate)) (atCommit (candidateHead candidate)) changedSteps
  where
    atCommit commit = ReadRepoContext repoPath (T.unpack commit)

rejectCandidate :: FilePath -> AgentSession -> PreparedApply -> String -> ExceptT String IO ()
rejectCandidate repoPath session_ candidate failures = do
    liftIO $ do
        putStrLn $
            "Agent apply refused for session "
                ++ T.unpack (sessionId session_)
                ++ ": changeset "
                ++ T.unpack (shortCommit (candidateHead candidate))
                ++ " onto "
                ++ T.unpack (targetBranch session_)
                ++ " at "
                ++ T.unpack (shortCommit (targetHead candidate))
                ++ ": "
                ++ intercalate "; " (lines failures)
        removeWorktreeIfExists repoPath (candidateWorktree candidate)
    saveSessionUpdate session_{status = "evaluation_failed", preparedApply = Nothing, lastError = Just (T.pack failures)}

discardStaleApplyConflict :: AgentSession -> ExceptT String IO AgentSession
discardStaleApplyConflict session_ =
    case preparedApply session_ of
        Just candidate
            | applyConflictsPending candidate -> do
                repoPath <- liftIO userRepoPath
                worktreeExists <- liftIO $ doesDirectoryExist (candidateWorktree candidate)
                currentAgentHead <- stripOutput <$> runGitChecked repoPath ["rev-parse", T.unpack (agentBranch session_)]
                if worktreeExists && currentAgentHead == agentHead candidate
                    then return session_
                    else do
                        liftIO $ removeWorktreeIfExists repoPath (candidateWorktree candidate)
                        return session_{status = "open", preparedApply = Nothing}
        _ -> return session_

finalizeApplyResolution :: AgentSession -> ExceptT String IO (AgentSession, Maybe Text)
finalizeApplyResolution session_ = do
    current <- discardStaleApplyConflict session_
    case preparedApply current of
        Just candidate
            | applyConflictsPending candidate -> do
                let applyWorktree = candidateWorktree candidate
                unmerged <- worktreeUnmergedPaths applyWorktree
                markers <- liftIO $ filterM (fileHasConflictMarkers applyWorktree) unmerged
                if not (null markers)
                    then do
                        conflictSummary <- collectConflictSummary applyWorktree "" ""
                        return (current{status = "prepare_conflict", lastError = Just conflictSummary}, Nothing)
                    else do
                        edited <- filter isAgentOutputPath <$> changedWorktreePaths applyWorktree
                        let resolvedPaths = nub (unmerged ++ edited)
                        unless (null resolvedPaths) $
                            void $
                                runGitChecked applyWorktree (["add", "-A", "--"] ++ map T.unpack resolvedPaths)
                        staged <- hasStagedChanges applyWorktree
                        when staged $
                            void $
                                runGitChecked applyWorktree ["commit", "-m", applyCommitSubject current]
                        candidateHead_ <- stripOutput <$> runGitChecked applyWorktree ["rev-parse", "HEAD"]
                        return
                            ( current{status = "open", preparedApply = Just candidate{candidateHead = candidateHead_}}
                            , Just candidateHead_
                            )
        _ -> return (current, Nothing)

worktreeUnmergedPaths :: FilePath -> ExceptT String IO [Text]
worktreeUnmergedPaths worktree = do
    output <- runGitChecked worktree ["diff", "--name-only", "--diff-filter=U"]
    return $ nub $ filter (not . T.null) $ T.lines output

fileHasConflictMarkers :: FilePath -> Text -> IO Bool
fileHasConflictMarkers worktree path = do
    let fullPath = worktree </> T.unpack path
    exists <- doesFileExist fullPath
    if not exists
        then return False
        else do
            content <- BS.readFile fullPath
            return $ any (`BS.isInfixOf` content) conflictMarkerBytes
  where
    conflictMarkerBytes = ["<<<<<<<", "=======", ">>>>>>>"] :: [BS.ByteString]

pushCandidate :: FilePath -> AgentSession -> ApplyOrigin -> [Int] -> PreparedApply -> ExceptT String IO ()
pushCandidate repoPath session_ origin dropped candidate = do
    rewritten <- rewriteRelocatedReviewedSteps repoPath candidate
    let changesetRange = T.unpack (targetHead candidate) ++ ".." ++ T.unpack (candidateHead rewritten)
        candidateSha = T.unpack (candidateHead rewritten)
        branchName = T.unpack (targetBranch session_)
    changedPaths <- T.lines <$> runGitChecked repoPath ["diff", "--name-only", "--no-renames", changesetRange]
    let stepIds = nub (mapMaybe appliedStepId changedPaths)
    reviewed <- reviewedSteps repoPath (targetHead rewritten) stepIds
    tolerated <- pathOnlyReviewedChanges repoPath rewritten reviewed
    verdict <-
        if tolerated
            then liftIO $ verifyCandidate repoPath rewritten stepIds
            else return (Left (reviewedStepsError reviewed))
    case verdict of
        Left failures -> rejectCandidate repoPath session_ rewritten failures
        Right () -> do
            cfg <- liftIO $ resolveConfigPath >>= loadConfig
            changesetDiff <- runGitChecked repoPath ["diff", changesetRange]
            pushResult <- liftIO $ runGitWithSshKey (userRepoKeyfile (configUserRepo cfg)) (candidateWorktree rewritten) ["push", "origin", candidateSha ++ ":" ++ branchName]
            case pushResult of
                (ExitFailure code, stdout, stderr) ->
                    throwError $ "git push failed with exit code " ++ show code ++ formatGitOutput stdout stderr
                (ExitSuccess, _, _) -> do
                    _ <- runGitChecked repoPath ["update-ref", "refs/heads/" ++ branchName, candidateSha]
                    liftIO headMoved
                    resetWorktree (worktreePath session_) (candidateHead rewritten)
                    liftIO $ removeWorktreeIfExists repoPath (candidateWorktree rewritten)
                    liftIO $ void $ forkIO $ broadcastAppliedStatuses (candidateHead rewritten) (nub (mapMaybe appliedProjectId changedPaths)) stepIds
                    appendLifecycleTurn
                        (sessionId session_)
                        applyChangesetPrompt
                        (T.unwords ((appliedVerb origin <> " to `" <> targetBranch session_ <> "` at " <> shortCommit (candidateHead rewritten) <> ".") : [droppedStepsNote dropped | not (null dropped)]))
                        changesetDiff
                    saveSessionUpdate
                        session_
                            { status = "open"
                            , baseCommit = candidateHead rewritten
                            , preparedApply = Nothing
                            , lastError = remainingError origin
                            }

rewriteRelocatedReviewedSteps :: FilePath -> PreparedApply -> ExceptT String IO PreparedApply
rewriteRelocatedReviewedSteps repoPath candidate = do
    changedPaths <- T.lines <$> runGitChecked repoPath ["diff", "--name-only", "--no-renames", range]
    if not (any isProjectFile changedPaths)
        then return candidate
        else do
            before <- projectTreeAt (targetHead candidate)
            after <- projectTreeAt (candidateHead candidate)
            let relocations = stepRelocations before after
            if Map.null relocations
                then return candidate
                else do
                    reviewed <- allReviewedSteps repoPath (targetHead candidate)
                    if null reviewed
                        then return candidate
                        else do
                            definitions <- evaluatedStepDefinitions (ReadRepoContext repoPath (T.unpack (candidateHead candidate))) reviewed
                            let rewritten =
                                    [ (stepId, rewrittenDefinition)
                                    | (stepId, Just definition) <- Map.toList definitions
                                    , (True, rewrittenDefinition) <- [rewriteDependencyRefs relocations definition]
                                    ]
                            if null rewritten
                                then return candidate
                                else do
                                    forM_ rewritten $ \(stepId, definition) -> do
                                        nixText <- either throwError pure (stepDefinitionNix definition)
                                        liftIO $ TIO.writeFile (stepFilePath (candidateWorktree candidate) stepId) (nixText <> "\n")
                                    _ <- runGitChecked (candidateWorktree candidate) (["add", "--"] ++ [T.unpack ("steps/" <> T.pack (show stepId) <> ".nix") | (stepId, _) <- rewritten])
                                    _ <- runGitChecked (candidateWorktree candidate) ["commit", "--amend", "--no-edit"]
                                    amendedHead <- stripOutput <$> runGitChecked (candidateWorktree candidate) ["rev-parse", "HEAD"]
                                    return candidate{candidateHead = amendedHead}
  where
    range = T.unpack (targetHead candidate) ++ ".." ++ T.unpack (candidateHead candidate)
    isProjectFile path = "projects/" `T.isPrefixOf` path && ".nix" `T.isSuffixOf` path

projectTreeAt :: Text -> ExceptT String IO Value
projectTreeAt commit = do
    repoPath <- liftIO userRepoPath
    evaluation <- ExceptT (runAppEffects (runExceptT (evalProjectDefinitions (ReadRepoContext repoPath (T.unpack commit)))))
    return evaluation

evaluatedStepDefinitions :: ReadRepoContext -> [Int] -> ExceptT String IO (Map.Map Int (Maybe Value))
evaluatedStepDefinitions ctx stepIds = do
    output <- ExceptT (runAppEffects (runExceptT (runNixEvalJsonApplyInRepo ctx (flakeStepDefinitionsExpression stepIds) "")))
    either throwError return (decodeStepDefinitions output)

allReviewedSteps :: FilePath -> Text -> ExceptT String IO [Int]
allReviewedSteps repoPath target = do
    (_, matches, _) <- liftIO $ runGitIn repoPath ["grep", "-l", "-F", "reviewedRevision", T.unpack target, "--", "steps"]
    reviewedSteps repoPath target (mapMaybe (appliedStepId <=< T.stripPrefix (target <> ":")) (T.lines (T.pack matches)))

pathOnlyReviewedChanges :: FilePath -> PreparedApply -> [Int] -> ExceptT String IO Bool
pathOnlyReviewedChanges _ _ [] = return True
pathOnlyReviewedChanges repoPath candidate reviewed = do
    targetDefinitions <- evaluatedStepDefinitions (ReadRepoContext repoPath (T.unpack (targetHead candidate))) reviewed
    candidateDefinitions <- evaluatedStepDefinitions (ReadRepoContext repoPath (T.unpack (candidateHead candidate))) reviewed
    let unchanged stepId = normalize (Map.lookup stepId targetDefinitions) == normalize (Map.lookup stepId candidateDefinitions)
        normalize = fmap (fmap stripReferencePaths)
    return (all unchanged reviewed)

reviewedStepsError :: [Int] -> String
reviewedStepsError stepIds = "Reviewed steps cannot be changed: " ++ stepList stepIds ++ "."

droppedStepsNote :: [Int] -> Text
droppedStepsNote stepIds = "Changes to reviewed steps were left out: " <> T.pack (stepList stepIds) <> "."

stepList :: [Int] -> String
stepList = intercalate ", " . map (("step " ++) . show)

reviewedSteps :: FilePath -> Text -> [Int] -> ExceptT String IO [Int]
reviewedSteps repoPath commit stepIds =
    Map.keys . Map.filter isJust <$> ExceptT (runAppEffects (runExceptT (readableStepReviews (ReadRepoContext repoPath (T.unpack commit)) stepIds)))

findReviewedSteps :: AgentSession -> ExceptT String IO [Int]
findReviewedSteps session_ = do
    repoPath <- liftIO userRepoPath
    target <- stripOutput <$> runGitChecked repoPath ["rev-parse", T.unpack (targetBranch session_)]
    (_, matches, _) <- liftIO $ runGitIn repoPath ["grep", "-l", "-F", "reviewedRevision", T.unpack target, "--", "steps"]
    reviewedSteps repoPath target (mapMaybe (appliedStepId <=< T.stripPrefix (target <> ":")) (T.lines (T.pack matches)))

dropReviewedStepChanges :: FilePath -> Text -> AgentSession -> ExceptT String IO [Int]
dropReviewedStepChanges repoPath target session_ = do
    changed <- T.lines <$> runGitChecked worktree ["diff", "--name-only", "--no-renames", base, "HEAD"]
    reviewed <- reviewedSteps repoPath target (nub (mapMaybe appliedStepId changed))
    unless (null reviewed) $ do
        _ <- runGitChecked worktree (["restore", "--source", base, "--staged", "--worktree", "--"] ++ [T.unpack path | path <- changed, maybe False (`elem` reviewed) (appliedStepId path)])
        void $ runGitChecked worktree ["commit", "-m", agentCommitSubject "Agent" session_ (Just "Leave out changes to reviewed steps")]
    pure reviewed
  where
    worktree = worktreePath session_
    base = T.unpack (baseCommit session_)

resetWorktree :: FilePath -> Text -> ExceptT String IO ()
resetWorktree worktree commit =
    mapM_ (runGitChecked worktree) [["clean", "-fd"], ["reset", "--hard", T.unpack commit], ["clean", "-fd"]]

discardAgentSession :: Text -> ExceptT String IO ()
discardAgentSession sid = do
    session_ <- requireEditableSession sid
    hasRunner <- sessionHasActiveRunner session_
    when hasRunner $ throwError "runner_active"
    branchState <- collectGitState session_
    repoPath <- liftIO userRepoPath
    latest <- stripOutput <$> runGitChecked repoPath ["rev-parse", T.unpack (targetBranch session_)]
    resetWorktree (worktreePath session_) latest
    case preparedApply session_ of
        Nothing -> return ()
        Just candidate -> liftIO $ removeWorktreeIfExists repoPath (candidateWorktree candidate)
    when (hasAgentCommits branchState) $
        appendLifecycleTurn
            sid
            discardChangesetPrompt
            ("Discarded. No changes were applied to `" <> targetBranch session_ <> "`.")
            (branchDiff branchState)
    saveSessionUpdate session_{status = "open", baseCommit = latest, activeTurnId = Nothing, preparedApply = Nothing, lastError = Nothing}
    return ()

appendLifecycleTurn :: Text -> Text -> Text -> Text -> ExceptT String IO ()
appendLifecycleTurn sid prompt body changesetDiff = do
    tid <- liftIO newTurnId
    logPath <- liftIO $ turnLogFilePath sid tid
    now <- liftIO getCurrentTime
    let turn =
            AgentTurn
                { turnId = tid
                , turnSessionId = sid
                , turnPrompt = prompt
                , turnImages = []
                , turnAreaCaptures = []
                , turnAutomatic = False
                , turnStatus = "succeeded"
                , turnExitCode = Just 0
                , turnStartedAt = now
                , turnFinishedAt = Just now
                , turnLogPath = logPath
                , turnLog = ""
                }
    liftIO $ createDirectoryIfMissing True (takeDirectory logPath)
    liftIO $ createTurnLog logPath (renderLifecycleLog body changesetDiff)
    liftIO $ saveTurn turn

renderLifecycleLog :: Text -> Text -> Text
renderLifecycleLog body changesetDiff =
    T.unlines $ ["[stdout] " <> body, "[system] changeset-diff"] ++ T.lines changesetDiff

archiveAgentSession :: Text -> ExceptT String IO ()
archiveAgentSession sid = do
    session_ <- loadSessionOrThrow sid
    hasRunner <- sessionHasActiveRunner session_
    when hasRunner $ throwError "runner_active"
    saveSessionUpdate session_{status = "archived", activeTurnId = Nothing}
    return ()

purgeAgentSession :: Text -> ExceptT String IO ()
purgeAgentSession sid = do
    session_ <- loadSessionOrThrow sid
    hasRunner <- sessionHasActiveRunner session_
    when hasRunner $ throwError "runner_active"
    repoPath <- liftIO userRepoPath
    liftIO $ removeWorktreeIfExists repoPath (worktreePath session_)
    case preparedApply session_ of
        Nothing -> return ()
        Just candidate -> liftIO $ removeWorktreeIfExists repoPath (candidateWorktree candidate)
    _ <- liftIO $ runGitIn repoPath ["branch", "-D", T.unpack (agentBranch session_)]
    sessionRoot <- liftIO $ sessionDir sid
    liftIO $ removePathForcibly sessionRoot
    liftIO $ forgetSessionTurns sid

getAgentUsage :: IO AgentUsage
getAgentUsage = do
    sessions <- listSessions
    viewSessions <- mapM deriveUsageSession sessions
    let countStatus st = length $ filter ((== st) . status) viewSessions
    return
        AgentUsage
            { totalSessions = length viewSessions
            , openSessions = countStatus "open"
            , runningSessions = countStatus "running"
            , appliedSessions = countStatus "applied"
            , discardedSessions = countStatus "discarded"
            }
  where
    deriveUsageSession session_ = do
        turns_ <- loadRepairedSessionTurns session_
        return $ deriveSessionRuntime session_ turns_

collectGitState :: AgentSession -> ExceptT String IO AgentGitState
collectGitState session_ = do
    usable <- liftIO $ isWorktreeCheckout (worktreePath session_)
    if not usable
        then
            return
                AgentGitState
                    { headCommit = ""
                    , commitLog = ""
                    , branchDiff = ""
                    , hasAgentCommits = False
                    }
        else do
            head_ <- stripOutput <$> runGitChecked (worktreePath session_) ["rev-parse", "HEAD"]
            baseReachable <- baseCommitReachable (worktreePath session_) (baseCommit session_)
            (log_, diff_, hasCommits) <-
                if baseReachable
                    then do
                        l <- runGitChecked (worktreePath session_) ["log", "--oneline", commitRange session_]
                        d <- runGitChecked (worktreePath session_) ["diff", commitRange session_]
                        return (l, d, not (T.null (T.strip l)))
                    else
                        return
                            ( "(base commit " <> baseCommit session_ <> " is no longer reachable; cannot compute branch diff)"
                            , ""
                            , head_ /= baseCommit session_
                            )
            return
                AgentGitState
                    { headCommit = head_
                    , commitLog = log_
                    , branchDiff = diff_
                    , hasAgentCommits = hasCommits
                    }


commitRange :: AgentSession -> String
commitRange =
    (++ "..HEAD") . T.unpack . baseCommit


isWorktreeCheckout :: FilePath -> IO Bool
isWorktreeCheckout path = do
    (exitCode, out, _) <- runGitIn path ["rev-parse", "--is-inside-work-tree"]
    return $ exitCode == ExitSuccess && T.strip (T.pack out) == "true"


baseCommitReachable :: FilePath -> Text -> ExceptT String IO Bool
baseCommitReachable worktree base = ExceptT $ do
    (code, _, _) <- runGitIn worktree ["cat-file", "-e", T.unpack base <> "^{commit}"]
    return $ case code of
        ExitSuccess -> Right True
        ExitFailure _ -> Right False

changedWorktreePaths :: FilePath -> ExceptT String IO [Text]
changedWorktreePaths worktree = do
    output <- runGitChecked worktree ["ls-files", "--modified", "--deleted", "--others", "--exclude-standard", "-z"]
    return $ nub $ filter (not . T.null) $ T.splitOn "\0" output

hasStagedChanges :: FilePath -> ExceptT String IO Bool
hasStagedChanges worktree = ExceptT $ do
    (exitCode, stdout, stderr) <- runGitIn worktree ["diff", "--cached", "--quiet", "--exit-code"]
    return $ case exitCode of
        ExitSuccess -> Right False
        ExitFailure 1 -> Right True
        ExitFailure code -> Left $ "git diff --cached --quiet --exit-code failed with exit code " ++ show code ++ formatGitOutput stdout stderr

broadcastAppliedStatuses :: Text -> [Int] -> [Int] -> IO ()
broadcastAppliedStatuses commit projectIds stepIds = do
    mapM_ (\pid -> runAppEffects $ broadcastProjectStatus pid commit Nothing) projectIds
    mapM_ (\sid -> runAppEffects $ broadcastStatusForStepProjects sid commit Nothing) stepIds

sessionHasActiveRunner :: AgentSession -> ExceptT String IO Bool
sessionHasActiveRunner session_ = do
    turns_ <- liftIO $ loadRepairedSessionTurns session_
    compacting <- liftIO $ sessionCompacting (sessionId session_)
    return $ compacting || isJust (latestUnfinishedTurn turns_)

requireEditableSession :: Text -> ExceptT String IO AgentSession
requireEditableSession sid = do
    session_ <- loadSessionOrThrow sid
    when (status session_ == "applied") $ throwError "session_applied"
    when (status session_ == "discarded") $ throwError "session_discarded"
    when (status session_ == "archived") $ throwError "session_archived"
    return session_

loadSessionOrThrow :: Text -> ExceptT String IO AgentSession
loadSessionOrThrow sid = ExceptT $ loadSessionById sid

saveSessionUpdate :: AgentSession -> ExceptT String IO ()
saveSessionUpdate session_ = do
    touched <- liftIO $ touchSession session_
    liftIO $ saveSession touched

loadRepairedSessionTurns :: AgentSession -> IO [AgentTurn]
loadRepairedSessionTurns session_ = do
    loadedTurns <- sortOn turnStartedAtCompat <$> listTurnsWithLogs (sessionId session_)
    mapM (repairLoggedTerminalTurn session_) loadedTurns

deriveSessionRuntime :: AgentSession -> [AgentTurn] -> AgentSession
deriveSessionRuntime session_ turns_ =
    let baseSession =
            session_
                { status =
                    if status session_ == "running"
                        then "open"
                        else status session_
                , activeTurnId = Nothing
                }
     in case latestUnfinishedTurn turns_ of
            Just turn
                | sessionAllowsRunner baseSession ->
                    baseSession{status = "running", activeTurnId = Just (turnId turn)}
            _ -> baseSession

sessionAllowsRunner :: AgentSession -> Bool
sessionAllowsRunner session_ =
    status session_ `notElem` ["applied", "discarded", "archived"]

repairLoggedTerminalTurn :: AgentSession -> AgentTurn -> IO AgentTurn
repairLoggedTerminalTurn session_ turn
    | not (turnIsUnfinished turn) = return turn
    | not (turnLogHasFinalizationFailure (turnLog turn)) = return turn
    | otherwise =
        case inferTurnExitCode (turnLog turn) of
            Nothing -> markTurnInterrupted session_ turn
            Just exitCode -> finalizeTurnWithExitCode session_ turn exitCode

markTurnInterrupted :: AgentSession -> AgentTurn -> IO AgentTurn
markTurnInterrupted session_ turn = do
    finishedAt <- turnTerminalTime session_ turn
    let interrupted =
            turn
                { turnStatus = "interrupted"
                , turnExitCode = Nothing
                , turnFinishedAt = Just finishedAt
                }
    saveTurnBestEffort interrupted
    return interrupted

finalizeTurnWithExitCode :: AgentSession -> AgentTurn -> Int -> IO AgentTurn
finalizeTurnWithExitCode session_ turn exitCode = do
    finishedAt <- turnTerminalTime session_ turn
    let finalStatus =
            if exitCode == 0
                then "succeeded"
                else "failed"
        repaired =
            turn
                { turnStatus = finalStatus
                , turnExitCode = Just exitCode
                , turnFinishedAt = Just finishedAt
                }
    saveTurnBestEffort repaired
    return repaired

saveTurnBestEffort :: AgentTurn -> IO ()
saveTurnBestEffort turn =
    void (try (saveTurn turn) :: IO (Either IOException ()))

collectConflictSummary :: FilePath -> String -> String -> ExceptT String IO Text
collectConflictSummary worktree mergeOut mergeErr = do
    statusOut <- runGitChecked worktree ["status", "--porcelain"]
    return $ T.pack mergeErr <> T.pack mergeOut <> "\n" <> statusOut

runGitChecked :: FilePath -> [String] -> ExceptT String IO Text
runGitChecked path args = ExceptT $ do
    (exitCode, stdout, stderr) <- runGitIn path args
    return $ case exitCode of
        ExitSuccess -> Right $ T.pack stdout
        ExitFailure code -> Left $ "git " ++ unwords args ++ " failed with exit code " ++ show code ++ formatGitOutput stdout stderr

stripOutput :: Text -> Text
stripOutput = T.strip

shortCommit :: Text -> Text
shortCommit = T.take 12

formatGitOutput :: String -> String -> String
formatGitOutput stdout stderr =
    (if null stdout then "" else "\nstdout:\n" ++ stdout)
        ++ (if null stderr then "" else "\nstderr:\n" ++ stderr)

removeWorktreeIfExists :: FilePath -> FilePath -> IO ()
removeWorktreeIfExists repoPath path = do
    exists <- doesDirectoryExist path
    when exists $ do
        _ <- runGitIn repoPath ["worktree", "remove", "--force", path]
        stillExists <- doesDirectoryExist path
        when stillExists $ removePathForcibly path

turnStartedAtCompat :: AgentTurn -> String
turnStartedAtCompat = show . turnStartedAt

sweepStaleRunningSessions :: IO ()
sweepStaleRunningSessions = do
    sessions <- listSessions
    mapM_ resetStaleSession sessions
  where
    resetStaleSession session_ = do
        turns_ <- listTurnsWithLogs (sessionId session_)
        let unfinishedTurns = filter turnIsUnfinished turns_
        mapM_ (repairStaleUnfinishedTurn session_) unfinishedTurns
        now <- getCurrentTime
        let hadPersistedRunner = status session_ == "running" || activeTurnId session_ /= Nothing
            staleFailure = any (maybe False (/= 0) . inferTurnExitCode . turnLog) unfinishedTurns
            shouldSave = hadPersistedRunner || staleFailure
            nextStatus =
                if status session_ == "running"
                    then "open"
                    else status session_
            nextError =
                if staleFailure
                    then Just "runner exited while backend was offline"
                    else lastError session_
        when shouldSave $
            saveSession
                session_
                    { status = nextStatus
                    , activeTurnId = Nothing
                    , lastError = nextError
                    , updatedAt = now
                    }

    repairStaleUnfinishedTurn session_ turn =
        case inferTurnExitCode (turnLog turn) of
            Just exitCode -> void $ finalizeTurnWithExitCode session_ turn exitCode
            Nothing -> do
                void (try (runExceptT (commitAgentTurnOutputs session_ turn)) :: IO (Either SomeException (Either String (Maybe Text, [Text]))))
                void $ markTurnInterrupted session_ turn

turnTerminalTime :: AgentSession -> AgentTurn -> IO UTCTime
turnTerminalTime session_ turn = do
    result <- try (getModificationTime (turnLogPath turn)) :: IO (Either IOException UTCTime)
    return $ case result of
        Right modified -> modified
        Left _ -> updatedAt session_
