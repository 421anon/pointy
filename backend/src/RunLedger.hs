{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module RunLedger (
    AttemptState (..),
    FailureDomain (..),
    FailureKind (..),
    JobOutcome (..),
    RunAttempt (..),
    TerminalState (..),
    clearRunLedger,
    failureDomainName,
    failureKindName,
    initRunLedger,
    jobOutcome,
    jobTerminalState,
    latestJobIdFor,
    lookupAttemptByBuildKey,
    lookupAttemptByCertDrv,
    lookupAttemptByCertOut,
    lookupAttemptByStepId,
    outcomeDomain,
    outcomeFromSlurmState,
    outcomeMessage,
    platformFailureSummary,
    platformStoppedSummary,
    readAttemptLog,
    recordRunColdBlocked,
    recordRunEnqueued,
    recordRunFailed,
    recordRunSubmissionFailure,
    recordRunSucceeded,
    recordSubmittedJob,
    recordTerminalStates,
    recordedStepStatus,
    reloadRunLedger,
    runLedgerDirectory,
    stepLogFromAttempt,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, writeTVar)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecodeStrict', encode, object, withObject, withText, (.:), (.:?), (.!=), (.=))
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import StepLog (BuildRef (..), BuildStage (..), StepBuild (..), StepLogView (..), logSections, shownOutput)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory, removeFile, removePathForcibly, renameFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeFileName)
import System.IO (IOMode (AppendMode), hClose, hFlush, openBinaryTempFile, withBinaryFile)
import System.IO.Unsafe (unsafePerformIO)

data JobOutcome = OutOfMemory | TimeLimitReached | NodeFailed | PlatformFailed
    deriving (Eq, Show)

data TerminalState = TerminalState
    { terminalStateJobId :: String
    , terminalStateJobName :: String
    , terminalStateName :: String
    , terminalStateExitCode :: Maybe Int
    }
    deriving (Eq, Show)

data LatestJob = LatestJob
    { latestJobId :: Integer
    , latestJobState :: Maybe Text
    , latestJobExitCode :: Maybe Int
    }
    deriving (Eq, Show)

instance ToJSON LatestJob where
    toJSON job =
        object
            [ "id" .= latestJobId job
            , "state" .= latestJobState job
            , "exitCode" .= latestJobExitCode job
            ]

instance FromJSON LatestJob where
    parseJSON = withObject "LatestJob" $ \o ->
        LatestJob <$> o .: "id" <*> o .:? "state" <*> o .:? "exitCode"

platformFailureExitCode :: Int
platformFailureExitCode = 75

outcomeFromSlurmState :: String -> Maybe Int -> Maybe JobOutcome
outcomeFromSlurmState "OUT_OF_MEMORY" _ = Just OutOfMemory
outcomeFromSlurmState "TIMEOUT" _ = Just TimeLimitReached
outcomeFromSlurmState "NODE_FAIL" _ = Just NodeFailed
outcomeFromSlurmState "FAILED" (Just code) | code == platformFailureExitCode = Just PlatformFailed
outcomeFromSlurmState _ _ = Nothing

outcomeMessage :: JobOutcome -> Text
outcomeMessage OutOfMemory = "Ran out of memory: the step needed more than its memory requirement. Raise the requirement and run it again."
outcomeMessage TimeLimitReached = "The run reached the platform's time limit before it finished."
outcomeMessage NodeFailed = platformStoppedSummary
outcomeMessage PlatformFailed = platformFailureSummary

outcomeDomain :: JobOutcome -> FailureDomain
outcomeDomain OutOfMemory = UserFailure
outcomeDomain TimeLimitReached = InfraFailure
outcomeDomain NodeFailed = InfraFailure
outcomeDomain PlatformFailed = InfraFailure

platformFailureSummary :: Text
platformFailureSummary =
    "The platform could not run this step. This is not caused by the step itself. Run it again later."

platformStoppedSummary :: Text
platformStoppedSummary =
    "The platform stopped this run before it finished. Run it again."

data FailureDomain = InfraFailure | UserFailure
    deriving (Eq, Show)

failureDomainName :: FailureDomain -> Text
failureDomainName InfraFailure = "infra"
failureDomainName UserFailure = "user"

instance ToJSON FailureDomain where
    toJSON = String . failureDomainName

instance FromJSON FailureDomain where
    parseJSON = withText "FailureDomain" $ \value -> case value of
        "infra" -> pure InfraFailure
        "user" -> pure UserFailure
        other -> fail ("unknown failure domain: " ++ T.unpack other)

data FailureKind
    = SubmissionFailed
    | ClusterKilled
    | RunnerOrPublishFailed
    | StepBuildFailed
    | UpstreamFailed
    | CertificationFailed
    | PackageBuildFailed
    deriving (Eq, Show)

failureKindName :: FailureKind -> Text
failureKindName SubmissionFailed = "submission-failed"
failureKindName ClusterKilled = "cluster-killed"
failureKindName RunnerOrPublishFailed = "runner-or-publish-failed"
failureKindName StepBuildFailed = "step-build-failed"
failureKindName UpstreamFailed = "upstream-failed"
failureKindName CertificationFailed = "certification-failed"
failureKindName PackageBuildFailed = "package-failed"

instance ToJSON FailureKind where
    toJSON = String . failureKindName

instance FromJSON FailureKind where
    parseJSON = withText "FailureKind" $ \value -> case value of
        "submission-failed" -> pure SubmissionFailed
        "cluster-killed" -> pure ClusterKilled
        "runner-or-publish-failed" -> pure RunnerOrPublishFailed
        "step-build-failed" -> pure StepBuildFailed
        "upstream-failed" -> pure UpstreamFailed
        "certification-failed" -> pure CertificationFailed
        "package-failed" -> pure PackageBuildFailed
        other -> fail ("unknown failure kind: " ++ T.unpack other)

data AttemptState
    = AttemptRunning
    | AttemptSucceeded
    | AttemptFailed
    | AttemptColdBlocked
    deriving (Eq, Show)

attemptStateName :: AttemptState -> Text
attemptStateName AttemptRunning = "running"
attemptStateName AttemptSucceeded = "succeeded"
attemptStateName AttemptFailed = "failed"
attemptStateName AttemptColdBlocked = "cold-blocked"

instance ToJSON AttemptState where
    toJSON = String . attemptStateName

instance FromJSON AttemptState where
    parseJSON = withText "AttemptState" $ \value -> case value of
        "running" -> pure AttemptRunning
        "succeeded" -> pure AttemptSucceeded
        "failed" -> pure AttemptFailed
        "cold-blocked" -> pure AttemptColdBlocked
        other -> fail ("unknown attempt state: " ++ T.unpack other)

data RunAttempt = RunAttempt
    { attemptId :: Text
    , attemptStepId :: Int
    , attemptCommit :: Text
    , attemptCertDrv :: FilePath
    , attemptCertOut :: FilePath
    , attemptBuildKey :: Text
    , attemptJobId :: Maybe Text
    , attemptSlurmState :: Maybe Text
    , attemptState :: AttemptState
    , attemptDomain :: Maybe FailureDomain
    , attemptKind :: Maybe FailureKind
    , attemptSummary :: Maybe Text
    , attemptFailed :: Maybe BuildRef
    , attemptVia :: [BuildRef]
    , attemptOutput :: Maybe Text
    , attemptLogFile :: Maybe FilePath
    , attemptStartedAt :: UTCTime
    , attemptFinishedAt :: Maybe UTCTime
    }
    deriving (Eq, Show)

instance ToJSON RunAttempt where
    toJSON attempt =
        object
            [ "id" .= attemptId attempt
            , "stepId" .= attemptStepId attempt
            , "commit" .= attemptCommit attempt
            , "certDrv" .= attemptCertDrv attempt
            , "certOut" .= attemptCertOut attempt
            , "buildKey" .= attemptBuildKey attempt
            , "jobId" .= attemptJobId attempt
            , "slurmState" .= attemptSlurmState attempt
            , "state" .= attemptState attempt
            , "domain" .= attemptDomain attempt
            , "kind" .= attemptKind attempt
            , "summary" .= attemptSummary attempt
            , "failed" .= attemptFailed attempt
            , "via" .= attemptVia attempt
            , "output" .= attemptOutput attempt
            , "logFile" .= attemptLogFile attempt
            , "startedAt" .= attemptStartedAt attempt
            , "finishedAt" .= attemptFinishedAt attempt
            ]

instance FromJSON RunAttempt where
    parseJSON = withObject "RunAttempt" $ \o ->
        RunAttempt
            <$> o .: "id"
            <*> o .: "stepId"
            <*> o .: "commit"
            <*> o .: "certDrv"
            <*> o .: "certOut"
            <*> o .: "buildKey"
            <*> o .:? "jobId"
            <*> o .:? "slurmState"
            <*> o .: "state"
            <*> o .:? "domain"
            <*> o .:? "kind"
            <*> o .:? "summary"
            <*> o .:? "failed"
            <*> o .:? "via" .!= []
            <*> o .:? "output"
            <*> o .:? "logFile"
            <*> o .: "startedAt"
            <*> o .:? "finishedAt"

data LedgerEvent
    = AttemptEvent RunAttempt
    | SlurmJobEvent Text Text (Maybe Text) (Maybe Int)
    deriving (Eq, Show)

instance ToJSON LedgerEvent where
    toJSON (AttemptEvent attempt) =
        object
            [ "type" .= ("attempt" :: Text)
            , "attempt" .= attempt
            ]
    toJSON (SlurmJobEvent name jobId mState mExitCode) =
        object
            [ "type" .= ("slurmJob" :: Text)
            , "jobName" .= name
            , "jobId" .= jobId
            , "state" .= mState
            , "exitCode" .= mExitCode
            ]

instance FromJSON LedgerEvent where
    parseJSON = withObject "LedgerEvent" $ \o -> do
        kind <- o .: "type" :: Parser Text
        case kind of
            "attempt" -> AttemptEvent <$> o .: "attempt"
            "slurmJob" -> SlurmJobEvent <$> o .: "jobName" <*> o .: "jobId" <*> o .:? "state" <*> o .:? "exitCode"
            other -> fail ("unknown ledger event type: " ++ T.unpack other)

data LedgerSnapshot = LedgerSnapshot
    { snapshotAttempts :: [RunAttempt]
    , snapshotSlurmJobs :: Map Text LatestJob
    }
    deriving (Eq, Show)

instance ToJSON LedgerSnapshot where
    toJSON snapshot =
        object
            [ "attempts" .= snapshotAttempts snapshot
            , "slurmJobs" .= snapshotSlurmJobs snapshot
            ]

instance FromJSON LedgerSnapshot where
    parseJSON = withObject "LedgerSnapshot" $ \o ->
        LedgerSnapshot
            <$> o .:? "attempts" .!= []
            <*> o .:? "slurmJobs" .!= Map.empty

data LoadedLedger = LoadedLedger
    { ledgerRoot :: FilePath
    , ledgerAttempts :: Map Text RunAttempt
    , ledgerByCertOut :: Map FilePath Text
    , ledgerByCertDrv :: Map FilePath Text
    , ledgerByStepId :: Map Int Text
    , ledgerByBuildKey :: Map Text Text
    , ledgerSlurmJobs :: Map Text LatestJob
    , ledgerPendingLines :: Int
    , ledgerSeq :: Integer
    }

emptyLedger :: FilePath -> LoadedLedger
emptyLedger root =
    LoadedLedger
        { ledgerRoot = root
        , ledgerAttempts = Map.empty
        , ledgerByCertOut = Map.empty
        , ledgerByCertDrv = Map.empty
        , ledgerByStepId = Map.empty
        , ledgerByBuildKey = Map.empty
        , ledgerSlurmJobs = Map.empty
        , ledgerPendingLines = 0
        , ledgerSeq = 0
        }

{-# NOINLINE ledgerWriteLock #-}
ledgerWriteLock :: MVar ()
ledgerWriteLock = unsafePerformIO (newMVar ())

{-# NOINLINE ledgerCache #-}
ledgerCache :: TVar (Maybe LoadedLedger)
ledgerCache = unsafePerformIO (newTVarIO Nothing)

runLedgerDirectory :: IO FilePath
runLedgerDirectory = do
    configured <- lookupEnv "POINTY_RUN_LEDGER_DIR"
    case configured of
        Just directory | not (null directory) -> pure directory
        _ -> (</> ".local" </> "state" </> "pointy" </> "runs") <$> getHomeDirectory

snapshotPath :: FilePath -> FilePath
snapshotPath root = root </> "runs.snapshot.json"

journalPath :: FilePath -> FilePath
journalPath root = root </> "runs.jsonl"

logsDirectory :: FilePath -> FilePath
logsDirectory root = root </> "logs"

byStepDirectory :: FilePath -> FilePath
byStepDirectory root = root </> "by-step"

initRunLedger :: IO ()
initRunLedger = do
    _ <- ensureLedgerLoaded
    pure ()

clearRunLedger :: IO ()
clearRunLedger =
    withMVar ledgerWriteLock $ \_ -> do
        root <- runLedgerDirectory
        tryIO $ removePathForcibly (snapshotPath root)
        tryIO $ removePathForcibly (journalPath root)
        tryIO $ removePathForcibly (logsDirectory root)
        tryIO $ removePathForcibly (byStepDirectory root)
        atomically $ writeTVar ledgerCache (Just (emptyLedger root))

reloadRunLedger :: IO ()
reloadRunLedger =
    withMVar ledgerWriteLock $ \_ ->
        atomically $ writeTVar ledgerCache Nothing

ensureLedgerLoaded :: IO LoadedLedger
ensureLedgerLoaded = do
    root <- runLedgerDirectory
    cached <- readTVarIO ledgerCache
    case cached of
        Just ledger | ledgerRoot ledger == root -> pure ledger
        _ -> withMVar ledgerWriteLock $ \_ -> do
            cached' <- readTVarIO ledgerCache
            case cached' of
                Just ledger | ledgerRoot ledger == root -> pure ledger
                _ -> do
                    loaded <- loadLedgerFromDisk root
                    atomically $ writeTVar ledgerCache (Just loaded)
                    pure loaded

loadLedgerFromDisk :: FilePath -> IO LoadedLedger
loadLedgerFromDisk root = do
    let initial = emptyLedger root
    withSnap <- readSnapshot (snapshotPath root) initial
    withJournal <- replayJournal (journalPath root) withSnap
    pure withJournal
  where
    readSnapshot path base = do
        exists <- doesFileExist path
        if not exists
            then pure base
            else do
                outcome <- try (BS.readFile path) :: IO (Either IOException ByteString)
                pure $ case outcome of
                    Left _ -> base
                    Right bytes -> case eitherDecodeStrict' bytes of
                        Left _ -> base
                        Right snapshot ->
                            let withAttempts = foldl' (\acc attempt -> applyEvent (AttemptEvent attempt) acc) base (sortOn attemptStartedAt (snapshotAttempts snapshot))
                             in withAttempts{ledgerSlurmJobs = Map.union (snapshotSlurmJobs snapshot) (ledgerSlurmJobs withAttempts)}
    replayJournal path base = do
        exists <- doesFileExist path
        if not exists
            then pure base
            else do
                outcome <- try (BS.readFile path) :: IO (Either IOException ByteString)
                pure $ case outcome of
                    Left _ -> base
                    Right bytes ->
                        let rawLines = filter (not . BS.null) (BC.lines bytes)
                            events = mapMaybe eitherDecodeStrictMaybe rawLines
                         in (foldl' (flip applyEvent) base events){ledgerPendingLines = length rawLines}
    eitherDecodeStrictMaybe bytes = case eitherDecodeStrict' bytes of
        Left _ -> Nothing
        Right value -> Just value

applyEvent :: LedgerEvent -> LoadedLedger -> LoadedLedger
applyEvent (AttemptEvent attempt) ledger =
    let nextAttempts = Map.insert (attemptId attempt) attempt (ledgerAttempts ledger)
        aid = attemptId attempt
        nextByOut =
            if null (attemptCertOut attempt)
                then ledgerByCertOut ledger
                else Map.insert (attemptCertOut attempt) aid (ledgerByCertOut ledger)
        nextByDrv =
            if null (attemptCertDrv attempt)
                then ledgerByCertDrv ledger
                else Map.insert (attemptCertDrv attempt) aid (ledgerByCertDrv ledger)
        nextByStep = Map.insert (attemptStepId attempt) aid (ledgerByStepId ledger)
        nextByKey =
            if T.null (attemptBuildKey attempt)
                then ledgerByBuildKey ledger
                else Map.insert (attemptBuildKey attempt) aid (ledgerByBuildKey ledger)
     in ledger
            { ledgerAttempts = nextAttempts
            , ledgerByCertOut = nextByOut
            , ledgerByCertDrv = nextByDrv
            , ledgerByStepId = nextByStep
            , ledgerByBuildKey = nextByKey
            , ledgerPendingLines = ledgerPendingLines ledger + 1
            , ledgerSeq = ledgerSeq ledger + 1
            }
applyEvent (SlurmJobEvent name jobId mState mExitCode) ledger =
    let nextJobs = case numericJobId (T.unpack jobId) of
            Just number ->
                boundedSlurmJobs (Map.insertWith laterJob name (LatestJob number mState mExitCode) (ledgerSlurmJobs ledger))
            Nothing -> ledgerSlurmJobs ledger
        nextAttempts = case Map.lookup name (ledgerByBuildKey ledger) >>= (`Map.lookup` ledgerAttempts ledger) of
            Just attempt | shouldAttach attempt ->
                let updated =
                        attempt
                            { attemptJobId = attemptJobId attempt <|> Just jobId
                            , attemptSlurmState = mState <|> attemptSlurmState attempt
                            }
                 in Map.insert (attemptId updated) updated (ledgerAttempts ledger)
            _ -> ledgerAttempts ledger
     in ledger
            { ledgerSlurmJobs = nextJobs
            , ledgerAttempts = nextAttempts
            , ledgerPendingLines = ledgerPendingLines ledger + 1
            }
  where
    shouldAttach attempt = case attemptJobId attempt of
        Nothing -> True
        Just existingId -> existingId == jobId

laterJob :: LatestJob -> LatestJob -> LatestJob
laterJob candidate existing = case compare (latestJobId candidate) (latestJobId existing) of
    GT -> candidate
    LT -> existing
    EQ ->
        existing
            { latestJobState = latestJobState candidate <|> latestJobState existing
            , latestJobExitCode = latestJobExitCode candidate <|> latestJobExitCode existing
            }

boundedSlurmJobs :: Map Text LatestJob -> Map Text LatestJob
boundedSlurmJobs known
    | Map.size known > latestJobLimit =
        Map.fromList (take latestJobLimit (sortOn (Down . latestJobId . snd) (Map.toList known)))
    | otherwise = known

latestJobLimit :: Int
latestJobLimit = 4096

maxRetainedAttempts :: Int
maxRetainedAttempts = 2000

compactLineThreshold :: Int
compactLineThreshold = 256

numericJobId :: String -> Maybe Integer
numericJobId jobId
    | not (null jobId) && all isDigit jobId = Just (read jobId)
    | otherwise = Nothing

appendAndPublish :: LedgerEvent -> IO ()
appendAndPublish event = do
    _ <- ensureLedgerLoaded
    withMVar ledgerWriteLock $ \_ -> do
        root <- runLedgerDirectory
        current <- readTVarIO ledgerCache
        base <- case current of
            Just ledger | ledgerRoot ledger == root -> pure ledger
            _ -> loadLedgerFromDisk root
        let updated = applyEvent event base
        persisted <- persistEvent root event updated
        atomically $ writeTVar ledgerCache (Just persisted)

persistEvent :: FilePath -> LedgerEvent -> LoadedLedger -> IO LoadedLedger
persistEvent root event ledger = do
    outcome <- try @SomeException $ do
        createDirectoryIfMissing True root
        createDirectoryIfMissing True (logsDirectory root)
        createDirectoryIfMissing True (byStepDirectory root)
        let line = BL.toStrict (encode event) <> "\n"
        withBinaryFile (journalPath root) AppendMode $ \handle -> do
            BS.hPut handle line
            hFlush handle
        case event of
            AttemptEvent attempt -> writeStepSummaryFile root attempt
            SlurmJobEvent name _ _ _ ->
                forM_ (Map.lookup name (ledgerByBuildKey ledger) >>= (`Map.lookup` ledgerAttempts ledger)) $ \attempt ->
                    writeStepSummaryFile root attempt
        if ledgerPendingLines ledger >= compactLineThreshold || Map.size (ledgerAttempts ledger) > maxRetainedAttempts
            then compactLedgerOnDisk root ledger
            else pure ledger
    pure $ either (const ledger) id outcome

compactLedgerOnDisk :: FilePath -> LoadedLedger -> IO LoadedLedger
compactLedgerOnDisk root ledger = do
    let ordered = sortOn (Down . attemptStartedAt) (Map.elems (ledgerAttempts ledger))
        (keptList, droppedList) = splitAt maxRetainedAttempts ordered
        keptIds = Set.fromList (map attemptId keptList)
        keptMap = Map.fromList [(attemptId a, a) | a <- keptList]
        pruned =
            LoadedLedger
                { ledgerRoot = root
                , ledgerAttempts = keptMap
                , ledgerByCertOut = Map.filter (`Set.member` keptIds) (ledgerByCertOut ledger)
                , ledgerByCertDrv = Map.filter (`Set.member` keptIds) (ledgerByCertDrv ledger)
                , ledgerByStepId = Map.filter (`Set.member` keptIds) (ledgerByStepId ledger)
                , ledgerByBuildKey = Map.filter (`Set.member` keptIds) (ledgerByBuildKey ledger)
                , ledgerSlurmJobs = ledgerSlurmJobs ledger
                , ledgerPendingLines = 0
                , ledgerSeq = ledgerSeq ledger
                }
        snapshot = LedgerSnapshot keptList (ledgerSlurmJobs ledger)
    writeAtomicBytes (snapshotPath root) (BL.toStrict (encode snapshot))
    writeAtomicBytes (journalPath root) BS.empty
    forM_ droppedList $ \dropped ->
        forM_ (attemptLogFile dropped) $ \rel ->
            tryIO (removeFile (root </> rel))
    pure pruned

writeStepSummaryFile :: FilePath -> RunAttempt -> IO ()
writeStepSummaryFile root attempt =
    writeAtomicBytes
        (byStepDirectory root </> (show (attemptStepId attempt) ++ ".txt"))
        (TE.encodeUtf8 (renderStepSummary attempt))

renderStepSummary :: RunAttempt -> Text
renderStepSummary attempt =
    T.unlines $
        [ "step: " <> T.pack (show (attemptStepId attempt))
        , "state: " <> attemptStateName (attemptState attempt)
        , "started_at: " <> T.pack (iso8601Show (attemptStartedAt attempt))
        ]
            ++ ["finished_at: " <> T.pack (iso8601Show finished) | Just finished <- [attemptFinishedAt attempt]]
            ++ ["cause: " <> cause | Just cause <- [summaryCause attempt]]
            ++ ["summary: " <> summary | Just summary <- [summaryText attempt]]
            ++ ["log_file: " <> T.pack rel | Just rel <- [attemptLogFile attempt]]

summaryCause :: RunAttempt -> Maybe Text
summaryCause attempt
    | attemptState attempt == AttemptColdBlocked = Nothing
    | attemptDomain attempt == Just InfraFailure = Just "platform"
    | otherwise = case attemptFailed attempt of
        Just (StepRef failedId _ _)
            | failedId == attemptStepId attempt -> Just "step"
            | otherwise -> Just ("upstream step " <> T.pack (show failedId))
        Just (PackageRef _) -> Just "step"
        Nothing -> Nothing

summaryText :: RunAttempt -> Maybe Text
summaryText attempt
    | attemptDomain attempt == Just InfraFailure
    , attemptState attempt /= AttemptColdBlocked =
        Just (fromMaybe platformFailureSummary (attemptSummary attempt))
    | otherwise = attemptSummary attempt

writeAtomicBytes :: FilePath -> ByteString -> IO ()
writeAtomicBytes path bytes = do
    (staging, handle) <- openBinaryTempFile (takeDirectoryOf path) (takeFileName path ++ ".tmp")
    BS.hPut handle bytes
    hClose handle
    renameFile staging path
  where
    takeDirectoryOf file = case reverse (dropWhile (/= '/') (reverse file)) of
        "" -> "."
        prefix -> prefix

tryIO :: IO () -> IO ()
tryIO action = do
    _ <- try action :: IO (Either IOException ())
    pure ()

newAttemptId :: Int -> UTCTime -> IO Text
newAttemptId stepId now = do
    ledger <- ensureLedgerLoaded
    pure $ T.pack (show stepId ++ "-" ++ show (ledgerSeq ledger + 1) ++ "-" ++ filter isDigit (iso8601Show now))

maxStoredLogBytes :: Int
maxStoredLogBytes = 2 * 1024 * 1024

boundLogBytes :: ByteString -> ByteString
boundLogBytes bytes
    | BS.length bytes <= maxStoredLogBytes = bytes
    | otherwise =
        let headLen = 512 * 1024
            tailLen = maxStoredLogBytes - headLen
         in BS.take headLen bytes
                <> "\n... [log truncated; kept first 512 KiB and last 1.5 MiB] ...\n"
                <> BS.drop (BS.length bytes - tailLen) bytes

storeAttemptLog :: Text -> ByteString -> IO (Maybe FilePath)
storeAttemptLog aid logBytes
    | BS.null logBytes = pure Nothing
    | otherwise = do
        root <- runLedgerDirectory
        let rel = "logs" </> (T.unpack aid ++ ".log")
        outcome <- try @IOException $ do
            createDirectoryIfMissing True (logsDirectory root)
            writeAtomicBytes (root </> rel) (boundLogBytes logBytes)
        pure $ either (const Nothing) (const (Just rel)) outcome

readAttemptLog :: RunAttempt -> IO (Maybe ByteString)
readAttemptLog attempt = case attemptLogFile attempt of
    Nothing -> pure Nothing
    Just rel -> do
        root <- runLedgerDirectory
        outcome <- try @IOException (BS.readFile (root </> rel))
        pure $ either (const Nothing) Just outcome

recordSubmittedJob :: String -> String -> IO ()
recordSubmittedJob jobName jobId =
    appendAndPublish (SlurmJobEvent (T.pack jobName) (T.pack jobId) Nothing Nothing)

recordTerminalStates :: [TerminalState] -> IO ()
recordTerminalStates states =
    forM_ states $ \state ->
        appendAndPublish
            ( SlurmJobEvent
                (T.pack (terminalStateJobName state))
                (T.pack (terminalStateJobId state))
                (Just (T.pack (terminalStateName state)))
                (terminalStateExitCode state)
            )

jobOutcome :: String -> IO (Maybe JobOutcome)
jobOutcome jobName = do
    ledger <- ensureLedgerLoaded
    pure $ do
        job <- Map.lookup (T.pack jobName) (ledgerSlurmJobs ledger)
        state <- latestJobState job
        outcomeFromSlurmState (T.unpack state) (latestJobExitCode job)

jobTerminalState :: String -> IO (Maybe Text)
jobTerminalState jobName = do
    ledger <- ensureLedgerLoaded
    pure (latestJobState =<< Map.lookup (T.pack jobName) (ledgerSlurmJobs ledger))

latestJobIdFor :: String -> IO (Maybe String)
latestJobIdFor jobName = do
    ledger <- ensureLedgerLoaded
    pure (show . latestJobId <$> Map.lookup (T.pack jobName) (ledgerSlurmJobs ledger))

recordRunEnqueued :: Int -> Text -> FilePath -> FilePath -> Text -> [Text] -> IO RunAttempt
recordRunEnqueued stepId commit certDrv certOut buildKey jobIds = do
    now <- getCurrentTime
    aid <- newAttemptId stepId now
    let attempt =
            RunAttempt
                { attemptId = aid
                , attemptStepId = stepId
                , attemptCommit = commit
                , attemptCertDrv = certDrv
                , attemptCertOut = certOut
                , attemptBuildKey = buildKey
                , attemptJobId = listToMaybe jobIds
                , attemptSlurmState = Nothing
                , attemptState = AttemptRunning
                , attemptDomain = Nothing
                , attemptKind = Nothing
                , attemptSummary = Nothing
                , attemptFailed = Nothing
                , attemptVia = []
                , attemptOutput = Nothing
                , attemptLogFile = Nothing
                , attemptStartedAt = now
                , attemptFinishedAt = Nothing
                }
    appendAndPublish (AttemptEvent attempt)
    pure attempt

recordRunSubmissionFailure :: Int -> Text -> FilePath -> FilePath -> Text -> IO RunAttempt
recordRunSubmissionFailure stepId commit certDrv certOut errText = do
    now <- getCurrentTime
    aid <- newAttemptId stepId now
    logRel <- storeAttemptLog aid (TE.encodeUtf8 errText)
    let attempt =
            RunAttempt
                { attemptId = aid
                , attemptStepId = stepId
                , attemptCommit = commit
                , attemptCertDrv = certDrv
                , attemptCertOut = certOut
                , attemptBuildKey = ""
                , attemptJobId = Nothing
                , attemptSlurmState = Nothing
                , attemptState = AttemptFailed
                , attemptDomain = Just InfraFailure
                , attemptKind = Just SubmissionFailed
                , attemptSummary = Just platformFailureSummary
                , attemptFailed = Just (StepRef stepId "" StageBuild)
                , attemptVia = []
                , attemptOutput = Just errText
                , attemptLogFile = logRel
                , attemptStartedAt = now
                , attemptFinishedAt = Just now
                }
    appendAndPublish (AttemptEvent attempt)
    pure attempt

recordRunColdBlocked :: Int -> Text -> FilePath -> FilePath -> Text -> IO RunAttempt
recordRunColdBlocked stepId commit certDrv certOut message = do
    now <- getCurrentTime
    aid <- newAttemptId stepId now
    let attempt =
            RunAttempt
                { attemptId = aid
                , attemptStepId = stepId
                , attemptCommit = commit
                , attemptCertDrv = certDrv
                , attemptCertOut = certOut
                , attemptBuildKey = ""
                , attemptJobId = Nothing
                , attemptSlurmState = Nothing
                , attemptState = AttemptColdBlocked
                , attemptDomain = Just InfraFailure
                , attemptKind = Nothing
                , attemptSummary = Just message
                , attemptFailed = Nothing
                , attemptVia = []
                , attemptOutput = Nothing
                , attemptLogFile = Nothing
                , attemptStartedAt = now
                , attemptFinishedAt = Just now
                }
    appendAndPublish (AttemptEvent attempt)
    pure attempt

recordRunSucceeded :: Int -> Text -> FilePath -> FilePath -> IO ()
recordRunSucceeded stepId commit certDrv certOut = do
    now <- getCurrentTime
    ledger <- ensureLedgerLoaded
    existing <- lookupAttemptByCertDrv certDrv
    aid <- maybe (newAttemptId stepId now) (pure . attemptId) existing
    let baseJobId = existing >>= attemptJobId
        baseStarted = maybe now attemptStartedAt existing
        attempt =
            RunAttempt
                { attemptId = aid
                , attemptStepId = stepId
                , attemptCommit = commit
                , attemptCertDrv = certDrv
                , attemptCertOut = certOut
                , attemptBuildKey = maybe "" attemptBuildKey existing
                , attemptJobId = baseJobId
                , attemptSlurmState = Just "COMPLETED"
                , attemptState = AttemptSucceeded
                , attemptDomain = Nothing
                , attemptKind = Nothing
                , attemptSummary = Nothing
                , attemptFailed = Nothing
                , attemptVia = []
                , attemptOutput = Nothing
                , attemptLogFile = Nothing
                , attemptStartedAt = baseStarted
                , attemptFinishedAt = Just now
                }
    _ <- pure ledger
    appendAndPublish (AttemptEvent attempt)

recordRunFailed ::
    Int ->
    Text ->
    FilePath ->
    FilePath ->
    FailureDomain ->
    FailureKind ->
    Text ->
    Maybe BuildRef ->
    [BuildRef] ->
    Maybe Text ->
    Maybe ByteString ->
    IO RunAttempt
recordRunFailed stepId commit certDrv certOut domain kind summary mFailed via mOutput mRawLog = do
    now <- getCurrentTime
    existing <- lookupAttemptByCertDrv certDrv
    aid <- maybe (newAttemptId stepId now) (pure . attemptId) existing
    logRel <- case mRawLog of
        Just bytes -> storeAttemptLog aid bytes
        Nothing -> pure Nothing
    let buildKey = maybe "" attemptBuildKey existing
    mJobId <- case existing >>= attemptJobId of
        Just jid -> pure (Just jid)
        Nothing ->
            if T.null buildKey
                then pure Nothing
                else fmap T.pack <$> latestJobIdFor (T.unpack buildKey)
    mSlurmState <- case existing >>= attemptSlurmState of
        Just st -> pure (Just st)
        Nothing ->
            if T.null buildKey
                then pure Nothing
                else jobTerminalState (T.unpack buildKey)
    let attempt =
            RunAttempt
                { attemptId = aid
                , attemptStepId = stepId
                , attemptCommit = commit
                , attemptCertDrv = certDrv
                , attemptCertOut = certOut
                , attemptBuildKey = buildKey
                , attemptJobId = mJobId
                , attemptSlurmState = mSlurmState
                , attemptState = AttemptFailed
                , attemptDomain = Just domain
                , attemptKind = Just kind
                , attemptSummary = Just summary
                , attemptFailed = mFailed
                , attemptVia = via
                , attemptOutput = mOutput
                , attemptLogFile = logRel
                , attemptStartedAt = maybe now attemptStartedAt existing
                , attemptFinishedAt = Just now
                }
    appendAndPublish (AttemptEvent attempt)
    pure attempt

lookupAttemptByCertOut :: FilePath -> IO (Maybe RunAttempt)
lookupAttemptByCertOut certOut = do
    ledger <- ensureLedgerLoaded
    pure (Map.lookup certOut (ledgerByCertOut ledger) >>= (`Map.lookup` ledgerAttempts ledger))

lookupAttemptByCertDrv :: FilePath -> IO (Maybe RunAttempt)
lookupAttemptByCertDrv certDrv = do
    ledger <- ensureLedgerLoaded
    pure (Map.lookup certDrv (ledgerByCertDrv ledger) >>= (`Map.lookup` ledgerAttempts ledger))

lookupAttemptByStepId :: Int -> IO (Maybe RunAttempt)
lookupAttemptByStepId stepId = do
    ledger <- ensureLedgerLoaded
    pure (Map.lookup stepId (ledgerByStepId ledger) >>= (`Map.lookup` ledgerAttempts ledger))

lookupAttemptByBuildKey :: Text -> IO (Maybe RunAttempt)
lookupAttemptByBuildKey buildKey = do
    ledger <- ensureLedgerLoaded
    pure (Map.lookup buildKey (ledgerByBuildKey ledger) >>= (`Map.lookup` ledgerAttempts ledger))

recordedStepStatus :: FilePath -> IO (Maybe (Text, Maybe Text))
recordedStepStatus certOut = do
    recorded <- lookupAttemptByCertOut certOut
    pure $ case recorded of
        Just attempt | attemptState attempt == AttemptFailed, Just summary <- attemptSummary attempt ->
            Just ("failure", Just summary)
        _ -> Nothing

stepLogFromAttempt :: [StepBuild] -> Bool -> RunAttempt -> IO StepLogView
stepLogFromAttempt builds stale attempt = do
    mRaw <- readAttemptLog attempt
    let rawText = maybe (fromMaybe "" (attemptOutput attempt)) TE.decodeUtf8Lenient mRaw
        defaultRef =
            fromMaybe (StepRef (attemptStepId attempt) "" StageBuild) $
                listToMaybe [StepRef (stepBuildId b) (stepBuildName b) StageBuild | b <- builds, stepBuildId b == attemptStepId attempt]
        failedRef = enrichRef (fromMaybe defaultRef (attemptFailed attempt))
        enrichedVia = map enrichRef (attemptVia attempt)
        outputText = case attemptOutput attempt of
            Just out | not (T.null (T.strip out)) -> out
            _ -> case mRaw of
                Just bytes ->
                    let phases = case failedRef of
                            StepRef sid _ StageBuild -> listToMaybe [stepBuildPhases b | b <- builds, stepBuildId b == sid]
                            _ -> Nothing
                        filtered = shownOutput phases (logSections bytes)
                     in if T.null (T.strip filtered) then T.stripEnd rawText else filtered
                Nothing -> fromMaybe "" (attemptSummary attempt)
    pure
        StepLogView
            { viewFailed = failedRef
            , viewVia = enrichedVia
            , viewReason = attemptSummary attempt
            , viewOutput = outputText
            , viewLog = rawText
            , viewDomain = failureDomainName <$> attemptDomain attempt
            , viewKind = failureKindName <$> attemptKind attempt
            , viewCommit = Just (attemptCommit attempt)
            , viewStale = stale
            , viewJobId = attemptJobId attempt
            , viewOccurredAt = attemptFinishedAt attempt <|> Just (attemptStartedAt attempt)
            }
  where
    nameById = Map.fromList [(stepBuildId b, stepBuildName b) | b <- builds]
    enrichRef (StepRef sid name stage)
        | T.null name = StepRef sid (Map.findWithDefault "" sid nameById) stage
    enrichRef ref = ref
