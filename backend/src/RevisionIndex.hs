{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module RevisionIndex (
    scanError,
    parseHistory,
    repoHead,
    gitHistoryAt,
    pendingCommits,
    readEvaluations,
    startScan,
    writeCommitGraph,
) where

import Bisect (bisectBatch)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (void, when)
import Control.Monad.Except (liftEither, runExceptT, throwError, withExceptT)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.ByteString (ByteString)
import Data.Char (isDigit, isHexDigit)
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import EffectRunner (runAppEffects)
import Effectful (liftIO)
import NixEvaluator (EvalFailure (..), HistoryEvaluator, historyEvaluators)
import StepEvaluations (CachedStep (..), KeyedSteps, RevisionKind (..), StepEvaluations, appendEvaluationRecords, evaluateKeyedSteps, evaluatedCommit, loadStepEvaluations, recordEvaluation)
import StorageBus (viewInputsChanged)
import System.Exit (ExitCode (..))
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import UserRepo (commitContext, runGitIn, runHistoryEvalJsonApplyInRepo)

data ScanStatus = ScanStatus
    { scanRunning :: Bool
    , scanUnavailable :: Maybe Text
    , scanRetryPending :: Bool
    }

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

data ScanQueue = ScanQueue
    { queuePending :: [Text]
    , queueFailure :: Maybe (UTCTime, Text)
    }

{-# NOINLINE evaluationsRef #-}
evaluationsRef :: MVar (Maybe StepEvaluations)
evaluationsRef = unsafePerformIO (newMVar Nothing)

{-# NOINLINE keyedStepsRef #-}
keyedStepsRef :: IORef KeyedSteps
keyedStepsRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE scanStateRef #-}
scanStateRef :: MVar ScanStatus
scanStateRef = unsafePerformIO (newMVar (ScanStatus False Nothing False))

scanError :: IO (Maybe Text)
scanError = scanUnavailable <$> readMVar scanStateRef

repoHead :: FilePath -> IO (Either Text Text)
repoHead repoPath = do
    (code, output, err) <- runGitIn repoPath ["rev-parse", "--verify", "HEAD"]
    pure $ case code of
        ExitSuccess -> Right (T.strip (T.pack output))
        ExitFailure _ -> Left (T.pack err)

gitHistoryAt :: FilePath -> Text -> IO (Either Text [(Text, UTCTime)])
gitHistoryAt repoPath commit = do
    (code, output, err) <- runGitIn repoPath ["log", "--format=%H %ct", T.unpack commit, "--"]
    pure $ case code of
        ExitSuccess -> Right (parseHistory output)
        ExitFailure _ -> Left (T.pack err)

parseHistory :: String -> [(Text, UTCTime)]
parseHistory output = mapMaybe parseHeader (lines output)
  where
    parseHeader line = case words line of
        [commit, seconds]
            | length commit == 40 && all isHexDigit commit
            , all isDigit seconds
            , Just value <- (readMaybe seconds :: Maybe Integer) ->
                Just (T.pack commit, posixSecondsToUTCTime (fromIntegral value))
        _ -> Nothing

{- | Keeps Git's commit graph with changed-path filters current, so path-limited
history (a step's versions) skips commits that cannot have touched the path.
-}
writeCommitGraph :: FilePath -> IO ()
writeCommitGraph repoPath = do
    (code, _, err) <- runGitIn repoPath ["commit-graph", "write", "--reachable", "--changed-paths"]
    when (code /= ExitSuccess) $ putStrLn ("Cannot write the commit graph: " ++ err)

pendingCommits :: StepEvaluations -> [(Text, UTCTime)] -> [Text]
pendingCommits evaluations history =
    [commit | (commit, _) <- history, not (evaluatedCommit commit evaluations)]

readEvaluations :: IO StepEvaluations
readEvaluations = modifyMVar evaluationsRef $ \cached -> do
    evaluations <- maybe loadStepEvaluations pure cached
    pure (Just evaluations, evaluations)

startScan :: FilePath -> [Text] -> Bool -> IO ()
startScan _ [] _ = pure ()
startScan repoPath pending headMoved' = do
    shouldStart <- modifyMVar scanStateRef $ \state ->
        let retryReady = case scanUnavailable state of
                Nothing -> True
                Just _ -> headMoved'
         in if scanRunning state || not retryReady
                then pure (state{scanRetryPending = scanRetryPending state || headMoved'}, False)
                else pure (state{scanRunning = True, scanUnavailable = Nothing, scanRetryPending = False}, True)
    when shouldStart $
        void $
            forkIO $ do
                outcome <- try (scanCommits repoPath pending)
                unavailable <- case outcome of
                    Right unavailable -> pure (fmap snd unavailable)
                    Left (err :: SomeException) -> pure (Just (T.pack (displayException err)))
                modifyMVar_ scanStateRef $ \state ->
                    pure
                        state
                            { scanRunning = False
                            , scanUnavailable = if scanRetryPending state then Nothing else unavailable
                            }
                mapM_ (\reason -> putStrLn ("Storage history scan paused: " ++ T.unpack reason)) unavailable
                viewInputsChanged

scanCommits :: FilePath -> [Text] -> IO (Maybe (UTCTime, Text))
scanCommits repoPath pending = do
    queue <- newMVar (ScanQueue pending Nothing)
    forConcurrently_ historyEvaluators (scanWorker queue)
    queueFailure <$> readMVar queue
  where
    scanWorker queue evaluator = do
        next <- takeScanCommit queue
        case next of
            Nothing -> pure ()
            Just commit -> do
                outcome <- try @SomeException (evaluateCommit evaluator repoPath commit)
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

evaluateCommit :: HistoryEvaluator -> FilePath -> Text -> IO (Either EvalFailure (Map Int CachedStep))
evaluateCommit evaluator repoPath commit = runExceptT $ do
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
            previous <- liftIO (readIORef keyedStepsRef)
            (steps, next) <- evaluateKeyedSteps previous keys evaluateIds
            liftIO $ atomicWriteIORef keyedStepsRef $! next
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
