{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module NixEvaluator (
    NixEvaluator,
    HistoryEvaluator,
    RepoSource (..),
    RepoExpression,
    EvalFailure (..),
    defaultNixEvaluator,
    historyEvaluators,
    storageHeadEvaluator,
    jsonExpression,
    rawExpression,
    jsonAppliedExpression,
    evaluate,
    evaluateHistory,
    evaluateExpression,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM (TMVar, TQueue, atomically, check, newEmptyTMVarIO, newTQueueIO, orElse, putTMVar, readTQueue, readTVar, registerDelay, retry, takeTMVar, writeTQueue)
import Control.Exception (SomeException, catch, mask, try)
import Control.Monad (replicateM, void)
import Data.Aeson ((.=))
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (isInfixOf)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Logging (logEvent, summarizeForLog)
import NixEvaluator.NixRepl (NixEvalOutput (..), NixEvalRequest (..), NixEvalTarget (..), ReplKind (..), ReplOutcome (..), ReplSession, closeSession, openSession, readSessionMemoryBytes, runRequest)
import System.IO.Unsafe (unsafePerformIO)

data RepoSource
    = RepoRef String
    deriving (Eq, Ord)

data RepoExpression = RepoExpression
    { expressionOutput :: NixEvalOutput
    , expressionApply :: Maybe String
    , expressionAttr :: String
    }

data EvalFailure
    = EvalError String
    | EvalUnavailable String
    deriving (Eq, Show)

data NixEvaluator = NixEvaluator
    { pureWorker :: ReplWorker
    }

newtype HistoryEvaluator = HistoryEvaluator (TQueue QueuedEval)

data ReplWorker = ReplWorker
    { replWorkerKind :: ReplKind
    , replWorkerQueue :: TQueue QueuedEval
    , replWorkerPolicy :: ReplWorkerPolicy
    }

data ReplWorkerPolicy = WarmHandover | HistoryRelease

data ReplWorkerState = ReplWorkerState
    { workerActive :: Maybe ActiveRepl
    , workerReplacement :: Maybe (TMVar (Either String ActiveRepl))
    }

data ActiveRepl = ActiveRepl
    { activeSession :: ReplSession
    , activeRecentRequests :: [NixEvalRequest]
    , activeReplacementThresholdBytes :: Maybe Integer
    }

data ReplWorkerEvent
    = ReplacementFinished (Either String ActiveRepl)
    | EvalRequested QueuedEval
    | IdleTimedOut

data QueuedEval = QueuedEval Word64 NixEvalRequest (TMVar (Either EvalFailure ByteString))

warmRequestCount :: Int
warmRequestCount = 8

warmReplFallbackMemoryLimitBytes :: Integer
warmReplFallbackMemoryLimitBytes = 2 * 1024 * 1024 * 1024

historyReplMemoryLimitBytes :: Integer
historyReplMemoryLimitBytes = 2 * 1024 * 1024 * 1024

historySessionIdleSeconds :: Int
historySessionIdleSeconds = 60

unavailableFailureMarkers :: [String]
unavailableFailureMarkers =
    [ "while fetching the input"
    , "unable to download"
    , "could not resolve host"
    , "couldn't resolve host"
    , "connection refused"
    , "timed out"
    , "http error"
    , "cannot connect to socket"
    , "no space left on device"
    , "out of memory"
    , "unable to fork"
    ]

{-# NOINLINE defaultNixEvaluator #-}
defaultNixEvaluator :: NixEvaluator
defaultNixEvaluator = unsafePerformIO newNixEvaluator

newNixEvaluator :: IO NixEvaluator
newNixEvaluator = NixEvaluator <$> newWorker PureRepl WarmHandover

{-# NOINLINE historyEvaluators #-}
historyEvaluators :: [HistoryEvaluator]
historyEvaluators = unsafePerformIO $ replicateM 12 (HistoryEvaluator . replWorkerQueue <$> newWorker PureRepl HistoryRelease)

{-# NOINLINE storageHeadEvaluator #-}
storageHeadEvaluator :: HistoryEvaluator
storageHeadEvaluator = unsafePerformIO (HistoryEvaluator . replWorkerQueue <$> newWorker PureRepl HistoryRelease)

jsonExpression :: String -> RepoExpression
jsonExpression = expression EvalJson Nothing

rawExpression :: String -> RepoExpression
rawExpression = expression EvalRaw Nothing

jsonAppliedExpression :: String -> String -> RepoExpression
jsonAppliedExpression applyExpr = expression EvalJson $ Just applyExpr

expression :: NixEvalOutput -> Maybe String -> String -> RepoExpression
expression output applyExpr attr = RepoExpression output applyExpr attr

evaluate :: NixEvaluator -> RepoSource -> RepoExpression -> IO (Either String ByteString)
evaluate evaluator source repoExpr =
    eitherFailureMessage <$> evaluateRequest evaluator (requestForSource source repoExpr)

evaluateHistory :: HistoryEvaluator -> RepoSource -> RepoExpression -> IO (Either EvalFailure ByteString)
evaluateHistory (HistoryEvaluator queue) source repoExpr =
    enqueueEval queue (requestForSource source repoExpr)

requestForSource :: RepoSource -> RepoExpression -> NixEvalRequest
requestForSource source repoExpr =
    NixEvalRequest
        { evalOutput = expressionOutput repoExpr
        , evalApply = expressionApply repoExpr
        , evalTarget = EvalInstallable (sourceInstallable source) (expressionAttr repoExpr)
        }

sourceInstallable :: RepoSource -> String
sourceInstallable (RepoRef reference) = reference

evaluateExpression :: NixEvaluator -> String -> IO (Either String ByteString)
evaluateExpression evaluator expr =
    eitherFailureMessage <$> evaluateRequest evaluator (NixEvalRequest EvalJson Nothing (EvalExpr expr))

evaluateRequest :: NixEvaluator -> NixEvalRequest -> IO (Either EvalFailure ByteString)
evaluateRequest evaluator request =
    enqueueEval (replWorkerQueue (pureWorker evaluator)) request

enqueueEval :: TQueue QueuedEval -> NixEvalRequest -> IO (Either EvalFailure ByteString)
enqueueEval queue request = do
    queuedAt <- getMonotonicTimeNSec
    response <- newEmptyTMVarIO
    atomically $ writeTQueue queue (QueuedEval queuedAt request response)
    atomically $ takeTMVar response

newWorker :: ReplKind -> ReplWorkerPolicy -> IO ReplWorker
newWorker kind policy = do
    queue <- newTQueueIO
    let worker = ReplWorker kind queue policy
    void $ forkIO $ replWorkerLoop worker $ ReplWorkerState Nothing Nothing
    pure worker

replWorkerLoop :: ReplWorker -> ReplWorkerState -> IO ()
replWorkerLoop worker state =
    nextWorkerEvent worker state >>= handleWorkerEvent worker state >>= replWorkerLoop worker

nextWorkerEvent :: ReplWorker -> ReplWorkerState -> IO ReplWorkerEvent
nextWorkerEvent worker state = do
    awaitIdleTimeout <- case (replWorkerPolicy worker, workerActive state) of
        (HistoryRelease, Just _) -> do
            timedOut <- registerDelay (historySessionIdleSeconds * 1000000)
            pure $ readTVar timedOut >>= check
        _ -> pure retry
    atomically $
        (ReplacementFinished <$> maybe retry takeTMVar (workerReplacement state))
            `orElse` (EvalRequested <$> readTQueue (replWorkerQueue worker))
            `orElse` (IdleTimedOut <$ awaitIdleTimeout)

handleWorkerEvent :: ReplWorker -> ReplWorkerState -> ReplWorkerEvent -> IO ReplWorkerState
handleWorkerEvent worker state = \case
    ReplacementFinished (Right replacement) -> do
        logHandover worker (workerActive state) replacement
        mapM_ (forkIO . closeQuietly . activeSession) $ workerActive state
        pure $ ReplWorkerState (Just replacement) Nothing
    ReplacementFinished (Left err) -> do
        logWarning $ show (replWorkerKind worker) ++ " nix repl kept because its replacement failed to warm up: " ++ err
        pure $ ReplWorkerState (forgetRecentRequests <$> workerActive state) Nothing
    EvalRequested queued -> do
        active <- answerQueuedEval worker (workerActive state) queued
        case replWorkerPolicy worker of
            WarmHandover -> maintainWarmWorker worker state{workerActive = active}
            HistoryRelease -> do
                kept <- maybe (pure Nothing) (releaseOverHistoryLimit worker) active
                pure state{workerActive = kept}
    IdleTimedOut -> do
        mapM_ (closeQuietly . activeSession) $ workerActive state
        pure state{workerActive = Nothing}
  where
    forgetRecentRequests repl = repl{activeRecentRequests = []}

answerQueuedEval :: ReplWorker -> Maybe ActiveRepl -> QueuedEval -> IO (Maybe ActiveRepl)
answerQueuedEval worker current (QueuedEval queuedAt request response) = do
    started <- getMonotonicTimeNSec
    let requestFields = evalRequestFields request
        waitedMillis = (started - queuedAt) `div` 1000000
    logEvent "nix.eval.start" (requestFields ++ ["queued_ms" .= waitedMillis])
    (result, active) <- runRequestWithRetry True worker current request
    finished <- getMonotonicTimeNSec
    logEvent
        "nix.eval.finish"
        (requestFields ++ ["duration_ms" .= ((finished - started) `div` 1000000)] ++ evalResultFields result)
    atomically $ putTMVar response result
    pure active

evalRequestFields :: NixEvalRequest -> [Pair]
evalRequestFields request = case evalTarget request of
    EvalExpr exprText ->
        [ "output" .= outputName
        , "expr" .= summarizeForLog 240 exprText
        , "expr_len" .= flattenedLength exprText
        ]
    EvalInstallable installable attr ->
        [ "output" .= outputName
        , "installable" .= installable
        , "attr" .= attr
        ]
            ++ applyFields
  where
    outputName = case evalOutput request of
        EvalJson -> "json" :: String
        EvalRaw -> "raw"
    applyFields = case evalApply request of
        Nothing -> []
        Just applyExpr ->
            [ "apply" .= summarizeForLog 400 applyExpr
            , "apply_len" .= flattenedLength applyExpr
            ]

evalResultFields :: Either EvalFailure ByteString -> [Pair]
evalResultFields = \case
    Left (EvalError message) ->
        [ "outcome" .= ("error" :: String)
        , "error" .= summarizeForLog 240 message
        ]
    Left (EvalUnavailable message) ->
        [ "outcome" .= ("unavailable" :: String)
        , "error" .= summarizeForLog 240 message
        ]
    Right output ->
        [ "outcome" .= ("ok" :: String)
        , "bytes" .= BS.length output
        ]

flattenedLength :: String -> Int
flattenedLength = length . unwords . words

runRequestWithRetry :: Bool -> ReplWorker -> Maybe ActiveRepl -> NixEvalRequest -> IO (Either EvalFailure ByteString, Maybe ActiveRepl)
runRequestWithRetry mayRetry worker current request =
    maybe (openRepl worker) (pure . Right) current >>= \case
        Left err -> retryAfterDeath err
        Right repl -> do
            (outcome, served) <- serveRequest worker repl request
            case outcome of
                ReplSucceeded output -> pure (Right output, Just served)
                ReplFailed err -> pure (Left (classifyFailure err), Just served)
                ReplDied err -> do
                    closeQuietly $ activeSession served
                    retryAfterDeath err
  where
    retryAfterDeath err
        | mayRetry = runRequestWithRetry False worker Nothing request
        | otherwise = pure (Left (EvalUnavailable err), Nothing)

openRepl :: ReplWorker -> IO (Either String ActiveRepl)
openRepl worker =
    try (openSession $ replWorkerKind worker) >>= \case
        Left (err :: SomeException) -> pure $ Left $ "failed to start " ++ show (replWorkerKind worker) ++ " nix repl: " ++ show err
        Right session -> pure $ Right $ ActiveRepl session [] Nothing

serveRequest :: ReplWorker -> ActiveRepl -> NixEvalRequest -> IO (ReplOutcome, ActiveRepl)
serveRequest worker repl request = do
    outcome <-
        runRequest (activeSession repl) request
            `catch` \(err :: SomeException) -> pure $ ReplDied $ "nix repl session failed: " ++ show err
    served <- case (replWorkerPolicy worker, outcome) of
        (WarmHandover, ReplSucceeded _) -> measureOnceWarm repl{activeRecentRequests = recentRequests}
        _ -> pure repl
    pure (outcome, served)
  where
    recentRequests = take warmRequestCount $ request : filter (/= request) (activeRecentRequests repl)

hasFullWarmupWindow :: ActiveRepl -> Bool
hasFullWarmupWindow repl = length (activeRecentRequests repl) == warmRequestCount

hasReplacementThreshold :: ActiveRepl -> Bool
hasReplacementThreshold repl = case activeReplacementThresholdBytes repl of
    Just _ -> hasFullWarmupWindow repl
    Nothing -> False

maintainWarmWorker :: ReplWorker -> ReplWorkerState -> IO ReplWorkerState
maintainWarmWorker worker state = case workerActive state of
    Nothing -> pure state
    Just repl
        | hasReplacementThreshold repl -> startReplacementWhenOutgrown worker state
        | otherwise -> releaseOverWarmFallbackLimit worker state

releaseOverWarmFallbackLimit :: ReplWorker -> ReplWorkerState -> IO ReplWorkerState
releaseOverWarmFallbackLimit worker state = case workerActive state of
    Nothing -> pure state
    Just repl ->
        readSessionMemoryBytes (activeSession repl) >>= \case
            Just memoryBytes | memoryBytes > warmReplFallbackMemoryLimitBytes -> do
                closeQuietly $ activeSession repl
                logWarning $
                    show (replWorkerKind worker)
                        ++ " nix repl released at "
                        ++ formatMiB memoryBytes
                        ++ " RSS"
                pure state{workerActive = Nothing}
            _ -> pure state

measureOnceWarm :: ActiveRepl -> IO ActiveRepl
measureOnceWarm repl = case activeReplacementThresholdBytes repl of
    Nothing | hasFullWarmupWindow repl -> do
        warmBytes <- readSessionMemoryBytes $ activeSession repl
        pure repl{activeReplacementThresholdBytes = (2 *) <$> warmBytes}
    _ -> pure repl

startReplacementWhenOutgrown :: ReplWorker -> ReplWorkerState -> IO ReplWorkerState
startReplacementWhenOutgrown worker state = case state of
    ReplWorkerState (Just repl) Nothing
        | Just thresholdBytes <- activeReplacementThresholdBytes repl
        , hasFullWarmupWindow repl -> do
            memoryBytes <- readSessionMemoryBytes $ activeSession repl
            if maybe False (> thresholdBytes) memoryBytes
                then do
                    finished <- newEmptyTMVarIO
                    void $ forkIO $ mask $ \restore -> do
                        outcome <- try (restore $ warmReplacement worker (reverse $ activeRecentRequests repl))
                        atomically $ putTMVar finished $ case outcome of
                            Left (err :: SomeException) -> Left ("warm replacement thread failed: " ++ show err)
                            Right result -> result
                    pure state{workerReplacement = Just finished}
                else pure state
    _ -> pure state

warmReplacement :: ReplWorker -> [NixEvalRequest] -> IO (Either String ActiveRepl)
warmReplacement worker requests = openRepl worker >>= either (pure . Left) (`replay` requests)
  where
    replay repl [] = pure $ Right repl
    replay repl (request : rest) = do
        (outcome, served) <- serveRequest worker repl request
        case outcome of
            ReplSucceeded _ -> replay served rest
            ReplFailed err -> abandon served err
            ReplDied err -> abandon served err
    abandon repl err = closeQuietly (activeSession repl) >> pure (Left err)

releaseOverHistoryLimit :: ReplWorker -> ActiveRepl -> IO (Maybe ActiveRepl)
releaseOverHistoryLimit worker repl =
    readSessionMemoryBytes (activeSession repl) >>= \case
        Just memoryBytes | memoryBytes > historyReplMemoryLimitBytes -> do
            closeQuietly $ activeSession repl
            logWarning $ show (replWorkerKind worker) ++ " history nix repl released at " ++ formatMiB memoryBytes ++ " RSS"
            pure Nothing
        _ -> pure $ Just repl

classifyFailure :: String -> EvalFailure
classifyFailure message
    | any (`isInfixOf` map toLower message) unavailableFailureMarkers = EvalUnavailable message
    | otherwise = EvalError message

eitherFailureMessage :: Either EvalFailure ByteString -> Either String ByteString
eitherFailureMessage = either (Left . failureMessage) Right

failureMessage :: EvalFailure -> String
failureMessage = \case
    EvalError message -> message
    EvalUnavailable message -> message

logHandover :: ReplWorker -> Maybe ActiveRepl -> ActiveRepl -> IO ()
logHandover worker released replacement = do
    releasedBytes <- maybe (pure Nothing) (readSessionMemoryBytes . activeSession) released
    logLine $
        show (replWorkerKind worker)
            ++ " nix repl released at "
            ++ maybe "unknown" formatMiB releasedBytes
            ++ " RSS to a warm replacement with a threshold of "
            ++ maybe "unknown" formatMiB (activeReplacementThresholdBytes replacement)

closeQuietly :: ReplSession -> IO ()
closeQuietly session = closeSession session `catch` \(_ :: SomeException) -> pure ()

logWarning :: String -> IO ()
logWarning message = logLine $ "Warning: " ++ message

logLine :: String -> IO ()
logLine message = putStrLn message `catch` \(_ :: SomeException) -> pure ()

formatMiB :: Integer -> String
formatMiB bytes = show (bytes `div` (1024 * 1024)) ++ " MiB"
