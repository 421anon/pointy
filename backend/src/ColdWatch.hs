{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module ColdWatch (
    WatchOutcome (..),
    startColdWatch,
    watchOnce,
) where

import ColdProvider (ColdStatusReport (..))
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (race, wait, withAsync)
import Control.Exception (IOException, SomeAsyncException, SomeException, catch, displayException, finally, fromException, throwIO, try)
import Control.Monad (forM_, unless, void)
import Data.Aeson (FromJSON (..), decodeStrict, withObject, (.:), (.:?), (.!=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Handlers.Cold (recordAndBroadcastColdStatus)
import Interpreters.Production (coldStorageCommand)
import StorageBus (awaitTrackedPathsChange, setColdWatchConnected, trackedPathsSnapshot)
import StoreReleaseSignal (requestStoreReleaseRetry)
import System.Exit (ExitCode (..))
import System.IO (Handle, hFlush)
import System.Process (CreateProcess (..), StdStream (..), proc, terminateProcess, waitForProcess, withCreateProcess)

data ColdWatchReport = ColdWatchReport
    { watchReportPath :: Text
    , watchReportStatus :: ColdStatusReport
    , watchReportLocalChanged :: Bool
    }
    deriving (Eq, Show)

instance FromJSON ColdWatchReport where
    parseJSON value =
        withObject "cold storage watch event" (\object ->
            ColdWatchReport
                <$> object .: "path"
                <*> parseJSON value
                <*> object .:? "localChanged" .!= False) value

parseColdWatchReport :: BS.ByteString -> Maybe ColdWatchReport
parseColdWatchReport = decodeStrict

applyColdWatchReport :: ColdWatchReport -> IO ()
applyColdWatchReport report =
    recordAndBroadcastColdStatus (watchReportPath report) dataset (Just status) (watchReportLocalChanged report)
  where
    ColdStatusReport status dataset = watchReportStatus report

data WatchOutcome = WatchOutcome
    { watchReceivedStatus :: Bool
    , watchFailure :: Maybe Text
    }
    deriving (Eq, Show)

startColdWatch :: IO ()
startColdWatch = do
    command <- coldStorageCommand
    case command of
        Nothing -> pure ()
        Just program -> void $ forkIO (supervise program initialBackoffMicros)

supervise :: FilePath -> Int -> IO ()
supervise program delay = do
    outcome <- watchOnce program `catch` handleFailure
    case watchFailure outcome of
        Just message -> putStrLn ("cold storage watch: " ++ T.unpack message)
        Nothing -> pure ()
    let received = watchReceivedStatus outcome
        nextDelay = if received then initialBackoffMicros else min maxBackoffMicros (delay * 2)
    threadDelay (if received then initialBackoffMicros else delay)
    supervise program nextDelay
  where
    handleFailure (err :: SomeException) = case fromException err of
        Just async -> throwIO (async :: SomeAsyncException)
        Nothing -> pure (WatchOutcome False (Just (T.pack (displayException err))))

initialBackoffMicros :: Int
initialBackoffMicros = 1000000

maxBackoffMicros :: Int
maxBackoffMicros = 60000000

watchOnce :: FilePath -> IO WatchOutcome
watchOnce program = do
    outcome <-
        try @IOException $
            withCreateProcess (proc program ["watch"]){std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe} $ \input output errors processHandle ->
                case (input, output, errors) of
                    (Just inputHandle, Just outputHandle, Just errorHandle) -> do
                        setColdWatchConnected True
                        (stream, exitCode, stderrText) <-
                            ( do
                                withAsync (BS.hGetContents errorHandle) $ \stderrAsync -> do
                                    stream <- race (readStatuses outputHandle) (writeSubscriptions inputHandle)
                                    terminateProcess processHandle
                                    code <- waitForProcess processHandle
                                    stderrBytes <- wait stderrAsync
                                    pure (stream, code, TE.decodeUtf8Lenient stderrBytes)
                            )
                                `finally` ( do
                                    setColdWatchConnected False
                                    void (try @IOException (terminateProcess processHandle))
                                )
                        pure (watchOutcome stream exitCode stderrText)
                    _ -> do
                        terminateProcess processHandle
                        void (waitForProcess processHandle)
                        pure (WatchOutcome False (Just "cold storage watch produced no pipes"))
    pure $ either (\err -> WatchOutcome False (Just (T.pack (displayException err)))) id outcome
  where
    watchOutcome stream exitCode stderrText =
        let (received, streamFailure) = case stream of
                Left statuses -> (statuses, Nothing)
                Right streamError -> (False, streamError)
            exitFailure = case exitCode of
                ExitSuccess -> Nothing
                ExitFailure code ->
                    Just $
                        fromMaybe
                            ("cold storage watch command exited with code " <> T.pack (show code))
                            (firstStderrLine stderrText)
            failure = streamFailure <|> exitFailure <|> Just "cold storage watch stream ended"
         in WatchOutcome received failure

firstStderrLine :: Text -> Maybe Text
firstStderrLine stderrText = case filter (not . T.null) (map T.strip (T.lines stderrText)) of
    line : _ -> Just line
    [] -> Nothing

readStatuses :: Handle -> IO Bool
readStatuses output = go False
  where
    go received = do
        line <- try @IOException (BC.hGetLine output)
        case line of
            Left _ -> pure received
            Right bytes -> case parseColdWatchReport bytes of
                Nothing -> go received
                Just report -> do
                    applyColdWatchReport report
                    unless received requestStoreReleaseRetry
                    go True

writeSubscriptions :: Handle -> IO (Maybe Text)
writeSubscriptions input = do
    outcome <- try @IOException (writeTrackedPaths input)
    pure $ either (\err -> Just (T.pack (displayException err))) (const Nothing) outcome

writeTrackedPaths :: Handle -> IO ()
writeTrackedPaths input = do
    (initial, version) <- trackedPathsSnapshot
    writePaths initial
    loop version initial
  where
    loop version sent = do
        (paths, next) <- awaitTrackedPathsChange version
        let fresh = paths `Set.difference` sent
        writePaths fresh
        loop next (Set.union sent fresh)
    writePaths paths =
        forM_ (Set.toList paths) $ \path -> do
            BC.hPutStrLn input (TE.encodeUtf8 path)
            hFlush input
