{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Logging (logEvent, summarizeForLog) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (SomeException, bracket, catch, try)
import Control.Monad (forM_, when)
import Data.Aeson (encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, getHomeDirectory, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (AppendMode), hClose, hFlush, openFile)
import System.IO.Unsafe (unsafePerformIO)

maxEventLogBytes :: Integer
maxEventLogBytes = 20 * 1024 * 1024

maxEventLogBackups :: Int
maxEventLogBackups = 20

data LoggerState
    = LoggerUninitialized
    | LoggerDisabled
    | LoggerReady FilePath Integer

{-# NOINLINE eventLoggerRef #-}
eventLoggerRef :: MVar LoggerState
eventLoggerRef = unsafePerformIO (newMVar LoggerUninitialized)

logEvent :: String -> [Pair] -> IO ()
logEvent kind fields = do
    now <- getCurrentTime
    let record =
            object $
                [ "ts" .= iso8601Show now
                , "kind" .= kind
                ]
                    ++ fields
        line = LBS.toStrict (encode record)
    outcome <- try @SomeException $ modifyMVar_ eventLoggerRef (appendEventLine line)
    case outcome of
        Left (_ :: SomeException) -> pure ()
        Right () -> pure ()

appendEventLine :: ByteString -> LoggerState -> IO LoggerState
appendEventLine line state = case state of
    LoggerDisabled -> pure LoggerDisabled
    LoggerUninitialized -> do
        mPath <- resolveEventLogPath
        case mPath of
            Nothing -> pure LoggerDisabled
            Just path -> do
                createDirectoryIfMissing True (takeDirectory path)
                exists <- doesFileExist path
                size <- if exists then getFileSize path else pure 0
                appendToFile line path size
    LoggerReady path size -> appendToFile line path size

appendToFile :: ByteString -> FilePath -> Integer -> IO LoggerState
appendToFile line path size = do
    let lineLength = fromIntegral (BS.length line) + 1
        writeLine = bracket (openFile path AppendMode) hClose $ \handle -> do
            BS.hPut handle line
            BS.hPut handle (BS.singleton 10)
            hFlush handle
    if size > 0 && size + lineLength > maxEventLogBytes
        then do
            rotateFiles path
            written <- try @SomeException writeLine
            case written of
                Right () -> pure $ LoggerReady path lineLength
                Left (_ :: SomeException) -> do
                    remaining <- eventLogSize path
                    pure $ LoggerReady path remaining
        else do
            writeLine
            pure $ LoggerReady path (size + lineLength)

eventLogSize :: FilePath -> IO Integer
eventLogSize path =
    (do
         exists <- doesFileExist path
         if exists then getFileSize path else pure 0)
        `catch` \(_ :: SomeException) -> pure 0

resolveEventLogPath :: IO (Maybe FilePath)
resolveEventLogPath = do
    override <- lookupEnv "POINTY_EVENT_LOG"
    case override of
        Just "" -> pure Nothing
        Just path -> pure (Just path)
        Nothing -> do
            home <- getHomeDirectory
            pure $ Just (home </> ".local" </> "state" </> "pointy" </> "logs" </> "events.jsonl")

rotateFiles :: FilePath -> IO ()
rotateFiles path = do
    let backup :: Int -> FilePath
        backup n = path ++ "." ++ show n
    removeIfExists (backup maxEventLogBackups)
    forM_ [maxEventLogBackups - 1, maxEventLogBackups - 2 .. 1] $ \n ->
        renameIfExists (backup n) (backup (n + 1))
    renameIfExists path (backup 1)

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
    exists <- doesFileExist path
    when exists (removeFile path)

renameIfExists :: FilePath -> FilePath -> IO ()
renameIfExists from to = do
    exists <- doesFileExist from
    when exists (renameFile from to)

summarizeForLog :: Int -> String -> String
summarizeForLog limit message =
    if length flattened <= limit
        then flattened
        else take limit flattened ++ "... (len=" ++ show (length flattened) ++ ")"
  where
    flattened = unwords (words message)
