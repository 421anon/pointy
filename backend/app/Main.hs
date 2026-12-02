{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Agent.Git (sweepStaleRunningSessions)
import Agent.Sandbox (prepareAgentCgroup)
import App (runServerWithDrain)
import Config (loadConfig, resolveConfigPath, warnMissingProviderKeys)
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever)
import Control.Monad.Except (runExceptT)
import Effects (holdExistingGcRoots, retryPendingReleases, retryPendingSettles)
import Handlers.RunStep (restoreJobsFromSlurm)
import Handlers.Storage (withPathMutationLock)
import Handlers.Statuses (restoreRunningStatuses)
import Interpreters.Production (runProduction)
import RunLedger (initRunLedger)
import SlurmWatch (startSlurmWatch)
import StorageReclaim (runReclaimer)
import Data.Maybe (fromMaybe)
import System.Environment (lookupEnv)
import System.IO (BufferMode (..), hSetBuffering, stdout)
import Text.Read (readMaybe)
import UserRepo (ensureUserRepo, fetchRepo)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    putStrLn "Loading configuration..."
    configPath <- resolveConfigPath
    config <- loadConfig configPath
    warnMissingProviderKeys config
    putStrLn "Limiting agent sandbox memory..."
    prepareAgentCgroup
    putStrLn "Ensuring user repo is configured..."
    ensureUserRepo config
    putStrLn "Loading run diagnostics ledger..."
    initRunLedger
    putStrLn "Resetting stale agent runner state..."
    sweepStaleRunningSessions

    putStrLn "Fetching repository updates..."
    fetchResult <- runExceptT fetchRepo
    case fetchResult of
        Left err -> putStrLn $ "Warning: Failed to fetch repository: " ++ err
        Right () -> putStrLn "Repository fetched successfully."

    listenHost <- fromMaybe "127.0.0.1" <$> lookupEnv "POINTY_LISTEN_HOST"
    portText <- lookupEnv "POINTY_LISTEN_PORT"
    let listenPort = maybe 8081 id (portText >>= readMaybe) :: Int
    putStrLn ("Starting server on " ++ listenHost ++ ":" ++ show listenPort ++ "...")
    runServerWithDrain runProduction id listenHost listenPort afterServerStart
  where
    afterServerStart = do
        putStrLn "Server listening."
        putStrLn "Starting Slurm event watcher..."
        startSlurmWatch
        _ <- forkIO $ do
            putStrLn "Restoring slurm jobs..."
            runProduction restoreJobsFromSlurm
            putStrLn "Slurm jobs restored."
            putStrLn "Retrying pending shared-store releases..."
            runProduction retryPendingReleases
            runProduction retryPendingSettles
            putStrLn "Pending shared-store operations retried."
            putStrLn "Restoring running statuses..."
            runProduction restoreRunningStatuses
            putStrLn "Running statuses restored."
        _ <- forkIO holdGcRootsUntilHeld
        _ <- forkIO runReclaimer
        _ <- forkIO $ forever $ do
            threadDelay settleRetryMicros
            runProduction retryPendingReleases
            runProduction retryPendingSettles
        pure ()

settleRetryMicros :: Int
settleRetryMicros = 60 * 1000000

holdGcRootsUntilHeld :: IO ()
holdGcRootsUntilHeld = do
    putStrLn "Holding existing GC roots in the shared store..."
    held <- withPathMutationLock (runProduction holdExistingGcRoots)
    if held
        then putStrLn "Existing GC roots held."
        else do
            threadDelay settleRetryMicros
            holdGcRootsUntilHeld
