{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Agent.Git (sweepStaleRunningSessions)
import Agent.Sandbox (prepareAgentCgroup)
import App (runServerWithDrain)
import Config (loadConfig, resolveConfigPath, warnMissingProviderKeys)
import Control.Concurrent (forkIO)
import Control.Monad.Except (runExceptT)
import Effects (holdExistingGcRoots)
import Handlers.RunStep (restoreJobsFromSlurm)
import Handlers.Storage (withPathMutationLock)
import Handlers.Statuses (restoreRunningStatuses)
import Interpreters.Production (runProduction)
import RunLedger (initRunLedger)
import SlurmWatch (startSlurmWatch)
import StorageReclaim (runReclaimer)
import StoreReleaseRetry (retryStoreReleasePending, startStoreReleaseRetry)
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
        startStoreReleaseRetry
        _ <- forkIO $ do
            putStrLn "Restoring slurm jobs..."
            runProduction restoreJobsFromSlurm
            putStrLn "Slurm jobs restored."
            putStrLn "Retrying pending shared-store operations..."
            retryStoreReleasePending
            putStrLn "Pending shared-store operations retried."
            putStrLn "Restoring running statuses..."
            runProduction restoreRunningStatuses
            putStrLn "Running statuses restored."
        _ <- forkIO holdGcRoots
        _ <- forkIO runReclaimer
        pure ()

holdGcRoots :: IO ()
holdGcRoots = do
    putStrLn "Holding existing GC roots in the shared store..."
    held <- withPathMutationLock (runProduction holdExistingGcRoots)
    putStrLn $
        if held
            then "Existing GC roots held."
            else "Existing GC roots will be held when the shared store is reachable again."
