{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString.Char8 as BC
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import JobOutcome (TerminalState (..), recordTerminalStates)
import RunLedger (
    AttemptState (..),
    FailureDomain (..),
    FailureKind (..),
    RunAttempt (..),
    clearRunLedger,
    lookupAttemptByBuildKey,
    lookupAttemptByCertDrv,
    lookupAttemptByCertOut,
    lookupAttemptByStepId,
    readAttemptLog,
    recordRunEnqueued,
    recordRunFailed,
    recordRunSubmissionFailure,
    recordRunSucceeded,
    recordedStepStatus,
    reloadRunLedger,
    stepLogFromAttempt,
 )
import StepLog (BuildRef (..), BuildStage (..), StepBuild (..), StepLogView (..))
import System.Directory (doesFileExist)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

main :: IO ()
main =
    withSystemTempDirectory "run-ledger-test" $ \ledgerDir ->
        bracket
            (lookupEnv "POINTY_RUN_LEDGER_DIR")
            (maybe (unsetEnv "POINTY_RUN_LEDGER_DIR") (setEnv "POINTY_RUN_LEDGER_DIR"))
            $ \_ -> do
                setEnv "POINTY_RUN_LEDGER_DIR" ledgerDir
                clearRunLedger
                runTests ledgerDir

runTests :: FilePath -> IO ()
runTests ledgerDir = do
    _ <-
        recordRunSubmissionFailure
            101
            "commit-a"
            "/nix/store/aaaa-step-101.drv"
            "/nix/store/aaaa-step-101"
            "sbatch failed (exit ExitFailure 4): Memory specification cannot be satisfied"
    reloadRunLedger
    subAttempt <- lookupAttemptByCertDrv "/nix/store/aaaa-step-101.drv"
    assertEqual "submission failure domain" (Just InfraFailure) (subAttempt >>= attemptDomain)
    assertEqual "submission failure kind" (Just SubmissionFailed) (subAttempt >>= attemptKind)
    assertEqual "submission summary is first line" (Just "sbatch failed (exit ExitFailure 4): Memory specification cannot be satisfied") (subAttempt >>= attemptSummary)

    _ <-
        recordRunEnqueued
            102
            "commit-b"
            "/nix/store/bbbb-step-102.drv"
            "/nix/store/bbbb-step-102"
            "pointy-nix-build-bbbb"
            ["9001"]
    recordTerminalStates [TerminalState "9001" "pointy-nix-build-bbbb" "OUT_OF_MEMORY"]
    _ <-
        recordRunFailed
            102
            "commit-b"
            "/nix/store/bbbb-step-102.drv"
            "/nix/store/bbbb-step-102"
            InfraFailure
            ClusterKilled
            "The cluster killed the build because it exceeded its memory limit (OUT_OF_MEMORY)."
            (Just (StepRef 102 "memhog" StageBuild))
            []
            (Just "The cluster killed the build because it exceeded its memory limit (OUT_OF_MEMORY).")
            (Just "partial stdout line 1\nslurmstepd: error: Detected 1 oom_kill event\n")

    reloadRunLedger
    oomAttempt <- lookupAttemptByCertOut "/nix/store/bbbb-step-102"
    assertEqual "reloaded OOM job id" (Just "9001") (oomAttempt >>= attemptJobId)
    assertEqual "reloaded OOM slurm state" (Just "OUT_OF_MEMORY") (oomAttempt >>= attemptSlurmState)
    assertEqual "reloaded OOM kind" (Just ClusterKilled) (oomAttempt >>= attemptKind)
    rawBytes <- maybe (pure Nothing) readAttemptLog oomAttempt
    assertEqual "raw log file survived reload" (Just "partial stdout line 1\nslurmstepd: error: Detected 1 oom_kill event\n") rawBytes

    summaryExists <- doesFileExist (ledgerDir </> "by-step" </> "102.txt")
    assertBool "by-step summary file exists" summaryExists
    summaryText <- TIO.readFile (ledgerDir </> "by-step" </> "102.txt")
    assertBool "by-step summary includes job id" ("slurm_job_id: 9001" `T.isInfixOf` summaryText)
    assertBool "by-step summary includes slurm state" ("slurm_state: OUT_OF_MEMORY" `T.isInfixOf` summaryText)
    assertBool "by-step summary includes log file" ("log_file: logs/" `T.isInfixOf` summaryText)

    staleAttempt <- lookupAttemptByStepId 102
    staleView <- maybe (fail "missing step 102 attempt") (stepLogFromAttempt [StepBuild 102 "memhog" "/nix/store/bbbb-step-102-inner.drv" (Just "/nix/store/bbbb-step-102.drv") []] True) staleAttempt
    assertEqual "stale flag is propagated" True (viewStale staleView)
    assertEqual "stale view domain" (Just "infra") (viewDomain staleView)
    assertEqual "stale view kind" (Just "cluster-killed") (viewKind staleView)
    assertEqual "stale view commit" (Just "commit-b") (viewCommit staleView)
    assertEqual "stale view jobId" (Just "9001") (viewJobId staleView)

    _ <-
        recordRunEnqueued
            103
            "commit-c"
            "/nix/store/cccc-step-103.drv"
            "/nix/store/cccc-step-103"
            "pointy-nix-build-cccc"
            ["9002"]
    _ <-
        recordRunFailed
            103
            "commit-c"
            "/nix/store/cccc-step-103.drv"
            "/nix/store/cccc-step-103"
            InfraFailure
            RunnerOrPublishFailed
            "Build failed without a Nix build log (Slurm state: FAILED)."
            Nothing
            []
            (Just "Build failed without a Nix build log (Slurm state: FAILED).")
            Nothing
    pubAttempt <- lookupAttemptByBuildKey "pointy-nix-build-cccc"
    assertEqual "runner/publish failure state" (Just AttemptFailed) (attemptState <$> pubAttempt)
    assertEqual "runner/publish failure kind" (Just RunnerOrPublishFailed) (pubAttempt >>= attemptKind)

    _ <-
        recordRunEnqueued
            104
            "commit-d"
            "/nix/store/dddd-step-104.drv"
            "/nix/store/dddd-step-104"
            "pointy-nix-build-dddd"
            ["9003"]
    recordRunSucceeded 104 "commit-d" "/nix/store/dddd-step-104.drv" "/nix/store/dddd-step-104"
    reloadRunLedger
    okAttempt <- lookupAttemptByStepId 104
    assertEqual "succeeded state persists across reload" (Just AttemptSucceeded) (attemptState <$> okAttempt)
    assertEqual "succeeded job id kept" (Just "9003") (okAttempt >>= attemptJobId)

    let largeLog = BC.unlines [BC.pack ("line " ++ show n) | n <- [1 .. 50 :: Int]]
    _ <-
        recordRunFailed
            105
            "commit-e"
            "/nix/store/eeee-step-105.drv"
            "/nix/store/eeee-step-105"
            UserFailure
            StepBuildFailed
            "line 50"
            (Just (StepRef 105 "worker" StageBuild))
            []
            Nothing
            (Just largeLog)
    view105 <- maybe (fail "missing step 105 attempt") (stepLogFromAttempt [] False) =<< lookupAttemptByStepId 105
    assertBool "empty output falls back to raw log sections" ("line 50" `T.isInfixOf` viewOutput view105)

    recorded103 <- recordedStepStatus "/nix/store/cccc-step-103"
    assertEqual "recordedStepStatus returns summary" (Just ("failure", Just "Build failed without a Nix build log (Slurm state: FAILED).")) recorded103

    let hugeLog = BC.replicate (2 * 1024 * 1024 + 50000) 'x'
    hugeAttempt <-
        recordRunFailed
            106
            "commit-f"
            "/nix/store/ffff-step-106.drv"
            "/nix/store/ffff-step-106"
            UserFailure
            StepBuildFailed
            "oversized log"
            (Just (StepRef 106 "huge" StageBuild))
            []
            Nothing
            (Just hugeLog)
    storedHuge <- readAttemptLog hugeAttempt
    assertBool "oversized raw log is bounded and marked" (maybe False (\bs -> "... [log truncated;" `BC.isInfixOf` bs) storedHuge)

    clearRunLedger
    cleared <- lookupAttemptByStepId 102
    assertEqual "clearRunLedger empties index and disk" Nothing cleared

assertBool :: String -> Bool -> IO ()
assertBool label ok = unless ok (fail label)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
    | actual == expected = pure ()
    | otherwise = fail $ label ++ ": expected " ++ show expected ++ ", got " ++ show actual
