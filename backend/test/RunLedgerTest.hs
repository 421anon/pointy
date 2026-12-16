{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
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
    platformFailureSummary,
    platformStoppedSummary,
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
            InfraFailure
            SubmissionFailed
            101
            platformFailureSummary
            "sbatch failed (exit ExitFailure 4): Memory specification cannot be satisfied"
    reloadRunLedger
    subAttempt <- lookupAttemptByCertDrv "/nix/store/aaaa-step-101.drv"
    assertEqual "submission failure domain" (Just InfraFailure) (subAttempt >>= attemptDomain)
    assertEqual "submission failure kind" (Just SubmissionFailed) (subAttempt >>= attemptKind)
    assertEqual "submission summary is plain" (Just platformFailureSummary) (subAttempt >>= attemptSummary)
    assertEqual "submission raw error kept for operators" (Just "sbatch failed (exit ExitFailure 4): Memory specification cannot be satisfied") (subAttempt >>= attemptOutput)

    _ <-
        recordRunEnqueued
            102
            "commit-b"
            "/nix/store/bbbb-step-102.drv"
            "/nix/store/bbbb-step-102"
            "pointy-nix-build-bbbb"
            ["9001"]
    recordTerminalStates [TerminalState "9001" "pointy-nix-build-bbbb" "OUT_OF_MEMORY" Nothing]
    _ <-
        recordRunFailed
            102
            "commit-b"
            "/nix/store/bbbb-step-102.drv"
            "/nix/store/bbbb-step-102"
            InfraFailure
            ClusterKilled
            platformStoppedSummary
            (Just (StepRef 102 "memhog" StageBuild))
            []
            (Just platformStoppedSummary)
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
    assertBool "by-step summary names the platform cause" ("cause: platform" `T.isInfixOf` summaryText)
    assertBool "by-step summary carries the plain platform message" (("summary: " <> platformStoppedSummary) `T.isInfixOf` summaryText)
    assertBool "by-step summary keeps the log file for operators" ("log_file: logs/" `T.isInfixOf` summaryText)
    assertBool "by-step summary hides the job id" (not ("slurm_job_id" `T.isInfixOf` summaryText))
    assertBool "by-step summary hides the cluster state" (not ("slurm_state" `T.isInfixOf` summaryText))
    assertBool "by-step summary hides the attempt id" (not ("attempt_id" `T.isInfixOf` summaryText))
    assertBool "by-step summary hides the certificate" (not ("certificate" `T.isInfixOf` summaryText))
    assertBool "by-step summary hides the failure kind" (not ("kind:" `T.isInfixOf` summaryText))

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
            platformFailureSummary
            Nothing
            []
            (Just platformFailureSummary)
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
    summary105 <- TIO.readFile (ledgerDir </> "by-step" </> "105.txt")
    assertBool "own step failure names the step cause" ("cause: step" `T.isInfixOf` summary105)
    assertBool "own step failure keeps the recorded summary" ("summary: line 50" `T.isInfixOf` summary105)

    _ <-
        recordRunFailed
            107
            "commit-g"
            "/nix/store/gggg-step-107.drv"
            "/nix/store/gggg-step-107"
            UserFailure
            UpstreamFailed
            "step 101 build failed"
            (Just (StepRef 101 "upstream" StageBuild))
            [StepRef 101 "upstream" StageBuild]
            (Just "step 101 build failed")
            (Just "upstream log line\n")
    summary107 <- TIO.readFile (ledgerDir </> "by-step" </> "107.txt")
    assertBool "upstream failure names the upstream step" ("cause: upstream step 101" `T.isInfixOf` summary107)
    assertBool "upstream failure keeps the log file" ("log_file: logs/" `T.isInfixOf` summary107)

    recorded103 <- recordedStepStatus "/nix/store/cccc-step-103"
    assertEqual "recordedStepStatus returns summary" (Just ("failure", Just platformFailureSummary)) recorded103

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

    forM_ [1 .. 300 :: Int] $ \n -> do
        let drv = "/nix/store/hhhh-step-" ++ show n ++ ".drv"
            out = "/nix/store/hhhh-step-" ++ show n
        _ <- recordRunEnqueued (1000 + n) "commit-h" drv out (T.pack ("pointy-nix-build-h" ++ show n)) [T.pack (show (20000 + n))]
        recordRunSucceeded (1000 + n) "commit-h" drv out
    journalLines <- length . BC.lines <$> BC.readFile (ledgerDir </> "runs.jsonl")
    assertBool "superseded journal lines are compacted away" (journalLines < 600)
    reloadRunLedger
    early <- lookupAttemptByStepId 1001
    assertEqual "an attempt recorded before compaction survives a reload" (Just AttemptSucceeded) (attemptState <$> early)
    late <- lookupAttemptByStepId 1300
    assertEqual "an attempt recorded after compaction survives a reload" (Just "20300") (late >>= attemptJobId)

    _ <- recordRunEnqueued 3001 "commit-k" "/nix/store/kkkk-step-3001.drv" "/nix/store/kkkk-step-3001" "pointy-nix-build-k3001" ["30001"]
    forM_ [1 .. 2500 :: Int] $ \n -> do
        _ <- recordRunEnqueued 3002 "commit-k" "/nix/store/kkkk-step-3002.drv" "/nix/store/kkkk-step-3002" "pointy-nix-build-k3002" [T.pack (show (40000 + n))]
        recordRunSucceeded 3002 "commit-k" "/nix/store/kkkk-step-3002.drv" "/nix/store/kkkk-step-3002"
    reloadRunLedger
    quiet <- lookupAttemptByStepId 3001
    assertEqual "a step's only attempt survives any number of runs of another step" (Just "30001") (quiet >>= attemptJobId)
    rerun <- lookupAttemptByStepId 3002
    assertEqual "the latest rerun of a target is the one kept" (Just "42500") (rerun >>= attemptJobId)
    rerunLines <- length . BC.lines <$> BC.readFile (ledgerDir </> "runs.jsonl")
    assertBool "rerunning a target does not grow the journal past one compaction's worth" (rerunLines < 302 + 2 * 256 + 2)

    clearRunLedger
    BC.writeFile
        (ledgerDir </> "runs.snapshot.json")
        "{\"attempts\":[{\"id\":\"legacy-1\",\"stepId\":2001,\"commit\":\"commit-l\",\"certDrv\":\"/nix/store/llll-step-2001.drv\",\"certOut\":\"/nix/store/llll-step-2001\",\"buildKey\":\"pointy-nix-build-llll\",\"state\":\"succeeded\",\"startedAt\":\"2026-11-01T10:00:00Z\"}],\"slurmJobs\":{}}"
    reloadRunLedger
    migrated <- lookupAttemptByStepId 2001
    assertEqual "an attempt from an earlier version's snapshot is loaded" (Just "legacy-1") (attemptId <$> migrated)
    snapshotKept <- doesFileExist (ledgerDir </> "runs.snapshot.json")
    assertBool "the earlier version's snapshot is folded into the journal and removed" (not snapshotKept)
    BC.appendFile (ledgerDir </> "runs.jsonl") "not json\n{\"type\":\"attempt\",\"attempt\":{\"id\":\"future-1\",\"stepId\":2002,\"kind\":\"from-a-later-version\"}}\n"
    reloadRunLedger
    survivor <- lookupAttemptByStepId 2001
    assertEqual "an unreadable journal line costs only itself" (Just "legacy-1") (attemptId <$> survivor)

assertBool :: String -> Bool -> IO ()
assertBool label ok = unless ok (fail label)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
    | actual == expected = pure ()
    | otherwise = fail $ label ++ ": expected " ++ show expected ++ ", got " ++ show actual
