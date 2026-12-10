{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import BuildLog (buildStepStore, rawStatusesBatched, validPaths)
import BuildStatus (StepPaths (..), checkStatus)
import ColdProvider (ColdFile (..), ColdFileState (..), ColdStatus (..), OffloadProgress (..))
import ColdWatch (watchOnce)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently)
import Control.Monad (when)
import Data.Aeson (Value (..), eitherDecode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import Data.List (nub)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effects (ColdStorage (..), Nix (..), Slurm (..), SlurmQuery (..), StoreRelease (..), holdExistingGcRoots, pathPresent, retryPendingReleases, retryPendingSettles, rootStorePath, settleJobs)
import Fixture.Document (FixtureDocument (..))
import Interpreters.Fixture (newFixtureState, runFixture)
import Handlers.Storage (HeadStep (..), RunningJob (..), runningRefusal, runningStepStates, stepInputClosures)
import qualified Handlers.Storage as Storage
import Interpreters.Production (coldStorageFailure, holdArgs, settleJobArgs, settleUploadArgs, storeReleaseArgs)
import qualified Released
import Released (forgetHolds, forgetPendingReleases, forgetSettleJobs, forgetSettleUpload, isPendingHold, isPendingRelease, isReleased, markReleased, pendingHolds, pendingReleases, pendingSettleJobs, pendingSettleUploads, releasedPaths, rememberHolds, rememberPendingReleases, rememberSettleJobs, rememberSettleUpload)
import ReclaimWake (awaitReclaimWake)
import SlurmWatch (TerminalJob (..), WatchEvent (..), applyWatchEvent)
import StoreReleaseSignal (takeStoreReleaseRetryRequest)
import System.Directory (createDirectoryIfMissing, createFileLink, doesPathExist, emptyPermissions, removePathForcibly, setOwnerExecutable, setOwnerReadable, setPermissions)
import System.Environment (setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Exit (ExitCode (..))
import System.Timeout (timeout)
import BuildRunner (BuildKey (..), JobComment (..), JobId (..), StepRequirements (..), buildKeyForOutPath, encodeJobComment, parseSlurmJobLine, submitAndWait, unBuildKey, unJobId)
import StepEvaluations (CachedStep (..), EvaluationRecord, RevisionKind (..), StepEvaluations, decodeEvaluationLog, emptyStepEvaluations, encodeEvaluationRecords, evaluateKeyedSteps, recordEvaluation, stepAtCommit, stepRevisionRoots)
import StorageBus (ColdRecheck (..), OffloadState (..), StorageBlocker (..), StorageCapacity (..), StorageRevision (..), coldStatusPathsToCheck, deletionRefusals, knownColdCapacity, knownColdDatasets, knownColdStatuses, parseStorageCapacity, recordColdStatus, revisionMovable, trackPaths)
import StorageGraph (PathInfo (..), RevisionAccount (..), StoreAccounting (..), accountStore)
import StorageHistory (ColdSummary (..), RevisionSeed (..), parseHistory, revisionsFromHistory, summarizeCold)
import StorageReclaim (keptOutputMessage, pendingReclaims, reclaimPending, scheduleReclaims)

main :: IO ()
main = withSystemTempDirectory "storage-center-test" $ \home -> do
    setEnv "HOME" home
    let configPath = home ++ "/config.json"
    writeFile configPath "{\"user-repo\": {\"url\": \"git@example.invalid:repo\", \"keyfile\": \"/dev/null\", \"branch\": \"main\"}}"
    setEnv "POINTY_CONFIG_PATH" configPath
    checkHistoryParsing
    checkRevisions
    checkEvaluationLog
    checkKeyedHistory
    checkHeadSteps
    checkStoreAccounting
    checkNonOutputRootAccounting
    checkStoreUnavailable
    checkBlockerShape
    checkRunningBlocker
    checkRunningClosures home
    checkCold
    checkUploadCold
    checkColdWatch home
    checkColdStatusPaths
    checkColdCapacity
    checkSubmitSingleFlight
    checkSettleEveryJobId
    checkReclaim home
    checkLiveOutputs
    checkRevisionRoots
    checkUploadPreservation
    checkRevisionMovable
    checkCapacity
    checkCertificationRequiresOutput
    checkValidityBatchSkipsNonStorePaths
    checkRevisionBlockScope
    checkStoreReleaseArgs
    checkSettleArgs
    checkOffloadFailure
    checkHoldRetry
    checkReleaseRetryAfterPublisherSuccess
    checkReclaimerWakesOnJobEnd
    checkHoldExistingGcRoots home
    checkRootStorePathHold home
    checkReleaseOfRerootedPath home
    checkReleasedSet

checkStoreUnavailable :: IO ()
checkStoreUnavailable = do
    result <- runEff $ interpret (\_ op -> case op of
        RunNixCli ("path-info" : "--offline" : "--json" : _) -> pure (ExitFailure 1, "", "daemon disconnected")
        RunNixCli _ -> pure (ExitFailure 1, "", "query failed")
        _ -> error "unexpected nix operation") (Storage.pathInfos ["/nix/store/root"])
    assertEqual "an unavailable store is not an empty closure" (Left "Cannot check which store paths are valid: daemon disconnected") result
    partial <- runEff $ interpret (\_ op -> case op of
        RunNixCli ["path-info", "--offline", "--json", "/nix/store/live", "/nix/store/gone"] -> pure (ExitSuccess, "{\"/nix/store/live\":{\"narSize\":42},\"/nix/store/gone\":null}", "")
        RunNixCli args
            | last args == "/nix/store/live" -> pure (ExitSuccess, "{\"/nix/store/live\":{\"narSize\":42}}", "")
            | otherwise -> pure (ExitFailure 1, "", "invalid path")
        _ -> error "unexpected nix operation") (Storage.pathInfos ["/nix/store/live", "/nix/store/gone"])
    assertEqual "confirmed missing paths do not hide live roots" (Right (Map.singleton "/nix/store/live" (PathInfo 42 []))) partial

checkHistoryParsing :: IO ()
checkHistoryParsing = do
    assertEqual
        "commits are newest first"
        ( [ ("c" <> T.replicate 39 "c", time 300)
          , ("b" <> T.replicate 39 "b", time 200)
          , ("a" <> T.replicate 39 "a", time 100)
          ]
        )
        (parseHistory sampleLog)

checkRevisions :: IO ()
checkRevisions = do
    assertEqual
        "one row per output path, dated at the commit that first produced it, even when it reappears"
        [ RevisionSeed 1 "First" Derived (commit 1) (time 1) "/nix/store/a"
        , RevisionSeed 1 "First" Derived (commit 4) (time 4) "/nix/store/b"
        , RevisionSeed 2 "Extract" Upload (commit 1) (time 1) "/nix/store/x"
        , RevisionSeed 2 "Second" Upload (commit 2) (time 2) "/nix/store/y"
        ]
        (seedsOf sampleHistory)
    assertEqual
        "a missing step starts a fresh revision when it comes back with another output"
        [RevisionSeed 1 "N" Derived (commit 1) (time 1) "/nix/store/a", RevisionSeed 1 "N" Derived (commit 3) (time 3) "/nix/store/b"]
        (seedsOf [atCommit 3 [(1, "N", Derived, Just "/nix/store/b")], atCommit 2 [(1, "N", Derived, Nothing)], atCommit 1 [(1, "N", Derived, Just "/nix/store/a")]])
    assertEqual
        "a commit not yet scanned leaves the history around it intact"
        [RevisionSeed 1 "First" Derived (commit 1) (time 1) "/nix/store/a", RevisionSeed 1 "First" Derived (commit 4) (time 4) "/nix/store/b"]
        (revisionsFromHistory (fst (evaluationsOf [atCommit 4 [(1, "First", Derived, Just "/nix/store/b")], atCommit 1 [(1, "First", Derived, Just "/nix/store/a")]])) [(commit 4, time 4), (commit 3, time 3), (commit 1, time 1)])

checkEvaluationLog :: IO ()
checkEvaluationLog = do
    let (evaluations, records) = evaluationsOf sampleHistory
        encoded = encodeEvaluationRecords records
        tornRecord = LBS.take 9 (encodeEvaluationRecords (snd (recordEvaluation (commit 5) (Map.singleton 3 (CachedStep "New" (Just "/nix/store/z") Derived (Just "/nix/store/z-cert") (Just "/nix/store/z-extras"))) evaluations)))
        kindlessStep = LBS.pack "\2\0\0\0\0\0"
    assertEqual "the log reloads to the same evaluations" (evaluations, LBS.length encoded) (decodeEvaluationLog encoded)
    assertEqual "a torn last record is dropped and only the valid prefix counts" (evaluations, LBS.length encoded) (decodeEvaluationLog (encoded <> tornRecord))
    assertEqual "a step recorded without its kind ends the valid log, so the commits after it are scanned again" (evaluations, LBS.length encoded) (decodeEvaluationLog (encoded <> kindlessStep <> encoded))

checkKeyedHistory :: IO ()
checkKeyedHistory = do
    let old = CachedStep "Old" (Just "/nix/store/out") Upload (Just "/nix/store/cert") Nothing
        new = old{cachedStepName = "New", cachedStepCertificate = Just "/nix/store/new-cert", cachedStepExtras = Just "/nix/store/extras"}
        oldKeys = Map.fromList [(1, Just "a"), (2, Just "b"), (3, Nothing), (4, Just "d"), (5, Just "e")]
        newKeys = Map.insert 6 (Just "b") (Map.insert 2 (Just "changed") (Map.delete 5 oldKeys))
        oldRows = Map.insert 4 old{cachedStepCertificate = Nothing} (Map.map (const old) oldKeys)
        select rows ids = pure (Map.restrictKeys rows (Set.fromList ids))
    (before, cache) <- evaluateKeyedSteps Map.empty oldKeys (select oldRows)
    (after, _) <- evaluateKeyedSteps cache newKeys $ \ids -> do
        assertEqual "only matching step ids with usable paths and matching keys skip evaluation" [2, 3, 4, 6] ids
        select (Map.map (const new) newKeys) ids
    assertEqual "a removed step stays absent and an unchanged step keeps its own metadata"
        (Map.insert 1 old (Map.map (const new) newKeys)) after
    let (history, _) = recordEvaluation (commit 2) after (fst (recordEvaluation (commit 1) before emptyStepEvaluations))
    assertEqual "a changed key retains both revisions' deletion roots even when the output is unchanged"
        (Map.singleton "/nix/store/out" (Set.fromList ["/nix/store/cert", "/nix/store/new-cert", "/nix/store/extras"]))
        (stepRevisionRoots 2 history)

checkHeadSteps :: IO ()
checkHeadSteps = do
    assertEqual
        "head steps decode from any derivation"
        (Right (HeadStep "reader" "/nix/store/out" "/nix/store/cert"))
        (eitherDecode "{\"name\":\"reader\",\"output\":\"/nix/store/out\",\"certificate\":\"/nix/store/cert\"}")
    assertEqual
        "head steps ignore the library fields of older revisions"
        (Right (HeadStep "busy" "/nix/store/out" "/nix/store/cert"))
        (eitherDecode "{\"name\":\"busy\",\"inputs\":[2],\"output\":\"/nix/store/out\",\"certificate\":\"/nix/store/cert\",\"upload\":\"/nix/store/data\"}")

checkStoreAccounting :: IO ()
checkStoreAccounting = do
    let accounting = accountStore infos roots outputs
        revision path = Map.lookup path (accountingRevisions accounting)
        revisionOf path = maybe (error ("missing revision " ++ T.unpack path)) id (revision path)
    assertEqual "the notebook keeps everything its roots reach" 2320 (accountingKeptBytes accounting)
    assertEqual "only outputs get rows" 5 (Map.size (accountingRevisions accounting))
    assertEqual "a row owns what its inputs do not" 100 (accountOwnBytes (revisionOf o1))
    assertEqual "a path two unrelated steps reach is not freed by either" 100 (accountFreedBytes (revisionOf o1))
    assertEqual "an output another rooted output reaches frees nothing" 0 (accountFreedBytes (revisionOf o2))
    assertEqual "the reached output still owns its whole closure" 900 (accountOwnBytes (revisionOf o2))
    assertEqual "the reached output keeps only its own root" [o2] (accountRooted (revisionOf o2))
    assertEqual "a diamond sibling frees only itself" 60 (accountFreedBytes (revisionOf o3))
    assertEqual "a row keeps only its own roots" [o1] (accountRooted (revisionOf o1))
    assertEqual "an uploaded file is charged to its step" 520 (accountOwnBytes (revisionOf upout))
    assertEqual "an uploaded file is deleted with its step" [upout, up] (accountRooted (revisionOf upout))
  where
    o1 = storePath 'a' "out-1"
    o2 = storePath 'b' "out-2"
    o3 = storePath 'j' "out-3"
    base = storePath 'c' "base"
    tool = storePath 'd' "tool"
    cert = storePath 'e' "cert"
    up = storePath 'f' "store-ref"
    upout = storePath 'g' "up-out"
    dlfile = storePath 'h' "data.bin"
    dlout = storePath 'i' "dl-out"
    infos =
        Map.fromList
            [ (o1, PathInfo 100 [o2, tool])
            , (o2, PathInfo 200 [base, tool])
            , (o3, PathInfo 60 [base])
            , (base, PathInfo 300 [])
            , (tool, PathInfo 400 [])
            , (cert, PathInfo 10 [])
            , (up, PathInfo 500 [])
            , (upout, PathInfo 20 [up])
            , (dlfile, PathInfo 700 [])
            , (dlout, PathInfo 30 [dlfile])
            ]
    roots = Set.fromList [o1, o2, o3, cert, up, upout, dlout]
    outputs = Set.fromList [o1, o2, o3, upout, dlout]

checkNonOutputRootAccounting :: IO ()
checkNonOutputRootAccounting = do
    let outer = storePath 'a' "output-certificate"
        output = storePath 'b' "output"
        payload = storePath 'c' "payload"
        infos =
            Map.fromList
                [ (outer, PathInfo 10 [output])
                , (output, PathInfo 100 [payload])
                , (payload, PathInfo 50 [])
                ]
        accounting = accountStore infos (Set.fromList [outer, output, payload]) (Set.singleton output)
        account = maybe (error "missing output account") id (Map.lookup output (accountingRevisions accounting))
    assertEqual "a non-output root does not claim another output" 150 (accountFreedBytes account)
    assertEqual "the output still owns its closure" 150 (accountOwnBytes account)
    assertEqual "the non-output root stays out of the output's roots" [output, payload] (accountRooted account)

storePath :: Char -> Text -> Text
storePath fill name = "/nix/store/" <> T.replicate 32 (T.singleton fill) <> "-" <> name

checkBlockerShape :: IO ()
checkBlockerShape = do
    assertEqual
        "a step blocker names the reading step and its state"
        (object ["kind" .= ("step" :: Text), "step" .= (2 :: Int), "name" .= ("reader" :: Text), "state" .= ("queued" :: Text)])
        (toJSON (StorageBlockerStep 2 "reader" "queued"))
    assertEqual
        "an error blocker carries its message"
        (object ["kind" .= ("error" :: Text), "message" .= ("unknown" :: Text)])
        (toJSON (StorageBlockerError "unknown"))

checkRunningBlocker :: IO ()
checkRunningBlocker = do
    let headSteps =
            Map.fromList
                [ (1, HeadStep "owner" "/nix/store/owner-out" "/nix/store/owner-cert")
                , (2, HeadStep "reader" "/nix/store/reader-out" "/nix/store/reader-cert")
                , (3, HeadStep "extras-reader" "/nix/store/other-out" "/nix/store/other-cert")
                ]
        certificateKey = (2, "/nix/store/reader-cert")
        readerKey = (2, "/nix/store/reader-out")
        certificateOnly = RunningJob "RUNNING" "step" 2 "/nix/store/reader-cert"
        fullBuild = RunningJob "RUNNING" "step" 2 "/nix/store/reader-out"
        certificateClosure = Map.singleton certificateKey (Just (Set.fromList ["/nix/store/reader-cert", "/nix/store/owner-out"]))
        reading = Map.singleton readerKey (Just (Set.fromList ["/nix/store/reader-out", "/nix/store/owner-out"]))
        bothJobs =
            Map.fromList
                [ (certificateKey, certificateOnly)
                , (readerKey, fullBuild)
                ]
        bothClosures =
            Map.fromList
                [ (certificateKey, Just (Set.singleton "/nix/store/reader-cert"))
                , (readerKey, Just (Set.fromList ["/nix/store/reader-out", "/nix/store/owner-out"]))
                ]
        ownerOnly = Map.singleton readerKey (Just (Set.singleton "/nix/store/owner-out"))
        unknownInputs = Just (StorageBlockerError "Cannot tell which inputs step 2 (reader) reads. Try again when its job roots are readable.")
    assertEqual
        "a certificate build blocks the output it reads"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton certificateKey certificateOnly) certificateClosure "/nix/store/owner-out")
    assertEqual
        "a full build of the reader blocks the output"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton readerKey fullBuild) reading "/nix/store/owner-out")
    assertEqual
        "an extras build blocks the output it reads"
        (Just (StorageBlockerStep 3 "extras-reader" "queued"))
        ( runningRefusal
            headSteps
            (Map.singleton (3, "/nix/store/other-cert") (RunningJob "PENDING" "extras" 3 "/nix/store/other-cert"))
            (Map.singleton (3, "/nix/store/other-cert") (Just (Set.fromList ["/nix/store/other-cert", "/nix/store/owner-out"])))
            "/nix/store/owner-out"
        )
    assertEqual
        "an unrelated run does not block the output"
        Nothing
        (runningRefusal headSteps (Map.singleton certificateKey certificateOnly) (Map.singleton certificateKey (Just (Set.singleton "/nix/store/reader-cert"))) "/nix/store/owner-out")
    assertEqual
        "the owner's own certificate run still blocks its output"
        (Just (StorageBlockerStep 1 "owner" "running"))
        ( runningRefusal
            headSteps
            (Map.singleton (1, "/nix/store/owner-cert") (RunningJob "RUNNING" "step" 1 "/nix/store/owner-cert"))
            (Map.singleton (1, "/nix/store/owner-cert") (Just (Set.fromList ["/nix/store/owner-cert", "/nix/store/owner-out"])))
            "/nix/store/owner-out"
        )
    assertEqual
        "both jobs of one step keep their own inputs"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps bothJobs bothClosures "/nix/store/owner-out")
    assertEqual
        "a job's own output is protected even when its closure omits it"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton readerKey fullBuild) ownerOnly "/nix/store/reader-out")
    assertEqual
        "unknown job inputs fail closed"
        unknownInputs
        (runningRefusal headSteps (Map.singleton certificateKey certificateOnly) (Map.singleton certificateKey Nothing) "/nix/store/owner-out")
    assertEqual
        "a missing inputs closure fails closed"
        unknownInputs
        (runningRefusal headSteps (Map.singleton certificateKey certificateOnly) Map.empty "/nix/store/owner-out")
    assertEqual
        "an empty inputs closure fails closed"
        unknownInputs
        (runningRefusal headSteps (Map.singleton certificateKey certificateOnly) (Map.singleton certificateKey (Just Set.empty)) "/nix/store/owner-out")
    assertEqual
        "a job's own output is still named when its inputs are unknown"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton certificateKey certificateOnly) (Map.singleton certificateKey Nothing) "/nix/store/reader-cert")
    assertEqual
        "a running job is named over a queued job of the same step"
        (Just (StorageBlockerStep 2 "reader" "running"))
        ( runningRefusal
            headSteps
            ( Map.fromList
                [ (certificateKey, RunningJob "PENDING" "step" 2 "/nix/store/reader-cert")
                , (readerKey, fullBuild)
                ]
            )
            ( Map.fromList
                [ (certificateKey, Just (Set.fromList ["/nix/store/reader-cert", "/nix/store/owner-out"]))
                , (readerKey, Just (Set.fromList ["/nix/store/reader-out", "/nix/store/owner-out"]))
                ]
            )
            "/nix/store/owner-out"
        )
    assertEqual
        "squeue keeps both jobs of one step"
        ( Just
            ( Map.fromList
                [ (certificateKey, certificateOnly)
                , (readerKey, fullBuild)
                ]
            )
        )
        ( runningStepStates
            <$> traverse
                parseSlurmJobLine
                [ "42|pointy-nix-build-abc|" ++ encodeJobComment (JobComment "step" 2 "c0ffee" "/nix/store/reader-cert") ++ "|RUNNING|1:00|None"
                , "43|pointy-nix-build-def|" ++ encodeJobComment (JobComment "step" 2 "c0ffee" "/nix/store/reader-out") ++ "|RUNNING|1:00|None"
                ]
        )
    assertEqual
        "a queued duplicate does not hide a running job"
        (Just (Map.singleton certificateKey certificateOnly))
        ( runningStepStates
            <$> traverse
                parseSlurmJobLine
                [ "42|pointy-nix-build-abc|" ++ encodeJobComment (JobComment "step" 2 "c0ffee" "/nix/store/reader-cert") ++ "|RUNNING|1:00|None"
                , "43|pointy-nix-build-abc|" ++ encodeJobComment (JobComment "step" 2 "c0ffee" "/nix/store/reader-cert") ++ "|PENDING|1:00|None"
                ]
        )

checkRunningClosures :: FilePath -> IO ()
checkRunningClosures home = do
    let step1Out = "/nix/store/11111111111111111111111111111111-step1-out"
        step1Drv = "/nix/store/11111111111111111111111111111111-step1.drv"
        step1Cert = "/nix/store/11111111111111111111111111111111-step1-cert"
        step1CertDrv = "/nix/store/11111111111111111111111111111111-step1-cert.drv"
        step2Out = "/nix/store/22222222222222222222222222222222-step2-out"
        step2Drv = "/nix/store/22222222222222222222222222222222-step2.drv"
        step2Cert = "/nix/store/22222222222222222222222222222222-step2-cert"
        step2CertDrv = "/nix/store/22222222222222222222222222222222-step2-cert.drv"
        step3Out = "/nix/store/33333333333333333333333333333333-step3-out"
        step3Drv = "/nix/store/33333333333333333333333333333333-step3.drv"
        step3Cert = "/nix/store/33333333333333333333333333333333-step3-cert"
        step3CertDrv = "/nix/store/33333333333333333333333333333333-step3-cert.drv"
        helperOut = "/nix/store/44444444444444444444444444444444-helper-out"
        helperDrv = "/nix/store/44444444444444444444444444444444-helper.drv"
        srcInput = "/nix/store/55555555555555555555555555555555-source-input"
        rootFor outPath = home ++ "/.local/state/pointy/gc-roots/derivations/" ++ unBuildKey (buildKeyForOutPath outPath)
        key3 = (3, step3Cert)
        job3 = RunningJob "RUNNING" "step" 3 step3Cert
        states3 = Map.singleton key3 job3
        job1Pending = RunningJob "PENDING" "step" 1 step3Cert
        key2 = (2, step2Cert)
        job2Running = RunningJob "RUNNING" "step" 2 step2Cert
        drvs =
            Map.fromList
                [ (step3CertDrv, (step3Cert, [step3Drv], []))
                , (step3Drv, (step3Out, [step2Drv, helperDrv], [srcInput]))
                , (helperDrv, (helperOut, [step2Drv], []))
                , (step2CertDrv, (step2Cert, [step2Drv], []))
                , (step2Drv, (step2Out, [step1Drv], []))
                , (step1CertDrv, (step1Cert, [step1Drv], []))
                , (step1Drv, (step1Out, [], []))
                ]
        linkRoot outPath drv = do
            createDirectoryIfMissing True (rootFor outPath)
            createFileLink drv (rootFor outPath ++ "/root-one")

    missing <- runEff $ runNixClosureTest drvs Set.empty True True (stepInputClosures states3)
    assertEqual "job inputs are unknown without derivation roots" (Map.singleton key3 Nothing) missing

    linkRoot step3Cert step3CertDrv

    failedShow <- runEff $ runNixClosureTest drvs Set.empty False True (stepInputClosures states3)
    assertEqual "a failed derivation show leaves job inputs unknown" (Map.singleton key3 Nothing) failedShow

    failedValid <- runEff $ runNixClosureTest drvs Set.empty True False (stepInputClosures states3)
    assertEqual "a failed store validity check leaves job inputs unknown" (Map.singleton key3 Nothing) failedValid

    builtDirect <- runEff $ runNixClosureTest drvs (Set.fromList [step2Out, step1Out]) True True (stepInputClosures states3)
    assertEqual
        "an unbuilt step reads its direct built input and unbuilt helper, not transitive dependencies"
        (Map.singleton key3 (Just (Set.fromList (map T.pack [step3CertDrv, step3Cert, step3Drv, step3Out, helperDrv, helperOut, step2Out, srcInput]))))
        builtDirect

    builtSelf <- runEff $ runNixClosureTest drvs (Set.fromList [step3Out, step2Out, step1Out]) True True (stepInputClosures states3)
    assertEqual
        "a built-not-certified job reads only its own output, not its inputs"
        (Map.singleton key3 (Just (Set.fromList (map T.pack [step3CertDrv, step3Cert, step3Out]))))
        builtSelf

    linkRoot step2Cert step2CertDrv
    let twoJobs = Map.fromList [((1, step3Cert), job1Pending), (key2, job2Running)]
    splitJobs <- runEff $ runNixClosureTest drvs (Set.singleton step1Out) True True (stepInputClosures twoJobs)
    assertEqual
        "a queued downstream job does not claim the upstream running job's inputs"
        ( Map.fromList
            [ ((1, step3Cert), Just (Set.fromList (map T.pack [step3CertDrv, step3Cert, step3Drv, step3Out, helperDrv, helperOut, step2Out, srcInput])))
            , (key2, Just (Set.fromList (map T.pack [step2CertDrv, step2Cert, step2Drv, step2Out, step1Out])))
            ]
        )
        splitJobs
    let headSteps =
            Map.fromList
                [ (1, HeadStep "consumer" "/nix/store/consumer-out" (T.pack step3Cert))
                , (2, HeadStep "middle" (T.pack step2Out) (T.pack step2Cert))
                , (3, HeadStep "cold-source" (T.pack step1Out) (T.pack step1Cert))
                ]
    assertEqual
        "the upstream running job, not the queued downstream job with a lower step id, blocks the upstream input"
        (Just (StorageBlockerStep 2 "middle" "running"))
        (runningRefusal headSteps twoJobs splitJobs (T.pack step1Out))
    assertEqual
        "a cold transitive output is not blocked when only a downstream consumer runs"
        Nothing
        (runningRefusal headSteps states3 builtDirect (T.pack step1Out))

    removePathForcibly (home ++ "/.local/state/pointy/gc-roots/derivations")

runNixClosureTest ::
    (IOE :> es) =>
    Map FilePath (FilePath, [FilePath], [FilePath]) ->
    Set.Set FilePath ->
    Bool ->
    Bool ->
    Eff (Nix : es) a ->
    Eff es a
runNixClosureTest drvs validSet allowShow allowPathInfo = interpret $ \_ operation -> case operation of
    RunNixCli ("derivation" : "show" : paths)
        | not allowShow -> pure (ExitFailure 1, "", "cannot show derivation")
        | otherwise ->
            pure
                ( ExitSuccess
                , LBS.toStrict $
                    encode $
                        object
                            [ "version" .= (4 :: Int)
                            , "derivations"
                                .= object
                                    [ Key.fromString (storeName drv)
                                        .= object
                                            [ "outputs" .= object ["out" .= object ["path" .= storeName out]]
                                            , "inputs"
                                                .= object
                                                    [ "drvs" .= object [Key.fromString (storeName dep) .= object ["outputs" .= (["out"] :: [Text]), "dynamicOutputs" .= object []] | dep <- deps]
                                                    , "srcs" .= map storeName srcs
                                                    ]
                                            ]
                                    | drv <- paths
                                    , Just (out, deps, srcs) <- [Map.lookup drv drvs]
                                    ]
                            ]
                , ""
                )
    RunNixCli ("path-info" : "--offline" : "--json" : paths)
        | not allowPathInfo -> pure (ExitFailure 1, "", "store unavailable")
        | otherwise ->
            pure
                ( ExitSuccess
                , LBS.toStrict $
                    encode $
                        object
                            [ Key.fromString path .= if Set.member path validSet then object ["valid" .= True] else Null
                            | path <- paths
                            ]
                , ""
                )
    _ -> error "unexpected nix operation"
  where
    storeName = T.unpack . snd . T.breakOnEnd "/" . T.pack

checkCold :: IO ()
checkCold = do
    assertEqual "unknown status keeps the output local and unmovable" (ColdSummary "unknown" 1000 0 0 0 (Just "Cold storage status is unavailable.")) (summarizeCold 1000 Nothing)
    assertEqual "an untracked output is local" (ColdSummary "local" 1000 0 0 0 Nothing) (summarizeCold 1000 (Just (ColdStatus [] Nothing Nothing)))
    assertEqual "an offloading output is still local and reports its progress" (ColdSummary "offloading" 1000 0 400 900 Nothing) (summarizeCold 1000 (Just (ColdStatus [file "big.bin" 900 (Offloading 400 900)] Nothing Nothing)))
    assertEqual "an onloading output counts its returned bytes as local" (ColdSummary "onloading" 500 500 400 900 Nothing) (summarizeCold 1000 (Just (ColdStatus [file "big.bin" 900 (Onloading 400 900)] Nothing Nothing)))
    assertEqual "a failed onload leaves the file cold and names the error" (ColdSummary "failed" 100 900 0 0 (Just "box down")) (summarizeCold 1000 (Just (ColdStatus [file "big.bin" 900 (OnloadFailed "box down")] Nothing Nothing)))
    assertEqual "an offloaded output is cold and uses no local bytes" (ColdSummary "cold" 0 900 0 0 Nothing) (summarizeCold 1000 (Just (ColdStatus [file "big.bin" 900 Offloaded] Nothing Nothing)))
    assertEqual
        "a failed onload keeps the file's bytes cold beside an offloaded one"
        (ColdSummary "failed" 200 800 0 0 (Just "box down"))
        (summarizeCold 1000 (Just (ColdStatus [file "a.bin" 300 Offloaded, file "b.bin" 500 (OnloadFailed "box down")] Nothing Nothing)))
  where
    file path size state = ColdFile path size state

checkUploadCold :: IO ()
checkUploadCold = do
    let alias = storePath 'a' "up-out"
        payload = storePath 'b' "store-ref"
        infos =
            Map.fromList
                [ (alias, PathInfo 20 [payload])
                , (payload, PathInfo 500 [])
                ]
        accounting = accountStore infos (Set.fromList [alias, payload]) (Set.singleton alias)
        account = maybe (error "missing upload account") id (Map.lookup alias (accountingRevisions accounting))
        sameDataset = Map.fromList [(alias, payload), (payload, payload)]
        status files = ColdStatus files Nothing Nothing
        coldStatus = status [ColdFile "data.bin" 500 Offloaded]
        colds = Map.fromList [(alias, Just coldStatus), (payload, Just coldStatus)]
        onloadingStatus = status [ColdFile "data.bin" 500 (Onloading 400 500)]
        onloadingColds = Map.fromList [(alias, Just onloadingStatus), (payload, Just onloadingStatus)]
        idleStatus = status []
        idleColds = Map.fromList [(alias, Just idleStatus), (payload, Just idleStatus)]
        emptyAliasColds = Map.fromList [(alias, Just idleStatus), (payload, Just coldStatus)]
        reversedAccount = account{accountRooted = reverse (accountRooted account)}
        offloads =
            Map.fromList
                [ (alias, OffloadRunning (OffloadProgress 0 500))
                , (payload, OffloadRunning (OffloadProgress 250 500))
                ]
        separateDataset = Map.fromList [(alias, alias), (payload, payload)]
        separateColds =
            Map.fromList
                [ (alias, Just (status [ColdFile "alias.bin" 4 Offloaded]))
                , (payload, Just (status [ColdFile "payload.bin" 500 Offloaded]))
                ]
        aliasOnly = account{accountRooted = [alias]}
    assertEqual
        "an upload's alias and store-ref dataset are counted once"
        (ColdSummary "cold" 0 500 0 0 Nothing)
        (Storage.revisionColdSummary True colds sameDataset Map.empty infos account)
    assertEqual
        "an empty alias status does not hide the dataset status"
        (ColdSummary "cold" 0 500 0 0 Nothing)
        (Storage.revisionColdSummary True emptyAliasColds sameDataset Map.empty infos reversedAccount)
    assertEqual
        "returned bytes of a shared dataset are counted once"
        (ColdSummary "onloading" 400 100 400 500 Nothing)
        (Storage.revisionColdSummary True onloadingColds sameDataset Map.empty infos account)
    assertEqual
        "one dataset's offload progress is not summed twice"
        (ColdSummary "offloading" 500 0 250 500 Nothing)
        (Storage.revisionColdSummary True idleColds sameDataset offloads infos account)
    assertEqual
        "distinct datasets under one upload still count separately"
        (ColdSummary "cold" 0 504 0 0 Nothing)
        (Storage.revisionColdSummary True separateColds separateDataset Map.empty infos account)
    assertEqual
        "a dataset reached only through its alias charges nothing for the alias"
        (ColdSummary "cold" 0 500 0 0 Nothing)
        (Storage.revisionColdSummary True colds sameDataset Map.empty infos aliasOnly)

checkColdWatch :: FilePath -> IO ()
checkColdWatch home = do
    let pathA = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-cold-a"
        pathB = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-cold-b"
        script = home ++ "/cold-watch.sh"
        logPath = home ++ "/cold-watch.log"
        statusA = "{\"path\":\"" ++ pathA ++ "\",\"dataset\":\"dataset-a\",\"files\":[]}"
        statusB = "{\"path\":\"" ++ pathB ++ "\",\"files\":[{\"path\":\"data.bin\",\"size\":7,\"state\":\"offloaded\"}],\"localChanged\":true}"
        scriptText =
            unlines
                [ "#!/bin/sh"
                , "read first"
                , "read second"
                , "printf '%s\\n' '" ++ statusA ++ "'"
                , "printf '%s\\n' '" ++ statusB ++ "'"
                , "printf '%s\\n' \"$first\" >> '" ++ logPath ++ "'"
                , "printf '%s\\n' \"$second\" >> '" ++ logPath ++ "'"
                , "exit 0"
                ]
    writeFile script scriptText
    setPermissions script (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
    trackPaths (Set.fromList (map T.pack [pathA, pathB]))
    first <- timeout 5000000 (watchOnce script)
    second <- timeout 5000000 (watchOnce script)
    assertEqual "the watch applies the status lines of every connection" [True, True] (map isJust [first, second])
    statuses <- knownColdStatuses
    assertEqual "a watch status becomes the recorded status" (Just (Just (ColdStatus [] Nothing Nothing))) (Map.lookup (T.pack pathA) statuses)
    assertEqual
        "offloaded files from a watch status are recorded"
        (Just (Just (ColdStatus [ColdFile "data.bin" 7 Offloaded] Nothing Nothing)))
        (Map.lookup (T.pack pathB) statuses)
    datasets <- knownColdDatasets
    assertEqual "the watch keeps the provider dataset" (Just "dataset-a") (Map.lookup (T.pack pathA) datasets)
    logged <- lines <$> readFile logPath
    assertEqual "each connection subscribes every tracked path" [[pathA, pathB], [pathA, pathB]] (pairsOf logged)
  where
    pairsOf (first : second : rest) = [first, second] : pairsOf rest
    pairsOf _ = []

checkColdStatusPaths :: IO ()
checkColdStatusPaths = do
    let first = T.pack "/nix/store/a"
        second = T.pack "/nix/store/b"
        third = T.pack "/nix/store/c"
        tracked = Set.fromList [first, second, third]
        known = Map.fromList [(first, Nothing), (second, Just (ColdStatus [] Nothing Nothing))]
    assertEqual
        "a connected watch delivers snapshots for newly tracked paths"
        Set.empty
        (coldStatusPathsToCheck True tracked known RecheckNone)
    assertEqual
        "without the watch, paths without a known status are fetched"
        (Set.singleton third)
        (coldStatusPathsToCheck False tracked known RecheckNone)
    assertEqual
        "cold work rechecks paths whose status is unknown"
        (Set.fromList [first, second])
        (coldStatusPathsToCheck True tracked known (RecheckPaths (Set.singleton second)))

checkColdCapacity :: IO ()
checkColdCapacity = do
    let path = T.pack "/nix/store/cccccccccccccccccccccccccccccccc-capacity"
    trackPaths (Set.singleton path)
    recordColdStatus path Nothing (Just (ColdStatus [] (Just 1000) (Just 250)))
    assertEqual
        "cold used bytes are capacity minus available"
        (Just (StorageCapacity "filesystem" "cold storage" 1000 (Just 750) 250))
        =<< knownColdCapacity
    recordColdStatus path Nothing (Just (ColdStatus [] (Just 100) (Just 250)))
    assertEqual
        "cold used bytes stay unknown when available exceeds capacity"
        (Just (StorageCapacity "filesystem" "cold storage" 100 Nothing 250))
        =<< knownColdCapacity

checkSubmitSingleFlight :: IO ()
checkSubmitSingleFlight = do
    submissions <- newIORef (0 :: Int)
    queries <- newIORef (0 :: Int)
    let key = BuildKey "pointy-nix-build-single-flight"
        requirements = StepRequirements "1G" 1 "0" "0"
        run action =
            runEff $
                interpret
                    ( \_ operation -> case operation of
                        QuerySlurm (JobStatesByName _) -> do
                            count <- liftIO (atomicModifyIORef' queries (\n -> (n + 1, n)))
                            when (count == 0) $ liftIO (threadDelay 200000)
                            pure (Right "")
                        QuerySlurm (JobIdsByName _) -> pure (Right "")
                        SubmitJob _ -> liftIO (modifyIORef' submissions (+ 1)) >> pure (Right "41")
                        CancelJob _ -> pure ()
                        _ -> error "unexpected Slurm operation"
                    )
                    action
    (first, second) <-
        concurrently
            (run (submitAndWait requirements key "" ["true"]))
            (run (submitAndWait requirements key "" ["true"]))
    submitted <- readIORef submissions
    assertEqual "concurrent callers for one build key submit once" 1 submitted
    assertEqual
        "concurrent callers share the submitted job id"
        (["41"], ["41"])
        (map unJobId (snd first), map unJobId (snd second))

checkSettleEveryJobId :: IO ()
checkSettleEveryJobId = do
    submissions <- newIORef (0 :: Int)
    queries <- newIORef (0 :: Int)
    let key = BuildKey "pointy-nix-build-settle-all"
        requirements = StepRequirements "1G" 1 "0" "0"
        run action =
            runEff $
                interpret
                    ( \_ operation -> case operation of
                        QuerySlurm (JobStatesByName _) -> do
                            count <- liftIO (atomicModifyIORef' queries (\n -> (n + 1, n)))
                            pure (Right (if count == 0 then "RUNNING\n" else ""))
                        QuerySlurm (JobIdsByName _) -> pure (Right "41\n42\n")
                        SubmitJob _ -> liftIO (modifyIORef' submissions (+ 1)) >> pure (Right "99")
                        CancelJob _ -> pure ()
                        _ -> error "unexpected Slurm operation"
                    )
                    action
    (exitCode, jobIds) <- run (submitAndWait requirements key "" ["true"])
    submitted <- readIORef submissions
    assertEqual "a running job is not submitted again" 0 submitted
    assertEqual
        "every job id the call waited on is returned for settling"
        (ExitSuccess, ["41", "42"])
        (exitCode, map unJobId jobIds)

checkOffloadFailure :: IO ()
checkOffloadFailure = do
    assertEqual "the panel shows the provider's first stderr line" "box unreachable" (coldStorageFailure 1 "\n  box unreachable  \nmore output")
    assertEqual "an empty stderr falls back to the exit code" "cold storage command exited with code 7" (coldStorageFailure 7 "")

checkReclaim :: FilePath -> IO ()
checkReclaim home = do
    let sharedOut = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-shared-out"
        sharedCert = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-shared-cert"
    scheduleReclaims (Map.fromList [(sharedOut, sharedOut), (sharedCert, sharedOut)])
    shared <- runReclaim True True (Just (Set.fromList [sharedOut, sharedCert])) (Map.singleton sharedOut [sharedCert]) (Set.fromList [sharedOut, sharedCert]) coldReject coldReject
    assertEqual "a shared reclaim deletes the whole batch with one nix store delete, referrers first" [("delete", [sharedCert, sharedOut])] (reclaimNix shared)
    assertEqual "a shared reclaim never contacts the cold provider" [] (reclaimCold shared)
    assertEqual "a shared reclaim releases every deleted path" [sharedCert, sharedOut] (map T.pack (reclaimReleased shared))
    assertEqual "a shared reclaim marks deleted paths released" True =<< isReleased (T.unpack sharedOut)
    assertEqual "a finished reclaim leaves nothing pending" Map.empty =<< pendingReclaims

    let uploadOut = "/nix/store/66666666666666666666666666666666-store-ref"
        staleScript = "/nix/store/77777777777777777777777777777777-trotter-script-body"
        staleCertificate = "/nix/store/88888888888888888888888888888888-pointy-certificate"
    scheduleReclaims (Map.singleton uploadOut uploadOut)
    garbageReferrers <- runReclaim True True (Just (Set.singleton uploadOut)) (Map.singleton uploadOut [staleScript, staleCertificate]) (Set.fromList [uploadOut, staleScript, staleCertificate]) coldReject coldReject
    assertEqual
        "unrooted paths that refer to an output are deleted with it, before it"
        [("delete", [staleCertificate, staleScript, uploadOut])]
        (reclaimNix garbageReferrers)
    assertEqual "an output freed from its stale referrers shows no error" Nothing . Map.lookup uploadOut =<< deletionRefusals
    assertEqual "stale referrers are released with the output" [staleCertificate, staleScript, uploadOut] (map T.pack (reclaimReleased garbageReferrers))

    let aliveOut = "/nix/store/cccccccccccccccccccccccccccccccc-alive-out"
        aliveCert = "/nix/store/dddddddddddddddddddddddddddddddd-alive-cert"
    scheduleReclaims (Map.fromList [(aliveOut, aliveOut), (aliveCert, aliveOut)])
    alive <- runReclaim True True (Just (Set.fromList [aliveOut, aliveCert])) Map.empty (Set.singleton aliveCert) coldReject coldReject
    assertEqual
        "an output Nix keeps alive is rooted again while the rest of the batch is deleted"
        [("delete", [aliveCert, aliveOut]), ("root", [aliveOut])]
        (reclaimNix alive)
    assertEqual "only the paths Nix deleted are released" [aliveCert] (map T.pack (reclaimReleased alive))
    assertEqual "a kept output is not marked released" False =<< isReleased (T.unpack aliveOut)
    refusals <- deletionRefusals
    assertEqual "a kept output shows why it was kept" (Just keptOutputMessage) (Map.lookup aliveOut refusals)
    assertEqual "a deleted secondary path reports nothing" Nothing (Map.lookup aliveCert refusals)

    let coldOut = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-cold-out"
        coldCert = "/nix/store/ffffffffffffffffffffffffffffffff-cold-cert"
    scheduleReclaims (Map.fromList [(coldOut, coldOut), (coldCert, coldOut)])
    coldRefused <- runReclaim False True (Just (Set.fromList [coldOut, coldCert])) Map.empty (Set.fromList [coldOut, coldCert]) coldReady (\path -> if path == coldOut then Left "provider down" else Right ())
    assertEqual "a refused cold copy deletes nothing locally" [("root", [coldOut]), ("root", [coldCert])] (reclaimNix coldRefused)
    assertEqual "a refused output cold copy stops before its secondary paths" [("status", coldOut), ("delete", coldOut)] (reclaimCold coldRefused)
    assertEqual
        "the output shows the cold provider's refusal"
        (Just "Could not delete the output from cold storage: provider down")
        . Map.lookup coldOut
        =<< deletionRefusals

    let localOut = "/nix/store/11111111111111111111111111111111-local-out"
        localExtras = "/nix/store/22222222222222222222222222222222-local-extras"
    scheduleReclaims (Map.fromList [(localOut, localOut), (localExtras, localOut)])
    local <-
        runReclaim
            False
            True
            (Just (Set.fromList [localOut, localExtras]))
            Map.empty
            (Set.fromList [localOut, localExtras])
            (\path -> if path == localExtras then Right (LBS.toStrict (encode (ColdStatus [ColdFile "big.bin" 10 Offloaded] Nothing Nothing))) else coldReady path)
            (const (Right ()))
    assertEqual
        "cold copies go before the local delete, output first"
        [("status", localOut), ("delete", localOut), ("status", localExtras), ("delete", localExtras)]
        (reclaimCold local)
    assertEqual "a local reclaim deletes the batch once" [("delete", [localExtras, localOut])] (reclaimNix local)
    assertEqual "a local reclaim releases nothing" [] (reclaimReleased local)

    let unknownOut = "/nix/store/33333333333333333333333333333333-unknown-out"
    scheduleReclaims (Map.singleton unknownOut unknownOut)
    unknown <- runReclaim True False Nothing Map.empty Set.empty coldReject coldReject
    assertEqual "unknown validity deletes nothing" [] (reclaimNix unknown)
    assertEqual "unknown validity keeps the path pending" [unknownOut] . Map.keys =<< pendingReclaims
    retried <- runReclaim True False (Just (Set.singleton unknownOut)) Map.empty (Set.singleton unknownOut) coldReject coldReject
    assertEqual "a later pass deletes the pending path" [("delete", [unknownOut])] (reclaimNix retried)
    assertEqual "the retried path leaves the journal" Map.empty =<< pendingReclaims

    let rebuiltOut = "/nix/store/44444444444444444444444444444444-rebuilt-out"
        goneOut = "/nix/store/55555555555555555555555555555555-gone-out"
        rootDirectory = home ++ "/.local/state/pointy/gc-roots"
    scheduleReclaims (Map.fromList [(rebuiltOut, rebuiltOut), (goneOut, goneOut)])
    createDirectoryIfMissing True rootDirectory
    createFileLink (T.unpack rebuiltOut) (rootDirectory ++ "/" ++ T.unpack (T.takeWhileEnd (/= '/') rebuiltOut))
    untouched <- runReclaim True False (Just Set.empty) Map.empty Set.empty coldReject coldReject
    assertEqual "a path rooted again or already gone is never deleted" [] (reclaimNix untouched)
    assertEqual "rooted and gone paths leave the journal" Map.empty =<< pendingReclaims
    removePathForcibly rootDirectory
    Released.clearReleased (map T.unpack [sharedOut, sharedCert, uploadOut, staleScript, staleCertificate, aliveCert, unknownOut])
  where
    coldReady _ = Right (LBS.toStrict (encode (ColdStatus [] Nothing Nothing)))
    coldReject _ = Left "deleting from shared storage is disabled"

data ReclaimTrace = ReclaimTrace
    { reclaimNix :: [(String, [Text])]
    , reclaimCold :: [(String, Text)]
    , reclaimReleased :: [FilePath]
    }

runReclaim :: Bool -> Bool -> Maybe (Set.Set Text) -> Map.Map Text [Text] -> Set.Set Text -> (Text -> Either Text ByteString) -> (Text -> Either Text ()) -> IO ReclaimTrace
runReclaim shared coldConfigured valid referrers dead coldStatus coldDelete = do
    nixTrace <- newIORef []
    coldTrace <- newIORef []
    released <- newIORef []
    runEff $
        runReclaimRelease released shared $
            runReclaimCold coldTrace coldConfigured coldStatus coldDelete $
                runReclaimNix nixTrace valid referrers dead reclaimPending
    ReclaimTrace <$> readIORef nixTrace <*> readIORef coldTrace <*> readIORef released

runReclaimNix :: (IOE :> es) => IORef [(String, [Text])] -> Maybe (Set.Set Text) -> Map.Map Text [Text] -> Set.Set Text -> Eff (Nix : es) a -> Eff es a
runReclaimNix trace valid referrers dead = interpret $ \_ operation -> case operation of
    RunNixCli ("path-info" : "--offline" : "--json" : paths) -> pure $ case valid of
        Nothing -> (ExitFailure 1, "", "daemon disconnected")
        Just known -> (ExitSuccess, LBS.toStrict (encode (Map.fromList [(path, if T.pack path `Set.member` known then object [] else Null) | path <- paths])), "")
    RunNixStoreCli ("--query" : "--referrers-closure" : paths) ->
        let closure = nub (concat [path : map T.unpack (Map.findWithDefault [] (T.pack path) referrers) | path <- paths])
         in pure (ExitSuccess, LBS.toStrict (LBS.pack (unlines closure)), "")
    RunNixCli ("store" : "delete" : "--skip-alive" : paths) -> do
        liftIO (modifyIORef' trace (++ [("delete", map T.pack paths)]))
        pure (ExitSuccess, "", LBS.toStrict (LBS.pack (unlines (["finding garbage collector roots...", "deleting garbage within specified paths..."] ++ ["deleting '" ++ path ++ "'" | path <- paths, T.pack path `Set.member` dead] ++ ["deleting unused links..."]))))
    RegisterGcRoot _ path -> do
        liftIO (modifyIORef' trace (++ [("root", [T.pack path])]))
        pure (Right ())
    _ -> error "unexpected nix operation"

runReclaimCold :: (IOE :> es) => IORef [(String, Text)] -> Bool -> (Text -> Either Text ByteString) -> (Text -> Either Text ()) -> Eff (ColdStorage : es) a -> Eff es a
runReclaimCold trace configured coldStatus coldDelete = interpret $ \_ operation -> case operation of
    ColdStorageConfigured -> pure configured
    ColdStorageStatus path -> do
        liftIO (modifyIORef' trace (++ [("status", path)]))
        pure (coldStatus path)
    ColdStorageDelete path -> do
        liftIO (modifyIORef' trace (++ [("delete", path)]))
        pure (coldDelete path)
    ColdStorageOnload _ _ -> pure (Right ())
    ColdStorageOffload _ _ -> pure (Right ())

runReclaimRelease :: (IOE :> es) => IORef [FilePath] -> Bool -> Eff (StoreRelease : es) a -> Eff es a
runReclaimRelease released configured = interpret $ \_ operation -> case operation of
    StoreReleaseConfigured -> pure configured
    StoreReleasePaths paths -> do
        liftIO (modifyIORef' released (++ map T.unpack paths))
        pure (Right ())
    StoreReleaseHold _ -> pure (Right ())
    StoreReleaseHoldStream _ -> pure (Right ())
    StoreReleaseSettleJobs _ -> pure (Right ())
    StoreReleaseSettleUpload _ -> pure (Right ())

checkLiveOutputs :: IO ()
checkLiveOutputs = do
    let infos =
            Map.fromList
                [ ("/nix/store/old", PathInfo 10 [])
                , ("/nix/store/old-cert", PathInfo 1 ["/nix/store/old"])
                , ("/nix/store/used", PathInfo 10 [])
                , ("/nix/store/downstream", PathInfo 10 ["/nix/store/used"])
                ]
        roots = Set.fromList ["/nix/store/old", "/nix/store/old-cert", "/nix/store/used", "/nix/store/downstream"]
        old = Storage.RevisionDeletion "/nix/store/old" ["/nix/store/old", "/nix/store/old-cert"]
        used = Storage.RevisionDeletion "/nix/store/used" ["/nix/store/used"]
    assertEqual
        "an output a kept root references is refused, the rest is deleted with its own roots"
        ([("a", old)], ["b"])
        (Storage.withoutLiveOutputs infos roots [("a", old), ("b", used)])
    let chainInfos =
            Map.fromList
                [ ("/nix/store/first", PathInfo 10 [])
                , ("/nix/store/second", PathInfo 10 [])
                , ("/nix/store/second-cert", PathInfo 1 ["/nix/store/first"])
                , ("/nix/store/keeper", PathInfo 1 ["/nix/store/second"])
                ]
        chainRoots = Set.fromList ["/nix/store/first", "/nix/store/second", "/nix/store/second-cert", "/nix/store/keeper"]
        first = Storage.RevisionDeletion "/nix/store/first" ["/nix/store/first"]
        second = Storage.RevisionDeletion "/nix/store/second" ["/nix/store/second", "/nix/store/second-cert"]
    assertEqual
        "a refused revision keeps its roots, so outputs only they reference are refused too"
        ([], ["second", "first"])
        (Storage.withoutLiveOutputs chainInfos chainRoots [("first", first), ("second", second)])
    let keeperInfos = Map.insert "/nix/store/keeps-downstream" (PathInfo 1 ["/nix/store/downstream"]) infos
        keeperRoots = Set.insert "/nix/store/keeps-downstream" roots
        withDownstream = Storage.RevisionDeletion "/nix/store/old" ["/nix/store/old", "/nix/store/old-cert", "/nix/store/downstream"]
    assertEqual
        "a secondary path another root still reaches stays rooted"
        ([("a", old)], [])
        (Storage.withoutLiveOutputs keeperInfos keeperRoots [("a", withDownstream)])

checkRevisionRoots :: IO ()
checkRevisionRoots = do
    let step path certificate extras = CachedStep "S" (Just path) Derived (Just certificate) extras
        (evaluations, _) =
            evaluationsOf
                [ (commit 3, time 3, Map.fromList [(1, step "/nix/store/b" "/nix/store/c3" Nothing), (2, step "/nix/store/a" "/nix/store/z" Nothing)])
                , (commit 2, time 2, Map.singleton 1 (step "/nix/store/a" "/nix/store/c2" (Just "/nix/store/e2")))
                , (commit 1, time 1, Map.singleton 1 (step "/nix/store/a" "/nix/store/c1" Nothing))
                ]
    assertEqual
        "every certificate and extras recorded for a step's output belongs to that revision, and no other step's"
        ( Map.fromList
            [ ("/nix/store/a", Set.fromList ["/nix/store/c1", "/nix/store/c2", "/nix/store/e2"])
            , ("/nix/store/b", Set.singleton "/nix/store/c3")
            ]
        )
        (stepRevisionRoots 1 evaluations)
    assertEqual "a step's output is found at the commit that recorded it" (Just "/nix/store/c2") (cachedStepCertificate =<< stepAtCommit (commit 2) 1 evaluations)

checkUploadPreservation :: IO ()
checkUploadPreservation = do
    let upload = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-store-ref"
        other = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-other-out"
        hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
        otherHash = "sha256-BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB="
        hashes = Map.singleton upload hash
        twoSteps =
            Map.fromList
                [ (1, Storage.HeadUpload True (Just hash))
                , (2, Storage.HeadUpload True (Just otherHash))
                ]
        sharedSteps = Map.insert 2 (Storage.HeadUpload True (Just hash)) twoSteps
        ownStep = Map.singleton 1 (Storage.HeadUpload True (Just hash))
    assertEqual
        "an unbuilt step sharing the upload hash keeps the payload"
        (Set.singleton upload)
        (Storage.uploadPathsStillUsed Nothing sharedSteps hashes [upload])
    assertEqual
        "a head revision of the deleted step still keeps the payload"
        (Set.singleton upload)
        (Storage.uploadPathsStillUsed Nothing ownStep hashes [upload])
    assertEqual
        "deleting the head revision drops only its own reference"
        Set.empty
        (Storage.uploadPathsStillUsed (Just 1) ownStep hashes [upload])
    assertEqual
        "a different hash frees the payload"
        Set.empty
        (Storage.uploadPathsStillUsed Nothing (Map.singleton 2 (Storage.HeadUpload True (Just otherHash))) hashes [upload])
    assertEqual
        "an unreadable head upload keeps every payload"
        (Set.singleton upload)
        (Storage.uploadPathsStillUsed Nothing (Map.insert 2 (Storage.HeadUpload False Nothing) twoSteps) hashes [upload])
    assertEqual
        "a missing store hash keeps the payload"
        (Set.singleton upload)
        (Storage.uploadPathsStillUsed Nothing sharedSteps Map.empty [upload])
    assertEqual
        "a non-SRI head hash keeps the payload"
        (Set.singleton upload)
        (Storage.uploadPathsStillUsed Nothing (Map.singleton 1 (Storage.HeadUpload True (Just "sha256:abcd"))) hashes [upload])
    assertEqual
        "a non-SRI store hash keeps the payload"
        (Set.singleton upload)
        (Storage.uploadPathsStillUsed Nothing sharedSteps (Map.singleton upload "sha256:abcd") [upload])
    assertEqual
        "a non-upload path is never protected"
        Set.empty
        (Storage.uploadPathsStillUsed Nothing sharedSteps hashes [other])

checkStoreReleaseArgs :: IO ()
checkStoreReleaseArgs = do
    assertEqual
        "the release command gets one release argument and then every path"
        ["release", "/nix/store/a", "/nix/store/b"]
        (storeReleaseArgs ["/nix/store/a", "/nix/store/b"])
    assertEqual
        "the hold command gets one hold argument and then every path"
        ["hold", "/nix/store/a", "/nix/store/b"]
        (holdArgs ["/nix/store/a", "/nix/store/b"])

checkSettleArgs :: IO ()
checkSettleArgs = do
    assertEqual
        "the settle command names the job kind and every Slurm job id"
        ["settle", "job", "41", "42"]
        (settleJobArgs ["41", "42"])
    assertEqual
        "an upload settle names the upload kind and the store path"
        ["settle", "upload", "/nix/store/data"]
        (settleUploadArgs "/nix/store/data")
    rememberSettleJobs ["41", "42"]
    assertEqual "pending job settles persist" ["41", "42"] =<< pendingSettleJobs
    forgetSettleJobs ["41", "42"]
    assertEqual "settled jobs leave the pending queue" [] =<< pendingSettleJobs
    rememberSettleUpload "/nix/store/data"
    assertEqual "pending upload settles persist" ["/nix/store/data"] =<< pendingSettleUploads
    forgetSettleUpload "/nix/store/data"
    assertEqual "settled uploads leave the pending queue" [] =<< pendingSettleUploads
    rememberPendingReleases ["/nix/store/data"]
    assertEqual "failed releases persist in the pending release journal" ["/nix/store/data"] =<< pendingReleases
    forgetPendingReleases ["/nix/store/data"]
    assertEqual "successful releases leave the pending release journal" [] =<< pendingReleases

checkHoldRetry :: IO ()
checkHoldRetry = do
    let held = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-held"
        kept = "/nix/store/ffffffffffffffffffffffffffffffff-kept"
    rememberHolds [held]
    holds <- newIORef ([] :: [FilePath])
    runEff $ runStoreReleaseTest holds True (Right ()) retryPendingSettles
    assertEqual "the retry loop holds paths left in the pending hold journal" [held] =<< readIORef holds
    assertEqual "successful holds leave the pending hold journal" [] =<< pendingHolds
    rememberHolds [kept]
    failing <- newIORef ([] :: [FilePath])
    runEff $ runStoreReleaseTest failing True (Left "shared store down") retryPendingSettles
    assertEqual "a failed retry still sends the pending hold" [kept] =<< readIORef failing
    assertEqual "failed holds stay in the pending hold journal" [kept] =<< pendingHolds
    forgetHolds [kept]
    assertEqual "forgetting a failed hold drops it" [] =<< pendingHolds

checkReleaseRetryAfterPublisherSuccess :: IO ()
checkReleaseRetryAfterPublisherSuccess = do
    let path = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-retry"
    rememberPendingReleases [path]
    settled <- newIORef ([] :: [FilePath])
    runEff $ runStoreReleaseOutcome settled True (Right ()) (settleJobs ["93"])
    assertEqual "a successful publisher command requests a retry while a release is pending" True =<< takeStoreReleaseRetryRequest
    releases <- newIORef ([] :: [FilePath])
    runEff $ runReclaimRelease releases True retryPendingReleases
    assertEqual "the requested retry delivers the pending release" [path] =<< readIORef releases
    assertEqual "the requested retry clears the pending release journal" [] =<< pendingReleases
    _ <- takeStoreReleaseRetryRequest
    rememberPendingReleases [path]
    failed <- newIORef ([] :: [FilePath])
    runEff $ runStoreReleaseOutcome failed True (Left "shared store down") (settleJobs ["94"])
    assertEqual "a failed publisher command does not request a retry" False =<< takeStoreReleaseRetryRequest
    forgetPendingReleases [path]
    forgetSettleJobs ["94"]

checkReclaimerWakesOnJobEnd :: IO ()
checkReclaimerWakesOnJobEnd = do
    awaitReclaimWake
    woken <-
        timeout 1000000 $
            concurrently
                (awaitReclaimWake)
                (applyWatchEvent (WatchSnapshot "" Nothing [TerminalJob "95" "pointy-nix-build-reclaim" (Just "COMPLETED") Nothing]))
    assertEqual "a Slurm job-end snapshot wakes the reclaimer" (Just ()) (fmap fst woken)

checkHoldExistingGcRoots :: FilePath -> IO ()
checkHoldExistingGcRoots home = do
    let directory = home ++ "/.local/state/pointy/gc-roots"
        target = home ++ "/rooted-output"
        dangling = home ++ "/deleted-output"
    createDirectoryIfMissing True directory
    writeFile target ""
    createFileLink target (directory ++ "/root-one")
    createFileLink target (directory ++ "/root-two")
    createFileLink dangling (directory ++ "/dangling")
    createDirectoryIfMissing True (directory ++ "/derivations")
    createFileLink target (directory ++ "/derivations/job-root")
    holds <- newIORef ([] :: [FilePath])
    held <- runEff $ runStoreReleaseTest holds True (Right ()) holdExistingGcRoots
    assertEqual "a delivered startup hold reports success" True held
    offered <- Set.fromList <$> readIORef holds
    assertEqual "startup offers every GC root target once, skipping derivations links" (Set.fromList [target, dangling]) offered
    refused <- newIORef ([] :: [FilePath])
    failed <- runEff $ runStoreReleaseTest refused True (Left "shared store down") holdExistingGcRoots
    assertEqual "an undelivered startup hold reports failure so it is retried" False failed
    pending <- Set.fromList <$> pendingHolds
    assertEqual
        "an undelivered startup hold stays pending for the reachability retry"
        (Set.fromList ["/nix/store/rooted-output", "/nix/store/deleted-output"])
        pending
    forgetHolds ["/nix/store/rooted-output", "/nix/store/deleted-output"]
    removePathForcibly directory

checkRootStorePathHold :: FilePath -> IO ()
checkRootStorePathHold home = do
    let path = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-rooted"
        existing = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-already-rooted"
        rootDirectory = home ++ "/.local/state/pointy/gc-roots"
    roots <- newIORef ([] :: [FilePath])
    holds <- newIORef ([] :: [FilePath])
    rooted <- runEff $ runStoreReleaseTest holds True (Right ()) (runNixRootTest roots (rootStorePath path))
    assertEqual "rooting a store path registers its GC root" (Right ()) rooted
    assertEqual "the registered GC root targets the store path" [path] =<< readIORef roots
    assertEqual "a rooted store path is held in the shared store" [path] =<< readIORef holds
    disabled <- newIORef ([] :: [FilePath])
    _ <- runEff $ runStoreReleaseTest disabled False (Right ()) (runNixRootTest roots (rootStorePath (path ++ "-disabled")))
    assertEqual "without the release command rooting sends no hold" [] =<< readIORef disabled
    createDirectoryIfMissing True rootDirectory
    createFileLink existing (rootDirectory ++ "/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-already-rooted")
    skipped <- newIORef ([] :: [FilePath])
    _ <- runEff $ runStoreReleaseTest skipped True (Right ()) (runNixRootTest roots (rootStorePath existing))
    assertEqual "an already rooted path with no outstanding hold is not held again" [] =<< readIORef skipped
    rememberHolds [existing]
    repending <- newIORef ([] :: [FilePath])
    _ <- runEff $ runStoreReleaseTest repending True (Right ()) (runNixRootTest roots (rootStorePath existing))
    assertEqual "an outstanding hold is sent for an already rooted path" [existing] =<< readIORef repending
    assertEqual "a delivered hold leaves the pending queue" [] =<< pendingHolds
    markReleased [existing]
    rereleased <- newIORef ([] :: [FilePath])
    _ <- runEff $ runStoreReleaseTest rereleased True (Right ()) (runNixRootTest roots (rootStorePath existing))
    assertEqual "re-rooting a released path holds it again" [existing] =<< readIORef rereleased
    assertEqual "re-rooting clears the released marker" False =<< isReleased existing
    rememberPendingReleases [existing]
    rerelasing <- newIORef ([] :: [FilePath])
    _ <- runEff $ runStoreReleaseTest rerelasing True (Right ()) (runNixRootTest roots (rootStorePath existing))
    assertEqual "a pending release makes re-rooting hold again" [existing] =<< readIORef rerelasing
    assertEqual "re-rooting cancels the pending release" [] =<< pendingReleases
    assertEqual "a pending release is no longer reported" False =<< isPendingRelease existing
    assertEqual "a pending hold is reported" True =<< do rememberHolds [existing] >> isPendingHold existing
    forgetHolds [existing]
    removePathForcibly rootDirectory

checkReleaseOfRerootedPath :: FilePath -> IO ()
checkReleaseOfRerootedPath home = do
    let rerooted = "/nix/store/cccccccccccccccccccccccccccccccc-rerooted"
        deleted = "/nix/store/dddddddddddddddddddddddddddddddd-deleted"
        rootDirectory = home ++ "/.local/state/pointy/gc-roots"
    createDirectoryIfMissing True rootDirectory
    createFileLink rerooted (rootDirectory ++ "/cccccccccccccccccccccccccccccccc-rerooted")
    rememberPendingReleases [rerooted, deleted]
    holds <- newIORef ([] :: [FilePath])
    runEff $ runStoreReleaseTest holds True (Right ()) retryPendingReleases
    assertEqual "a delivered release leaves the pending release journal" [] =<< pendingReleases
    assertEqual "a path rooted again while its release was in flight is held again" [rerooted] =<< readIORef holds
    assertEqual "the re-hold leaves the pending hold journal once delivered" [] =<< pendingHolds
    removePathForcibly rootDirectory

runStoreReleaseOutcome :: (IOE :> es) => IORef [FilePath] -> Bool -> Either Text () -> Eff (StoreRelease : es) a -> Eff es a
runStoreReleaseOutcome released configured outcome = interpret $ \_ operation -> case operation of
    StoreReleaseConfigured -> pure configured
    StoreReleasePaths paths -> do
        liftIO (modifyIORef' released (++ map T.unpack paths))
        pure outcome
    StoreReleaseHold _ -> pure outcome
    StoreReleaseHoldStream _ -> pure outcome
    StoreReleaseSettleJobs _ -> pure outcome
    StoreReleaseSettleUpload _ -> pure outcome

runStoreReleaseTest :: (IOE :> es) => IORef [FilePath] -> Bool -> Either Text () -> Eff (StoreRelease : es) a -> Eff es a
runStoreReleaseTest holds configured holdResult = interpret $ \_ operation -> case operation of
    StoreReleaseConfigured -> pure configured
    StoreReleasePaths _ -> pure (Right ())
    StoreReleaseHold paths -> do
        liftIO (modifyIORef' holds (++ map T.unpack paths))
        pure holdResult
    StoreReleaseHoldStream paths -> do
        liftIO (modifyIORef' holds (++ map T.unpack paths))
        pure holdResult
    StoreReleaseSettleJobs _ -> pure (Right ())
    StoreReleaseSettleUpload _ -> pure (Right ())

runNixRootTest :: (IOE :> es) => IORef [FilePath] -> Eff (Nix : es) a -> Eff es a
runNixRootTest roots = interpret $ \_ operation -> case operation of
    RegisterGcRoot _ outPath -> do
        liftIO (modifyIORef' roots (++ [outPath]))
        pure (Right ())
    PathValid path -> do
        liftIO (Right <$> doesPathExist path)
    _ -> error "unexpected nix operation"

checkReleasedSet :: IO ()
checkReleasedSet = do
    let path = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-present"
    markReleased [path]
    assertEqual "a released path is recorded under the state directory" (Set.singleton path) =<< releasedPaths
    assertEqual "a released deletion marker alone is not retried as a release" [] =<< pendingReleases
    assertEqual "a released path is reported released" True =<< isReleased path
    document <- either fail pure (eitherDecode (LBS.pack "{\"valid\":[\"/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-present\"]}") :: Either String FixtureDocument)
    state <- newFixtureState document
    assertEqual "a valid but released path is not present for the account" False =<< runFixture state (pathPresent path)
    assertEqual "a valid but released path is not in a validity batch" (Just Set.empty) =<< runFixture state (validPaths [path])
    assertEqual "rooting clears the released entry" (Right ()) =<< runFixture state (rootStorePath path)
    assertEqual "a rooted path is no longer released" False =<< isReleased path
    assertEqual "a rooted path is present again" True =<< runFixture state (pathPresent path)

checkRevisionMovable :: IO ()
checkRevisionMovable = do
    assertEqual "a local revision is movable" True (revisionMovable (revision 1 "Name" 1 10 0 "local" Nothing))
    assertEqual "a failed onload is not movable" False (revisionMovable (revision 1 "Name" 1 10 0 "failed" Nothing))
    assertEqual "an offloading revision is not movable" False (revisionMovable (revision 1 "Name" 1 10 0 "offloading" Nothing))
    assertEqual "a cold revision is not movable" False (revisionMovable (revision 1 "Name" 1 0 10 "cold" Nothing))
  where
    revision stepId name seconds local cold state blocked =
        StorageRevision
            { revisionStep = stepId
            , revisionName = name
            , revisionCurrentName = Just name
            , revisionCurrent = False
            , revisionKind = "derived"
            , revisionCommit = commit seconds
            , revisionCommittedAt = time seconds
            , revisionLocal = local
            , revisionCold = cold
            , revisionFrees = 0
            , revisionState = state
            , revisionDone = 0
            , revisionTotal = 0
            , revisionError = Nothing
            , revisionBlocked = blocked
            }

checkCapacity :: IO ()
checkCapacity = do
    assertEqual
        "a quota may report used bytes"
        (Right (StorageCapacity "quota" "quota" 1000 (Just 400) 600))
        (parseStorageCapacity (LBS.pack "{\"kind\":\"quota\",\"totalBytes\":1000,\"usedBytes\":400}"))
    assertEqual
        "available bytes derive used bytes and a filesystem defaults to a disk label"
        (Right (StorageCapacity "filesystem" "disk" 1000 (Just 250) 750))
        (parseStorageCapacity (LBS.pack "{\"totalBytes\":1000,\"availableBytes\":750,\"kind\":\"filesystem\"}"))
    assertEqual
        "a provider label names the capacity"
        (Right (StorageCapacity "quota" "account quota" 1000 Nothing 1000))
        (parseStorageCapacity (LBS.pack "{\"kind\":\"quota\",\"totalBytes\":1000,\"label\":\"account quota\"}"))
    assertEqual
        "available bytes clamp below zero"
        (Right (StorageCapacity "filesystem" "disk" 1000 (Just 1000) 0))
        (parseStorageCapacity (LBS.pack "{\"kind\":\"filesystem\",\"totalBytes\":1000,\"availableBytes\":-5}"))
    assertEqual "both byte counts are rejected" True (isLeft (parseStorageCapacity (LBS.pack "{\"kind\":\"filesystem\",\"totalBytes\":1000,\"usedBytes\":400,\"availableBytes\":600}")))
    assertEqual
        "a quota may report only its total"
        (Right (StorageCapacity "quota" "quota" 1000 Nothing 1000))
        (parseStorageCapacity (LBS.pack "{\"kind\":\"quota\",\"totalBytes\":1000}"))
    assertEqual "a quota does not report available bytes" True (isLeft (parseStorageCapacity (LBS.pack "{\"kind\":\"quota\",\"totalBytes\":1000,\"availableBytes\":600}")))
    assertEqual "a filesystem still needs a byte count" True (isLeft (parseStorageCapacity (LBS.pack "{\"kind\":\"filesystem\",\"totalBytes\":1000}")))
    assertEqual "a missing kind is rejected" True (isLeft (parseStorageCapacity (LBS.pack "{\"totalBytes\":1000,\"usedBytes\":400}")))
    assertEqual "a non-positive total is rejected" True (isLeft (parseStorageCapacity (LBS.pack "{\"kind\":\"quota\",\"totalBytes\":0,\"usedBytes\":0}")))
    assertEqual "an unknown kind is rejected" True (isLeft (parseStorageCapacity (LBS.pack "{\"kind\":\"other\",\"totalBytes\":1000,\"usedBytes\":400}")))

checkCertificationRequiresOutput :: IO ()
checkCertificationRequiresOutput = do
    document <- either fail pure (eitherDecode "{\"valid\":[\"/nix/store/cert\"]}" :: Either String FixtureDocument)
    state <- newFixtureState document
    single <- runFixture state (checkStatus (StepPaths "/nix/store/cert" "/nix/store/output"))
    assertEqual "a certificate does not make a missing output successful" ("not-started", Nothing) single
    batched <- runFixture state $ do
        store <- buildStepStore (Map.singleton 1 "cert") (Map.singleton 1 "/nix/store/output")
        rawStatusesBatched store (const False) (Map.singleton 1 "cert")
    assertEqual "batched status also checks output presence" (Map.singleton 1 ("not-started", Nothing)) batched

checkValidityBatchSkipsNonStorePaths :: IO ()
checkValidityBatchSkipsNonStorePaths = do
    document <- either fail pure (eitherDecode "{\"valid\":[\"/nix/store/present\"]}" :: Either String FixtureDocument)
    state <- newFixtureState document
    validity <- runFixture state (validPaths ["/nix/store/present", "/invalid"])
    assertEqual "a non-store path does not poison the validity batch" (Just (Set.singleton "/nix/store/present")) validity

checkRevisionBlockScope :: IO ()
checkRevisionBlockScope = do
    let headSteps =
            Map.fromList
                [ (1, HeadStep "runner" "/nix/store/shared" "/nix/store/runner-cert")
                , (4, HeadStep "also-owner" "/nix/store/shared" "/nix/store/also-owner-cert")
                , (5, HeadStep "unrelated" "/nix/store/other" "/nix/store/unrelated-cert")
                ]
        running = Map.singleton (1, "/nix/store/shared") (RunningJob "RUNNING" "step" 1 "/nix/store/shared")
        closures = Map.singleton (1, "/nix/store/shared") (Just (Set.fromList ["/nix/store/shared", "/nix/store/shared-input"]))
    assertEqual
        "a historical revision that no running job reads is not blocked"
        Nothing
        (runningRefusal headSteps running closures "/nix/store/old-output")
    assertEqual
        "an output the running job reads is blocked"
        (Just (StorageBlockerStep 1 "runner" "running"))
        (runningRefusal headSteps running closures "/nix/store/shared")
    assertEqual
        "an input of the running job is blocked too"
        (Just (StorageBlockerStep 1 "runner" "running"))
        (runningRefusal headSteps running closures "/nix/store/shared-input")
    assertEqual
        "an output only an idle step owns is not blocked"
        Nothing
        (runningRefusal headSteps running closures "/nix/store/other")

sampleLog :: String
sampleLog =
    unlines
        [ "cccccccccccccccccccccccccccccccccccccccc 300"
        , "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb 200"
        , "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa 100"
        ]

sampleHistory :: [(Text, UTCTime, Map Int CachedStep)]
sampleHistory =
    [ atCommit 4 [(1, "First", Derived, Just "/nix/store/b"), (2, "Second", Upload, Just "/nix/store/y")]
    , atCommit 3 [(1, "First", Derived, Just "/nix/store/a")]
    , atCommit 2 [(1, "First", Derived, Just "/nix/store/a"), (2, "Second", Upload, Just "/nix/store/y")]
    , atCommit 1 [(1, "First", Derived, Just "/nix/store/a"), (2, "Extract", Upload, Just "/nix/store/x")]
    ]

atCommit :: Integer -> [(Int, Text, RevisionKind, Maybe Text)] -> (Text, UTCTime, Map Int CachedStep)
atCommit seconds steps =
    ( commit seconds
    , time seconds
    , Map.fromList [(stepId, CachedStep name path kind (fmap (<> "-cert") path) Nothing) | (stepId, name, kind, path) <- steps]
    )

evaluationsOf :: [(Text, UTCTime, Map Int CachedStep)] -> (StepEvaluations, [EvaluationRecord])
evaluationsOf = foldl' record (emptyStepEvaluations, [])
  where
    record (evaluations, written) (scanned, _, steps) = fmap (written ++) (recordEvaluation scanned steps evaluations)

seedsOf :: [(Text, UTCTime, Map Int CachedStep)] -> [RevisionSeed]
seedsOf history = revisionsFromHistory (fst (evaluationsOf history)) [(scanned, at) | (scanned, at, _) <- history]

commit :: Integer -> Text
commit seconds = T.pack (take 40 (cycle (show seconds)))

time :: Integer -> UTCTime
time = posixSecondsToUTCTime . fromIntegral

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
    | actual == expected = pure ()
    | otherwise = fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
