{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import BuildLog (buildStepStore, rawStatusesBatched, validPaths)
import BuildStatus (StepPaths (..), checkStatus)
import ColdProvider (ColdFile (..), ColdFileState (..), ColdStatus (..), OffloadProgress (..))
import Control.Monad.Except (runExceptT)
import Data.Aeson (Value (..), eitherDecode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effects (ColdStorage (..), Nix (..), StoreRelease (..), holdExistingGcRoots, pathPresent, retryPendingSettles, rootStorePath)
import Fixture.Document (FixtureDocument (..))
import Interpreters.Fixture (newFixtureState, runFixture)
import Handlers.Storage (HeadStep (..), RunningJob (..), deleteColdCopy, deleteStorePaths, runningRefusal, runningStepStates, stepInputClosures)
import qualified Handlers.Storage as Storage
import Interpreters.Production (holdArgs, settleJobArgs, settleUploadArgs, storeReleaseArgs)
import qualified Released
import Released (forgetHolds, forgetPendingReleases, forgetSettleJobs, forgetSettleUpload, isReleased, markReleased, pendingHolds, pendingReleases, pendingSettleJobs, pendingSettleUploads, releasedPaths, rememberHolds, rememberPendingReleases, rememberSettleJobs, rememberSettleUpload)
import System.Directory (createDirectoryIfMissing, createFileLink, doesPathExist, removePathForcibly)
import System.Environment (setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Exit (ExitCode (..))
import BuildRunner (JobComment (..), buildKeyForOutPath, encodeJobComment, parseSlurmJobLine, unBuildKey)
import StepEvaluations (CachedStep (..), EvaluationRecord, RevisionKind (..), StepEvaluations, decodeEvaluationLog, emptyStepEvaluations, encodeEvaluationRecords, recordEvaluation)
import StorageBus (OffloadState (..), StorageBlocker (..), StorageCapacity (..), StorageRevision (..), parseStorageCapacity, revisionMovable)
import StorageGraph (PathInfo (..), RevisionAccount (..), StoreAccounting (..), accountStore)
import StorageHistory (ColdSummary (..), RevisionSeed (..), parseHistory, revisionsFromHistory, summarizeCold)

main :: IO ()
main = withSystemTempDirectory "storage-center-test" $ \home -> do
    setEnv "HOME" home
    checkHistoryParsing
    checkRevisions
    checkEvaluationLog
    checkHeadSteps
    checkStoreAccounting
    checkNonOutputRootAccounting
    checkStoreUnavailable
    checkBlockerShape
    checkRunningBlocker
    checkRunningClosures home
    checkCold
    checkUploadCold
    checkColdCopyDeletion
    checkDeletionProtection
    checkDeletionQueryFailure
    checkUploadPreservation
    checkRevisionMovable
    checkCapacity
    checkCertificationRequiresOutput
    checkValidityBatchSkipsNonStorePaths
    checkRevisionBlockScope
    checkStoreDeletionSequence
    checkStoreReleaseArgs
    checkSettleArgs
    checkHoldRetry
    checkHoldExistingGcRoots home
    checkRootStorePathHold
    checkReleasedSet

checkStoreUnavailable :: IO ()
checkStoreUnavailable = do
    result <- runEff $ interpret (\_ op -> case op of
        RunNixCli ["--offline", "path-info", "--all"] -> pure (ExitFailure 1, "", "daemon disconnected")
        RunNixCli _ -> pure (ExitFailure 1, "", "query failed")
        _ -> error "unexpected nix operation") (Storage.pathInfos ["/nix/store/root"])
    assertEqual "an unavailable store is not an empty closure" (Left "Cannot list valid store paths: daemon disconnected") result
    partial <- runEff $ interpret (\_ op -> case op of
        RunNixCli ["--offline", "path-info", "--all"] -> pure (ExitSuccess, "/nix/store/live\n", "")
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
        tornRecord = LBS.take 9 (encodeEvaluationRecords (snd (recordEvaluation (commit 5) (Map.singleton 3 (CachedStep "New" (Just "/nix/store/z") Derived)) evaluations)))
        kindlessStep = LBS.pack "\2\0\0\0\0\0"
    assertEqual "the log reloads to the same evaluations" (evaluations, LBS.length encoded) (decodeEvaluationLog encoded)
    assertEqual "a torn last record is dropped and only the valid prefix counts" (evaluations, LBS.length encoded) (decodeEvaluationLog (encoded <> tornRecord))
    assertEqual "a step recorded without its kind ends the valid log, so the commits after it are scanned again" (evaluations, LBS.length encoded) (decodeEvaluationLog (encoded <> kindlessStep <> encoded))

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

checkColdCopyDeletion :: IO ()
checkColdCopyDeletion = do
    unconfigured <- runColdCopyDeletion False (Left "unused") (Right ())
    assertEqual
        "cold copy deletion is skipped when cold storage is not configured"
        (Right (), [])
        unconfigured
    empty <- runColdCopyDeletion True (Right (statusBytes (ColdStatus [] Nothing Nothing))) (Right ())
    assertEqual
        "an empty cold status still deletes the provider's copy"
        (Right (), ["/nix/store/out"])
        empty
    offloaded <- runColdCopyDeletion True (Right (statusBytes (ColdStatus [ColdFile "big.bin" 10 Offloaded] Nothing Nothing))) (Right ())
    assertEqual
        "an offloaded output deletes the provider's copy"
        (Right (), ["/nix/store/out"])
        offloaded
    offloading <- runColdCopyDeletion True (Right (statusBytes (ColdStatus [ColdFile "big.bin" 10 (Offloading 1 10)] Nothing Nothing))) (Right ())
    assertEqual
        "a freezing output is refused without deleting its cold copy"
        (Left (), [])
        offloading
    unavailable <- runColdCopyDeletion True (Left "status unavailable") (Right ())
    assertEqual
        "an unreadable cold status is refused without deleting its cold copy"
        (Left (), [])
        unavailable
    failed <- runColdCopyDeletion True (Right (statusBytes (ColdStatus [ColdFile "big.bin" 10 Offloaded] Nothing Nothing))) (Left "provider down")
    assertEqual
        "a provider failure reports no deletion"
        (Left (), ["/nix/store/out"])
        failed
  where
    statusBytes = LBS.toStrict . encode

runColdCopyDeletion :: Bool -> Either Text ByteString -> Either Text () -> IO (Either () (), [Text])
runColdCopyDeletion configured statusResult deleteResult = do
    deleted <- newIORef []
    outcome <-
        runEff $
            runColdStorageTest deleted configured statusResult deleteResult
                (runExceptT (deleteColdCopy "/nix/store/out"))
    recorded <- readIORef deleted
    pure (either (const (Left ())) Right outcome, recorded)

runColdStorageTest :: (IOE :> es) => IORef [Text] -> Bool -> Either Text ByteString -> Either Text () -> Eff (ColdStorage : es) a -> Eff es a
runColdStorageTest deleted configured statusResult deleteResult =
    interpret $ \_ operation -> case operation of
        ColdStorageConfigured -> pure configured
        ColdStorageStatus _ -> pure statusResult
        ColdStorageOnload _ _ -> pure (Right ())
        ColdStorageOffload _ _ -> pure (Right ())
        ColdStorageDelete outPath -> do
            liftIO (modifyIORef' deleted (outPath :))
            pure deleteResult

checkStoreDeletionSequence :: IO ()
checkStoreDeletionSequence = do
    calls <- newIORef []
    deleted <- runEff $ runNixTest calls (const (Right True)) (deleteStorePaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"])
    assertEqual "paths are deleted one per call in order" ["/nix/store/a", "/nix/store/b", "/nix/store/c"] =<< readIORef calls
    assertEqual "a successful delete deletes every path" (Right ()) deleted
    refusedCalls <- newIORef []
    refused <- runEff $ runNixTest refusedCalls (\path -> Right (path /= "/nix/store/b")) (deleteStorePaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"])
    assertEqual "a refused path does not stop later deletes" ["/nix/store/a", "/nix/store/b", "/nix/store/c"] =<< readIORef refusedCalls
    assertEqual "a refused path reports Nix's error line" (Left "error: this path is still alive") refused

runNixTest :: (IOE :> es) => IORef [FilePath] -> (FilePath -> Either String Bool) -> Eff (Nix : es) a -> Eff es a
runNixTest calls validity = interpret $ \_ operation -> case operation of
    RunNixStoreCli ["--delete", path] -> do
        liftIO (modifyIORef' calls (++ [path]))
        pure $ case validity path of
            Right True -> (ExitSuccess, "", "")
            _ -> (ExitFailure 1, "", "error: this path is still alive")
    PathValid path -> do
        liftIO (modifyIORef' calls (++ [path]))
        pure $ case validity path of
            Right valid -> Right valid
            Left message -> Left (LBS.pack message)
    _ -> error "unexpected nix operation"

checkDeletionProtection :: IO ()
checkDeletionProtection = do
    let out = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-delete-out"
        cert = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-delete-cert"
    nixTrace <- newIORef []
    coldTrace <- newIORef []
    released <- newIORef []
    shared <-
        runDeletion
            True
            True
            nixTrace
            coldTrace
            released
            (const (Right True))
            (const (Right ()))
            coldReject
            coldReject
            [out, cert, out]
    assertEqual "a shared delete succeeds" (Right ()) shared
    assertEqual "a shared delete never contacts the cold provider" [] =<< readIORef coldTrace
    assertEqual
        "a shared delete removes the output before its secondary paths"
        [("delete", out), ("delete", cert)]
        =<< readIORef nixTrace
    assertEqual "a shared delete releases every deleted path" [out, cert] =<< readIORef released
    Released.clearReleased [out, cert]

    let refusedOut = "/nix/store/dddddddddddddddddddddddddddddddd-refused-out"
        refusedCert = "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-refused-cert"
    refusedTrace <- newIORef []
    refusedCold <- newIORef []
    refusedReleased <- newIORef []
    refused <-
        runDeletion
            True
            True
            refusedTrace
            refusedCold
            refusedReleased
            (const (Right False))
            (const (Right ()))
            coldReject
            coldReject
            [refusedOut, refusedCert]
    assertEqual "a refused shared output fails the delete" (Left ()) refused
    assertEqual
        "a refused output stops before deleting its secondary paths"
        [("delete", refusedOut), ("root", refusedOut), ("root", refusedCert)]
        =<< readIORef refusedTrace
    assertEqual "a refused shared output makes no cold calls" [] =<< readIORef refusedCold
    assertEqual "a refused shared output releases nothing" [] =<< readIORef refusedReleased
    assertEqual "a refused shared output is not marked released" False =<< isReleased refusedOut

    let localOut = "/nix/store/ffffffffffffffffffffffffffffffff-local-out"
        localCert = "/nix/store/11111111111111111111111111111111-local-cert"
        localExtras = "/nix/store/22222222222222222222222222222222-local-extras"
    localNixTrace <- newIORef []
    localColdTrace <- newIORef []
    localReleased <- newIORef []
    localRefused <-
        runDeletion
            False
            True
            localNixTrace
            localColdTrace
            localReleased
            (\path -> Right (path /= localOut))
            (const (Right ()))
            (\path ->
                if path == T.pack localExtras
                    then Right (LBS.toStrict (encode (ColdStatus [ColdFile "big.bin" 10 Offloaded] Nothing Nothing)))
                    else coldReady path)
            (const (Right ()))
            [localOut, localCert, localExtras]
    assertEqual "a refused local output fails the delete" (Left ()) localRefused
    assertEqual
        "a refused local output deletes only its own cold copy"
        [("status", T.pack localOut), ("delete", T.pack localOut)]
        =<< readIORef localColdTrace
    assertEqual
        "a refused local output keeps its secondary paths"
        [("delete", localOut), ("root", localOut), ("root", localCert), ("root", localExtras)]
        =<< readIORef localNixTrace
    assertEqual "a refused local output releases nothing" [] =<< readIORef localReleased

    let keptOut = "/nix/store/33333333333333333333333333333333-kept-out"
        keptCert = "/nix/store/44444444444444444444444444444444-kept-cert"
        keptExtras = "/nix/store/55555555555555555555555555555555-kept-extras"
    keptNixTrace <- newIORef []
    keptColdTrace <- newIORef []
    keptReleased <- newIORef []
    kept <-
        runDeletion
            False
            True
            keptNixTrace
            keptColdTrace
            keptReleased
            (\path -> Right (path /= keptExtras))
            (const (Right ()))
            coldReady
            (const (Right ()))
            [keptOut, keptCert, keptExtras]
    assertEqual "a deleted output still succeeds when an extra is refused" (Right ()) kept
    assertEqual
        "secondary cold copies are removed only after the output is deleted"
        [ ("status", T.pack keptOut)
        , ("delete", T.pack keptOut)
        , ("status", T.pack keptCert)
        , ("delete", T.pack keptCert)
        , ("status", T.pack keptExtras)
        , ("delete", T.pack keptExtras)
        ]
        =<< readIORef keptColdTrace
    assertEqual
        "a refused extra is re-rooted after the output is deleted"
        [("delete", keptOut), ("delete", keptCert), ("delete", keptExtras), ("root", keptExtras)]
        =<< readIORef keptNixTrace
    assertEqual "a local delete releases nothing" [] =<< readIORef keptReleased
  where
    coldReady _ = Right (LBS.toStrict (encode (ColdStatus [] Nothing Nothing)))
    coldReject _ = Left "deleting from shared storage is disabled on Pointy Cloud"

runDeletion ::
    Bool ->
    Bool ->
    IORef [(String, FilePath)] ->
    IORef [(String, Text)] ->
    IORef [FilePath] ->
    (FilePath -> Either String Bool) ->
    (FilePath -> Either String ()) ->
    (Text -> Either Text ByteString) ->
    (Text -> Either Text ()) ->
    [FilePath] ->
    IO (Either () ())
runDeletion shared coldConfigured nixTrace coldTrace released deletable rootable coldStatus coldDelete paths =
    either (const (Left ())) Right
        <$> runEff
            ( runDeletionRelease released True
                ( runDeletionCold coldTrace coldConfigured coldStatus coldDelete
                    ( runDeletionNix nixTrace deletable rootable
                        (runExceptT (Storage.deleteRevisionPaths shared paths))
                    )
                )
            )

runDeletionNix :: (IOE :> es) => IORef [(String, FilePath)] -> (FilePath -> Either String Bool) -> (FilePath -> Either String ()) -> Eff (Nix : es) a -> Eff es a
runDeletionNix trace deletable rootable = interpret $ \_ operation -> case operation of
    RunNixStoreCli ["--delete", path] -> do
        liftIO (modifyIORef' trace (++ [("delete", path)]))
        pure $ case deletable path of
            Right True -> (ExitSuccess, "", "")
            _ -> (ExitFailure 1, "", "error: this path is still alive")
    RunNixCli args -> do
        liftIO (modifyIORef' trace (++ [("nix", unwords args)]))
        pure (ExitFailure 1, "", "unexpected store query")
    PathValid path -> do
        liftIO (modifyIORef' trace (++ [("valid", path)]))
        pure (Right True)
    RegisterGcRoot _ path -> do
        liftIO (modifyIORef' trace (++ [("root", path)]))
        pure (rootable path)
    _ -> error "unexpected nix operation"

runDeletionCold :: (IOE :> es) => IORef [(String, Text)] -> Bool -> (Text -> Either Text ByteString) -> (Text -> Either Text ()) -> Eff (ColdStorage : es) a -> Eff es a
runDeletionCold trace configured coldStatus coldDelete = interpret $ \_ operation -> case operation of
    ColdStorageConfigured -> pure configured
    ColdStorageStatus path -> do
        liftIO (modifyIORef' trace (++ [("status", path)]))
        pure (coldStatus path)
    ColdStorageDelete path -> do
        liftIO (modifyIORef' trace (++ [("delete", path)]))
        pure (coldDelete path)
    ColdStorageOnload _ _ -> pure (Right ())
    ColdStorageOffload _ _ -> pure (Right ())

runDeletionRelease :: (IOE :> es) => IORef [FilePath] -> Bool -> Eff (StoreRelease : es) a -> Eff es a
runDeletionRelease released configured = interpret $ \_ operation -> case operation of
    StoreReleaseConfigured -> pure configured
    StoreReleasePaths paths -> do
        liftIO (modifyIORef' released (++ map T.unpack paths))
        pure (Right ())
    StoreReleaseHold _ -> pure (Right ())
    StoreReleaseHoldStream _ -> pure (Right ())
    StoreReleaseSettleJobs _ -> pure (Right ())
    StoreReleaseSettleUpload _ -> pure (Right ())

checkDeletionQueryFailure :: IO ()
checkDeletionQueryFailure = do
    result <-
        runEff $
            interpret
                ( \_ operation -> case operation of
                    PathValid _ -> pure (Left "the store is unreachable")
                    _ -> error "a deletion must not mutate when validity is unknown"
                )
                (runExceptT (Storage.validDeletionPaths ["/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-query-out"]))
    assertEqual "an unreadable store validity refuses the delete" True (isLeft result)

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
    assertEqual
        "deletion drops protected uploads and alias duplicates"
        [other]
        (Storage.deletableRevisionPaths [other, upload, other] (Set.singleton upload))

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
    removePathForcibly directory

checkRootStorePathHold :: IO ()
checkRootStorePathHold = do
    let path = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-rooted"
    roots <- newIORef ([] :: [FilePath])
    holds <- newIORef ([] :: [FilePath])
    rooted <- runEff $ runStoreReleaseTest holds True (Right ()) (runNixRootTest roots (rootStorePath path))
    assertEqual "rooting a store path registers its GC root" (Right ()) rooted
    assertEqual "the registered GC root targets the store path" [path] =<< readIORef roots
    assertEqual "a rooted store path is held in the shared store" [path] =<< readIORef holds
    disabled <- newIORef ([] :: [FilePath])
    _ <- runEff $ runStoreReleaseTest disabled False (Right ()) (runNixRootTest roots (rootStorePath (path ++ "-disabled")))
    assertEqual "without the release command rooting sends no hold" [] =<< readIORef disabled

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
    , Map.fromList [(stepId, CachedStep name path kind) | (stepId, name, kind, path) <- steps]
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
