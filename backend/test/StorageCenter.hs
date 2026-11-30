{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import BuildLog (buildStepStore, rawStatusesBatched, validPaths)
import BuildStatus (StepPaths (..), checkStatus)
import ColdProvider (ColdFile (..), ColdFileState (..), ColdStatus (..))
import Control.Monad.Except (runExceptT)
import Data.Aeson (eitherDecode, encode, object, toJSON, (.=))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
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
import Handlers.Storage (HeadStep (..), RunningJob (..), deleteColdCopy, deleteStorePaths, runningRefusal, runningStepStates)
import Interpreters.Production (holdArgs, settleJobArgs, settleUploadArgs, storeReleaseArgs)
import Released (forgetHolds, forgetPendingReleases, forgetSettleJobs, forgetSettleUpload, isReleased, markReleased, pendingHolds, pendingReleases, pendingSettleJobs, pendingSettleUploads, releasedPaths, rememberHolds, rememberPendingReleases, rememberSettleJobs, rememberSettleUpload)
import System.Directory (createDirectoryIfMissing, createFileLink, doesPathExist, removePathForcibly)
import System.Environment (setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Exit (ExitCode (..))
import BuildRunner (JobComment (..), encodeJobComment, parseSlurmJobLine)
import StepEvaluations (CachedStep (..), EvaluationRecord, StepEvaluations, decodeEvaluationLog, emptyStepEvaluations, encodeEvaluationRecords, recordEvaluation)
import StorageBus (StorageBlocker (..), StorageCapacity (..), StorageRevision (..), parseStorageCapacity, revisionMovable)
import StorageGraph (PathInfo (..), RevisionAccount (..), RevisionKind (..), StoreAccounting (..), accountStore)
import StorageHistory (ColdSummary (..), RevisionSeed (..), parseHistory, revisionsFromHistory, summarizeCold)

main :: IO ()
main = withSystemTempDirectory "storage-center-test" $ \home -> do
    setEnv "HOME" home
    checkHistoryParsing
    checkRevisions
    checkEvaluationLog
    checkHeadSteps
    checkStoreAccounting
    checkBlockerShape
    checkRunningBlocker
    checkCold
    checkColdCopyDeletion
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
        [ RevisionSeed 1 "First" (commit 1) (time 1) "/nix/store/a"
        , RevisionSeed 1 "First" (commit 4) (time 4) "/nix/store/b"
        , RevisionSeed 2 "Extract" (commit 1) (time 1) "/nix/store/x"
        , RevisionSeed 2 "Second" (commit 2) (time 2) "/nix/store/y"
        ]
        (seedsOf sampleHistory)
    assertEqual
        "a missing step starts a fresh revision when it comes back with another output"
        [RevisionSeed 1 "N" (commit 1) (time 1) "/nix/store/a", RevisionSeed 1 "N" (commit 3) (time 3) "/nix/store/b"]
        (seedsOf [atCommit 3 [(1, "N", Just "/nix/store/b")], atCommit 2 [(1, "N", Nothing)], atCommit 1 [(1, "N", Just "/nix/store/a")]])
    assertEqual
        "a commit not yet scanned leaves the history around it intact"
        [RevisionSeed 1 "First" (commit 1) (time 1) "/nix/store/a", RevisionSeed 1 "First" (commit 4) (time 4) "/nix/store/b"]
        (revisionsFromHistory (fst (evaluationsOf [atCommit 4 [(1, "First", Just "/nix/store/b")], atCommit 1 [(1, "First", Just "/nix/store/a")]])) [(commit 4, time 4), (commit 3, time 3), (commit 1, time 1)])

checkEvaluationLog :: IO ()
checkEvaluationLog = do
    let (evaluations, records) = evaluationsOf sampleHistory
        encoded = encodeEvaluationRecords records
        tornRecord = LBS.take 9 (encodeEvaluationRecords (snd (recordEvaluation (commit 5) (Map.singleton 3 (CachedStep "New" (Just "/nix/store/z"))) evaluations)))
    assertEqual "the log reloads to the same evaluations" (evaluations, LBS.length encoded) (decodeEvaluationLog encoded)
    assertEqual "a torn last record is dropped and only the valid prefix counts" (evaluations, LBS.length encoded) (decodeEvaluationLog (encoded <> tornRecord))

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
    assertEqual "a shared base comes off both sides" 200 (accountFreedBytes (revisionOf o2))
    assertEqual "a diamond sibling frees only itself" 60 (accountFreedBytes (revisionOf o3))
    assertEqual "a row keeps only its own roots" [o1] (accountRooted (revisionOf o1))
    assertEqual "an uploaded file is charged to its step" 520 (accountOwnBytes (revisionOf upout))
    assertEqual "an uploaded file is deleted with its step" [upout, up] (accountRooted (revisionOf upout))
    assertEqual "an upload is recognised by the file it ingested" Upload (accountKind (revisionOf upout))
    assertEqual "a download is recognised by a fetched file" Download (accountKind (revisionOf dlout))
    assertEqual "everything else is derived" Derived (accountKind (revisionOf o1))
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
            [ (o1, PathInfo 100 [o2, tool] False)
            , (o2, PathInfo 200 [base, tool] False)
            , (o3, PathInfo 60 [base] False)
            , (base, PathInfo 300 [] False)
            , (tool, PathInfo 400 [] False)
            , (cert, PathInfo 10 [] False)
            , (up, PathInfo 500 [] False)
            , (upout, PathInfo 20 [up] False)
            , (dlfile, PathInfo 700 [] True)
            , (dlout, PathInfo 30 [dlfile] False)
            ]
    roots = Set.fromList [o1, o2, o3, cert, up, upout, dlout]
    outputs = Set.fromList [o1, o2, o3, upout, dlout]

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
        certificateOnly = RunningJob "RUNNING" "step" 2 "/nix/store/reader-cert"
        certificateClosure = Map.singleton 2 (Set.fromList ["/nix/store/reader-cert", "/nix/store/owner-out"])
        reading = Map.singleton 2 (Set.fromList ["/nix/store/reader-out", "/nix/store/owner-out"])
    assertEqual
        "a certificate build blocks the output it reads"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton 2 certificateOnly) certificateClosure "/nix/store/owner-out")
    assertEqual
        "a full build of the reader blocks the output"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton 2 (RunningJob "RUNNING" "step" 2 "/nix/store/reader-out")) reading "/nix/store/owner-out")
    assertEqual
        "an extras build blocks the output it reads"
        (Just (StorageBlockerStep 3 "extras-reader" "queued"))
        ( runningRefusal
            headSteps
            (Map.singleton 3 (RunningJob "PENDING" "extras" 3 "/nix/store/other-cert"))
            (Map.singleton 3 (Set.fromList ["/nix/store/other-cert", "/nix/store/owner-out"]))
            "/nix/store/owner-out"
        )
    assertEqual
        "an unrelated run does not block the output"
        Nothing
        (runningRefusal headSteps (Map.singleton 2 certificateOnly) (Map.singleton 2 (Set.singleton "/nix/store/reader-cert")) "/nix/store/owner-out")
    assertEqual
        "the owner's own certificate run still blocks its output"
        (Just (StorageBlockerStep 1 "owner" "running"))
        ( runningRefusal
            headSteps
            (Map.singleton 1 (RunningJob "RUNNING" "step" 1 "/nix/store/owner-cert"))
            (Map.singleton 1 (Set.fromList ["/nix/store/owner-cert", "/nix/store/owner-out"]))
            "/nix/store/owner-out"
        )
    assertEqual
        "a squeue line keeps the step's job kind and certificate path"
        (Just (Map.singleton 2 certificateOnly))
        (runningStepStates <$> traverse parseSlurmJobLine ["42|pointy-nix-build-abc|" ++ encodeJobComment (JobComment "step" 2 "c0ffee" "/nix/store/reader-cert") ++ "|RUNNING|1:00|None"])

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
        running = Map.singleton 1 (RunningJob "RUNNING" "step" 1 "/nix/store/shared")
        closures = Map.singleton 1 (Set.fromList ["/nix/store/shared", "/nix/store/shared-input"])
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
    [ atCommit 4 [(1, "First", Just "/nix/store/b"), (2, "Second", Just "/nix/store/y")]
    , atCommit 3 [(1, "First", Just "/nix/store/a")]
    , atCommit 2 [(1, "First", Just "/nix/store/a"), (2, "Second", Just "/nix/store/y")]
    , atCommit 1 [(1, "First", Just "/nix/store/a"), (2, "Extract", Just "/nix/store/x")]
    ]

atCommit :: Integer -> [(Int, Text, Maybe Text)] -> (Text, UTCTime, Map Int CachedStep)
atCommit seconds steps =
    ( commit seconds
    , time seconds
    , Map.fromList [(stepId, CachedStep name path) | (stepId, name, path) <- steps]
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
