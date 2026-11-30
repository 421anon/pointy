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
import Handlers.Storage (HeadStep (..), RunningJob (..), deleteColdCopy, deleteSharedLocalPaths, deleteStorePaths, deletionPaths, headUploadPaths, pathOwners, runningRefusal, runningStepStates, uploadedPathUsedByOtherStep)
import Interpreters.Production (holdArgs, settleJobArgs, settleUploadArgs, storeReleaseArgs)
import Released (forgetHolds, forgetPendingReleases, forgetSettleJobs, forgetSettleUpload, isReleased, markReleased, pendingHolds, pendingReleases, pendingSettleJobs, pendingSettleUploads, releasedPaths, rememberHolds, rememberPendingReleases, rememberSettleJobs, rememberSettleUpload)
import System.Directory (createDirectoryIfMissing, createFileLink, doesPathExist, removePathForcibly)
import System.Environment (setEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Exit (ExitCode (..))
import BuildRunner (JobComment (..), encodeJobComment, parseSlurmJobLine)
import StepEvaluations (CachedStep (..), EvaluationRecord, StepEvaluations, decodeEvaluationLog, emptyStepEvaluations, encodeEvaluationRecords, recordEvaluation)
import StorageBus (StorageBlocker (..), StorageCapacity (..), StorageRevision (..), parseStorageCapacity, revisionMovable)
import StorageHistory (ColdSummary (..), RevisionSeed (..), directReadersOf, parseHistory, revisionsFromHistory, summarizeCold)

main :: IO ()
main = withSystemTempDirectory "storage-center-test" $ \home -> do
    setEnv "HOME" home
    checkHistoryParsing
    checkRevisions
    checkEvaluationLog
    checkDirectReaders
    checkHeadStepInputs
    checkBlockerShape
    checkRunningBlocker
    checkCold
    checkColdCopyDeletion
    checkRevisionMovable
    checkCapacity
    checkCertificationRequiresOutput
    checkValidityBatchSkipsNonStorePaths
    checkSharedOutputOwners
    checkRevisionBlockScope
    checkDeletionPaths
    checkStoreDeletionSequence
    checkSharedDeleteBestEffort
    checkUploadRoots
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
        [ RevisionSeed 1 "First" "derived" (commit 1) (time 1) "/nix/store/a"
        , RevisionSeed 1 "First" "derived" (commit 4) (time 4) "/nix/store/b"
        , RevisionSeed 2 "Extract" "download" (commit 1) (time 1) "/nix/store/x"
        , RevisionSeed 2 "Second" "upload" (commit 2) (time 2) "/nix/store/y"
        ]
        (seedsOf sampleHistory)
    assertEqual
        "a missing step starts a fresh revision when it comes back with another output"
        [RevisionSeed 1 "N" "upload" (commit 1) (time 1) "/nix/store/a", RevisionSeed 1 "N" "derived" (commit 3) (time 3) "/nix/store/b"]
        (seedsOf [atCommit 3 [(1, "N", "derived", Just "/nix/store/b")], atCommit 2 [(1, "N", "derived", Nothing)], atCommit 1 [(1, "N", "upload", Just "/nix/store/a")]])
    assertEqual
        "a commit not yet scanned leaves the history around it intact"
        [RevisionSeed 1 "First" "derived" (commit 1) (time 1) "/nix/store/a", RevisionSeed 1 "First" "derived" (commit 4) (time 4) "/nix/store/b"]
        (revisionsFromHistory (fst (evaluationsOf [atCommit 4 [(1, "First", "derived", Just "/nix/store/b")], atCommit 1 [(1, "First", "derived", Just "/nix/store/a")]])) [(commit 4, time 4), (commit 3, time 3), (commit 1, time 1)])

checkEvaluationLog :: IO ()
checkEvaluationLog = do
    let (evaluations, records) = evaluationsOf sampleHistory
        encoded = encodeEvaluationRecords records
        tornRecord = LBS.take 9 (encodeEvaluationRecords (snd (recordEvaluation (commit 5) (Map.singleton 3 (CachedStep "New" (Just "/nix/store/z") "derived")) evaluations)))
    assertEqual "the log reloads to the same evaluations" (evaluations, LBS.length encoded) (decodeEvaluationLog encoded)
    assertEqual "a torn last record is dropped and only the valid prefix counts" (evaluations, LBS.length encoded) (decodeEvaluationLog (encoded <> tornRecord))

checkDirectReaders :: IO ()
checkDirectReaders = do
    assertEqual "only direct readers are reported" (Set.fromList [2]) (directReadersOf graph 1)
    assertEqual "a reader's own reader is not a direct reader" (Set.fromList [3]) (directReadersOf graph 2)
    assertEqual "a leaf has no readers" Set.empty (directReadersOf graph 3)
  where
    graph :: Map Int (Set Int)
    graph = Map.fromList [(1, Set.empty), (2, Set.singleton 1), (3, Set.singleton 2)]

checkHeadStepInputs :: IO ()
checkHeadStepInputs = do
    assertEqual
        "head steps decode their direct inputs"
        (Right (HeadStep "reader" (Set.singleton 2) "/nix/store/out" "/nix/store/cert" Nothing))
        (eitherDecode "{\"name\":\"reader\",\"inputs\":[2],\"output\":\"/nix/store/out\",\"certificate\":\"/nix/store/cert\"}")
    assertEqual
        "head steps decode their upload path"
        (Right (HeadStep "upload" Set.empty "/nix/store/out" "/nix/store/cert" (Just "/nix/store/data")))
        (eitherDecode "{\"name\":\"upload\",\"inputs\":[],\"output\":\"/nix/store/out\",\"certificate\":\"/nix/store/cert\",\"upload\":\"/nix/store/data\"}")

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
                [ (1, HeadStep "owner" Set.empty "/nix/store/owner-out" "/nix/store/owner-cert" Nothing)
                , (2, HeadStep "reader" (Set.singleton 1) "/nix/store/reader-out" "/nix/store/reader-cert" Nothing)
                , (3, HeadStep "extras-reader" (Set.singleton 1) "/nix/store/other-out" "/nix/store/other-cert" Nothing)
                ]
        certificateOnly = RunningJob "RUNNING" "step" "/nix/store/reader-cert"
    assertEqual
        "a certificate-only reader run does not block the output"
        Nothing
        (runningRefusal headSteps (Map.singleton 2 certificateOnly) 1)
    assertEqual
        "a full build of the reader blocks the output"
        (Just (StorageBlockerStep 2 "reader" "running"))
        (runningRefusal headSteps (Map.singleton 2 (RunningJob "RUNNING" "step" "/nix/store/reader-out")) 1)
    assertEqual
        "an extras build blocks the output it reads"
        (Just (StorageBlockerStep 3 "extras-reader" "queued"))
        (runningRefusal headSteps (Map.singleton 3 (RunningJob "PENDING" "extras" "/nix/store/other-cert")) 1)
    assertEqual
        "the owner's own certificate run still blocks its output"
        (Just (StorageBlockerStep 1 "owner" "running"))
        (runningRefusal headSteps (Map.singleton 1 (RunningJob "RUNNING" "step" "/nix/store/owner-cert")) 1)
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

checkDeletionPaths :: IO ()
checkDeletionPaths = do
    assertEqual
        "a certificate and extras are deleted before the output and its upload"
        ["/nix/store/cert", "/nix/store/extras", "/nix/store/out", "/nix/store/upload"]
        (deletionPaths "/nix/store/cert" (Just "/nix/store/extras") "/nix/store/out" (Just "/nix/store/upload"))
    assertEqual
        "an upload is deleted after the output"
        ["/nix/store/cert", "/nix/store/out", "/nix/store/upload"]
        (deletionPaths "/nix/store/cert" Nothing "/nix/store/out" (Just "/nix/store/upload"))
    assertEqual
        "each path is deleted once, certificate first"
        ["/nix/store/cert", "/nix/store/out"]
        (deletionPaths "/nix/store/cert" Nothing "/nix/store/out" (Just "/nix/store/out"))

checkStoreDeletionSequence :: IO ()
checkStoreDeletionSequence = do
    calls <- newIORef []
    deleted <- runEff $ runNixTest calls (const (Right True)) (deleteStorePaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"])
    assertEqual "paths are deleted one per call in order" ["/nix/store/a", "/nix/store/b", "/nix/store/c"] =<< readIORef calls
    assertEqual "a successful delete deletes every path" (Right ()) deleted
    refusedCalls <- newIORef []
    refused <- runEff $ runNixTest refusedCalls (\path -> Right (path /= "/nix/store/b")) (deleteStorePaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"])
    assertEqual "a refused path stops later deletes" ["/nix/store/a", "/nix/store/b"] =<< readIORef refusedCalls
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

checkSharedDeleteBestEffort :: IO ()
checkSharedDeleteBestEffort = do
    baseCalls <- newIORef []
    baseRefused <- runEff $ runNixTest baseCalls (\path -> Right (path /= "/nix/store/b")) (deleteSharedLocalPaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"] (Just "/nix/store/upload"))
    assertEqual "a base refusal stops before the upload" ["/nix/store/a", "/nix/store/b"] =<< readIORef baseCalls
    assertEqual "a base refusal reports the store error" (Left "error: this path is still alive") baseRefused
    uploadCalls <- newIORef []
    uploadRefused <- runEff $ runNixTest uploadCalls (\path -> Right (path /= "/nix/store/upload")) (deleteSharedLocalPaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"] (Just "/nix/store/upload"))
    assertEqual "the base paths are deleted before the upload" ["/nix/store/a", "/nix/store/b", "/nix/store/c", "/nix/store/upload"] =<< readIORef uploadCalls
    assertEqual "a refused upload keeps the completed base paths for release" (Right ["/nix/store/a", "/nix/store/b", "/nix/store/c"]) uploadRefused
    uploadDoneCalls <- newIORef []
    uploadDone <- runEff $ runNixTest uploadDoneCalls (const (Right True)) (deleteSharedLocalPaths ["/nix/store/a", "/nix/store/b", "/nix/store/c"] (Just "/nix/store/upload"))
    assertEqual "a successful upload is deleted last" ["/nix/store/a", "/nix/store/b", "/nix/store/c", "/nix/store/upload"] =<< readIORef uploadDoneCalls
    assertEqual "a successful upload is released with the base paths" (Right ["/nix/store/a", "/nix/store/b", "/nix/store/c", "/nix/store/upload"]) uploadDone
    sharedCalls <- newIORef []
    sharedDone <- runEff $ runNixTest sharedCalls (const (Right True)) (deleteSharedLocalPaths ["/nix/store/a", "/nix/store/upload"] (Just "/nix/store/upload"))
    assertEqual "an upload that is also a base path is deleted once" ["/nix/store/a", "/nix/store/upload"] =<< readIORef sharedCalls
    assertEqual "an upload that is also a base path is released once" (Right ["/nix/store/a", "/nix/store/upload"]) sharedDone

checkUploadRoots :: IO ()
checkUploadRoots = do
    let shared =
            Map.fromList
                [ (1, HeadStep "upload" Set.empty "/nix/store/out1" "/nix/store/cert1" (Just "/nix/store/data"))
                , (2, HeadStep "other-upload" Set.empty "/nix/store/out2" "/nix/store/cert2" (Just "/nix/store/data"))
                , (3, HeadStep "reader" Set.empty "/nix/store/out3" "/nix/store/cert3" Nothing)
                ]
        single = Map.fromList [(1, HeadStep "upload" Set.empty "/nix/store/out1" "/nix/store/cert1" (Just "/nix/store/data"))]
    assertEqual "head upload paths are deduplicated" ["/nix/store/data"] (headUploadPaths shared)
    assertEqual "another head step keeps the upload rooted" True (uploadedPathUsedByOtherStep 1 "/nix/store/data" shared)
    assertEqual "the deleting step's own reference does not keep the upload" False (uploadedPathUsedByOtherStep 1 "/nix/store/data" single)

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

checkSharedOutputOwners :: IO ()
checkSharedOutputOwners = do
    let owners = Map.fromList [(1, HeadStep "one" Set.empty "/nix/store/shared" "/nix/store/cert1" Nothing), (2, HeadStep "two" Set.empty "/nix/store/other" "/nix/store/cert2" Nothing), (3, HeadStep "three" Set.empty "/nix/store/shared" "/nix/store/cert3" Nothing)]
    assertEqual "all owners of a shared output are protected" [1, 3] (pathOwners owners "/nix/store/shared")

checkRevisionBlockScope :: IO ()
checkRevisionBlockScope = do
    let headSteps =
            Map.fromList
                [ (1, HeadStep "runner" Set.empty "/nix/store/shared" "/nix/store/runner-cert" Nothing)
                , (4, HeadStep "also-owner" Set.empty "/nix/store/shared" "/nix/store/also-owner-cert" Nothing)
                , (5, HeadStep "unrelated" Set.empty "/nix/store/other" "/nix/store/unrelated-cert" Nothing)
                ]
        running = Map.singleton 1 (RunningJob "RUNNING" "step" "/nix/store/shared")
    assertEqual
        "a historical revision that no HEAD output owns is not blocked"
        Nothing
        (blockedFor headSteps running "/nix/store/old-output")
    assertEqual
        "a shared output owned by another running step is blocked"
        (Just (StorageBlockerStep 1 "runner" "running"))
        (blockedFor headSteps running "/nix/store/shared")
    assertEqual
        "an output owned only by an idle step is not blocked"
        Nothing
        (blockedFor headSteps running "/nix/store/other")
  where
    blockedFor headSteps running outPath =
        listToMaybe
            [ blocker
            | owner <- pathOwners headSteps outPath
            , Just blocker <- [runningRefusal headSteps running owner]
            ]

sampleLog :: String
sampleLog =
    unlines
        [ "cccccccccccccccccccccccccccccccccccccccc 300"
        , "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb 200"
        , "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa 100"
        ]

sampleHistory :: [(Text, UTCTime, Map Int CachedStep)]
sampleHistory =
    [ atCommit 4 [(1, "First", "derived", Just "/nix/store/b"), (2, "Second", "upload", Just "/nix/store/y")]
    , atCommit 3 [(1, "First", "derived", Just "/nix/store/a")]
    , atCommit 2 [(1, "First", "derived", Just "/nix/store/a"), (2, "Second", "upload", Just "/nix/store/y")]
    , atCommit 1 [(1, "First", "derived", Just "/nix/store/a"), (2, "Extract", "download", Just "/nix/store/x")]
    ]

atCommit :: Integer -> [(Int, Text, Text, Maybe Text)] -> (Text, UTCTime, Map Int CachedStep)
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
