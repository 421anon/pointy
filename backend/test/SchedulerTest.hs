{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import BuildRunner (BuildKey (..), JobComment (..), buildKeyForOutPath, decodeJobComment)
import Config (loadConfig)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Monad (unless, void, when)
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Effectful (runEff)
import Effectful.Dispatch.Dynamic (interpret)
import EffectRunner (Runner (..), installRunner, runAppEffects)
import Effects
import Handlers.RunStep (buildExtras, runStepHandler, startScheduler, stopStepHandler)
import Interpreters.Production (submitArgs)
import JobWatch (markJobNameEnded, watchedJobs)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (setEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess)
import Text.Read (readMaybe)
import UserRepo (ReadRepoContext (..), ensureUserRepo)

data Submission = Submission
    { submittedStep :: Int
    , submittedArgs :: [String]
    , submittedPublished :: Bool
    }

data World = World
    { worldValid :: Set.Set FilePath
    , worldRunning :: Map.Map String Int
    , worldSubmitted :: [Submission]
    , worldRejections :: Map.Map String Int
    , worldPublished :: [[String]]
    , worldHolds :: [[String]]
    , worldReleaseConfigured :: Bool
    , worldNextJob :: Int
    , worldCold :: Maybe (Map.Map FilePath (Either T.Text [String]))
    , worldPathInfoBlock :: Maybe ([FilePath] -> IO ())
    }

graph :: Map.Map Int [Int]
graph =
    Map.fromList
        [ (1, []), (2, [1]), (3, [2])
        , (11, []), (12, [11]), (13, [12])
        , (21, []), (22, [21]), (23, [22]), (24, [22])
        , (31, []), (32, [31]), (33, [31]), (34, [32, 33])
        , (41, []), (42, [41])
        , (51, []), (52, [51])
        , (61, []), (62, []), (63, [61, 62]), (64, [63])
        , (71, []), (72, [71]), (73, [72])
        , (81, [])
        , (91, []), (92, [91])
        , (100, [])
        ]

certifiedAtStart :: [Int]
certifiedAtStart = [1, 11, 21, 31, 41, 51, 61, 62, 71, 91]

storePath :: Char -> Int -> String -> FilePath
storePath kind step name = "/nix/store/" ++ take 32 (kind : cycle (show step ++ "abc")) ++ "-" ++ name

certificate, certificateDrv, output, outputDrv :: Int -> FilePath
certificate step = storePath 'c' step "pointy-certificate"
certificateDrv step = storePath 'd' step "pointy-certificate.drv"
output step = storePath 'o' step ("step-" ++ show step)
outputDrv step = storePath 'p' step ("step-" ++ show step ++ ".drv")

jobName :: Int -> String
jobName = unBuildKey . buildKeyForOutPath . certificate

closure :: Int -> [Int]
closure root = Set.toList (go Set.empty [root])
  where
    go seen [] = seen
    go seen (step : rest)
        | Set.member step seen = go seen rest
        | otherwise = go (Set.insert step seen) (Map.findWithDefault [] step graph ++ rest)

trailingNumber :: String -> Maybe Int
trailingNumber attr = readMaybe (reverse (takeWhile (/= '.') (reverse attr)))

closureRoot :: String -> Int
closureRoot expression = fromMaybe 0 (readMaybe (takeWhile (/= '"') (drop 1 (dropWhile (/= '"') (afterStartSet expression)))))
  where
    afterStartSet text
        | null text || "startSet" `isPrefixOf` text = text
        | otherwise = afterStartSet (drop 1 text)

json :: Value -> BC.ByteString
json = LBS.toStrict . encode

worldRunner :: IORef World -> Runner
worldRunner world = Runner $ \action ->
    runEff
        . interpret
            ( \_ -> \case
                Embed _ -> pure (Left "no inference")
                JudgeCandidates _ -> pure (Left "no inference")
            )
        . interpret
            ( \_ -> \case
                StoreReleaseConfigured -> liftIO (worldReleaseConfigured <$> readIORef world)
                StoreReleasePublish derivations -> liftIO $ do
                    modifyIORef' world (\w -> w{worldPublished = worldPublished w ++ [map T.unpack derivations]})
                    pure (Right ())
                StoreReleasePaths _ -> pure (Right ())
                StoreReleaseHold paths -> liftIO $ do
                    atomicModifyIORef' world $ \w -> (w{worldHolds = map T.unpack paths : worldHolds w}, ())
                    pure (Right ())
                StoreReleaseHoldStream _ -> pure (Right ())
                StoreReleaseSettleJobs _ -> pure (Right ())
                StoreReleaseSettleUpload _ -> pure (Right ())
            )
        . interpret
            ( \_ -> \case
                ColdStorageConfigured -> liftIO (isJust . worldCold <$> readIORef world)
                ColdStorageStatus outPath -> liftIO $ do
                    w <- readIORef world
                    pure $ case Map.findWithDefault (Right []) (T.unpack outPath) (fromMaybe Map.empty (worldCold w)) of
                        Left reason -> Left reason
                        Right files -> Right (json (object ["files" .= [object ["path" .= file, "size" .= (1 :: Int), "state" .= ("offloaded" :: String)] | file <- files]]))
                ColdStorageOnload _ _ -> pure (Left "no cold storage")
                ColdStorageOffload _ _ -> pure (Left "no cold storage")
                ColdStorageDelete _ -> pure (Left "no cold storage")
            )
        . interpret
            ( \_ -> \case
                SubmitJob request -> liftIO $ atomicModifyIORef' world $ \w ->
                    let name = submitJobName request
                        step = maybe 0 jobCommentStep (decodeJobComment (submitComment request))
                     in case Map.lookup name (worldRejections w) of
                            Just remaining | remaining > 0 ->
                                (w{worldRejections = Map.insert name (remaining - 1) (worldRejections w)}, Left "sbatch failed (exit ExitFailure 255): Session open refused by peer")
                            _ ->
                                ( w
                                    { worldRunning = Map.insert name (worldNextJob w) (worldRunning w)
                                    , worldSubmitted = worldSubmitted w ++ [Submission step (submitArgs request) (submitDerivationPublished request)]
                                    , worldNextJob = worldNextJob w + 1
                                    }
                                , Right (show (worldNextJob w))
                                )
                QuerySlurm (JobStatesByName name) -> liftIO $ do
                    w <- readIORef world
                    pure (Right (if Map.member name (worldRunning w) then "RUNNING\n" else ""))
                QuerySlurm _ -> pure (Right "")
                CancelJob name -> liftIO $ do
                    modifyIORef' world (\w -> w{worldRunning = Map.delete name (worldRunning w)})
                    markJobNameEnded [name]
            )
        . interpret
            ( \_ -> \case
                PathValid path -> liftIO $ do
                    w <- readIORef world
                    pure (Right (".drv" `isSuffixOf` path || Set.member path (worldValid w)))
                RunNixCli ("path-info" : "--offline" : "--json" : paths) -> liftIO $ do
                    before <- worldPathInfoBlock <$> readIORef world
                    maybe (pure ()) ($ paths) before
                    w <- readIORef world
                    let entry path = (T.pack path, if Set.member path (worldValid w) then object ["narSize" .= (1 :: Int)] else Null)
                    pure (ExitSuccess, json (toJSON (Map.fromList (map entry paths))), "")
                RunNixCli _ -> pure (ExitFailure 1, "", "")
                RunNixStoreCli _ -> pure (ExitFailure 1, "", "")
                RegisterGcRoot _ _ -> pure (Right ())
                RegisterDerivationRoot _ drvPath ->
                    pure $
                        if drvPath == storePath 'f' 101 "extras.drv"
                            then Left "derivation is no longer available in the store"
                            else Right ()
                LocalLogStamp _ -> pure Nothing
                ProbeMimeType _ -> pure Nothing
                IngestDirectory{} -> pure (Left "no ingest")
            )
        . interpret
            ( \_ -> \case
                EvalJsonApply _ expression attr
                    | "genericClosure" `isInfixOf` expression && "stepRefsOf" `isInfixOf` expression ->
                        pure (Right (json (toJSON [(step, Map.findWithDefault [] step graph) | step <- closure (closureRoot expression)])))
                    | "meta.pointy.extras or null" `isInfixOf` expression && "\"91\"" `isInfixOf` expression ->
                        pure (Right (json (toJSON [object ["path" .= storePath 'e' 91 "extras", "drv" .= storePath 'f' 91 "extras.drv"]])))
                    | "meta.pointy.extras or null" `isInfixOf` expression && "\"112\"" `isInfixOf` expression ->
                        pure (Right (json (toJSON [object ["path" .= storePath 'e' 112 "extras", "drv" .= storePath 'f' 112 "extras.drv"]])))
                    | "extras: { path = extras.outPath" `isPrefixOf` expression, attr == "#pointy.steps.101.meta.pointy.extras" ->
                        pure (Right (json (object ["path" .= storePath 'e' 101 "extras", "drv" .= storePath 'f' 101 "extras.drv"])))
                    | "extras: { path = extras.outPath" `isPrefixOf` expression, attr == "#pointy.steps.102.meta.pointy.extras" ->
                        pure (Right (json (object ["path" .= storePath 'e' 102 "extras", "drv" .= storePath 'f' 102 "extras.drv"])))
                    | "extras: { path = extras.outPath" `isPrefixOf` expression, attr == "#pointy.steps.112.meta.pointy.extras" ->
                        pure (Right (json (object ["path" .= storePath 'e' 112 "extras", "drv" .= storePath 'f' 112 "extras.drv"])))
                    | "step.certificate or step" `isInfixOf` expression, Just 81 <- trailingNumber attr ->
                        pure (Left "error: attribute 'certificate' missing")
                    | "step.certificate or step" `isInfixOf` expression, Just step <- trailingNumber attr ->
                        pure (Right (json (object ["path" .= certificate step, "drv" .= certificateDrv step, "output" .= output step, "outputDrv" .= outputDrv step])))
                    | otherwise -> pure (Left ("no answer for " ++ attr))
                EvalJson _ attr
                    | ".requirements" `isSuffixOf` attr -> pure (Right (json (object ["ram" .= ("1G" :: String), "cpu" .= (1 :: Int), "ior" .= ("0" :: String), "iow" .= ("0" :: String)])))
                    | otherwise -> pure (Left ("no answer for " ++ attr))
                EvalRaw _ attr
                    | ".outPath" `isSuffixOf` attr, Just step <- trailingNumber (take (length attr - length (".outPath" :: String)) attr) -> pure (Right (BC.pack (output step)))
                    | otherwise -> pure (Left ("no answer for " ++ attr))
                EvalHistoryJsonApply{} -> error "the scheduler does not read history"
                EvalExpr _ -> pure (Left "no expressions")
            )
        $ action

steps :: IORef World -> IO [Int]
steps world = map submittedStep . worldSubmitted <$> readIORef world

finish :: IORef World -> Int -> Bool -> IO ()
finish world step = finishJobNamed world (jobName step) [certificate step, output step]

finishJobNamed :: IORef World -> String -> [FilePath] -> Bool -> IO ()
finishJobNamed world name validPaths succeeds = do
    w <- readIORef world
    unless (Map.member name (worldRunning w)) $ fail ("no running job for " ++ show name)
    modifyIORef' world $ \current ->
        current
            { worldRunning = Map.delete name (worldRunning current)
            , worldValid = if succeeds then foldr Set.insert (worldValid current) validPaths else worldValid current
            }
    markJobNameEnded [name]

eventually :: String -> IO Bool -> IO ()
eventually label condition = go (200 :: Int)
  where
    go 0 = fail ("timed out: " ++ label)
    go remaining = do
        satisfied <- condition
        unless satisfied $ threadDelay 100000 >> go (remaining - 1)

expect :: String -> Bool -> IO ()
expect label holds = unless holds (fail label)

waitWatched :: String -> IO ()
waitWatched name =
    eventually ("job " ++ name ++ " is watched") $
        any (\(_, watched, _) -> watched == name) <$> watchedJobs

run :: Int -> IO ()
run step = void (runAppEffects (runExceptT (runStepHandler step Nothing)))

failureLog :: FilePath -> Int -> IO String
failureLog home step = do
    let runs = home </> ".local" </> "state" </> "pointy" </> "runs"
        summaryFile = runs </> "by-step" </> (show step ++ ".txt")
    present <- doesFileExist summaryFile
    if not present
        then pure ""
        else do
            summary <- readFile summaryFile
            let logFile = listToMaybe (mapMaybe (fmap (dropWhile (== ' ')) . stripLabel "log_file:") (lines summary))
            case logFile of
                Just relative | "state: failed" `isInfixOf` summary -> readFile (runs </> relative)
                _ -> pure ""
  where
    stripLabel label line = if label `isPrefixOf` line then Just (drop (length label) line) else Nothing

stepSummary :: FilePath -> Int -> IO String
stepSummary home step = do
    let summaryFile = home </> ".local" </> "state" </> "pointy" </> "runs" </> "by-step" </> (show step ++ ".txt")
    present <- doesFileExist summaryFile
    if present then readFile summaryFile else pure ""

scheduledRuns :: FilePath -> IO String
scheduledRuns home = readFile (home </> ".local" </> "state" </> "pointy" </> "scheduled-runs.json")

writeConfig :: FilePath -> FilePath -> Int -> IO ()
writeConfig path origin maxRunning =
    writeFile path ("{\"user-repo\": {\"url\": \"" ++ origin ++ "\", \"keyfile\": \"/dev/null\", \"branch\": \"main\"}, \"slurm\": {\"max-running-builds\": " ++ show maxRunning ++ "}}")

main :: IO ()
main = withSystemTempDirectory "scheduler-test" $ \home -> do
    hSetBuffering stdout LineBuffering
    setEnv "HOME" home
    let origin = home </> "origin"
        configPath = home </> "config.json"
        git arguments = callProcess "git" (["-C", origin, "-c", "user.email=test@example.invalid", "-c", "user.name=test"] ++ arguments)
    createDirectoryIfMissing True origin
    git ["init", "-q", "-b", "main"]
    writeFile (origin </> "README") "scheduler test\n"
    git ["add", "."]
    git ["commit", "-q", "-m", "init"]
    writeConfig configPath origin 64
    setEnv "POINTY_CONFIG_PATH" configPath
    ensureUserRepo =<< loadConfig configPath
    commit <- takeWhile (/= '\n') <$> readProcess "git" ["-C", origin, "rev-parse", "HEAD"] ""
    world <- newIORef (World (Set.fromList (concatMap (\step -> [certificate step, output step]) certifiedAtStart)) Map.empty [] Map.empty [] [] False 100 Nothing Nothing)
    installRunner (worldRunner world)

    createDirectoryIfMissing True (home </> ".local" </> "state" </> "pointy")
    writeFile (home </> ".local" </> "state" </> "pointy" </> "scheduled-runs.json") ("[[3,\"" ++ commit ++ "\"]]")
    runAppEffects startScheduler
    eventually "a run saved before a restart submits the step whose inputs are certified" ((== [2]) <$> steps world)
    finish world 2 True
    eventually "the dependent is submitted once its input is certified" ((== [2, 3]) <$> steps world)
    finish world 3 True
    eventually "a finished run is no longer saved" ((== "[]") <$> scheduledRuns home)

    run 13
    eventually "the input of a failing chain is submitted" ((12 `elem`) <$> steps world)
    finish world 12 False
    eventually "the dependent of a failed build records why it was not submitted" (("dependency step(s) [12] did not build" `isInfixOf`) <$> failureLog home 13)
    expect "the dependent of a failed build is never submitted" . notElem 13 =<< steps world

    run 23
    run 24
    eventually "the shared input is submitted" ((22 `elem`) <$> steps world)
    finish world 22 True
    eventually "both dependents follow the shared input" ((\submitted -> all (`elem` submitted) [23, 24]) <$> steps world)
    expect "two runs share one job for their common input" . (== 1) . length . filter (== 22) =<< steps world
    finish world 23 True
    finish world 24 True

    writeConfig configPath origin 1
    modifyIORef' world (\w -> w{worldReleaseConfigured = True})
    run 34
    eventually "one of two ready steps is submitted under a limit of one" ((\submitted -> length (filter (`elem` [32, 33]) submitted) == 1) <$> steps world)
    threadDelay 1000000
    capped <- filter (`elem` [32, 33]) <$> steps world
    first <- case capped of
        [only] -> pure only
        _ -> fail ("the limit keeps the second ready step waiting, submitted: " ++ show capped)
    let second = if first == 32 then 33 else 32
    finish world first True
    eventually "the waiting step is submitted when a slot frees" ((second `elem`) <$> steps world)
    eventually "the certificate and output are held together" (([certificate first, output first] `elem`) . worldHolds <$> readIORef world)
    finish world second True
    eventually "the dependent of both is submitted" ((34 `elem`) <$> steps world)
    published <- worldPublished <$> readIORef world
    expect "each pass publishes its build recipes once, before submitting" (published == [[certificateDrv first], [certificateDrv second], [certificateDrv 34]])
    publishedFlags <- map submittedPublished . filter ((`elem` [32, 33, 34]) . submittedStep) . worldSubmitted <$> readIORef world
    expect "jobs submitted after a publish say so" (publishedFlags == [True, True, True])
    finish world 34 True
    writeConfig configPath origin 64
    modifyIORef' world (\w -> w{worldReleaseConfigured = False})

    modifyIORef' world (\w -> w{worldRejections = Map.fromList [(jobName 42, 1), (jobName 52, 10)]})
    run 42
    run 52
    eventually "a rejected submission is retried" ((42 `elem`) <$> steps world)
    eventually "a submission rejected on every attempt fails the step" (("Session open refused by peer" `isInfixOf`) <$> failureLog home 52)
    expect "a step whose submission kept failing is never submitted" . notElem 52 =<< steps world
    remaining <- Map.lookup (jobName 52) . worldRejections <$> readIORef world
    expect "the failing submission was attempted three times" (remaining == Just 7)
    finish world 42 True

    modifyIORef' world (\w -> w{worldCold = Just (Map.fromList [(output 61, Right ["counts.csv"]), (output 62, Left "status provider timed out"), (output 71, Left "status provider timed out")])})
    run 64
    eventually "a step reading a cold input and an input of unknown status is refused as cold" (("counts.csv of step 61" `isInfixOf`) <$> stepSummary home 63)
    expect "the refusal is recorded as blocked by cold inputs, not as a failure" . ("state: cold-blocked" `isInfixOf`) =<< stepSummary home 63
    eventually "the dependent of that step is refused because of the cold input" (("depends on step 63" `isInfixOf`) <$> stepSummary home 64)
    run 73
    eventually "a step whose input status is unavailable fails with the provider's reason" (("status provider timed out" `isInfixOf`) <$> failureLog home 72)
    eventually "the dependent names the step that did not build and carries its reason" ((\text -> all (`isInfixOf` text) ["dependency step(s) [72] did not build", "status provider timed out"]) <$> failureLog home 73)
    blocked <- stepSummary home 73
    expect "the dependent's summary names the upstream step" ("Upstream step 72 did not build" `isInfixOf` blocked)
    expect "the dependent's cause is the upstream step's platform problem" ("cause: platform" `isInfixOf` blocked)
    modifyIORef' world (\w -> w{worldCold = Nothing})
    run 81
    eventually "a step whose build target does not evaluate fails" (("state: failed" `isInfixOf`) <$> stepSummary home 81)
    expect "an evaluation failure is blamed on the step, not the platform" . ("cause: step" `isInfixOf`) =<< stepSummary home 81
    expect "steps refused before submission are never submitted" . not . any (`elem` [63, 64, 72, 73, 81]) =<< steps world

    writeConfig configPath origin 1
    run 92
    eventually "the requested build takes the only slot ahead of upstream extras" ((92 `elem`) <$> steps world)
    expect "upstream extras are not submitted over the limit" . notElem 91 =<< steps world
    finish world 92 True
    eventually "upstream extras run when the build frees its slot" ((91 `elem`) <$> steps world)
    let wrapsExtras arg = "--wrap=" `isPrefixOf` arg && storePath 'f' 91 "extras.drv" `isInfixOf` arg
    expect "the upstream extras use their own derivation" . any (\s -> submittedStep s == 91 && any wrapsExtras (submittedArgs s)) . worldSubmitted =<< readIORef world

    let extras91Name = unBuildKey (buildKeyForOutPath (storePath 'e' 91 "extras"))
    waitWatched extras91Name
    finishJobNamed world extras91Name [storePath 'e' 91 "extras"] True

    run 100
    eventually "the dummy build takes the only slot" ((100 `elem`) <$> steps world)
    waitWatched (jobName 100)
    let ctx = ReadRepoContext origin commit
    runAppEffects (buildExtras ctx 101)
    runAppEffects (buildExtras ctx 102)
    finish world 100 True
    eventually "extras deferred behind a rejected extras build still run" ((102 `elem`) <$> steps world)
    expect "the rejected extras build is never submitted" . notElem 101 =<< steps world

    let extras102Path = storePath 'e' 102 "extras"
        extras102Name = unBuildKey (buildKeyForOutPath extras102Path)
    waitWatched extras102Name
    arrivedFirst <- newEmptyMVar
    releaseFirst <- newEmptyMVar
    let blockPathInfo blockedPaths arrived release paths =
            when (any (`elem` paths) blockedPaths) $ do
                _ <- tryPutMVar arrived ()
                takeMVar release
    modifyIORef' world (\w -> w{worldPathInfoBlock = Just $ blockPathInfo [certificate 1, output 1] arrivedFirst releaseFirst})
    run 1
    takeMVar arrivedFirst
    arrivedSecond <- newEmptyMVar
    releaseSecond <- newEmptyMVar
    modifyIORef' world (\w -> w{worldPathInfoBlock = Just $ blockPathInfo [certificate 11, output 11] arrivedSecond releaseSecond})
    runAppEffects (buildExtras ctx 112)
    run 11
    putMVar releaseFirst ()
    takeMVar arrivedSecond
    runAppEffects (void (runExceptT (stopStepHandler 112 Nothing)))
    finishJobNamed world extras102Name [extras102Path] True
    putMVar releaseSecond ()
    modifyIORef' world (\w -> w{worldPathInfoBlock = Nothing})
    threadDelay 1000000
    expect "extras stopped while their scheduling pass was running are never submitted" . notElem 112 =<< steps world

    runAppEffects (buildExtras ctx 112)
    eventually "a fresh extras request after a stop is submitted" ((112 `elem`) <$> steps world)
    let wrapsExtras112 arg = "--wrap=" `isPrefixOf` arg && storePath 'f' 112 "extras.drv" `isInfixOf` arg
    expect "the fresh extras build uses its own derivation" . any (\s -> submittedStep s == 112 && any wrapsExtras112 (submittedArgs s)) . worldSubmitted =<< readIORef world
    let extras112Name = unBuildKey (buildKeyForOutPath (storePath 'e' 112 "extras"))
    waitWatched extras112Name
    finishJobNamed world extras112Name [storePath 'e' 112 "extras"] True

    arguments <- concatMap submittedArgs . worldSubmitted <$> readIORef world
    expect "no submission carries a Slurm dependency" (not (any ("--dependency" `isPrefixOf`) arguments))
    putStrLn "scheduler: all checks passed"
