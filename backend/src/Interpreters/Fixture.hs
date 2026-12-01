{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Interpreters.Fixture (
    FixtureState (..),
    FixtureJob (..),
    newFixtureState,
    newFixtureStateAtHead,
    resetFixture,
    runFixture,
    startFixtureWatcher,
) where

import BuildLog (isStorePath)
import BuildRunner (parseSlurmJobLine)
import ClusterBus (ClusterStatus (..), applySnapshot, wholeSeconds)
import ColdRefusal (clearAllColdRefusals)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Monad (filterM, forever, void)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import Data.ByteArray (convert)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.List (intercalate, sortOn, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.Vector.Unboxed as VU
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effects (AppEffects, ColdStorage (..), Eval (..), Inference (..), LogStamp (..), Nix (..), Slurm (..), SlurmQuery (..), StoreRelease (..), SubmitRequest (..))
import Fixture.Document (FixtureDocument (..), appliedAnswer, coldStorageStatus, derivationAnswer, derivationOutputs, forPriorCommit, jsonAnswer, logAnswer, narSizeFor, pseudoHash, rawAnswer)
import JobWatch (markJobNameEnded)
import NixEvaluator (EvalFailure (..), RepoSource (..))
import Processes (cli)
import ProviderHttp (JudgeTask (..))
import RunLedger (clearRunLedger)
import Text.Read (readMaybe)

import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName)

data FixtureState = FixtureState
    { fixtureDocument :: FixtureDocument
    , fixtureHeadCommit :: String
    , fixtureJobs :: TVar (Map.Map String FixtureJob)
    , fixtureNextJob :: TVar Int
    , fixtureJobTicks :: TVar (Map.Map String Int)
    }

data FixtureJob = FixtureJob
    { jobId :: String
    , jobName :: String
    , jobComment :: String
    , jobState :: String
    }

newFixtureState :: FixtureDocument -> IO FixtureState
newFixtureState document = newFixtureStateAtHead document ""

newFixtureStateAtHead :: FixtureDocument -> String -> IO FixtureState
newFixtureStateAtHead document headCommit =
    FixtureState document headCommit
        <$> newTVarIO Map.empty
        <*> newTVarIO 1
        <*> newTVarIO Map.empty

resetFixture :: FixtureState -> IO ()
resetFixture state = do
    names <- atomically $ do
        jobs <- readTVar (fixtureJobs state)
        writeTVar (fixtureJobs state) Map.empty
        writeTVar (fixtureNextJob state) 1
        writeTVar (fixtureJobTicks state) Map.empty
        pure (Map.keys jobs)
    markJobNameEnded names
    clearAllColdRefusals
    clearRunLedger

startFixtureWatcher :: FixtureState -> IO ()
startFixtureWatcher state = void $ forkIO $ forever $ do
    threadDelay fixtureTickMicros
    jobs <- atomically $ do
        current <- readTVar (fixtureJobs state)
        ticks <- readTVar (fixtureJobTicks state)
        let (ticks', updated) = Map.mapAccumWithKey advance ticks current
        writeTVar (fixtureJobTicks state) ticks'
        writeTVar (fixtureJobs state) updated
        pure (Map.elems updated)
    now <- wholeSeconds <$> getCurrentTime
    applySnapshot (Just (Available, Nothing)) now (mapMaybe parseSlurmJobLine (map formatJob jobs))
  where
    advance ticks name job
        | jobState job == runningState =
            let count = Map.findWithDefault 0 name ticks + 1
             in if count >= fixtureSavingTicks
                    then (Map.insert name 0 ticks, job{jobState = savingState})
                    else (Map.insert name count ticks, job)
        | jobState job == savingState = (ticks, job)
        | otherwise = (Map.delete name ticks, job)

fixtureTickMicros :: Int
fixtureTickMicros = 250000

fixtureSavingTicks :: Int
fixtureSavingTicks = 8

savingState :: String
savingState = "SAVING"

runFixture :: FixtureState -> Eff AppEffects a -> IO a
runFixture state action =
    runEff (runInferenceFixture (runStoreReleaseFixture (runColdStorageFixture state (runSlurmFixture state (runNixFixture state (runEvalFixture state action))))))

runInferenceFixture :: (IOE :> es) => Eff (Inference : es) a -> Eff es a
runInferenceFixture = interpret $ \_ -> \case
    Embed texts -> pure (Right (map fixtureVector texts))
    JudgeCandidates task -> pure (Right (Map.fromList [(candidateId, fixtureRelevance (judgeTaskQuery task) document) | (candidateId, document) <- judgeTaskCandidates task]))

runColdStorageFixture :: (IOE :> es) => FixtureState -> Eff (ColdStorage : es) a -> Eff es a
runColdStorageFixture state = interpret $ \_ -> \case
    ColdStorageConfigured -> pure (isJust (documentColdStorage (fixtureDocument state)))
    ColdStorageStatus outPath -> pure (Right (jsonBytes (coldStorageStatus (fixtureDocument state) outPath)))
    ColdStorageOnload _ _ -> pure (Right ())
    ColdStorageOffload _ _ -> pure (Right ())
    ColdStorageDelete _ -> pure (Right ())

runStoreReleaseFixture :: (IOE :> es) => Eff (StoreRelease : es) a -> Eff es a
runStoreReleaseFixture = interpret $ \_ -> \case
    StoreReleaseConfigured -> pure False
    StoreReleasePaths _ -> pure (Right ())
    StoreReleaseHold _ -> pure (Right ())
    StoreReleaseHoldStream _ -> pure (Right ())
    StoreReleaseSettleJobs _ -> pure (Right ())
    StoreReleaseSettleUpload _ -> pure (Right ())

jsonBytes :: A.Value -> BS.ByteString
jsonBytes = LBS.toStrict . A.encode

fixtureDimensions :: Int
fixtureDimensions = 64

fixtureVector :: Text -> VU.Vector Float
fixtureVector text =
    let tokens = T.words (T.toLower text)
        components =
            [ sum [tokenComponent token index | token <- tokens]
            | index <- [0 .. fixtureDimensions - 1]
            ]
        norm = sqrt (sum [component * component | component <- components])
     in VU.fromList [if norm == 0 then 0 else component / norm | component <- components]

tokenComponent :: Text -> Int -> Float
tokenComponent token index =
    let digest = hash (TE.encodeUtf8 (token <> ":" <> T.pack (show index))) :: Digest SHA256
        digestBytes = BS.unpack (BS.take 2 (convert digest))
     in case digestBytes of
            [a, b] -> fromIntegral (fromIntegral a * 256 + fromIntegral b :: Int) / 32768 - 1
            _ -> 0

fixtureRelevance :: Text -> Text -> Double
fixtureRelevance query document =
    let similarity = max 0 (cosine (fixtureVector query) (fixtureVector document))
     in min 1 (sqrt similarity)

cosine :: VU.Vector Float -> VU.Vector Float -> Double
cosine a b = realToFrac (VU.sum (VU.zipWith (*) a b))

runEvalFixture :: (IOE :> es) => FixtureState -> Eff (Eval : es) a -> Eff es a
runEvalFixture state = interpret $ \_ -> \case
    EvalJson ref attr -> do
        document <- liftIO $ documentForRef state ref
        pure (fmap bytes (jsonAnswer document attr))
    EvalRaw ref attr -> do
        document <- liftIO $ documentForRef state ref
        pure (fmap bytes (rawAnswer document attr))
    EvalJsonApply ref applyExpr attr -> do
        document <- liftIO $ documentForRef state ref
        pure (fmap bytes (appliedAnswer document applyExpr attr))
    EvalHistoryJsonApply ref applyExpr attr -> do
        document <- liftIO $ documentForRef state ref
        pure (first EvalError (fmap bytes (appliedAnswer document applyExpr attr)))
    EvalExpr expression -> liftIO $ evalNixExpression expression

documentForRef :: FixtureState -> RepoSource -> IO FixtureDocument
documentForRef state (RepoRef ref) = case commitFromRef ref of
    Just rev
        | not (null (fixtureHeadCommit state))
        , rev /= fixtureHeadCommit state -> do
            snapshot <- isSnapshotRef ref
            pure $ if snapshot then fixtureDocument state else forPriorCommit (fixtureDocument state)
    _ -> pure (fixtureDocument state)

isSnapshotRef :: String -> IO Bool
isSnapshotRef ref = case (repoPathFromRef ref, commitFromRef ref) of
    (Just repoPath, Just rev) -> do
        (code, out, _) <- cli "git" ["-C", repoPath, "rev-parse", "--verify", "--quiet", "refs/pointy/write-snapshot"]
        pure $ code == ExitSuccess && filter (`notElem` ("\n\r" :: String)) out == rev
    _ -> pure False

repoPathFromRef :: String -> Maybe FilePath
repoPathFromRef ref = do
    path <- stripPrefix "git+file://" ref
    let (repoPath, _) = break (== '?') path
    if null repoPath then Nothing else Just repoPath

commitFromRef :: String -> Maybe String
commitFromRef ref = case T.breakOn "rev=" (T.pack ref) of
    (_, rest) | not (T.null rest) ->
        let value = T.takeWhile (\c -> c /= '&' && c /= '#') (T.drop 4 rest)
         in if T.null value then Nothing else Just (T.unpack value)
    _ -> Nothing


evalNixExpression :: String -> IO (Either String BS.ByteString)
evalNixExpression expression = do
    (code, stdout, stderr) <- cli "nix" ["--extra-experimental-features", "nix-command", "eval", "--json", "--expr", expression]
    pure $ case code of
        ExitSuccess -> Right (bytes stdout)
        ExitFailure _ -> Left (T.unpack (T.strip (TE.decodeUtf8With (\_ _ -> Just '\xFFFD') (bytes stderr))))

runNixFixture :: (IOE :> es) => FixtureState -> Eff (Nix : es) a -> Eff es a
runNixFixture state = interpret $ \_ -> \case
    PathValid path -> Right <$> liftIO (fixturePathValid (fixtureDocument state) path)
    RunNixCli args -> liftIO $ answerNix (fixtureDocument state) args
    RunNixStoreCli args -> case args of
        ("--realise" : "--dry-run" : paths) -> liftIO (dryRunAnswer (fixtureDocument state) paths)
        ["--query", "--references", drv] -> pure (storePathsAnswer "references" (documentReferences (fixtureDocument state)) drv)
        ["--query", "--outputs", drv] -> pure (storePathsAnswer "outputs" (documentOutputs (fixtureDocument state)) drv)
        _ -> pure (ExitFailure 1, BS.empty, bytes ("fixture: unsupported nix-store invocation: " ++ unwords args))
    RegisterGcRoot _ _ -> pure (Right ())
    RegisterDerivationRoot _ _ -> pure (Right ())
    IngestDirectory _ _ _ -> pure (Left "fixture: the ingest program is not available")
    ProbeMimeType path -> liftIO $ do
        (code, stdout, _) <- cli "file" ["-b", "-L", "--mime-type", path]
        pure $ case code of
            ExitSuccess -> Just (T.strip (T.pack stdout))
            ExitFailure _ -> Nothing
    LocalLogStamp drv -> liftIO $ fixtureLogStamp (fixtureDocument state) drv

bytes :: String -> BS.ByteString
bytes = TE.encodeUtf8 . T.pack

fixtureLogStamp :: FixtureDocument -> FilePath -> IO (Maybe LogStamp)
fixtureLogStamp document drv = fmap (fmap stamp) (logAnswer document drv)
  where
    stamp content = LogStamp (posixSecondsToUTCTime 0) (fromIntegral (BS.length (bytes content)))

answerNix :: FixtureDocument -> [String] -> IO (ExitCode, BS.ByteString, BS.ByteString)
answerNix document args = case args of
    ["log", drv] -> logFor drv
    ["--option", "substituters", "", "log", drv] -> logFor drv
    ["--option", "substituters", "", "--offline", "log", drv] -> logFor drv
    ["path-info", "--derivation", path] -> pure $ case derivationAnswer document path of
        Just drv -> (ExitSuccess, bytes (drv ++ "\n"), BS.empty)
        Nothing -> (ExitFailure 1, BS.empty, bytes ("fixture: no derivation recorded for " ++ path))
    ("--offline" : "path-info" : "--json" : "--json-format" : "1" : "-r" : paths) | not (null paths) ->
        closureAnswer document paths
    ["--offline", "path-info", "--all"] ->
        pure (ExitSuccess, bytes (unlines (fixtureServedPaths document)), BS.empty)
    ("path-info" : "--offline" : "--json" : paths) | not (null paths) ->
        pathInfoAnswer document paths
    ("--offline" : "path-info" : "--json" : paths) | not (null paths) ->
        pathInfoAnswer document paths
    ("derivation" : "show" : paths) | not (null paths) ->
        pure (ExitSuccess, bytes (derivationShowJson document paths), BS.empty)
    _ -> pure (ExitFailure 1, BS.empty, bytes ("fixture: unsupported nix invocation: " ++ unwords args))
  where
    logFor drv = do
        recorded <- logAnswer document drv
        pure $ case recorded of
            Just buildLog -> (ExitSuccess, bytes buildLog, BS.empty)
            Nothing -> (ExitFailure 1, BS.empty, bytes ("fixture: no build log recorded for " ++ drv))

storePathsAnswer :: String -> Map.Map FilePath [FilePath] -> FilePath -> (ExitCode, BS.ByteString, BS.ByteString)
storePathsAnswer label recorded drv = case Map.lookup drv recorded of
    Just paths -> (ExitSuccess, bytes (unlines paths), BS.empty)
    Nothing -> (ExitFailure 1, BS.empty, bytes ("fixture: no " ++ label ++ " recorded for " ++ drv))

dryRunAnswer :: FixtureDocument -> [FilePath] -> IO (ExitCode, BS.ByteString, BS.ByteString)
dryRunAnswer document drvs = do
    unbuilt <- filterM (fmap not . derivationBuilt document) drvs
    pure (ExitSuccess, BS.empty, bytes (buildPlan unbuilt))
  where
    buildPlan [] = ""
    buildPlan [drv] = unlines ["this derivation will be built:", "  " ++ drv]
    buildPlan unbuilt = unlines (("these " ++ show (length unbuilt) ++ " derivations will be built:") : map ("  " ++) unbuilt)

derivationBuilt :: FixtureDocument -> FilePath -> IO Bool
derivationBuilt document drv = case derivationOutputs document drv of
    [] -> pure False
    outputs -> and <$> mapM (fixturePathValid document) outputs

fixturePathValid :: FixtureDocument -> FilePath -> IO Bool
fixturePathValid document path = (|| path `elem` documentValidPaths document) <$> doesPathExist path

fixtureServedPaths :: FixtureDocument -> [FilePath]
fixtureServedPaths document =
    documentValidPaths document
        ++ map T.unpack (Map.elems (documentOutPaths document))
        ++ map T.unpack (Map.elems (documentPriorOutPaths document))
        ++ map T.unpack (mapMaybe id (Map.elems (documentExtrasOutPaths document)))

fixtureServedPath :: FixtureDocument -> FilePath -> Bool
fixtureServedPath document path = path `elem` fixtureServedPaths document

closureValid :: FixtureDocument -> [FilePath] -> IO Bool
closureValid document paths = do
    existing <- traverse (doesPathExist) paths
    pure $ and (zipWith (\path exists -> exists || fixtureServedPath document path) paths existing)

derivationShowJson :: FixtureDocument -> [FilePath] -> String
derivationShowJson document paths =
    T.unpack . TE.decodeUtf8 . LBS.toStrict . A.encode $
        object
            [ "version" .= (4 :: Int)
            , "derivations"
                .= object
                    [ Key.fromText (T.pack (takeFileName drv)) .= object ["outputs" .= outputsOf drv, "inputs" .= object ["drvs" .= object [], "srcs" .= ([] :: [FilePath])]]
                    | drv <- mapMaybe deriverOf paths
                    ]
            ]
  where
    deriverOf path
        | path `elem` Map.elems (documentDerivations document) = Just path
        | otherwise = derivationAnswer document path
    outputsOf drv = object [Key.fromText name .= object ["path" .= takeFileName output] | (name, output) <- zip outputNames (derivationOutputs document drv)]
    outputNames = "out" : ["out" <> T.pack (show n) | n <- [2 :: Int ..]]

pathInfoAnswer :: FixtureDocument -> [FilePath] -> IO (ExitCode, BS.ByteString, BS.ByteString)
pathInfoAnswer document paths
    | any (not . isStorePath) paths = pure (ExitFailure 1, BS.empty, bytes "error: path is not in the Nix store")
    | otherwise = do
        validity <- traverse (fixturePathValid document) paths
        pure (ExitSuccess, bytes (pathInfoJson document (zip paths validity)), BS.empty)

closureAnswer :: FixtureDocument -> [FilePath] -> IO (ExitCode, BS.ByteString, BS.ByteString)
closureAnswer document paths
    | any (not . isStorePath) paths = pure invalid
    | otherwise = do
        validity <- closureValid document paths
        if validity
            then pure (ExitSuccess, bytes (closureJson document paths), BS.empty)
            else pure invalid
  where
    invalid = (ExitFailure 1, BS.empty, bytes "error: path is not in the Nix store")

closureJson :: FixtureDocument -> [FilePath] -> String
closureJson document paths =
    T.unpack . TE.decodeUtf8 . LBS.toStrict . A.encode $
        object
            [ Key.fromText (T.pack path)
                .= object
                    [ "narHash" .= pseudoHash path
                    , "narSize" .= narSizeFor document path
                    , "references" .= Map.findWithDefault [] path (documentReferences document)
                    , "valid" .= True
                    ]
            | path <- closureOf document paths
            ]

closureOf :: FixtureDocument -> [FilePath] -> [FilePath]
closureOf document = Set.toList . go Set.empty
  where
    go seen [] = seen
    go seen (path : rest)
        | Set.member path seen = go seen rest
        | otherwise = go (Set.insert path seen) (Map.findWithDefault [] path (documentReferences document) ++ rest)

pathInfoJson :: FixtureDocument -> [(FilePath, Bool)] -> String
pathInfoJson document entries =
    T.unpack . TE.decodeUtf8 . LBS.toStrict . A.encode $
        object
            [ Key.fromText (T.pack path)
                .= if valid
                    then object ["narHash" .= pseudoHash path, "narSize" .= narSizeFor document path, "valid" .= True]
                    else A.Null
            | (path, valid) <- entries
            ]


runSlurmFixture :: (IOE :> es) => FixtureState -> Eff (Slurm : es) a -> Eff es a
runSlurmFixture state = interpret $ \_ -> \case
    SubmitJob request -> liftIO $ do
        generated <- atomically $ do
            next <- readTVar (fixtureNextJob state)
            writeTVar (fixtureNextJob state) (next + 1)
            let jobId_ = show (1000 + next)
            modifyTVar' (fixtureJobs state) $ \jobs ->
                Map.insert
                    (submitJobName request)
                    FixtureJob
                        { jobId = jobId_
                        , jobName = submitJobName request
                        , jobComment = submitComment request
                        , jobState = if any isRunningJob jobs then pendingState else runningState
                        }
                    jobs
            pure jobId_
        pure (Right generated)
    QuerySlurm query -> liftIO $ do
        jobs <- Map.elems <$> readTVarIO (fixtureJobs state)
        pure $
            Right $
                case query of
                    JobStatesByName name -> unlines [jobState job | job <- jobs, jobName job == name]
                    JobIdsByName name -> unlines [jobId job | job <- jobs, jobName job == name]
                    JobsByNames names -> unlines [formatJob job | job <- jobs, jobName job `elem` names]
                    AllJobs -> unlines [formatJob job | job <- jobs]
                    AllAccountingJobs -> unlines [intercalate "|" [jobId job, jobName job, jobState job] | job <- jobs]
    CancelJob key -> liftIO $ do
        atomically $ modifyTVar' (fixtureJobs state) (admitNextPending . Map.delete key)
        markJobNameEnded [key]

formatJob :: FixtureJob -> String
formatJob job = intercalate "|" [jobId job, jobName job, jobComment job, jobState job, "0:00", waitReason job]

runningState :: String
runningState = "RUNNING"

pendingState :: String
pendingState = "PENDING"

isRunningJob :: FixtureJob -> Bool
isRunningJob job = jobState job == runningState

waitReason :: FixtureJob -> String
waitReason job
    | jobState job == pendingState = "Resources"
    | otherwise = "None"

admitNextPending :: Map.Map String FixtureJob -> Map.Map String FixtureJob
admitNextPending jobs
    | any isRunningJob jobs = jobs
    | otherwise = case sortOn submissionOrder [job | job <- Map.elems jobs, jobState job == pendingState] of
        next : _ -> Map.insert (jobName next) next{jobState = runningState} jobs
        [] -> jobs
  where
    submissionOrder job = readMaybe (jobId job) :: Maybe Int
