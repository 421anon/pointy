{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Interpreters.Production (runProduction, coldStorageCommand, coldStorageFailure, holdArgs, settleJobArgs, settleUploadArgs, storeReleaseArgs, submitArgs) where

import BuildRunner (shellCommand)
import ColdProvider (OffloadProgress, parseOffloadProgress)
import Config (Config (..), EmbeddingConfig (..), JudgeConfig (..), ProviderConfig (..), SearchConfig (..), loadConfig, resolveConfigPath)
import Control.Concurrent.Async (async, wait)
import Control.Exception (IOException, displayException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Char8 as BC
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effects (AppEffects, ColdStorage (..), Eval (..), Inference (..), LogStamp (..), Nix (..), Slurm (..), SlurmQuery (..), StoreRelease (..), SubmitRequest (..), uniquePath)
import Ingest (runIngest)
import Network.HTTP.Types.URI (Query, parseQuery)
import Processes (cli, cliBytes, cliWithEnvironment)
import NixEvaluator (defaultNixEvaluator, evaluate, evaluateExpression, evaluateHistory, jsonAppliedExpression, jsonExpression, rawExpression)
import ProviderHttp (embedRequest, judgeRequest)
import System.Directory (doesFileExist, getFileSize, getModificationTime, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (createSymbolicLink)
import System.Process (CreateProcess (..), StdStream (..), proc, readProcessWithExitCode, waitForProcess, withCreateProcess)
import System.Timeout (timeout)


runProduction :: Eff AppEffects a -> IO a
runProduction action = runEff (runInferenceProduction (runStoreReleaseProduction (runColdStorageProduction (runSlurmProduction (runNixProduction (runEvalProduction action))))))

runInferenceProduction :: (IOE :> es) => Eff (Inference : es) a -> Eff es a
runInferenceProduction = interpret $ \_ -> \case
    Embed texts -> do
        request <- liftIO inferenceEmbedRequest
        case request of
            Left err -> pure (Left err)
            Right (embedding, provider) -> liftIO (embedRequest embedding provider texts)
    JudgeCandidates task -> do
        request <- liftIO inferenceJudgeRequest
        case request of
            Left err -> pure (Left err)
            Right (judge, provider) -> liftIO (judgeRequest judge provider task)

inferenceEmbedRequest :: IO (Either String (EmbeddingConfig, ProviderConfig))
inferenceEmbedRequest = do
    config <- resolveConfigPath >>= loadConfig
    pure $ case configSearch config of
        Just search
            | not (T.null (embeddingProvider (searchEmbedding search))) ->
                case Map.lookup (embeddingProvider (searchEmbedding search)) (configProviders config) of
                    Just provider -> Right (searchEmbedding search, provider)
                    Nothing -> Left ("The embedding provider \"" <> T.unpack (embeddingProvider (searchEmbedding search)) <> "\" is not configured.")
        _ -> Left "Semantic search is not configured."

inferenceJudgeRequest :: IO (Either String (JudgeConfig, ProviderConfig))
inferenceJudgeRequest = do
    config <- resolveConfigPath >>= loadConfig
    pure $ case configSearch config >>= searchJudge of
        Just judge -> case Map.lookup (judgeProvider judge) (configProviders config) of
            Just provider -> Right (judge, provider)
            Nothing -> Left ("The judge provider \"" <> T.unpack (judgeProvider judge) <> "\" is not configured.")
        Nothing -> Left "The judge is not configured."


runEvalProduction :: (IOE :> es) => Eff (Eval : es) a -> Eff es a
runEvalProduction = interpret $ \_ -> \case
    EvalJson source attr -> liftIO $ evaluate defaultNixEvaluator source (jsonExpression attr)
    EvalRaw source attr -> liftIO $ evaluate defaultNixEvaluator source (rawExpression attr)
    EvalJsonApply source applyExpr attr -> liftIO $ evaluate defaultNixEvaluator source (jsonAppliedExpression applyExpr attr)
    EvalHistoryJsonApply evaluator source applyExpr attr -> liftIO $ evaluateHistory evaluator source (jsonAppliedExpression applyExpr attr)
    EvalExpr expression -> liftIO $ evaluateExpression defaultNixEvaluator expression

runNixProduction :: (IOE :> es) => Eff (Nix : es) a -> Eff es a
runNixProduction = interpret $ \_ -> \case
    RunNixCli args -> liftIO $ cliBytes "nix" args
    RunNixStoreCli args -> liftIO $ cliBytes "nix-store" args
    PathValid path -> do
        (code, _, err) <- liftIO $ cli "nix" ["--offline", "path-info", path]
        pure $ case code of
            ExitSuccess -> Right True
            ExitFailure _ | T.isInfixOf "does not exist in the store" (T.pack err) || T.isInfixOf "is not valid" (T.pack err) -> Right False
            ExitFailure _ -> Left (LBS.fromStrict (TE.encodeUtf8 (T.pack err)))
    RegisterGcRoot gcRootPath outPath -> do
        (code, _, err) <- liftIO $ cli "nix-store" ["--add-root", gcRootPath, "--realise", outPath]
        pure $ case code of
            ExitSuccess -> Right ()
            ExitFailure _ -> Left (gcRootErrorLine err)
    RegisterDerivationRoot gcRootPath drvPath -> do
        let expression =
                "derivation { name = \"pointy-realise-root\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"\" ]; target = builtins.storePath "
                    ++ show drvPath
                    ++ "; }"
        result <- liftIO $ try @IOException $ do
            (code, _, err) <- cli "nix-instantiate" ["--add-root", gcRootPath, "--indirect", "--expr", expression]
            case code of
                ExitSuccess -> retargetGcRoot gcRootPath drvPath
                ExitFailure _ ->
                    ioError $
                        userError $
                            "nix-instantiate --add-root " ++ gcRootPath ++ " failed: " ++ err
        return $ either (Left . displayException) Right result
    IngestDirectory directory name reportProgress -> liftIO $ runIngest directory name reportProgress
    ProbeMimeType path -> do
        (code, stdout, _) <- liftIO $ cli "file" ["-b", "-L", "--mime-type", path]
        pure $ case code of
            ExitSuccess -> Just (T.strip (T.pack stdout))
            ExitFailure _ -> Nothing
    LocalLogStamp drv -> liftIO $ productionLogStamp drv

gcRootErrorLine :: String -> String
gcRootErrorLine err = case [line | line <- T.lines (T.pack err), "error:" `T.isInfixOf` line] of
    [] -> T.unpack (T.strip (T.pack err))
    errors -> T.unpack (T.strip (last errors))

retargetGcRoot :: FilePath -> FilePath -> IO ()
retargetGcRoot gcRootPath target = do
    temporary <- uniquePath (takeDirectory gcRootPath) (takeFileName gcRootPath ++ ".tmp-")
    createSymbolicLink target temporary
    renameFile temporary gcRootPath

productionLogStamp :: FilePath -> IO (Maybe LogStamp)
productionLogStamp drv = do
    let base = takeFileName drv
        (prefix, rest) = splitAt 2 base
        plain = productionLogDir </> "drvs" </> prefix </> rest
    compressed <- stampOf (plain <> ".bz2")
    case compressed of
        Just stamp -> return (Just stamp)
        Nothing -> stampOf plain

stampOf :: FilePath -> IO (Maybe LogStamp)
stampOf path = do
    outcome <- try @IOException $ do
        exists <- doesFileExist path
        if exists
            then do
                modified <- getModificationTime path
                size <- getFileSize path
                return (Just (LogStamp modified size))
            else return Nothing
    return $ either (const Nothing) id outcome

{-# NOINLINE productionLogDir #-}
productionLogDir :: FilePath
productionLogDir = unsafePerformIO resolveProductionLogDir

resolveProductionLogDir :: IO FilePath
resolveProductionLogDir = do
    remote <- lookupEnv "NIX_REMOTE"
    case remote >>= remoteLogDir of
        Just directory -> return directory
        Nothing -> fromMaybe "/nix/var/log/nix" <$> lookupEnv "NIX_LOG_DIR"

remoteLogDir :: String -> Maybe FilePath
remoteLogDir remote = case break (== '?') remote of
    (_, '?' : query) -> do
        let params = parseQuery (BC.pack query)
        case queryParam "log" params of
            Just directory -> Just directory
            Nothing -> fmap (\root -> root </> "nix" </> "var" </> "log" </> "nix") (queryParam "root" params)
    _ -> Nothing

queryParam :: BS.ByteString -> Query -> Maybe String
queryParam key params = case lookup key params of
    Just (Just value) | not (BS.null value) -> Just (BC.unpack value)
    _ -> Nothing

runSlurmProduction :: (IOE :> es) => Eff (Slurm : es) a -> Eff es a
runSlurmProduction = interpret $ \_ -> \case
    SubmitJob request -> do
        (code, stdout, stderr) <- liftIO $ cliWithEnvironment [("POINTY_DERIVATION_PUBLISHED", "1") | submitDerivationPublished request] "sbatch" (submitArgs request)
        pure $ case code of
            ExitSuccess -> Right (takeWhile (/= ';') (takeWhile (/= '\n') stdout))
            ExitFailure _ -> Left ("sbatch failed (exit " ++ show code ++ "): " ++ stderr)
    QuerySlurm query -> do
        (code, stdout, stderr) <- liftIO $ cli (slurmQueryProgram query) (queryArgs query)
        pure $ case code of
            ExitSuccess -> Right stdout
            ExitFailure _ -> Left (slurmQueryProgram query ++ " failed: " ++ stderr)
    CancelJob key -> do
        _ <- liftIO $ cli "scancel" ["--name=" ++ key]
        pure ()

submitArgs :: SubmitRequest -> [String]
submitArgs request =
    ["--parsable", "--job-name=" ++ submitJobName request, "--comment=" ++ submitComment request, "--output=/dev/null", "--error=/dev/null"]
        ++ submitOptions request
        ++ ["--wrap=" ++ shellCommand (submitCommand request)]

slurmQueryProgram :: SlurmQuery -> String
slurmQueryProgram = \case
    AllAccountingJobs -> "sacct"
    _ -> "squeue"

queryArgs :: SlurmQuery -> [String]
queryArgs = \case
    JobStatesByName name -> ["-h", "-n", name, "-o", "%T"]
    JobIdsByName name -> ["-h", "-n", name, "-o", "%i"]
    JobsByNames names -> ["-h", "-n", intercalate "," names, "-o", "%i|%j|%k|%T|%M|%r"]
    AllJobs -> ["-h", "-o", "%i|%j|%k|%T|%M|%r"]
    AllAccountingJobs -> ["-X", "-n", "-P", "-o", "JobID,JobName%128,State"]


runColdStorageProduction :: (IOE :> es) => Eff (ColdStorage : es) a -> Eff es a
runColdStorageProduction = interpret $ \_ -> \case
    ColdStorageConfigured -> liftIO (isJust <$> coldStorageCommand)
    ColdStorageStatus outPath -> liftIO $ do
        command <- coldStorageCommand
        case command of
            Nothing -> pure (Left "cold storage is not configured")
            Just program ->
                fromMaybe (Left "cold storage status command timed out")
                    <$> timeout coldStatusTimeoutMicros (runColdStorage program ["status", T.unpack outPath])
    ColdStorageOnload outPath rel -> liftIO $ do
        command <- coldStorageCommand
        case command of
            Nothing -> pure (Left "cold storage is not configured")
            Just program -> fmap (const ()) <$> runColdStorage program ["onload", T.unpack outPath, rel]
    ColdStorageOffload outPath report -> liftIO $ do
        command <- coldStorageCommand
        case command of
            Nothing -> pure (Left "cold storage is not configured")
            Just program -> runColdOffload program outPath report
    ColdStorageDelete outPath -> liftIO $ do
        command <- coldStorageCommand
        case command of
            Nothing -> pure (Left "cold storage is not configured")
            Just program -> fmap (const ()) <$> runColdStorage program ["delete", T.unpack outPath]

coldStorageCommand :: IO (Maybe FilePath)
coldStorageCommand = do
    value <- lookupEnv "POINTY_COLD_STORAGE_COMMAND"
    pure $ case value of
        Just command | not (null command) -> Just command
        _ -> Nothing

runStoreReleaseProduction :: (IOE :> es) => Eff (StoreRelease : es) a -> Eff es a
runStoreReleaseProduction = interpret $ \_ -> \case
    StoreReleaseConfigured -> liftIO (isJust <$> storeReleaseCommand)
    StoreReleasePaths paths -> liftIO $ do
        command <- storeReleaseCommand
        case command of
            Nothing -> pure (Left "store release is not configured")
            Just program -> runStoreRelease program (storeReleaseArgs paths)
    StoreReleaseHold paths -> liftIO $ do
        command <- storeReleaseCommand
        case command of
            Nothing -> pure (Left "store release is not configured")
            Just program -> runStoreRelease program (holdArgs paths)
    StoreReleaseHoldStream paths -> liftIO $ do
        command <- storeReleaseCommand
        case command of
            Nothing -> pure (Left "store release is not configured")
            Just program -> runStoreReleaseInput program (holdArgs []) (T.unpack (T.unlines paths))
    StoreReleaseSettleJobs ids -> liftIO $ do
        command <- storeReleaseCommand
        case command of
            Nothing -> pure (Left "store release is not configured")
            Just program -> runStoreRelease program (settleJobArgs ids)
    StoreReleaseSettleUpload path -> liftIO $ do
        command <- storeReleaseCommand
        case command of
            Nothing -> pure (Left "store release is not configured")
            Just program -> runStoreRelease program (settleUploadArgs path)
    StoreReleasePublish derivations -> liftIO $ do
        command <- storeReleaseCommand
        case command of
            Nothing -> pure (Left "store release is not configured")
            Just program -> runStoreRelease program ("publish" : map T.unpack derivations)

storeReleaseCommand :: IO (Maybe FilePath)
storeReleaseCommand = do
    value <- lookupEnv "POINTY_STORE_RELEASE_COMMAND"
    pure $ case value of
        Just command | not (null command) -> Just command
        _ -> Nothing

storeReleaseArgs :: [Text] -> [String]
storeReleaseArgs paths = "release" : map T.unpack paths

holdArgs :: [Text] -> [String]
holdArgs paths = "hold" : map T.unpack paths

settleJobArgs :: [String] -> [String]
settleJobArgs ids = "settle" : "job" : ids

settleUploadArgs :: Text -> [String]
settleUploadArgs path = ["settle", "upload", T.unpack path]

runStoreRelease :: FilePath -> [String] -> IO (Either Text ())
runStoreRelease program args = runStoreReleaseInput program args ""

runStoreReleaseInput :: FilePath -> [String] -> String -> IO (Either Text ())
runStoreReleaseInput program args input = do
    result <-
        try (readProcessWithExitCode program args input) ::
            IO (Either IOException (ExitCode, String, String))
    pure $ case result of
        Left err -> Left (T.pack (show err))
        Right (ExitSuccess, _, _) -> Right ()
        Right (ExitFailure code, _, err) -> Left (storeReleaseFailure code (T.pack err))

storeReleaseFailure :: Int -> Text -> Text
storeReleaseFailure code err
    | T.null message = "store release command exited with code " <> T.pack (show code)
    | otherwise = message
  where
    message = T.strip err

coldStatusTimeoutMicros :: Int
coldStatusTimeoutMicros = 2000000

runColdStorage :: FilePath -> [String] -> IO (Either Text BS.ByteString)
runColdStorage program args = do
    result <-
        try (readProcessWithExitCode program args "") ::
            IO (Either IOException (ExitCode, String, String))
    pure $ case result of
        Left err -> Left (T.pack (show err))
        Right (ExitSuccess, out, _) -> Right (TE.encodeUtf8 (T.pack out))
        Right (ExitFailure code, _, err) -> Left (coldStorageFailure code (T.pack err))

runColdOffload :: FilePath -> Text -> (OffloadProgress -> IO ()) -> IO (Either Text ())
runColdOffload program outPath report = do
    result <- try $ withCreateProcess (proc program ["offload", T.unpack outPath]){std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe} $ \_ mOut mErr process ->
        case (mOut, mErr) of
            (Just out, Just err) -> do
                errors <- async (BS.hGetContents err)
                reportLines out
                code <- waitForProcess process
                stderrText <- TE.decodeUtf8Lenient <$> wait errors
                pure $ case code of
                    ExitSuccess -> Right ()
                    ExitFailure failure -> Left (coldStorageFailure failure stderrText)
            _ -> Left "cold storage offload command has no output pipes" <$ waitForProcess process
    pure (either (\(err :: IOException) -> Left (T.pack (show err))) id result)
  where
    reportLines handle = do
        line <- try (BC.hGetLine handle)
        case line of
            Left (_ :: IOException) -> pure ()
            Right bytes -> mapM_ report (parseOffloadProgress bytes) >> reportLines handle

coldStorageFailure :: Int -> Text -> Text
coldStorageFailure code err = case filter (not . T.null) (map T.strip (T.lines err)) of
    firstLine : _ -> firstLine
    [] -> "cold storage command exited with code " <> T.pack (show code)
