{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Agent.Runner (resetAgentSessions)
import App (runServer)
import Config (loadConfig)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, when)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Fixture.Document (FixtureAgent (..), FixtureDocument (..), loadDocument)
import Fixture.Server (fixtureApp)
import Handlers.RunStep (startSchedulerLoop)
import Interpreters.Fixture (newFixtureStateAtHead, resetFixture, runFixture, startFixtureWatcher)
import Processes (cli)
import System.Directory (createDirectoryIfMissing, getPermissions, removeDirectoryRecursive, removeFile, setCurrentDirectory, setOwnerExecutable, setPermissions)
import System.Environment (getArgs, getExecutablePath, setEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.Posix.Files (createSymbolicLink)
import UserRepo (ensureUserRepo)

data Options = Options
    { optionRepoSource :: FilePath
    , optionState :: FilePath
    , optionFrontend :: FilePath
    , optionPort :: Int
    , optionWorkDir :: FilePath
    }

parseOptions :: [String] -> Either String Options
parseOptions = go (Options "" "" "" 8081 "")
  where
    go options [] = Right options
    go options ("--repo-source" : value : rest) = go options{optionRepoSource = value} rest
    go options ("--state" : value : rest) = go options{optionState = value} rest
    go options ("--frontend" : value : rest) = go options{optionFrontend = value} rest
    go options ("--work-dir" : value : rest) = go options{optionWorkDir = value} rest
    go options ("--port" : value : rest) = go options{optionPort = read value} rest
    go _ (unknown : _) = Left ("unknown argument: " ++ unknown)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    arguments <- getArgs
    options <- either (\err -> putStrLn err >> exitFailure) pure (parseOptions arguments)
    when (null (optionRepoSource options) || null (optionState options) || null (optionFrontend options) || null (optionWorkDir options)) $
        putStrLn "usage: pointy-fixture-server --repo-source DIR --state FILE --frontend DIR --work-dir DIR [--port N]" >> exitFailure
    run options

run :: Options -> IO ()
run options = do
    let workDir = optionWorkDir options
        home = workDir </> "home"
        origin = workDir </> "origin.git"
        configPath = workDir </> "config.json"
        keyfile = workDir </> "key"
        planPath = workDir </> "agent-plan.json"
        capacityCommand = workDir </> "storage-capacity"
    createDirectoryIfMissing True home
    setEnv "HOME" home
    setEnv "XDG_CACHE_HOME" (workDir </> "cache")
    setEnv "GIT_CONFIG_GLOBAL" (workDir </> "gitconfig")
    writeFile (workDir </> "gitconfig") "[safe]\n\tdirectory = *\n"
    writeFile keyfile ""
    writeCapacityCommand capacityCommand
    setEnv "POINTY_STORAGE_CAPACITY_COMMAND" capacityCommand
    resetAgentSessions
    document <- either (\err -> error ("fixture document: " ++ err)) pure =<< loadDocument (optionState options)
    exeDir <- takeDirectory <$> getExecutablePath
    case documentAgent document of
        Just agent -> LBS.writeFile planPath (encode agent)
        Nothing -> removePath planPath
    removePath origin
    removePath (home </> "user-repo.git")
    removePath (home </> "user-repo.lock")
    removePath (home </> ".local" </> "state" </> "pointy")
    writeGcRoots document home
    cloneRepo (optionRepoSource options) origin
    writeConfig
        configPath
        origin
        keyfile
        (documentBranch document)
        (documentAgent document)
        (exeDir </> "pointy-fixture-sandbox")
        (exeDir </> "pointy-fixture-runner")
        planPath
    setEnv "POINTY_CONFIG_PATH" configPath
    config <- loadConfig configPath
    setCurrentDirectory workDir
    ensureUserRepo config
    headCommit <- readBranchHead origin (documentBranch document)
    state <- newFixtureStateAtHead document headCommit
    let reset = do
            resetFixture state
            resetAgentSessions
            removePath origin
            removePath (home </> ".local" </> "state" </> "pointy")
            writeGcRoots document home
            cloneRepo (optionRepoSource options) origin
            removePath (home </> "user-repo.git")
            removePath (home </> "user-repo.lock")
            ensureUserRepo config
    putStrLn ("Fixture server on port " ++ show (optionPort options))
    runServer
        (runFixture state)
        (fixtureApp state (optionFrontend options) reset)
        "127.0.0.1"
        (optionPort options)
        (putStrLn "Fixture server listening." >> startFixtureWatcher state >> startSchedulerLoop)

writeConfig :: FilePath -> FilePath -> FilePath -> T.Text -> Maybe FixtureAgent -> FilePath -> FilePath -> FilePath -> IO ()
writeConfig configPath origin keyfile branch mAgent sandboxCommand runnerCommand planPath =
    LBS.writeFile configPath (encode (object (baseConfig ++ agentConfig)))
  where
    baseConfig =
        [ "user-repo"
            .= object
                [ "url" .= ("file://" ++ origin)
                , "keyfile" .= keyfile
                , "branch" .= branch
                ]
        , "providers"
            .= [ object
                    [ "name" .= ("fixture" :: T.Text)
                    , "base-url" .= ("http://127.0.0.1:1/v1" :: T.Text)
                    , "api-key-env" .= ("POINTY_FIXTURE_API_KEY" :: T.Text)
                    ]
               ]
        , "models"
            .= object
                [ "coder"
                    .= object
                        [ "provider" .= ("fixture" :: T.Text)
                        , "protocol" .= ("openai-completions" :: T.Text)
                        , "model" .= ("fixture-chat" :: T.Text)
                        , "pi"
                            .= object
                                [ "name" .= ("Fixture Chat" :: T.Text)
                                , "contextWindow" .= (128000 :: Int)
                                , "maxTokens" .= (8192 :: Int)
                                , "input" .= (["text"] :: [T.Text])
                                ]
                        ]
                ]
        , "search"
            .= object
                [ "limit" .= (10 :: Int)
                , "judge-candidates" .= (24 :: Int)
                , "embedding"
                    .= object
                        [ "provider" .= ("fixture" :: T.Text)
                        , "protocol" .= ("openai-embeddings" :: T.Text)
                        , "model" .= ("fixture-embedding" :: T.Text)
                        , "batch-size" .= (128 :: Int)
                        , "min-similarity" .= (0.0 :: Double)
                        ]
                , "judge"
                    .= object
                        [ "provider" .= ("fixture" :: T.Text)
                        , "protocol" .= ("systemone" :: T.Text)
                        , "model" .= ("fixture-judge" :: T.Text)
                        , "min-relevance" .= (0.05 :: Double)
                        ]
                ]
        ]
    agentConfig = case mAgent of
        Nothing -> []
        Just agent ->
            [ "agent"
                .= object
                    [ "sbox-command" .= sandboxCommand
                    , "sbox-args" .= (["--network", "blocked", "--bind", "{home}", "{home}"] :: [String])
                    , "runner-command" .= runnerCommand
                    , "runner-args" .= (["--plan", planPath] :: [String])
                    , "title-prompt" .= (if isJust (agentTitle agent) then fixtureTitlePrompt else "")
                    ]
            ]

fixtureTitlePrompt :: String
fixtureTitlePrompt = "Name the chat that opens with the request in this message. Reply with the title only: five words at most, no quotes, no punctuation, no explanation."

cloneRepo :: FilePath -> FilePath -> IO ()
cloneRepo source target = do
    outcome <- cli "git" ["clone", "--bare", source, target]
    case outcome of
        (ExitSuccess, _, _) -> pure ()
        (ExitFailure code, _, err) -> error ("git clone --bare " ++ source ++ " failed (exit " ++ show code ++ "): " ++ err)

readBranchHead :: FilePath -> T.Text -> IO String
readBranchHead repo branch = do
    outcome <- cli "git" ["-C", repo, "rev-parse", "refs/heads/" ++ T.unpack branch]
    case outcome of
        (ExitSuccess, out, _) -> pure (T.unpack (T.strip (T.pack out)))
        (ExitFailure code, _, err) -> error ("git rev-parse failed (exit " ++ show code ++ "): " ++ err)

writeGcRoots :: FixtureDocument -> FilePath -> IO ()
writeGcRoots document home = do
    let directory = home </> ".local" </> "state" </> "pointy" </> "gc-roots"
    createDirectoryIfMissing True directory
    forM_ (Set.toList (Set.fromList fixtureRootPaths)) $ \path ->
        createSymbolicLink (T.unpack path) (directory </> takeFileName (T.unpack path))
  where
    fixtureRootPaths =
        map T.pack (documentValidPaths document)
            ++ Map.elems (documentOutPaths document)
            ++ Map.elems (documentPriorOutPaths document)
            ++ mapMaybe id (Map.elems (documentExtrasOutPaths document))

writeCapacityCommand :: FilePath -> IO ()
writeCapacityCommand path = do
    writeFile
        path
        "#!/bin/sh\nprintf '%s\\n' '{\"kind\":\"quota\",\"label\":\"account quota\",\"totalBytes\":2147483648}'\n"
    permissions <- getPermissions path
    setPermissions path (setOwnerExecutable True permissions)

removePath :: FilePath -> IO ()
removePath path = do
    outcome <- try (removeDirectoryRecursive path)
    case outcome of
        Right () -> pure ()
        Left (_ :: SomeException) -> do
            fileOutcome <- try (removeFile path)
            case fileOutcome of
                Right () -> pure ()
                Left (_ :: SomeException) -> pure ()
