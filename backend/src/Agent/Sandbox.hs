{-# LANGUAGE OverloadedStrings #-}

module Agent.Sandbox (
    SandboxPaths (..),
    sessionPaths,
    expandSandboxArg,
    bindPath,
    bindPathReadOnly,
    nixDaemonBindArgs,
    agentSandboxStore,
    piAgentConfigDir,
    piIsolationFlags,
    seedPiConfig,
    runnerEnvironment,
    toolEnvironment,
    runnerConfigArgs,
    agentMemoryMax,
    prepareAgentCgroup,
    sandboxProcess,
) where

import Agent.Session (AgentSession (..))
import Config (AgentConfig (..), ChatModelConfig (..), Config (..), ProviderConfig (..), agentChatModels, loadConfig, resolveConfigPath)
import Control.Monad (filterM, forM_)
import Data.List (stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import NixStore (NixStore (..), nixStore, rootedPath)
import Storage (scratchDirectory)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, doesPathExist, getHomeDirectory)
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.Process (CreateProcess, proc)

nixCompatSocket :: FilePath
nixCompatSocket = "/run/nix-daemon-socket"

nixDaemonBindArgs :: IO [String]
nixDaemonBindArgs = do
    compatArgs <- compatBindArgs
    remoteArgs <- remoteBindArgs
    scratchArgs <- maybe [] bindPathReadOnly <$> scratchDirectory
    return (compatArgs ++ remoteArgs ++ scratchArgs)
  where
    compatBindArgs = do
        exists <- doesFileExist nixCompatSocket
        return $
            if exists
                then ["--bind", nixCompatSocket, "/var/run/nix-daemon-socket"]
                else []
    remoteBindArgs = case storeSocketPath nixStore of
        Nothing -> pure []
        Just socket -> do
            socketExists <- doesPathExist socket
            rootArgs <- case storeRoot nixStore of
                Nothing -> pure []
                Just root -> do
                    rootExists <- doesPathExist root
                    if rootExists
                        then do
                            sandboxStore <- fromMaybe (rootedPath "/nix/store") <$> agentSandboxStore
                            pure (bindPathReadOnly root ++ ["--ro-bind", sandboxStore, "/nix/store"])
                        else pure []
            pure ((if socketExists then ["--bind", socket, socket] else []) ++ rootArgs)

agentSandboxStore :: IO (Maybe FilePath)
agentSandboxStore = do
    configured <- lookupEnv "POINTY_AGENT_SANDBOX_STORE"
    case configured of
        Just path | not (null path) -> do
            exists <- doesPathExist path
            if exists
                then pure (Just path)
                else ioError (userError ("POINTY_AGENT_SANDBOX_STORE does not exist: " ++ path))
        _ -> pure Nothing

bindPath :: FilePath -> [String]
bindPath path = ["--bind", path, path]

bindPathReadOnly :: FilePath -> [String]
bindPathReadOnly path = ["--ro-bind", path, path]

piAgentConfigDir :: IO FilePath
piAgentConfigDir = (\home -> home </> ".pi" </> "agent") <$> getHomeDirectory

piIsolationFlags :: [String]
piIsolationFlags = ["--no-context-files", "--no-skills", "--no-extensions", "--no-prompt-templates", "--no-themes", "--no-mcp", "--no-approve"]

seedPiConfig :: FilePath -> IO ()
seedPiConfig piHome = do
    srcDir <- piAgentConfigDir
    let dstDir = piHome </> ".pi" </> "agent"
    createDirectoryIfMissing True dstDir
    present <- filterM (doesFileExist . (srcDir </>)) ["models.json", "settings.json"]
    forM_ present $ \name -> copyFile (srcDir </> name) (dstDir </> name)

data SandboxPaths = SandboxPaths
    { sandboxWorktree :: FilePath
    , sandboxHome :: FilePath
    , sandboxPiHome :: FilePath
    , sandboxSessionId :: Text
    }

sessionPaths :: AgentSession -> SandboxPaths
sessionPaths session_ =
    SandboxPaths
        { sandboxWorktree = worktreePath session_
        , sandboxHome = sessionRoot </> "home"
        , sandboxPiHome = sessionRoot </> "pi"
        , sandboxSessionId = sessionId session_
        }
  where
    sessionRoot = takeDirectory (worktreePath session_)

expandSandboxArg :: SandboxPaths -> Text -> String
expandSandboxArg paths = T.unpack . flip (foldr (uncurry T.replace)) placeholders
  where
    placeholders =
        [ ("{worktree}", T.pack (sandboxWorktree paths))
        , ("{home}", T.pack (sandboxHome paths))
        , ("{sessionRoot}", T.pack (takeDirectory (sandboxWorktree paths)))
        , ("{sessionId}", sandboxSessionId paths)
        ]

runnerEnvironment :: [(String, String)] -> IO [(String, String)]
runnerEnvironment ownVars = chatApiKeyEnvs >>= sandboxEnvironment ownVars

sandboxNixConfig :: String
sandboxNixConfig = "experimental-features = nix-command flakes pipe-operators"

toolEnvironment :: [(String, String)] -> IO [(String, String)]
toolEnvironment ownVars = sandboxEnvironment (("NIX_CONFIG", sandboxNixConfig) : ownVars) []

sandboxEnvironment :: [(String, String)] -> [String] -> IO [(String, String)]
sandboxEnvironment ownVars chatKeyEnvs = do
    baseEnv <- getEnvironment
    path <- agentSandboxPath
    return $
        ("PATH", path)
            : ownVars
            ++ remoteVars
            ++ filter ((`elem` passthroughKeys) . fst) baseEnv
  where
    remoteVars = maybe [] (\remote -> [("NIX_REMOTE", remote)]) (storeRemote nixStore)
    passthroughKeys = ["USER", "LANG", "LOCALE_ARCHIVE"] ++ chatKeyEnvs

agentSandboxPath :: IO String
agentSandboxPath = do
    configured <- lookupEnv "POINTY_AGENT_SANDBOX_PATH"
    case configured of
        Just path | not (null path) -> pure path
        _ -> ioError (userError "POINTY_AGENT_SANDBOX_PATH is not set")

chatApiKeyEnvs :: IO [String]
chatApiKeyEnvs = do
    config <- resolveConfigPath >>= loadConfig
    pure
        [ T.unpack (providerApiKeyEnv provider)
        | chat <- agentChatModels config
        , Just provider <- [Map.lookup (chatProvider chat) (configProviders config)]
        ]

runnerConfigArgs :: (Text -> String) -> [Text] -> [String]
runnerConfigArgs expand = strip
  where
    strip [] = []
    strip (arg : rest)
        | arg `elem` managedWithValue = strip (drop 1 rest)
        | arg `elem` managedFlags = strip rest
        | otherwise = expand arg : strip rest
    managedWithValue = ["--mode", "--session", "--fork", "--model", "--thinking", "--provider"]
    managedFlags = ["-c", "--continue", "--no-session", "-p", "--print", "{prompt}"]

agentMemoryMax :: IO (Maybe Text)
agentMemoryMax = fmap T.pack <$> lookupEnv "POINTY_AGENT_MEMORY_MAX"

agentCgroup :: IO FilePath
agentCgroup = do
    membership <- lines <$> readFile "/proc/self/cgroup"
    case mapMaybe (stripPrefix "0::") membership of
        [ownCgroup] -> return ("/sys/fs/cgroup" ++ takeDirectory ownCgroup </> "agents")
        _ -> ioError (userError "the backend is not running in a cgroup v2 hierarchy")

prepareAgentCgroup :: IO ()
prepareAgentCgroup = agentMemoryMax >>= mapM_ limitAgents
  where
    limitAgents memoryMax = do
        cgroup <- agentCgroup
        writeFile (takeDirectory cgroup </> "cgroup.subtree_control") "+memory"
        createDirectoryIfMissing False cgroup
        writeFile (cgroup </> "memory.max") (T.unpack memoryMax)

sandboxProcess :: AgentConfig -> [String] -> IO CreateProcess
sandboxProcess cfg args = do
    memoryMax <- agentMemoryMax
    case memoryMax of
        Nothing -> return (proc (agentSboxCommand cfg) args)
        Just _ -> do
            cgroup <- agentCgroup
            return (proc "bash" (["-c", "echo $$ > \"$0/cgroup.procs\" && exec \"$@\"", cgroup, agentSboxCommand cfg] ++ args))
