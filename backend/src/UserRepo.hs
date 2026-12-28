{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module UserRepo (
    userRepoPath,
    ensureUserRepo,
    runNix,
    runNixEvalJsonInRepo,
    runNixEvalRawInRepo,
    runNixEvalJsonApplyInRepo,
    runHistoryEvalJsonApplyInRepo,
    runGit,
    runGitIn,
    runGitWithSshKey,
    ReadRepoContext (..),
    WriteRepoContext (..),
    RepoContext,
    withReadRepoTransaction,
    withReadRepoTransactionIO,
    withWriteRepoTransactionRaw,
    writeRepoHeadContext,
    snapshotWriteRepo,
    withUserRepoExclusiveIO,
    withUserRepoSharedIO,
    commitAndPushChanges,
    commitRepoChanges,
    pushRepoChanges,
    pushRepoChangesAt,
    commitContext,
    commitContextEff,
    fetchRepo,
    fetchRepoStrict,
    ensureRepoCommit,
) where

import Config (Config (..), UserRepoConfig (..), loadConfig, resolveConfigPath)
import Control.Concurrent (threadDelay)
import qualified Control.Exception as Exception
import Control.Monad (void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Effectful (Eff, IOE, (:>))
import Effectful.Exception (bracket, finally)
import Effects (Eval (..), Nix (..), evalHistoryJsonApply, evalJson, evalJsonApply, evalRaw, runNixCli)
import NixEvaluator (EvalFailure, HistoryEvaluator, RepoSource (..))
import StorageBus (headMoved)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getHomeDirectory, removeDirectoryRecursive, removeFile, renameDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (..))
import qualified System.FileLock
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (
    CreateProcess (..),
    proc,
    readCreateProcessWithExitCode,
 )

data ReadRepoContext = ReadRepoContext
    { readRepoPath :: FilePath
    , readCommitHash :: String
    }

newtype WriteRepoContext = WriteRepoContext
    { writeWorktreePath :: FilePath
    }

class RepoContext ctx where
    evaluatorSource :: ctx -> RepoSource

instance RepoContext ReadRepoContext where
    evaluatorSource (ReadRepoContext repoPath commitHash) =
        RepoRef $ "git+file://" ++ repoPath ++ "?rev=" ++ commitHash ++ "&allRefs=true"

runNix :: (Nix :> es) => [String] -> ExceptT String (Eff es) ByteString
runNix args = ExceptT $ do
    (code, stdout, stderr) <- runNixCli args
    pure $ case code of
        ExitSuccess -> Right stdout
        ExitFailure _ -> Left (T.unpack (TE.decodeUtf8Lenient stderr))

runNixEvalJsonInRepo :: (RepoContext ctx, Eval :> es) => ctx -> String -> ExceptT String (Eff es) ByteString
runNixEvalJsonInRepo ctx attr = ExceptT $ evalJson (evaluatorSource ctx) attr

runNixEvalRawInRepo :: (RepoContext ctx, Eval :> es) => ctx -> String -> ExceptT String (Eff es) ByteString
runNixEvalRawInRepo ctx attr = ExceptT $ evalRaw (evaluatorSource ctx) attr

runNixEvalJsonApplyInRepo :: (RepoContext ctx, Eval :> es) => ctx -> String -> String -> ExceptT String (Eff es) ByteString
runNixEvalJsonApplyInRepo ctx applyExpr attr = ExceptT $ evalJsonApply (evaluatorSource ctx) applyExpr attr

runHistoryEvalJsonApplyInRepo :: (RepoContext ctx, Eval :> es) => HistoryEvaluator -> ctx -> String -> String -> Eff es (Either EvalFailure ByteString)
runHistoryEvalJsonApplyInRepo evaluator ctx = evalHistoryJsonApply evaluator (evaluatorSource ctx)

userRepoPath :: IO FilePath
userRepoPath = do
    homeDir <- getHomeDirectory
    return $ homeDir </> "user-repo.git"

userRepoLockPath :: IO FilePath
userRepoLockPath = do
    homeDir <- getHomeDirectory
    return $ homeDir </> "user-repo.lock"

withRepoLock :: (IOE :> es) => FilePath -> RepoAccess -> Eff es a -> Eff es a
withRepoLock lockPath access action =
    bracket
        (liftIO $ System.FileLock.lockFile lockPath (lockMode access))
        (liftIO . System.FileLock.unlockFile)
        (const action)

lockMode :: RepoAccess -> SharedExclusive
lockMode ReadOnly = Shared
lockMode ReadWrite = Exclusive

withUserRepoExclusiveIO :: ExceptT String IO a -> IO (Either String a)
withUserRepoExclusiveIO action = do
    cfg <- resolveConfigPath >>= loadConfig
    followed <- followUserRepo (configUserRepo cfg)
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            lockPath <- userRepoLockPath
            System.FileLock.withFileLock lockPath Exclusive $ const (runExceptT action)

withUserRepoSharedIO :: IO a -> IO a
withUserRepoSharedIO action = do
    cfg <- resolveConfigPath >>= loadConfig
    followed <- followUserRepo (configUserRepo cfg)
    case followed of
        Left problem -> ioError (userError problem)
        Right () -> do
            lockPath <- userRepoLockPath
            System.FileLock.withFileLock lockPath Shared (const action)

withReadRepoTransactionIO :: (ReadRepoContext -> ExceptT String IO a) -> IO (Either String a)
withReadRepoTransactionIO action = do
    cfg <- resolveConfigPath >>= loadConfig
    followed <- followUserRepo (configUserRepo cfg)
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            let userRepo = configUserRepo cfg
                branch = T.unpack $ userRepoBranch userRepo
            repoPath <- userRepoPath
            lockPath <- userRepoLockPath
            System.FileLock.withFileLock lockPath Shared $ \_ -> runExceptT $ do
                ctx <- repoHeadContext repoPath branch
                action ctx
data RepoAccess = ReadOnly | ReadWrite deriving (Eq, Show)

runGit :: [String] -> IO (ExitCode, String, String)
runGit args = do
    repoPath <- userRepoPath
    readCreateProcessWithExitCode (proc "git" ("-C" : repoPath : args)) ""

runGitIn :: FilePath -> [String] -> IO (ExitCode, String, String)
runGitIn path args = readCreateProcessWithExitCode (proc "git" ("-C" : path : args)) ""

runGitWithSshKey :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
runGitWithSshKey keyfile path args = do
    controlPath <- sshControlPath
    let sshOptions =
            [ "IdentitiesOnly=yes"
            , "StrictHostKeyChecking=accept-new"
            , "ControlMaster=auto"
            , "ControlPersist=600"
            , "ControlPath=" ++ controlPath
            ]
        sshCommand =
            unwords . map shellQuote $
                ["ssh", "-i", keyfile] ++ concatMap (\option -> ["-o", option]) sshOptions
    environment <- (("GIT_SSH_COMMAND", sshCommand) :) <$> getEnvironment
    readCreateProcessWithExitCode (proc "git" ("-C" : path : args)){env = Just environment} ""

sshControlPath :: IO FilePath
sshControlPath = do
    sshDir <- (</> ".ssh") <$> getHomeDirectory
    createDirectoryIfMissing True sshDir
    pid <- getProcessID
    pure $ sshDir </> ("pointy-user-repo-" ++ show pid ++ "-%C")

shellQuote :: String -> String
shellQuote value = "'" ++ concatMap escape value ++ "'"
  where
    escape '\'' = "'\\''"
    escape char = [char]

getRemoteUrl :: FilePath -> IO (Maybe Text)
getRemoteUrl repoPath = do
    (exitCode, stdout, _) <- runGitIn repoPath ["remote", "get-url", "origin"]
    case exitCode of
        ExitSuccess -> return $ Just $ T.strip $ T.pack stdout
        ExitFailure _ -> return Nothing

followUserRepo :: UserRepoConfig -> IO (Either String ())
followUserRepo userRepo = do
    repoPath <- userRepoPath
    exists <- doesDirectoryExist repoPath
    remote <- if exists then getRemoteUrl repoPath else pure Nothing
    if exists && remote == Just (userRepoUrl userRepo)
        then pure (Right ())
        else do
            lockPath <- userRepoLockPath
            System.FileLock.withFileLock lockPath Exclusive $ const (reconcileUserRepo userRepo)

followUserRepoWithoutBlocking :: UserRepoConfig -> IO (Either String ())
followUserRepoWithoutBlocking userRepo = do
    repoPath <- userRepoPath
    exists <- doesDirectoryExist repoPath
    remote <- if exists then getRemoteUrl repoPath else pure Nothing
    if exists && remote == Just (userRepoUrl userRepo)
        then pure (Right ())
        else do
            lockPath <- userRepoLockPath
            mLock <- System.FileLock.tryLockFile lockPath Exclusive
            case mLock of
                Nothing -> pure (Left "The user repository is being replaced; retry the operation.")
                Just lock ->
                    Exception.finally
                        (reconcileUserRepo userRepo)
                        (System.FileLock.unlockFile lock)

reconcileUserRepo :: UserRepoConfig -> IO (Either String ())
reconcileUserRepo userRepo = do
    repoPath <- userRepoPath
    exists <- doesDirectoryExist repoPath
    remote <- if exists then getRemoteUrl repoPath else pure Nothing
    if exists && remote == Just (userRepoUrl userRepo)
        then pure (Right ())
        else
            if exists
                then replaceAndClone (repoPath ++ "-replaced") userRepo
                else cloneRepoFresh userRepo

ensureUserRepo :: Config -> IO ()
ensureUserRepo cfg = do
    repoPath <- userRepoPath
    lockPath <- userRepoLockPath
    let backupPath = repoPath ++ "-replaced"
        userRepo = configUserRepo cfg

    lockExists <- doesFileExist lockPath
    when lockExists $ do
        putStrLn "Removing stale lockfile..."
        removeFile lockPath

    result <- System.FileLock.withFileLock lockPath Exclusive $ const $ do
        exists <- doesDirectoryExist repoPath
        remote <- if exists then getRemoteUrl repoPath else pure Nothing
        if exists && remote == Just (userRepoUrl userRepo)
            then do
                putStrLn "User repo already configured correctly"
                cleanWorktrees repoPath
                pure (Right ())
            else
                if exists
                    then replaceAndClone backupPath userRepo
                    else cloneRepoFresh userRepo
    either error pure result

cleanWorktrees :: FilePath -> IO ()
cleanWorktrees repoPath = do
    putStrLn "Pruning stale git worktree metadata..."
    (exitCode, _, stderr) <- runGitIn repoPath ["worktree", "prune"]
    case exitCode of
        ExitSuccess -> return ()
        ExitFailure code -> putStrLn $ "Warning: git worktree prune failed (exit " ++ show code ++ "): " ++ stderr

replaceAndClone :: FilePath -> UserRepoConfig -> IO (Either String ())
replaceAndClone backupPath cfg = do
    repoPath <- userRepoPath
    putStrLn "User repo configuration mismatch, replacing..."
    backupExists <- doesDirectoryExist backupPath
    when backupExists $ do
        putStrLn "Removing old backup..."
        removeDirectoryRecursive backupPath
    putStrLn $ "Moving " ++ repoPath ++ " to " ++ backupPath
    moved <- Exception.try (renameDirectory repoPath backupPath) :: IO (Either Exception.IOException ())
    case moved of
        Left problem -> pure (Left ("Failed to move " ++ repoPath ++ " to " ++ backupPath ++ ": " ++ show problem))
        Right () -> cloneRepoFresh cfg

cloneRepoFresh :: UserRepoConfig -> IO (Either String ())
cloneRepoFresh cfg = do
    repoPath <- userRepoPath
    putStrLn $ "Cloning bare repo " ++ T.unpack (userRepoUrl cfg) ++ " branch " ++ T.unpack (userRepoBranch cfg)
    let action = do
            (exitCode, stdout, stderr) <-
                runGitWithSshKey
                    (userRepoKeyfile cfg)
                    "."
                    ["clone", "--bare", "--branch", T.unpack (userRepoBranch cfg), T.unpack (userRepoUrl cfg), repoPath]
            case exitCode of
                ExitSuccess -> return $ Right ()
                ExitFailure code -> return $ Left $ "Failed to clone repo (exit " ++ show code ++ "): " ++ stderr ++ stdout
    res <- retry 3 action
    case res of
        Right () -> putStrLn "User repo cloned successfully" >> pure (Right ())
        Left err -> pure (Left err)

commitContext :: FilePath -> Text -> ExceptT String IO ReadRepoContext
commitContext repoPath hash = do
    let commit = T.unpack hash
    (exitCode, resolved, _) <- liftIO $ runGitIn repoPath ["rev-parse", "--verify", "--end-of-options", commit ++ "^{commit}"]
    when (exitCode /= ExitSuccess) $ throwError ("Commit " ++ commit ++ " is not in the local user repository.")
    pure $ ReadRepoContext repoPath (T.unpack (T.strip (T.pack resolved)))

commitContextEff :: (IOE :> es) => FilePath -> Text -> ExceptT String (Eff es) ReadRepoContext
commitContextEff repoPath commit = ExceptT $ liftIO $ runExceptT $ commitContext repoPath commit

ensureRepoCommit :: String -> ExceptT String IO ()
ensureRepoCommit commit = do
    repoPath <- liftIO userRepoPath
    present <- liftIO $ repoContainsCommit repoPath commit
    when (not present) $ do
        fetchRepo
        presentAfterFetch <- liftIO $ repoContainsCommit repoPath commit
        when (not presentAfterFetch) $
            ExceptT $
                return $
                    Left $
                        "Git commit " ++ commit ++ " is unavailable after fetching the user repository"

repoContainsCommit :: FilePath -> String -> IO Bool
repoContainsCommit repoPath commit = do
    (exitCode, _, _) <- runGitIn repoPath ["cat-file", "-e", "--", commit ++ "^{commit}"]
    return $ exitCode == ExitSuccess

fetchRepo :: ExceptT String IO ()
fetchRepo = ExceptT $ do
    cfg <- resolveConfigPath >>= loadConfig
    let userRepo = configUserRepo cfg
        keyfile = userRepoKeyfile userRepo
        branch = T.unpack $ userRepoBranch userRepo
    followed <- followUserRepoWithoutBlocking userRepo
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            repoPath <- userRepoPath
            let refspec = branch ++ ":" ++ branch
                fetchFromRemote = runGitWithSshKey keyfile repoPath ["fetch", "origin", refspec]
                pushUnpushedLocalCommits = do
                    putStrLn "Fetch rejected (non-fast-forward): pushing unpushed local commits..."
                    runGitWithSshKey keyfile repoPath ["push", "origin", refspec]
                forceFetchFromRemote pushErr = do
                    putStrLn $ "Push also failed (" ++ pushErr ++ "), force-fetching from remote..."
                    runGitWithSshKey keyfile repoPath ["fetch", "origin", "+" ++ refspec]
                retryFetchAfterPush = do
                    putStrLn "Push succeeded, retrying fetch..."
                    fetchFromRemote
                action = do
                    (fetchCode, _, fetchErr) <- fetchFromRemote
                    case fetchCode of
                        ExitSuccess -> return $ Right ()
                        ExitFailure _ | "non-fast-forward" `isInfixOf` fetchErr -> do
                            (pushCode, _, pushErr) <- pushUnpushedLocalCommits
                            (fetchCode2, _, fetchErr2) <- case pushCode of
                                ExitSuccess -> retryFetchAfterPush
                                ExitFailure _ -> forceFetchFromRemote pushErr
                            case fetchCode2 of
                                ExitSuccess -> return $ Right ()
                                ExitFailure code2 -> return $ Left $ "git fetch failed with exit code " ++ show code2 ++ ": " ++ fetchErr2
                        ExitFailure code -> return $ Left $ "git fetch failed with exit code " ++ show code ++ ": " ++ fetchErr
            result <- retry 3 action
            headMoved
            pure result

fetchRepoStrict :: ExceptT String IO ()
fetchRepoStrict = ExceptT $ do
    cfg <- resolveConfigPath >>= loadConfig
    let userRepo = configUserRepo cfg
        keyfile = userRepoKeyfile userRepo
        branch = T.unpack $ userRepoBranch userRepo
    followed <- followUserRepoWithoutBlocking userRepo
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            repoPath <- userRepoPath
            let refspec = "+" ++ branch ++ ":" ++ branch
                action = do
                    (fetchCode, fetchOut, fetchErr) <- runGitWithSshKey keyfile repoPath ["fetch", "origin", refspec]
                    case fetchCode of
                        ExitSuccess -> return $ Right ()
                        ExitFailure code -> return $ Left $ "git fetch failed with exit code " ++ show code ++ formatGitOutput fetchOut fetchErr
            result <- retry 3 action
            headMoved
            pure result
  where
    formatGitOutput stdout stderr =
        (if null stdout then "" else "\nstdout:\n" ++ stdout)
            ++ (if null stderr then "" else "\nstderr:\n" ++ stderr)

retry :: Int -> IO (Either String a) -> IO (Either String a)
retry 0 action = action
retry n action = do
    res <- action
    case res of
        Left err -> do
            putStrLn $ "Action failed, retrying (" ++ show n ++ " left): " ++ err
            threadDelay 1000000
            retry (n - 1) action
        Right val -> return $ Right val

repoHeadContext :: (MonadIO m) => FilePath -> String -> ExceptT String m ReadRepoContext
repoHeadContext repoPath branch = do
    (exitCode, revOut, err) <- liftIO (runGitIn repoPath ["rev-parse", branch])
    case exitCode of
        ExitFailure _ -> throwError ("git rev-parse failed: " ++ err)
        ExitSuccess -> pure (ReadRepoContext repoPath (filter (`notElem` ("\n\r" :: String)) revOut))

withReadRepoTransaction :: (IOE :> es) => (ReadRepoContext -> ExceptT String (Eff es) a) -> Eff es (Either String a)
withReadRepoTransaction action = do
    cfg <- liftIO $ resolveConfigPath >>= loadConfig
    let userRepo = configUserRepo cfg
        branch = T.unpack $ userRepoBranch userRepo

    followed <- liftIO $ followUserRepo userRepo
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            repoPath <- liftIO userRepoPath
            lockPath <- liftIO userRepoLockPath
            withRepoLock lockPath ReadOnly $ runExceptT $ do
                ctx <- repoHeadContext repoPath branch
                action ctx

fetchAndWarn :: String -> IO ()
fetchAndWarn context = do
    result <- runExceptT fetchRepo
    case result of
        Left err -> putStrLn $ "Warning: Failed to fetch " ++ context ++ ": " ++ err
        Right () -> return ()

writeRepoHeadContext :: (IOE :> es) => WriteRepoContext -> Eff es (Either String ReadRepoContext)
writeRepoHeadContext (WriteRepoContext worktreePath) = do
    repoPath <- liftIO userRepoPath
    (code, out, err) <- liftIO $ runGitIn worktreePath ["rev-parse", "HEAD"]
    pure $ case code of
        ExitSuccess -> Right $ ReadRepoContext repoPath (filter (`notElem` ("\n\r" :: String)) out)
        ExitFailure _ -> Left ("git rev-parse HEAD failed in worktree: " ++ err)

snapshotWriteRepo :: (IOE :> es) => WriteRepoContext -> Eff es (Either String ReadRepoContext)
snapshotWriteRepo (WriteRepoContext worktreePath) = do
    repoPath <- liftIO userRepoPath
    liftIO $ do
        (addCode, addOut, addErr) <- runGitIn worktreePath ["add", "-A"]
        case addCode of
            ExitFailure code -> pure $ Left $ formatGitFailure "git add" code addOut addErr
            ExitSuccess -> do
                (treeCode, treeOut, treeErr) <- runGitIn worktreePath ["write-tree"]
                case treeCode of
                    ExitFailure code -> pure $ Left $ formatGitFailure "git write-tree" code treeOut treeErr
                    ExitSuccess -> do
                        (commitCode, commitOut, commitErr) <-
                            runGitIn worktreePath ["commit-tree", trimmed treeOut, "-p", "HEAD", "-m", "pointy write snapshot"]
                        case commitCode of
                            ExitFailure code -> pure $ Left $ formatGitFailure "git commit-tree" code commitOut commitErr
                            ExitSuccess -> do
                                let commit = trimmed commitOut
                                (refCode, refOut, refErr) <- runGitIn repoPath ["update-ref", "refs/pointy/write-snapshot", commit]
                                pure $ case refCode of
                                    ExitSuccess -> Right $ ReadRepoContext repoPath commit
                                    ExitFailure code -> Left $ formatGitFailure "git update-ref" code refOut refErr
  where
    trimmed = filter (`notElem` ("\n\r" :: String))
    formatGitFailure command code stdout stderr =
        command ++ " failed with exit code " ++ show code
            ++ (if null stdout then "" else "\nstdout:\n" ++ stdout)
            ++ (if null stderr then "" else "\nstderr:\n" ++ stderr)

withWriteRepoTransactionRaw :: (IOE :> es) => (WriteRepoContext -> ExceptT String (Eff es) a) -> Eff es (Either String a)
withWriteRepoTransactionRaw action = do
    cfg <- liftIO $ resolveConfigPath >>= loadConfig
    let userRepo = configUserRepo cfg
        branch = T.unpack $ userRepoBranch userRepo

    followed <- liftIO $ followUserRepo userRepo
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            repoPath <- liftIO userRepoPath
            lockPath <- liftIO userRepoLockPath

            withRepoLock lockPath ReadWrite $ do
                worktreePath <- liftIO $ createTempDirectory "/tmp" "pointy-worktree"
                let cleanup = liftIO $ do
                        void $ runGitIn repoPath ["update-ref", "-d", "refs/pointy/write-snapshot"]
                        void $ runGitIn repoPath ["worktree", "remove", "--force", worktreePath]
                res <-
                    ( runExceptT $ do
                        (addCode, _, addErr) <- liftIO $ runGitIn repoPath ["worktree", "add", worktreePath, branch]
                        case addCode of
                            ExitFailure _ -> ExceptT $ return $ Left $ "git worktree add failed: " ++ addErr
                            ExitSuccess -> return ()

                        _ <- liftIO $ runGitIn worktreePath ["config", "user.email", "backend@invalid.local"]
                        _ <- liftIO $ runGitIn worktreePath ["config", "user.name", "backend"]

                        action (WriteRepoContext worktreePath)
                    )
                    `finally` cleanup

                when (case res of Left e -> "Concurrent modification detected" `isInfixOf` e; _ -> False) $
                    liftIO $ fetchAndWarn "after write transaction"

                pure res

commitAndPushChanges :: (IOE :> es) => WriteRepoContext -> String -> ExceptT String (Eff es) ()
commitAndPushChanges ctx message = do
    committed <- commitRepoChanges ctx message
    case committed of
        Nothing -> return ()
        Just _ -> pushRepoChanges ctx

commitRepoChanges :: (IOE :> es) => WriteRepoContext -> String -> ExceptT String (Eff es) (Maybe String)
commitRepoChanges (WriteRepoContext worktreePath) message = ExceptT $ liftIO $ do
    (addCode, addOut, addErr) <- runGitIn worktreePath ["add", "-A"]
    case addCode of
        ExitFailure code -> return $ Left $ formatGitFailure "git add" code addOut addErr
        ExitSuccess -> do
            (statusCode, statusOut, statusErr) <- runGitIn worktreePath ["status", "--porcelain"]
            case statusCode of
                ExitFailure code -> return $ Left $ formatGitFailure "git status" code statusOut statusErr
                ExitSuccess | null statusOut -> return $ Right Nothing
                ExitSuccess -> do
                    (commitCode, commitOut, commitErr) <- runGitIn worktreePath ["commit", "-m", message]
                    case commitCode of
                        ExitSuccess -> do
                            (revCode, revOut, revErr) <- runGitIn worktreePath ["rev-parse", "HEAD"]
                            case revCode of
                                ExitSuccess -> return $ Right $ Just $ filter (`notElem` ("\n\r" :: String)) revOut
                                ExitFailure code -> return $ Left $ formatGitFailure "git rev-parse" code revOut revErr
                        ExitFailure code -> return $ Left $ formatGitFailure "git commit" code commitOut commitErr
  where
    formatGitFailure command code stdout stderr =
        command ++ " failed with exit code " ++ show code ++ formatGitOutput stdout stderr

    formatGitOutput stdout stderr =
        (if null stdout then "" else "\nstdout:\n" ++ stdout)
            ++ (if null stderr then "" else "\nstderr:\n" ++ stderr)

pushRepoChanges :: (IOE :> es) => WriteRepoContext -> ExceptT String (Eff es) ()
pushRepoChanges = pushChanges Nothing

pushRepoChangesAt :: (IOE :> es) => WriteRepoContext -> Text -> ExceptT String (Eff es) ()
pushRepoChangesAt ctx base = pushChanges (Just base) ctx

pushChanges :: (IOE :> es) => Maybe Text -> WriteRepoContext -> ExceptT String (Eff es) ()
pushChanges expected (WriteRepoContext worktreePath) = ExceptT $ liftIO $ do
    cfg <- resolveConfigPath >>= loadConfig
    followed <- followUserRepoWithoutBlocking (configUserRepo cfg)
    case followed of
        Left problem -> pure (Left problem)
        Right () -> do
            let keyfile = userRepoKeyfile (configUserRepo cfg)
                branch = T.unpack $ userRepoBranch (configUserRepo cfg)
            result <- case expected of
                Nothing -> pushWithRetry worktreePath keyfile branch
                Just base -> do
                    let ref = "refs/heads/" ++ branch
                        lease = "--force-with-lease=" ++ ref ++ ":" ++ T.unpack base
                    (code, _, err) <- runGitWithSshKey keyfile worktreePath ["push", lease, "origin", "HEAD:" ++ ref]
                    pure $ case code of
                        ExitSuccess -> Right ()
                        ExitFailure _ -> Left ("Concurrent modification detected or push failed. Refresh history and try again. " ++ err)
            published <- case (expected, result) of
                (Just base, Right ()) -> do
                    (code, _, err) <- runGitIn worktreePath ["update-ref", "refs/heads/" ++ branch, "HEAD", T.unpack base]
                    pure $ case code of
                        ExitSuccess -> Right ()
                        ExitFailure _ -> Left ("Concurrent modification detected while updating the local branch: " ++ err)
                _ -> pure result
            headMoved
            pure published
  where
    pushWithRetry wp kf br = do
        (exitCode, _, stderr) <- runGitWithSshKey kf wp ["push", "origin", "HEAD:" ++ br]
        case exitCode of
            ExitSuccess -> return $ Right ()
            ExitFailure _ | isRejectedPush stderr -> do
                (pullCode, _, pullErr) <- runGitWithSshKey kf wp ["pull", "--rebase", "origin", br]
                case pullCode of
                    ExitSuccess -> pushWithRetry wp kf br
                    ExitFailure _
                        | hasConflict pullErr -> do
                            _ <- runGitWithSshKey kf wp ["rebase", "--abort"]
                            return $ Left "Concurrent modification detected. The remote repository was updated by another process. Please retry your operation."
                        | otherwise -> return $ Left $ "git pull --rebase failed: " ++ pullErr
            ExitFailure code -> return $ Left $ "git push failed with exit code " ++ show code ++ ": " ++ stderr

    isRejectedPush stderr = any (`isInfixOf` stderr) ["rejected", "non-fast-forward", "fetch first"]

    hasConflict err = any (`isInfixOf` err) ["could not apply", "CONFLICT"]
