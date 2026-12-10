{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Config (loadConfig)
import Control.Monad (unless)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.Environment (setEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import UserRepo (ReadRepoContext (..), ensureUserRepo, userRepoPath, withReadRepoTransactionIO)

main :: IO ()
main = withSystemTempDirectory "user-repo-follow" $ \dir -> do
    let home = dir </> "home"
        configPath = dir </> "config.json"
    createDirectoryIfMissing True home
    setEnv "HOME" home
    setEnv "GIT_CONFIG_GLOBAL" (dir </> "gitconfig")
    writeFile (dir </> "gitconfig") "[safe]\n\tdirectory = *\n"
    (repoA, headA) <- createSource dir "A" "a"
    (repoB, headB) <- createSource dir "B" "b"
    writeConfig configPath repoA
    setEnv "POINTY_CONFIG_PATH" configPath
    config <- loadConfig configPath
    ensureUserRepo config
    cloned <- withReadRepoTransactionIO (pure . readCommitHash)
    assertEqual "the first clone tracks A" (Right (T.unpack headA)) cloned

    writeConfig configPath repoB
    followed <- withReadRepoTransactionIO (pure . readCommitHash)
    assertEqual "the next read transaction follows the configured url" (Right (T.unpack headB)) followed
    repoPath <- userRepoPath
    remote <- gitOut repoPath ["remote", "get-url", "origin"]
    assertEqual "the origin points at B" (T.pack repoB) remote
    backupExists <- doesDirectoryExist (repoPath ++ "-replaced")
    assertBool "the old bare repo is kept as user-repo.git-replaced" backupExists
    putStrLn "user-repo-follow: ok"

createSource :: FilePath -> String -> String -> IO (FilePath, T.Text)
createSource dir name content = do
    let work = dir </> name ++ "-work"
        bare = dir </> name ++ ".git"
    createDirectoryIfMissing True work
    _ <- git dir ["init", "-q", "-b", "main", work]
    _ <- git work ["config", "user.email", "test@example.invalid"]
    _ <- git work ["config", "user.name", "test"]
    writeFile (work </> "file.txt") content
    _ <- git work ["add", "-A"]
    _ <- git work ["commit", "-q", "-m", name]
    _ <- git dir ["clone", "-q", "--bare", work, bare]
    commit <- gitOut bare ["rev-parse", "main"]
    pure (bare, commit)

writeConfig :: FilePath -> FilePath -> IO ()
writeConfig path url =
    LBS.writeFile path $
        encode $
            object
                [ "user-repo"
                    .= object
                        [ "url" .= url
                        , "keyfile" .= ("/dev/null" :: FilePath)
                        , "branch" .= ("main" :: T.Text)
                        ]
                ]

git :: FilePath -> [String] -> IO String
git directory arguments = do
    (exitCode, out, err) <- readCreateProcessWithExitCode (proc "git" ("-C" : directory : arguments)) ""
    case exitCode of
        ExitSuccess -> pure out
        ExitFailure code -> fail (unwords ("git " : arguments) ++ " failed with exit " ++ show code ++ ": " ++ err)

gitOut :: FilePath -> [String] -> IO T.Text
gitOut directory arguments = T.strip . T.pack <$> git directory arguments

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
    unless (actual == expected) $
        putStrLn ("failed: " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual) >> exitFailure

assertBool :: String -> Bool -> IO ()
assertBool label condition = unless condition (putStrLn ("failed: " ++ label) >> exitFailure)

