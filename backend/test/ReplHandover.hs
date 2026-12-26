module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless)
import qualified Data.ByteString.Char8 as BC
import NixEvaluator (defaultNixEvaluator, evaluateExpression)
import System.Directory (createDirectory, doesDirectoryExist, doesFileExist, getPermissions, removeFile, setOwnerExecutable, setPermissions)
import System.Environment (getEnv, setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

main :: IO ()
main = withSystemTempDirectory "repl-handover" $ \root -> do
    let bin = root </> "bin"
        fakeNix = bin </> "nix"
    createDirectory bin
    writeFile fakeNix fakeNixRepl
    getPermissions fakeNix >>= setPermissions fakeNix . setOwnerExecutable True
    path <- getEnv "PATH"
    setEnv "PATH" (bin ++ ":" ++ path)
    setEnv "FAKE_STATE" root
    setEnv "POINTY_EVENT_LOG" (root </> "events.jsonl")
    keepsServingUntilReplacementIsWarm root
    keepsServingWhenReplacementFails root
    keepsServingWhenSessionDiesDuringReplacementWarming root
    putStrLn "repl-handover: ok"

keepsServingUntilReplacementIsWarm :: FilePath -> IO ()
keepsServingUntilReplacementIsWarm root = do
    writeFile (root </> "hold-2") ""
    forM_ (numbered "first" 8) $ expectAnswerFrom 1
    expectAnswerFrom 1 "grow-16"
    waitUntil "the replacement starts" $ doesFileExist (root </> "requests-2")
    expectAnswerFrom 1 "while-warming"
    removeFile (root </> "hold-2")
    waitUntil "the replacement takes over" $ (== Right (BC.pack "2\n")) <$> ask "while-warming"
    replayed <- take 8 . lines <$> readFile (root </> "requests-2")
    assertEqual "the replacement replays the recent requests in order" (map rendered $ drop 1 (numbered "first" 8) ++ ["grow-16"]) replayed
    waitUntilClosed root 1

keepsServingWhenReplacementFails :: FilePath -> IO ()
keepsServingWhenReplacementFails root = do
    writeFile (root </> "fail-3") ""
    expectAnswerFrom 2 "grow-64"
    waitUntil "the failing replacement starts" $ doesFileExist (root </> "requests-3")
    waitUntilClosed root 3
    forM_ (numbered "second" 8) $ expectAnswerFrom 2
    waitUntil "a later replacement takes over" $ (== Right (BC.pack "4\n")) <$> ask "second-8"
    waitUntilClosed root 2

keepsServingWhenSessionDiesDuringReplacementWarming :: FilePath -> IO ()
keepsServingWhenSessionDiesDuringReplacementWarming root = do
    writeFile (root </> "hold-5") ""
    expectAnswerFrom 4 "grow-32"
    waitUntil "the held replacement starts warming" $ doesFileExist (root </> "requests-5")
    writeFile (root </> "die-4") ""
    expectAnswerFrom 6 "die-4"
    waitUntilClosed root 4
    removeFile (root </> "hold-5")
    waitUntilClosed root 6
    expectAnswerFrom 5 "after-death"

numbered :: String -> Int -> [String]
numbered label count = [label ++ "-" ++ show n | n <- [1 .. count]]

rendered :: String -> String
rendered request = ":p builtins.toJSON ((" ++ request ++ "))"

ask :: String -> IO (Either String BC.ByteString)
ask = evaluateExpression defaultNixEvaluator

expectAnswerFrom :: Int -> String -> IO ()
expectAnswerFrom generation request =
    ask request >>= assertEqual ("the repl answering " ++ request) (Right (BC.pack (show generation ++ "\n")))

waitUntilClosed :: FilePath -> Int -> IO ()
waitUntilClosed root generation = do
    pid <- filter (/= '\n') <$> readFile (root </> "pid-" ++ show generation)
    waitUntil ("repl " ++ show generation ++ " closes") $ not <$> doesDirectoryExist ("/proc" </> pid)

waitUntil :: String -> IO Bool -> IO ()
waitUntil label condition = go (200 :: Int)
  where
    go 0 = fail $ "timed out waiting until " ++ label
    go attempts = do
        met <- condition
        unless met $ threadDelay 50000 >> go (attempts - 1)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
    unless (expected == actual) $
        fail $ label ++ ": expected " ++ show expected ++ ", got " ++ show actual

fakeNixRepl :: String
fakeNixRepl =
    unlines
        [ "#!/bin/sh"
        , "generation=1"
        , "while ! mkdir \"$FAKE_STATE/generation-$generation\" 2>/dev/null; do generation=$((generation + 1)); done"
        , "echo $$ > \"$FAKE_STATE/pid-$generation\""
        , "ballast="
        , "unquote() { marker=${1#*\\\"}; marker=${marker%%\\\"*}; }"
        , "while IFS= read -r line; do"
        , "  case $line in"
        , "    ':p builtins.trace '*) unquote \"$line\"; echo \"trace: $marker\" >&2; echo \"$marker\" ;;"
        , "    ':p builtins.toJSON '*)"
        , "      if [ -e \"$FAKE_STATE/die-$generation\" ]; then exit 0; fi"
        , "      printf '%s\\n' \"$line\" >> \"$FAKE_STATE/requests-$generation\""
        , "      while [ -e \"$FAKE_STATE/hold-$generation\" ]; do sleep 0.02; done"
        , "      case $line in *grow-*) size=${line##*grow-}; ballast=$ballast$(head -c \"${size%%)*}000000\" /dev/zero | tr '\\0' x) ;; esac"
        , "      if [ -e \"$FAKE_STATE/fail-$generation\" ]; then echo 'error: broken'; else echo \"$generation\"; fi ;;"
        , "    ':p '*) unquote \"$line\"; echo \"$marker\" ;;"
        , "  esac"
        , "done"
        ]
