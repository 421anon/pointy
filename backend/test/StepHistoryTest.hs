{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import StepEvaluations (CachedStep (..), RevisionKind (..), StepEvaluations, emptyStepEvaluations, recordEvaluation)
import StepHistory (Revision (..), historyAt)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

main :: IO ()
main = do
    metadataTest
    mergeParentTest
    revertTest
    directIndirectTest
    deletionCacheTest
    bareRepoTest
    putStrLn "StepHistoryTest: all tests passed"

metadataTest :: IO ()
metadataTest =
    withSystemTempDirectory "step-history-metadata" $ \root -> do
        let repo = root </> "repo"
        initRepo repo
        writeRepoFile repo "steps/1.nix" "v1\n"
        let author = "Evil\x1f| Author\tName"
            subject = "weird | \"quoted\"\tsubject\x1f\&end"
        c1 <- commitAll repo author 1 subject
        writeRepoFile repo "steps/1.nix" "v2\n"
        c2 <- commitAll repo "Second Author" 2 "second"
        let cache =
                buildCache
                    [ (c1, [(1, Just "/nix/store/aa")])
                    , (c2, [(1, Just "/nix/store/bb")])
                    ]
        (rows, scanning) <- historyFor repo c2 1 cache
        assertEqual "metadata scanning" False scanning
        case rows of
            [newest, oldest] -> do
                assertRow "metadata edit" c2 ["definition", "output"] True newest
                assertEqual "metadata author" "Second Author" (revAuthor newest)
                assertEqual "metadata subject" "second" (revSubject newest)
                assertRow "metadata root" c1 ["created"] False oldest
                assertEqual "unsafe author" (T.pack author) (revAuthor oldest)
                assertEqual "unsafe subject" (T.pack subject) (revSubject oldest)
            _ -> fail "metadata history should have two revisions"

mergeParentTest :: IO ()
mergeParentTest =
    withSystemTempDirectory "step-history-merge" $ \root -> do
        let repo = root </> "repo"
        initRepo repo
        writeRepoFile repo "steps/1.nix" "v1\n"
        cRoot <- commitAll repo "Main" 1 "root"
        _ <- runGit repo [] ["checkout", "-q", "-b", "side"]
        writeRepoFile repo "steps/1.nix" "v2\n"
        cSide <- commitAll repo "Side" 2 "side edit"
        _ <- runGit repo [] ["checkout", "-q", "main"]
        writeRepoFile repo "projects/0.nix" "{ name = \"Home\"; templates = [ ]; children = [ ]; }\n"
        cMain <- commitAll repo "Main" 3 "unrelated"
        cMerge <- mergeBranch repo "side" "Main" 4
        let cache =
                buildCache
                    [ (cRoot, [(1, Just "/nix/store/a")])
                    , (cSide, [(1, Just "/nix/store/b")])
                    , (cMain, [(1, Just "/nix/store/a")])
                    , (cMerge, [(1, Just "/nix/store/b")])
                    ]
        (rows, scanning) <- historyFor repo cMerge 1 cache
        assertEqual "merge scanning" False scanning
        case rows of
            [mergeRow, sideRow, rootRow] -> do
                assertRow "merge row" cMerge ["definition", "output"] True mergeRow
                assertRow "side row" cSide ["definition", "output"] False sideRow
                assertRow "root row" cRoot ["created"] False rootRow
            _ -> fail "merge history should have three revisions"

revertTest :: IO ()
revertTest =
    withSystemTempDirectory "step-history-revert" $ \root -> do
        let repo = root </> "repo"
        initRepo repo
        writeRepoFile repo "steps/1.nix" "v1\n"
        c1 <- commitAll repo "Author" 1 "v1"
        writeRepoFile repo "steps/1.nix" "v2\n"
        c2 <- commitAll repo "Author" 2 "v2"
        writeRepoFile repo "steps/1.nix" "v1\n"
        c3 <- commitAll repo "Author" 3 "back to v1"
        let cache =
                buildCache
                    [ (c1, [(1, Just "/nix/store/a")])
                    , (c2, [(1, Just "/nix/store/b")])
                    , (c3, [(1, Just "/nix/store/a")])
                    ]
        (rows, scanning) <- historyFor repo c3 1 cache
        assertEqual "revert scanning" False scanning
        case rows of
            [revertRow, middleRow, rootRow] -> do
                assertRow "revert row" c3 ["definition", "output"] True revertRow
                assertRow "middle row" c2 ["definition", "output"] False middleRow
                assertRow "root row" c1 ["created"] False rootRow
            _ -> fail "revert history should keep three revisions"
        viewedOutcome <- historyAt repo c3 (Just c2) 1 cache
        viewedRows <- either (fail . ("historyAt failed: " ++) . T.unpack) (pure . fst) viewedOutcome
        assertEqual "viewing keeps newer revisions" [c3, c2, c1] (map revCommit viewedRows)
        assertEqual "viewing marks the viewed version" [False, True, False] (map revViewing viewedRows)
        assertEqual "viewing keeps the branch tip current" [True, False, False] (map revCurrent viewedRows)

directIndirectTest :: IO ()
directIndirectTest =
    withSystemTempDirectory "step-history-indirect" $ \root -> do
        let repo = root </> "repo"
        initRepo repo
        writeRepoFile repo "steps/1.nix" "{ type = \"a\"; }\n"
        writeRepoFile repo "steps/2.nix" "{ args.input = { step = 1; }; }\n"
        c1 <- commitAll repo "Author" 1 "root"
        writeRepoFile repo "steps/1.nix" "{ type = \"a\"; # edit\n}\n"
        c2 <- commitAll repo "Author" 2 "definition only"
        writeRepoFile repo "srcFiles/1/data.txt" "one\n"
        c3 <- commitAll repo "Author" 3 "source add"
        writeRepoFile repo "srcFiles/1/data.txt" "two\n"
        c4 <- commitAll repo "Author" 4 "source edit"
        writeRepoFile repo "templates/foo.nix" "template\n"
        c5 <- commitAll repo "Author" 5 "global change"
        writeRepoFile repo "steps/3.nix" "{ type = \"unrelated\"; }\n"
        c6 <- commitAll repo "Author" 6 "unrelated step"
        writeRepoFile repo "steps/1.nix" "{ type = \"a\"; # edit 2\n}\n"
        c7 <- commitAll repo "Author" 7 "upstream definition edit"
        let cache =
                buildCache
                    [ (c1, [(1, Just "out1a"), (2, Just "out2a")])
                    , (c2, [(1, Just "out1a"), (2, Just "out2a")])
                    , (c3, [(1, Just "out1a"), (2, Just "out2a")])
                    , (c4, [(1, Just "out1b"), (2, Just "out2b")])
                    , (c5, [(1, Just "out1c"), (2, Just "out2c")])
                    , (c6, [(1, Just "out1c"), (2, Just "out2c")])
                    , (c7, [(1, Just "out1d"), (2, Just "out2d")])
                    ]
        (rows1, scanning1) <- historyFor repo c7 1 cache
        assertEqual "direct scanning" False scanning1
        case rows1 of
            [r7, r5, r4, r3, r2, r1] -> do
                assertRow "direct c7" c7 ["definition", "output"] True r7
                assertRow "direct c5 global" c5 ["output"] False r5
                assertRow "direct c4 source output" c4 ["source", "output"] False r4
                assertRow "direct c3 source only" c3 ["source"] False r3
                assertRow "direct c2 definition only" c2 ["definition"] False r2
                assertRow "direct c1 created" c1 ["created"] False r1
            _ -> fail "direct history should have six revisions"
        (rows2, scanning2) <- historyFor repo c7 2 cache
        assertEqual "indirect scanning" False scanning2
        case rows2 of
            [d7, d5, d4, d1] -> do
                assertRow "indirect c7 upstream output" c7 ["upstream", "output"] True d7
                assertRow "indirect c5 global output" c5 ["output"] False d5
                assertRow "indirect c4 upstream output" c4 ["upstream", "output"] False d4
                assertRow "indirect c1 created" c1 ["created"] False d1
            _ -> fail "indirect history should have four revisions"

deletionCacheTest :: IO ()
deletionCacheTest =
    withSystemTempDirectory "step-history-delete" $ \root -> do
        let repo = root </> "repo"
        initRepo repo
        writeRepoFile repo "steps/1.nix" "v1\n"
        c1 <- commitAll repo "Author" 1 "create"
        writeRepoFile repo "steps/1.nix" "v2\n"
        c2 <- commitAll repo "Author" 2 "edit"
        removeFile (repo </> "steps" </> "1.nix")
        c3 <- commitAll repo "Author" 3 "delete"
        writeRepoFile repo "steps/1.nix" "v3\n"
        c4 <- commitAll repo "Author" 4 "recreate"
        writeRepoFile repo "projects/0.nix" "{ name = \"Home\"; templates = [ ]; children = [ ]; }\n"
        c5 <- commitAll repo "Author" 5 "unrelated"
        let fullCache =
                buildCache
                    [ (c1, [(1, Just "outA")])
                    , (c2, [(1, Just "outB")])
                    , (c3, [])
                    , (c4, [(1, Just "outC")])
                    , (c5, [(1, Just "outC")])
                    ]
        (fullRows, fullScanning) <- historyFor repo c5 1 fullCache
        assertEqual "full cache scanning" False fullScanning
        case fullRows of
            [recreateRow, deleteRow, editRow, rootRow] -> do
                assertRow "recreate" c4 ["created"] True recreateRow
                assertRow "delete" c3 ["deleted"] False deleteRow
                assertRow "edit" c2 ["definition", "output"] False editRow
                assertRow "root" c1 ["created"] False rootRow
            _ -> fail "full cache history should have four revisions"
        (absentRows, absentScanning) <- historyFor repo c5 99 fullCache
        assertEqual "absent step rows" [] (map revCommit absentRows)
        assertEqual "absent step scanning" False absentScanning
        (emptyRows, emptyScanning) <- historyFor repo c5 1 emptyStepEvaluations
        assertEqual "empty cache scanning" True emptyScanning
        case emptyRows of
            [emptyRecreate, emptyDelete, emptyEdit, emptyRoot] -> do
                assertRow "empty recreate" c4 ["created"] True emptyRecreate
                assertRow "empty delete" c3 ["deleted"] False emptyDelete
                assertRow "empty edit" c2 ["definition"] False emptyEdit
                assertRow "empty root" c1 ["created"] False emptyRoot
            _ -> fail "empty cache history should have four revisions"
        let partialCache =
                buildCache
                    [ (c1, [(1, Just "outA")])
                    , (c3, [])
                    , (c4, [(1, Just "outC")])
                    , (c5, [(1, Just "outC")])
                    ]
        (partialRows, partialScanning) <- historyFor repo c5 1 partialCache
        assertEqual "partial cache scanning" True partialScanning
        case partialRows of
            [partialRecreate, partialDelete, partialEdit, partialRoot] -> do
                assertRow "partial recreate" c4 ["created"] True partialRecreate
                assertRow "partial delete" c3 ["deleted"] False partialDelete
                assertRow "partial edit not deleted" c2 ["definition"] False partialEdit
                assertRow "partial root" c1 ["created"] False partialRoot
            _ -> fail "partial cache history should have four revisions"
        let staleMissingCache =
                buildCache
                    [ (c1, [(1, Just "outA")])
                    , (c2, [])
                    , (c3, [])
                    , (c4, [(1, Just "outC")])
                    , (c5, [(1, Just "outC")])
                    ]
        (staleMissingRows, staleMissingScanning) <- historyFor repo c5 1 staleMissingCache
        assertEqual "stale missing scanning" True staleMissingScanning
        case staleMissingRows of
            [missingRecreate, missingDelete, missingEdit, missingRoot] -> do
                assertRow "stale missing recreate" c4 ["created"] True missingRecreate
                assertRow "stale missing delete" c3 ["deleted"] False missingDelete
                assertRow "stale missing edit" c2 ["definition"] False missingEdit
                assertRow "stale missing root" c1 ["created"] False missingRoot
            _ -> fail "stale missing history should have four revisions"
        let staleDeletedCache =
                buildCache
                    [ (c1, [(1, Just "outA")])
                    , (c2, [(1, Just "outB")])
                    , (c3, [(1, Just "outB")])
                    , (c4, [(1, Just "outC")])
                    , (c5, [(1, Just "outC")])
                    ]
        (staleDeletedRows, staleDeletedScanning) <- historyFor repo c5 1 staleDeletedCache
        assertEqual "stale deleted scanning" True staleDeletedScanning
        case staleDeletedRows of
            [staleRecreate, staleDelete, staleEdit, staleRoot] -> do
                assertRow "stale recreate" c4 ["created"] True staleRecreate
                assertRow "stale delete" c3 ["deleted"] False staleDelete
                assertRow "stale edit" c2 ["definition", "output"] False staleEdit
                assertRow "stale root" c1 ["created"] False staleRoot
            _ -> fail "stale deleted history should have four revisions"

bareRepoTest :: IO ()
bareRepoTest =
    withSystemTempDirectory "step-history-bare" $ \root -> do
        let work = root </> "work"
            bare = root </> "bare.git"
        initRepo work
        writeRepoFile work "steps/1.nix" "v1\n"
        c1 <- commitAll work "Author" 1 "one"
        writeRepoFile work "steps/1.nix" "v2\n"
        c2 <- commitAll work "Author" 2 "two"
        _ <- runGit root [] ["init", "-q", "--bare", bare]
        _ <- runGit work [] ["push", "-q", bare, "main"]
        let cache =
                buildCache
                    [ (c1, [(1, Just "out-a")])
                    , (c2, [(1, Just "out-b")])
                    ]
        (rows, scanning) <- historyFor bare c2 1 cache
        assertEqual "bare scanning" False scanning
        case rows of
            [newest, oldest] -> do
                assertRow "bare newest" c2 ["definition", "output"] True newest
                assertRow "bare oldest" c1 ["created"] False oldest
            _ -> fail "bare history should have two revisions"

initRepo :: FilePath -> IO ()
initRepo repo = do
    createDirectoryIfMissing True repo
    _ <- runGit repo [] ["init", "-q", "-b", "main"]
    _ <- runGit repo [] ["config", "user.name", "Test Author"]
    _ <- runGit repo [] ["config", "user.email", "test@example.invalid"]
    _ <- runGit repo [] ["config", "commit.gpgsign", "false"]
    pure ()

dateAt :: Int -> String
dateAt offset =
    "2020-01-01T00:"
        ++ pad (offset `div` 60)
        ++ ":"
        ++ pad (offset `mod` 60)
        ++ "Z"
  where
    pad value = if value < 10 then '0' : show value else show value

authorEnv :: String -> Int -> [(String, String)]
authorEnv author offset =
    [ ("GIT_AUTHOR_NAME", author)
    , ("GIT_AUTHOR_EMAIL", "test@example.invalid")
    , ("GIT_COMMITTER_NAME", author)
    , ("GIT_COMMITTER_EMAIL", "test@example.invalid")
    , ("GIT_AUTHOR_DATE", dateAt offset)
    , ("GIT_COMMITTER_DATE", dateAt offset)
    ]

commitAll :: FilePath -> String -> Int -> String -> IO Text
commitAll repo author offset subject = do
    _ <- runGit repo [] ["add", "-A"]
    _ <- runGit repo (authorEnv author offset) ["commit", "-q", "--allow-empty", "-m", subject]
    T.strip . T.pack <$> runGit repo [] ["rev-parse", "HEAD"]

mergeBranch :: FilePath -> String -> String -> Int -> IO Text
mergeBranch repo branch author offset = do
    _ <- runGit repo (authorEnv author offset) ["merge", "-q", "--no-ff", "-m", "merge " ++ branch, branch]
    T.strip . T.pack <$> runGit repo [] ["rev-parse", "HEAD"]

writeRepoFile :: FilePath -> FilePath -> String -> IO ()
writeRepoFile repo relative content = do
    let path = repo </> relative
    createDirectoryIfMissing True (takeDirectory path)
    writeFile path content

runGit :: FilePath -> [(String, String)] -> [String] -> IO String
runGit repo overrides arguments = do
    environment <- getEnvironment
    let overrideKeys = map fst overrides
        kept = filter (\(key, _) -> key `notElem` overrideKeys) environment
    (code, output, errors) <-
        readCreateProcessWithExitCode
            (proc "git" ("-C" : repo : arguments)){env = Just (overrides ++ kept)}
            ""
    case code of
        ExitSuccess -> pure output
        ExitFailure _ -> fail ("git " ++ unwords arguments ++ " failed: " ++ errors)

buildCache :: [(Text, [(Int, Maybe Text)])] -> StepEvaluations
buildCache = foldl add emptyStepEvaluations
  where
    add evaluations (commit, steps) =
        fst (recordEvaluation commit (Map.fromList (map entry steps)) evaluations)
    entry (stepId, path) =
        (stepId, CachedStep ("Step " <> T.pack (show stepId)) path Derived Nothing Nothing)

historyFor :: FilePath -> Text -> Int -> StepEvaluations -> IO ([Revision], Bool)
historyFor repo base stepId evaluations = do
    outcome <- historyAt repo base Nothing stepId evaluations
    case outcome of
        Left err -> fail ("historyAt failed: " ++ T.unpack err)
        Right result -> pure result

assertRow :: String -> Text -> [Text] -> Bool -> Revision -> IO ()
assertRow label commit changes current revision = do
    assertEqual (label ++ " commit") commit (revCommit revision)
    assertEqual (label ++ " changes") changes (revChanges revision)
    assertEqual (label ++ " current") current (revCurrent revision)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
    unless (expected == actual) $
        fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
