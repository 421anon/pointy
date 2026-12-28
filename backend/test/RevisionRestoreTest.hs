{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Config (loadConfig)
import Control.Monad (unless, when)
import Control.Monad.Except (runExceptT)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import EffectRunner (Runner (..), installRunner)
import Effects (AppM)
import Handlers.RevisionRestore (RestoreRequest (..), isCommitHash, restoreStepHandler, revisionDiffHandler)
import Interpreters.Production (runProduction)
import Processes (cliBytes)
import Servant.Server (ServerError (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive, removeFile)
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, proc, readCreateProcessWithExitCode)
import UserRepo (ensureUserRepo, userRepoPath)

oldBinaryBytes :: BS.ByteString
oldBinaryBytes = BS.pack [0, 1, 2, 255, 254, 0, 66]

newBinaryBytes :: BS.ByteString
newBinaryBytes = BS.pack [66, 0, 255, 1, 2, 3, 4, 5]

main :: IO ()
main = withSystemTempDirectory "revision-restore-test" $ \root -> do
    let home = root </> "home"
        gitconfig = root </> "gitconfig"
        configPath = root </> "config.json"
        work = root </> "work"
        origin = root </> "origin.git"
        outsideDir = root </> "outside"
        outsideFile = outsideDir </> "sentinel.txt"
        diffMarker = root </> "external-diff-called"
        evilScript = root </> "evil-diff.sh"
    createDirectoryIfMissing True home
    createDirectoryIfMissing True outsideDir
    writeFile outsideFile "outside sentinel\n"
    writeFile evilScript ("#!/bin/sh\ntouch \"" ++ diffMarker ++ "\"\nexit 0\n")
    callProcess "chmod" ["+x", evilScript]
    writeFile gitconfig $
        "[safe]\n\tdirectory = *\n"
            ++ "[diff]\n\texternal = " ++ evilScript ++ "\n"
            ++ "[diff \"evil\"]\n\ttextconv = " ++ evilScript ++ "\n"
    setEnv "HOME" home
    setEnv "GIT_CONFIG_GLOBAL" gitconfig
    setEnv "POINTY_CONFIG_PATH" configPath
    setEnv "NIX_REMOTE" ("local?root=" ++ root </> "store")
    setEnv "NIX_CONFIG" "experimental-features = nix-command flakes\nsubstituters =\n"

    (aCommit, bCommit) <- createFixture work outsideFile outsideDir
    callProcess "git" ["clone", "-q", "--bare", work, origin]
    writeConfig configPath origin
    config <- loadConfig configPath
    ensureUserRepo config
    userRepo <- userRepoPath
    createDirectoryIfMissing True (userRepo </> "info")
    writeFile (userRepo </> "info" </> "attributes") "steps/1.nix diff=evil\n"
    installRunner (Runner runProduction)

    testIsCommitHash
    testDiff aCommit bCommit diffMarker evilScript
    testRefusals origin userRepo aCommit bCommit
    cCommit <- testSuccessfulRestore origin userRepo outsideFile aCommit bCommit
    dCommit <- testRestoreMissingSource origin aCommit cCommit
    eCommit <- testRestoreSymlinkSource origin outsideDir aCommit dCommit
    _ <- expectFailureWith "stale base after restore" 409 "stale" (restoreStepHandler 1 (RestoreRequest aCommit bCommit))
    assertEqual "head unchanged after stale restore" eCommit =<< gitOut origin ["rev-parse", "main"]
    advanced <- gitOut origin ["-c", "user.email=test@example.invalid", "-c", "user.name=test", "commit-tree", "main^{tree}", "-p", T.unpack eCommit, "-m", "remote edit"]
    _ <- git origin ["update-ref", "refs/heads/main", T.unpack advanced]
    _ <- expectFailureStatus "refuse to rebase a restore over a remote edit" 409 (restoreStepHandler 6 (RestoreRequest bCommit eCommit))
    assertEqual "remote edit is not overwritten" advanced =<< gitOut origin ["rev-parse", "main"]
    assertEqual "failed restore is not left on the local branch" advanced =<< gitOut userRepo ["rev-parse", "main"]
    putStrLn "revision-restore: ok"

writeConfig :: FilePath -> FilePath -> IO ()
writeConfig path url =
    LBS.writeFile path $
        encode $
            object
                [ "user-repo"
                    .= object
                        [ "url" .= url
                        , "keyfile" .= ("/dev/null" :: String)
                        , "branch" .= ("main" :: Text)
                        ]
                ]

testIsCommitHash :: IO ()
testIsCommitHash = do
    assertTrue "accepts lowercase hex" (isCommitHash (T.replicate 40 "a"))
    assertTrue "accepts mixed-case hex" (isCommitHash (T.pack (take 40 (cycle "0123456789abcdefABCDEF"))))
    assertTrue "rejects short hash" (not (isCommitHash (T.replicate 39 "a")))
    assertTrue "rejects long hash" (not (isCommitHash (T.replicate 41 "a")))
    assertTrue "rejects non-hex character" (not (isCommitHash (T.replicate 39 "a" <> "g")))
    assertTrue "rejects whitespace" (not (isCommitHash (T.replicate 39 "a" <> " ")))

testDiff :: Text -> Text -> FilePath -> FilePath -> IO ()
testDiff aCommit bCommit diffMarker evilScript = do
    diff <- expectSuccess "scoped step diff" (revisionDiffHandler 1 aCommit bCommit)
    let diffText = T.unpack diff
    assertContains "diff includes step definition" "steps/1.nix" diffText
    assertContains "diff includes old source" "srcFiles/1/old.txt" diffText
    assertContains "diff includes binary marker" "Binary files" diffText
    assertContains "diff includes binary path" "srcFiles/1/data.bin" diffText
    assertContains "diff goes historical to base old line" "-  name = \"Old one\";" diffText
    assertContains "diff goes historical to base new line" "+  name = \"New one\";" diffText
    assertTrue "diff excludes project file" (not ("projects/0.nix" `isInfixOf` diffText))
    assertTrue "diff excludes other step" (not ("steps/2.nix" `isInfixOf` diffText))
    assertTrue "diff excludes other step source" (not ("srcFiles/2" `isInfixOf` diffText))
    assertTrue "diff excludes other source step" (not ("srcFiles/6" `isInfixOf` diffText))
    assertTrue "diff excludes sibling path prefix" (not ("srcFiles/10" `isInfixOf` diffText))
    assertTrue "diff excludes unrelated file" (not ("other.txt" `isInfixOf` diffText))
    assertTrue "diff does not follow symlink target" (not ("outside sentinel" `isInfixOf` diffText))
    assertContains "diff includes symlink path" "srcFiles/1/link" diffText

    emptyMissing <- expectSuccess "missing paths produce empty diff" (revisionDiffHandler 99 aCommit bCommit)
    assertEqual "missing paths yield empty diff" ("" :: Text) emptyMissing
    emptySame <- expectSuccess "same revision produces empty diff" (revisionDiffHandler 1 aCommit aCommit)
    assertEqual "same revision yields empty diff" ("" :: Text) emptySame
    missingSource <- expectSuccess "missing historical source directory still diffs" (revisionDiffHandler 6 aCommit bCommit)
    assertContains "diff includes newly added source file" "srcFiles/6/extra.txt" (T.unpack missingSource)

    _ <- expectFailureStatus "rejects non-hash revision" 400 (revisionDiffHandler 1 "HEAD" bCommit)
    _ <- expectFailureStatus "rejects option-like base" 400 (revisionDiffHandler 1 aCommit "--output=/tmp/pointy")
    _ <- expectFailureStatus "rejects unknown revision" 404 (revisionDiffHandler 1 (T.replicate 40 "f") bCommit)

    markerWasPresent <- doesFileExist diffMarker
    when markerWasPresent (removeFile diffMarker)
    setEnv "GIT_EXTERNAL_DIFF" evilScript
    _ <- expectSuccess "diff ignores environment external diff" (revisionDiffHandler 1 aCommit bCommit)
    unsetEnv "GIT_EXTERNAL_DIFF"
    called <- doesFileExist diffMarker
    assertTrue "external diff and textconv must not run" (not called)

testRefusals :: FilePath -> FilePath -> Text -> Text -> IO ()
testRefusals origin userRepo aCommit bCommit = do
    assertEqual "base starts at current commit" bCommit =<< gitOut origin ["rev-parse", "main"]
    _ <- expectFailureWith "stale base" 409 "stale" (restoreStepHandler 1 (RestoreRequest aCommit aCommit))
    assertEqual "head unchanged after stale base" bCommit =<< gitOut origin ["rev-parse", "main"]
    _ <- expectFailureWith "reviewed live step" 409 "Reviewed steps cannot be edited" (restoreStepHandler 2 (RestoreRequest aCommit bCommit))
    assertEqual "head unchanged after reviewed step" bCommit =<< gitOut origin ["rev-parse", "main"]
    _ <- expectFailureWith "missing live step" 409 "does not exist" (restoreStepHandler 4 (RestoreRequest aCommit bCommit))
    assertEqual "head unchanged after missing live step" bCommit =<< gitOut origin ["rev-parse", "main"]
    _ <- expectFailureWith "missing historical step" 409 "selected revision" (restoreStepHandler 3 (RestoreRequest aCommit bCommit))
    assertEqual "head unchanged after missing historical step" bCommit =<< gitOut origin ["rev-parse", "main"]
    _ <- expectFailureWith "unchanged revision" 409 "already has" (restoreStepHandler 1 (RestoreRequest bCommit bCommit))

    tree <- gitOut userRepo ["rev-parse", "HEAD^{tree}"]
    dangling <- gitOut userRepo ["-c", "user.email=test@example.invalid", "-c", "user.name=test", "commit-tree", T.unpack tree, "-m", "dangling"]
    _ <- expectFailureWith "unreachable revision" 409 "not reachable" (restoreStepHandler 1 (RestoreRequest dangling bCommit))
    assertEqual "head unchanged after unreachable revision" bCommit =<< gitOut origin ["rev-parse", "main"]

    _ <- expectFailureWith "invalid historical step" 409 "does not evaluate" (restoreStepHandler 5 (RestoreRequest aCommit bCommit))
    assertEqual "head unchanged after invalid step" bCommit =<< gitOut origin ["rev-parse", "main"]

    blob <- gitOut origin ["rev-parse", T.unpack aCommit ++ ":steps/1.nix"]
    _ <- expectFailureWith "non-commit revision" 409 "not in the user repository" (restoreStepHandler 1 (RestoreRequest blob bCommit))
    _ <- expectFailureStatus "malformed restore commit" 400 (restoreStepHandler 1 (RestoreRequest "HEAD" bCommit))
    _ <- expectFailureStatus "malformed restore base" 400 (restoreStepHandler 1 (RestoreRequest aCommit "not-a-hash"))
    _ <- expectFailureStatus "negative step id" 400 (restoreStepHandler (-1) (RestoreRequest aCommit bCommit))
    assertEqual "head unchanged after malformed requests" bCommit =<< gitOut origin ["rev-parse", "main"]

testSuccessfulRestore :: FilePath -> FilePath -> FilePath -> Text -> Text -> IO Text
testSuccessfulRestore origin userRepo outsideFile aCommit bCommit = do
    let showAt commit path = gitOut origin ["show", T.unpack commit ++ ":" ++ path]
    bProject <- showAt bCommit "projects/0.nix"
    bStep2 <- showAt bCommit "steps/2.nix"
    bSource2 <- showAt bCommit "srcFiles/2/untouched.txt"
    bOther <- showAt bCommit "other.txt"

    _ <- expectSuccess "restore definition and source tree" (restoreStepHandler 1 (RestoreRequest aCommit bCommit))
    cCommit <- gitOut origin ["rev-parse", "main"]
    assertTrue "restore creates a new commit" (cCommit /= bCommit)
    assertEqual "restore commit is based on the base" bCommit =<< gitOut origin ["rev-parse", T.unpack cCommit ++ "^"]
    assertEqual "local branch follows the restore commit" cCommit =<< gitOut userRepo ["rev-parse", "main"]

    restoredStep <- showAt cCommit "steps/1.nix"
    assertContains "restored definition has old name" "Old one" (T.unpack restoredStep)
    assertTrue "restored definition drops new name" (not ("New one" `T.isInfixOf` restoredStep))
    assertTrue "restored definition drops review revision" (not ("reviewedRevision" `T.isInfixOf` restoredStep))
    assertTrue "restored definition drops reviewed by" (not ("reviewedBy" `T.isInfixOf` restoredStep))
    assertTrue "restored definition drops review comments" (not ("reviewComments" `T.isInfixOf` restoredStep))
    assertTrue "restored definition drops old comment text" (not ("old comment" `T.isInfixOf` restoredStep))

    let expectedSources =
            sort
                [ "srcFiles/1/data.bin"
                , "srcFiles/1/link"
                , "srcFiles/1/nested/old.txt"
                , "srcFiles/1/old.txt"
                , "srcFiles/1/run.sh"
                ]
    actualSources <- map T.unpack . T.lines <$> gitOut origin ["ls-tree", "-r", "--name-only", T.unpack cCommit, "--", "srcFiles/1"]
    assertEqual "restored source tree matches historical files" expectedSources (sort actualSources)
    assertEqual "old source restored" "old plain" =<< showAt cCommit "srcFiles/1/old.txt"
    assertEqual "nested source restored" "old nested" =<< showAt cCommit "srcFiles/1/nested/old.txt"
    assertEqual "script content restored" "#!/bin/sh\necho old" =<< showAt cCommit "srcFiles/1/run.sh"
    modeLine <- gitOut origin ["ls-tree", T.unpack cCommit, "--", "srcFiles/1/run.sh"]
    assertTrue "executable mode restored" ("100755 " `isPrefixOf` T.unpack modeLine)
    restoredBinary <- gitBytes origin ["show", T.unpack cCommit ++ ":srcFiles/1/data.bin"]
    assertEqual "binary source restored" oldBinaryBytes restoredBinary
    linkTarget <- showAt cCommit "srcFiles/1/link"
    assertEqual "symlink target restored" (T.pack outsideFile) linkTarget
    outsideContent <- readFile outsideFile
    assertEqual "outside symlink target untouched" "outside sentinel\n" outsideContent
    newFileExists <- gitExists origin ["cat-file", "-e", T.unpack cCommit ++ ":srcFiles/1/new.txt"]
    assertTrue "newly introduced source removed" (not newFileExists)
    nestedNewExists <- gitExists origin ["cat-file", "-e", T.unpack cCommit ++ ":srcFiles/1/nested/new.txt"]
    assertTrue "newly introduced nested source removed" (not nestedNewExists)

    assertEqual "project file untouched" bProject =<< showAt cCommit "projects/0.nix"
    assertEqual "other step untouched" bStep2 =<< showAt cCommit "steps/2.nix"
    assertEqual "other source untouched" bSource2 =<< showAt cCommit "srcFiles/2/untouched.txt"
    assertEqual "other file untouched" bOther =<< showAt cCommit "other.txt"
    pure cCommit

testRestoreMissingSource :: FilePath -> Text -> Text -> IO Text
testRestoreMissingSource origin aCommit baseCommit = do
    _ <- expectSuccess "restore when historical source directory is absent" (restoreStepHandler 6 (RestoreRequest aCommit baseCommit))
    newHead <- gitOut origin ["rev-parse", "main"]
    assertTrue "missing source restore creates a commit" (newHead /= baseCommit)
    assertEqual "missing source restore parent" baseCommit =<< gitOut origin ["rev-parse", T.unpack newHead ++ "^"]
    gone <- gitExists origin ["cat-file", "-e", T.unpack newHead ++ ":srcFiles/6/extra.txt"]
    assertTrue "current source removed when historical has none" (not gone)
    remaining <- gitOut origin ["ls-tree", "-r", "--name-only", T.unpack newHead, "--", "srcFiles/6"]
    assertEqual "no source tree remains" ("" :: Text) remaining
    project <- gitOut origin ["show", T.unpack newHead ++ ":projects/0.nix"]
    baseProject <- gitOut origin ["show", T.unpack baseCommit ++ ":projects/0.nix"]
    assertEqual "project file not rolled back by source removal" baseProject project
    pure newHead

testRestoreSymlinkSource :: FilePath -> FilePath -> Text -> Text -> IO Text
testRestoreSymlinkSource origin outsideDir aCommit baseCommit = do
    _ <- expectSuccess "restore over symlinked source path" (restoreStepHandler 10 (RestoreRequest aCommit baseCommit))
    newHead <- gitOut origin ["rev-parse", "main"]
    assertTrue "symlink source restore creates a commit" (newHead /= baseCommit)
    assertEqual "symlink source restore parent" baseCommit =<< gitOut origin ["rev-parse", T.unpack newHead ++ "^"]
    assertEqual "historical source file restored" "real ten" =<< gitOut origin ["show", T.unpack newHead ++ ":srcFiles/10/real.txt"]
    treeLine <- gitOut origin ["ls-tree", T.unpack newHead, "--", "srcFiles/10"]
    assertTrue "historical source is a directory" ("040000 tree" `isPrefixOf` T.unpack treeLine)
    outsideRealExists <- doesFileExist (outsideDir </> "real.txt")
    assertTrue "restore does not write through the old symlink" (not outsideRealExists)
    sentinel <- readFile (outsideDir </> "sentinel.txt")
    assertEqual "outside directory untouched" "outside sentinel\n" sentinel
    pure newHead

createFixture :: FilePath -> FilePath -> FilePath -> IO (Text, Text)
createFixture work outsideFile outsideDir = do
    createDirectoryIfMissing True work
    _ <- git work ["init", "-q", "-b", "main"]
    _ <- git work ["config", "user.email", "test@example.invalid"]
    _ <- git work ["config", "user.name", "test"]
    let fakeReviewA = replicate 40 '1'
        fakeReviewB = replicate 40 '2'
    writeFileAt (work </> "flake.nix") fixtureFlake
    writeFileAt (work </> "projects" </> "0.nix") projectA
    writeFileAt (work </> "steps" </> "1.nix") (stepOneA fakeReviewA)
    writeFileAt (work </> "steps" </> "2.nix") (simpleStep "Two old" "two old")
    writeFileAt (work </> "steps" </> "4.nix") (simpleStep "Four" "four")
    writeFileAt (work </> "steps" </> "5.nix") "{\n  name = \"Invalid old\";\n  args.message = \"bad\";\n}\n"
    writeFileAt (work </> "steps" </> "6.nix") (simpleStep "Six" "six")
    writeFileAt (work </> "steps" </> "10.nix") (simpleStep "Ten" "ten")
    writeFileAt (work </> "srcFiles" </> "1" </> "old.txt") "old plain\n"
    writeFileAt (work </> "srcFiles" </> "1" </> "nested" </> "old.txt") "old nested\n"
    let runScript = work </> "srcFiles" </> "1" </> "run.sh"
    writeFileAt runScript "#!/bin/sh\necho old\n"
    callProcess "chmod" ["+x", runScript]
    BS.writeFile (work </> "srcFiles" </> "1" </> "data.bin") oldBinaryBytes
    callProcess "ln" ["-s", outsideFile, work </> "srcFiles" </> "1" </> "link"]
    writeFileAt (work </> "srcFiles" </> "2" </> "untouched.txt") "two\n"
    writeFileAt (work </> "srcFiles" </> "10" </> "real.txt") "real ten\n"
    writeFileAt (work </> "other.txt") "other old\n"
    writeFileAt (work </> ".gitattributes") "steps/1.nix diff=evil\nsrcFiles/1/* diff=evil\n"
    _ <- git work ["add", "-A"]
    _ <- git work ["commit", "-q", "-m", "historical"]
    aCommit <- gitOut work ["rev-parse", "HEAD"]

    writeFileAt (work </> "steps" </> "1.nix") (simpleStep "New one" "new")
    writeFileAt (work </> "steps" </> "2.nix") (stepTwoB fakeReviewB)
    writeFileAt (work </> "steps" </> "3.nix") (simpleStep "Three" "three")
    removeFile (work </> "steps" </> "4.nix")
    writeFileAt (work </> "steps" </> "5.nix") (simpleStep "Five" "five")
    removeFile (work </> "srcFiles" </> "1" </> "old.txt")
    removeFile (work </> "srcFiles" </> "1" </> "nested" </> "old.txt")
    writeFileAt (work </> "srcFiles" </> "1" </> "nested" </> "new.txt") "new nested\n"
    writeFileAt (work </> "srcFiles" </> "1" </> "new.txt") "introduced\n"
    writeFileAt runScript "#!/bin/sh\necho new\n"
    callProcess "chmod" ["644", runScript]
    BS.writeFile (work </> "srcFiles" </> "1" </> "data.bin") newBinaryBytes
    removeFile (work </> "srcFiles" </> "1" </> "link")
    callProcess "ln" ["-s", outsideDir </> "absent-target", work </> "srcFiles" </> "1" </> "link"]
    writeFileAt (work </> "srcFiles" </> "6" </> "extra.txt") "introduced source six\n"
    removeDirectoryRecursive (work </> "srcFiles" </> "10")
    callProcess "ln" ["-s", outsideDir, work </> "srcFiles" </> "10"]
    writeFileAt (work </> "projects" </> "0.nix") projectB
    writeFileAt (work </> "other.txt") "other new\n"
    _ <- git work ["add", "-A"]
    _ <- git work ["commit", "-q", "-m", "current"]
    bCommit <- gitOut work ["rev-parse", "HEAD"]
    pure (aCommit, bCommit)

simpleStep :: String -> String -> String
simpleStep name message =
    unlines
        [ "{"
        , "  type = \"hello\";"
        , "  name = \"" ++ name ++ "\";"
        , "  args.message = \"" ++ message ++ "\";"
        , "}"
        ]

stepOneA :: String -> String
stepOneA fakeReview =
    unlines
        [ "{"
        , "  type = \"hello\";"
        , "  name = \"Old one\";"
        , "  args.message = \"old\";"
        , "  reviewedRevision = \"" ++ fakeReview ++ "\";"
        , "  reviewedBy = \"Old Reviewer\";"
        , "  reviewComments = \"old comment\";"
        , "}"
        ]

stepTwoB :: String -> String
stepTwoB fakeReview =
    unlines
        [ "{"
        , "  type = \"hello\";"
        , "  name = \"Two\";"
        , "  args.message = \"two\";"
        , "  reviewedRevision = \"" ++ fakeReview ++ "\";"
        , "  reviewedBy = \"Reviewer\";"
        , "  reviewComments = \"locked\";"
        , "}"
        ]

projectA :: String
projectA =
    unlines
        [ "{"
        , "  name = \"Home old\";"
        , "  templates = [ ];"
        , "  children = ["
        , "    { step = { id = 1; hidden = false; sortKey = 0; }; }"
        , "  ];"
        , "}"
        ]

projectB :: String
projectB =
    unlines
        [ "{"
        , "  name = \"Home current\";"
        , "  templates = [ ];"
        , "  children = ["
        , "    { step = { id = 1; hidden = false; sortKey = 0; }; }"
        , "    { step = { id = 2; hidden = false; sortKey = 1; }; }"
        , "    { step = { id = 3; hidden = false; sortKey = 2; }; }"
        , "  ];"
        , "}"
        ]

fixtureFlake :: String
fixtureFlake =
    unlines
        [ "{"
        , "  outputs = { self }: {"
        , "    pointy = {"
        , "      schemaVersion = 0;"
        , "      steps = builtins.listToAttrs (map (file: let"
        , "        name = builtins.substring 0 (builtins.stringLength file - 4) file;"
        , "      in {"
        , "        inherit name;"
        , "        value = {"
        , "          def = let definition = import (./steps + \"/${file}\"); in if definition ? type then definition else throw \"step ${name} is invalid\";"
        , "        };"
        , "      }) (builtins.filter (file: builtins.match \"[0-9]+\\\\.nix\" file != null) (builtins.attrNames (builtins.readDir ./steps))));"
        , "      projects = {"
        , "        \"0\" = { id = 0; children = [ ]; };"
        , "      };"
        , "    };"
        , "  };"
        , "}"
        ]

writeFileAt :: FilePath -> String -> IO ()
writeFileAt path content = do
    createDirectoryIfMissing True (takeDirectory path)
    writeFile path content

git :: FilePath -> [String] -> IO String
git directory arguments = do
    (exitCode, out, err) <- readCreateProcessWithExitCode (proc "git" ("-C" : directory : arguments)) ""
    case exitCode of
        ExitSuccess -> pure out
        ExitFailure _ -> fail ("git " ++ unwords arguments ++ " failed: " ++ err)

gitOut :: FilePath -> [String] -> IO Text
gitOut directory arguments = T.strip . T.pack <$> git directory arguments

gitExists :: FilePath -> [String] -> IO Bool
gitExists directory arguments = do
    (exitCode, _, _) <- readCreateProcessWithExitCode (proc "git" ("-C" : directory : arguments)) ""
    pure (exitCode == ExitSuccess)

gitBytes :: FilePath -> [String] -> IO BS.ByteString
gitBytes directory arguments = do
    (exitCode, out, err) <- cliBytes "git" ("-C" : directory : arguments)
    case exitCode of
        ExitSuccess -> pure out
        ExitFailure _ -> fail ("git " ++ unwords arguments ++ " failed: " ++ T.unpack (TE.decodeUtf8Lenient err))

runHandler :: AppM a -> IO (Either ServerError a)
runHandler action = runProduction (runExceptT action)

expectSuccess :: String -> AppM a -> IO a
expectSuccess label action = do
    result <- runHandler action
    case result of
        Right value -> pure value
        Left err -> fail (label ++ ": unexpected HTTP " ++ show (errHTTPCode err) ++ ": " ++ errorBody err)

expectFailureStatus :: String -> Int -> AppM a -> IO ServerError
expectFailureStatus label code action = do
    result <- runHandler action
    case result of
        Right _ -> fail (label ++ ": expected HTTP " ++ show code ++ ", got success")
        Left err -> do
            assertEqual (label ++ " status") code (errHTTPCode err)
            pure err

expectFailureWith :: String -> Int -> String -> AppM a -> IO ServerError
expectFailureWith label code needle action = do
    err <- expectFailureStatus label code action
    assertTrue (label ++ ": expected error body to mention " ++ show needle ++ ", got " ++ show (errorBody err)) (needle `isInfixOf` errorBody err)
    pure err

errorBody :: ServerError -> String
errorBody = T.unpack . TE.decodeUtf8Lenient . LBS.toStrict . errBody

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
    unless (actual == expected) $
        fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

assertTrue :: String -> Bool -> IO ()
assertTrue label condition = unless condition (fail label)

assertContains :: String -> String -> String -> IO ()
assertContains label needle haystack =
    assertTrue (label ++ ": expected " ++ show needle ++ " in " ++ show (take 2000 haystack)) (needle `isInfixOf` haystack)
