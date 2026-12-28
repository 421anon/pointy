{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Handlers.RevisionRestore (
    RestoreRequest (..),
    revisionDiffHandler,
    restoreStepHandler,
    isCommitHash,
) where

import Certificates (withWriteRepoTransaction)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT, liftEither, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), Object, Value (..), eitherDecodeStrict', withObject, (.:))
import Data.Char (isHexDigit)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Effectful (Eff, IOE, (:>))
import Effects (AppM, Eval)
import Handlers.Statuses (forkBroadcastStatusForStepProjectsAtHead, forkWarmStepCertificate)
import Handlers.StepReview (ensureStepsUnreviewed, setReview)
import Processes (cliBytes)
import Servant (NoContent (..), ServerError (..), err400, err404, err409, err500)
import StepHistory (stepFiles)
import System.Exit (ExitCode (..))
import UserRepo (
    ReadRepoContext (..),
    WriteRepoContext (..),
    commitRepoChanges,
    pushRepoChangesAt,
    runNixEvalJsonInRepo,
    snapshotWriteRepo,
    withReadRepoTransaction,
    writeRepoHeadContext,
 )

data RestoreRequest = RestoreRequest
    { restoreCommit :: Text
    , restoreBase :: Text
    }
    deriving (Eq, Show)

instance FromJSON RestoreRequest where
    parseJSON = withObject "RestoreRequest" $ \fields ->
        RestoreRequest <$> fields .: "commit" <*> fields .: "base"

isCommitHash :: Text -> Bool
isCommitHash text = T.length text == 40 && T.all isHexDigit text

gitCommand :: FilePath -> [String] -> IO (ExitCode, ByteString, ByteString)
gitCommand path args = cliBytes "git" (["--no-pager", "-C", path] ++ args)

isCommitAt :: FilePath -> Text -> IO Bool
isCommitAt path commit = do
    (code, out, _) <- gitCommand path ["rev-parse", "--verify", "--end-of-options", T.unpack commit ++ "^{commit}"]
    pure $ case code of
        ExitSuccess -> T.strip (TE.decodeUtf8Lenient out) == commit
        ExitFailure _ -> False

git :: (IOE :> es) => FilePath -> [String] -> ExceptT String (Eff es) ByteString
git path args = do
    (code, out, err) <- liftIO $ gitCommand path args
    unless (code == ExitSuccess) $ throwError (T.unpack (TE.decodeUtf8Lenient err))
    pure out

restoreFiles :: (IOE :> es) => FilePath -> Int -> Text -> Text -> ExceptT String (Eff es) ()
restoreFiles path stepId revision base = do
    let (file, sources) = stepFiles stepId
        inspect commit missing = do
            listing <- git path ["ls-tree", "--format=%(objectmode) %(path)", T.unpack commit, "--", file, sources]
            let entries = [ (name, mode) | [mode, name] <- map words (lines (T.unpack (TE.decodeUtf8Lenient listing))) ]
            case lookup file entries of
                Nothing -> throwError missing
                Just mode -> unless (mode `elem` ["100644", "100755"]) $ throwError "Invalid step file."
            pure (lookup sources entries)
    current <- inspect base ("Step " ++ show stepId ++ " does not exist.")
    historical <- inspect revision ("Step " ++ show stepId ++ " does not exist at the selected revision.")
    unless (historical `elem` [Nothing, Just "040000"]) $ throwError "Invalid historical source directory."
    let files = file : [sources | current /= Nothing || historical /= Nothing]
    _ <- git path ["checkout", "--detach", "--quiet", T.unpack base]
    void $ git path (["restore", "--source=" ++ T.unpack revision, "--staged", "--worktree", "--"] ++ files)

diffOutput :: FilePath -> Int -> Text -> Text -> IO (Either String Text)
diffOutput repoPath stepId revision base = do
    let (file, sources) = stepFiles stepId
        args =
            [ "diff"
            , "--no-ext-diff"
            , "--no-textconv"
            , "--no-color"
            , "--no-renames"
            , "--no-relative"
            , "--end-of-options"
            , T.unpack revision
            , T.unpack base
            , "--"
            ]
                ++ [file, sources]
    (code, out, err) <- gitCommand repoPath args
    pure $ case code of
        ExitSuccess -> Right (TE.decodeUtf8Lenient out)
        ExitFailure _ -> Left (T.unpack (TE.decodeUtf8Lenient err))

validateRestoredStep :: (Eval :> es, IOE :> es) => WriteRepoContext -> Int -> ExceptT String (Eff es) Object
validateRestoredStep ctx stepId = do
    snapshot <- liftEither =<< lift (snapshotWriteRepo ctx)
    output <-
        withExceptT (("The restored step " ++ show stepId ++ " does not evaluate: ") ++) $
            runNixEvalJsonInRepo snapshot ("#pointy.steps." ++ show stepId ++ ".def")
    value <- liftEither $ either (Left . ("Failed to parse the restored step: " ++)) Right (eitherDecodeStrict' output :: Either String Value)
    case value of
        Object fields -> pure fields
        _ -> throwError ("The restored step " ++ show stepId ++ " is not an attribute set.")

validateRefs :: Int -> Text -> Text -> AppM (Text, Text)
validateRefs sid revision base
    | sid < 0 = failWith err400 "Step id must not be negative."
    | not (isCommitHash revision && isCommitHash base) = failWith err400 "Use full Git commit hashes."
    | otherwise = pure (T.toLower revision, T.toLower base)

failWith :: ServerError -> Text -> AppM a
failWith status message = throwError status{errBody = TLE.encodeUtf8 (TL.fromStrict message)}

revisionDiffHandler :: Int -> Text -> Text -> AppM Text
revisionDiffHandler stepId revision base = do
    (from, to) <- validateRefs stepId revision base
    repo <- lift (withReadRepoTransaction (pure . readRepoPath)) >>= either (failWith err500 . T.pack) pure
    let requireCommit sha = do
            valid <- liftIO $ isCommitAt repo sha
            unless valid $ failWith err404 ("Commit " <> sha <> " is not in the user repository.")
    requireCommit from
    requireCommit to
    liftIO (diffOutput repo stepId from to) >>= either (failWith err500 . T.pack) pure

restoreStepHandler :: Int -> RestoreRequest -> AppM NoContent
restoreStepHandler stepId request = do
    (revision, base) <- validateRefs stepId (restoreCommit request) (restoreBase request)
    result <- lift $ withWriteRepoTransaction $ \ctx@(WriteRepoContext path) -> do
        headCtx <- liftEither =<< lift (writeRepoHeadContext ctx)
        unless (base == T.pack (readCommitHash headCtx)) $
            throwError "The history base is stale. Refresh history and try again."
        valid <- liftIO $ isCommitAt path revision
        unless valid $ throwError ("Commit " ++ T.unpack revision ++ " is not in the user repository.")
        (code, _, err) <- liftIO $ gitCommand path ["merge-base", "--is-ancestor", T.unpack revision, T.unpack base]
        case code of
            ExitSuccess -> pure ()
            ExitFailure 1 -> throwError "This revision is not reachable from the current branch."
            ExitFailure _ -> throwError (T.unpack (TE.decodeUtf8Lenient err))
        restoreFiles path stepId revision base
        ensureStepsUnreviewed headCtx [stepId]
        fields <- validateRestoredStep ctx stepId
        when (any (`KeyMap.member` fields) ["reviewedRevision", "reviewedBy", "reviewComments"]) $ do
            setReview ctx stepId Nothing
            void (validateRestoredStep ctx stepId)
        committed <- commitRepoChanges ctx ("Restore step " ++ show stepId ++ " from " ++ T.unpack (T.take 7 revision))
        case committed of
            Nothing -> throwError "The step already has this definition and these source files."
            Just sha -> do
                pushRepoChangesAt ctx base
                liftIO $ forkWarmStepCertificate stepId (T.pack sha)
    either (failWith err409 . T.pack) pure result
    liftIO $ forkBroadcastStatusForStepProjectsAtHead stepId
    pure NoContent
