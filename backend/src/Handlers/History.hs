{-# LANGUAGE OverloadedStrings #-}

module Handlers.History (HistoryView, HistoryEntry, stepHistoryHandler) where

import Control.Monad (unless)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (ToJSON (..), object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Effects (AppM)
import Handlers.RevisionRestore (isCommitHash)
import OutputAvailability (outputAvailability)
import RevisionIndex (readEvaluations)
import Servant (ServerError (..), err400, err500)
import SingleFlightCache (SingleFlightCache, cachedSuccess, newSingleFlightCache)
import StepEvaluations (CachedStep (..), evaluatedCommitCount, kindLabel, stepAtCommit)
import StepHistory (Revision (..), historyAt)
import System.IO.Unsafe (unsafePerformIO)
import UserRepo (ReadRepoContext (..), commitContextEff, withReadRepoTransaction)

data HistoryView = HistoryView Text Bool [HistoryEntry]

data HistoryEntry = HistoryEntry Revision (Maybe CachedStep) Text (Maybe Bool)

instance ToJSON HistoryView where
    toJSON (HistoryView base scanning entries) =
        object ["head" .= base, "scanning" .= scanning, "revisions" .= entries]

instance ToJSON HistoryEntry where
    toJSON (HistoryEntry revision step availability sameOutput) =
        object
            [ "commit" .= revCommit revision
            , "author" .= revAuthor revision
            , "committedAt" .= revTime revision
            , "subject" .= revSubject revision
            , "changes" .= revChanges revision
            , "current" .= revCurrent revision
            , "viewing" .= revViewing revision
            , "name" .= (cachedStepName <$> step)
            , "kind" .= (kindLabel . cachedStepKind <$> step)
            , "availability" .= availability
            , "sameOutput" .= sameOutput
            ]

{-# NOINLINE timelines #-}
timelines :: SingleFlightCache (FilePath, Text, Maybe Text, Int, Int) ([Revision], Bool)
timelines = unsafePerformIO (newSingleFlightCache 16)

stepHistoryHandler :: Int -> Maybe Text -> AppM HistoryView
stepHistoryHandler stepId pinned = do
    unless (stepId >= 0) $ throwError err400{errBody = "Step id must not be negative."}
    unless (maybe True isCommitHash pinned) $ throwError err400{errBody = "Use a full Git commit hash."}
    result <- lift $ withReadRepoTransaction $ \headContext -> do
        let repo = readRepoPath headContext
        viewed <- traverse (fmap (T.pack . readCommitHash) . commitContextEff repo) pinned
        pure (repo, T.pack (readCommitHash headContext), viewed)
    (repo, base, viewed) <- either (failed . T.pack) pure result
    evaluations <- liftIO readEvaluations
    let key = (repo, base, viewed, stepId, evaluatedCommitCount evaluations)
    history <- liftIO $ cachedSuccess timelines key (historyAt repo base viewed stepId evaluations)
    (revisions, scanning) <- either failed pure history
    let at commit = stepAtCommit commit stepId evaluations
        baseOutput = at base >>= cachedStepPath
        steps = [(r, if "deleted" `elem` revChanges r then Nothing else at (revCommit r)) | r <- revisions]
        output = (>>= cachedStepPath) . snd
    availability <- lift $ outputAvailability (Set.fromList (mapMaybe output steps))
    let entry row@(revision, step) =
            let path = output row
                state = maybe "unknown" (\p -> Map.findWithDefault "unknown" p availability) path
                same = (==) <$> path <*> baseOutput
             in HistoryEntry revision step state same
    pure (HistoryView base scanning (map entry steps))
  where
    failed :: Text -> AppM a
    failed message = throwError err500{errBody = LBS.fromStrict (TE.encodeUtf8 message)}
