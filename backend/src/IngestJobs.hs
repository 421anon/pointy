{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module IngestJobs (
    IngestRequest (..),
    discardDirectory,
    ingestRefusalError,
    startIngestJob,
    updateStepNixFile,
) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..))
import qualified Data.Text as T
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import EffectRunner (runAppEffects)
import Effectful (Eff, IOE, liftIO, (:>))
import qualified Effectful.Exception as Effectful
import Effects (AppEffects, Eval, ingestDirectory, releaseDeletedStorePaths, rootStorePath, settleUpload, storePathRooted, storeReleaseConfigured)
import ProjectFiles (rewriteNixFile, stepFilePath)
import Handlers.Storage (withStorageMutationLockEff)
import Handlers.StepReview (ensureStepsUnreviewed)
import Ingest (IngestResult (..), storeRefName)
import qualified IngestBus
import Certificates (withWriteRepoTransaction)
import System.Directory (removeDirectoryRecursive)
import System.IO.Error (catchIOError)
import Servant (ServerError, err409, err503, errBody)
import UserRepo (WriteRepoContext (..), commitRepoChanges, pushRepoChanges, snapshotWriteRepo)

data IngestRequest = IngestRequest
    { ingestRequestStepId :: Int
    , ingestRequestDirectory :: FilePath
    , ingestRequestPath :: Maybe Text
    , ingestRequestMessage :: String
    , ingestRequestStaging :: Maybe FilePath
    }

startIngestJob :: IngestRequest -> IO (Either IngestBus.IngestRefusal Int)
startIngestJob request = do
    reserved <- IngestBus.reserveJob (ingestRequestStepId request) (sourceName request) (ingestRequestPath request)
    case reserved of
        Left refusal -> pure (Left refusal)
        Right ident -> do
            void $ forkIO (runJob ident request)
            pure (Right ident)

ingestRefusalError :: IngestBus.IngestRefusal -> ServerError
ingestRefusalError IngestBus.IngestAlreadyRunning = err409{errBody = "An ingest job is already running for this step."}
ingestRefusalError IngestBus.IngestDraining = err503{errBody = "The server is restarting. Try again in a few minutes."}

sourceName :: IngestRequest -> Text
sourceName request = maybe "upload" (const "scratch") (ingestRequestPath request)

data IngestFailure = IngestFailure
    { ingestFailureMessage :: String
    , ingestFailureResult :: Maybe IngestResult
    }

runJob :: Int -> IngestRequest -> IO ()
runJob ident request = do
    outcome <- try (runAppEffects (ingest ident request))
    case outcome of
        Left (err :: SomeException) -> failJob Nothing (show err)
        Right (Left failure) -> failJob (ingestFailureResult failure) (ingestFailureMessage failure)
        Right (Right result) -> do
            when (not (ingestReferencesSource result)) (discardStaging request)
            IngestBus.recordSuccess ident (ingestNarHash result)
  where
    failJob ingested message = do
        when (maybe True (not . ingestReferencesSource) ingested) (discardStaging request)
        IngestBus.recordFailure ident (T.pack message)

ingest :: Int -> IngestRequest -> Eff AppEffects (Either IngestFailure IngestResult)
ingest ident request = do
    result <- ingestDirectory (ingestRequestDirectory request) storeRefName (IngestBus.recordProgress ident)
    case result of
        Left message -> pure (Left (IngestFailure message Nothing))
        Right ingested -> do
            landed <- liftIO (newIORef False)
            written <-
                withStorageMutationLockEff $ do
                    outcome <-
                        Effectful.try $
                            withWriteRepoTransaction $ \context -> do
                                snapshot <- ExceptT $ snapshotWriteRepo context
                                ensureStepsUnreviewed snapshot [ingestRequestStepId request]
                                updateStepNixFile context (ingestRequestStepId request) (ingestNarHash ingested)
                                _ <- commitRepoChanges context (ingestRequestMessage request)
                                liftIO (writeIORef landed True)
                                pushRepoChanges context
                    committedLocally <- liftIO (readIORef landed)
                    settleIngested committedLocally (ingestStorePath ingested)
                    pure outcome
            pure $ case written of
                Left (err :: SomeException) -> Left (IngestFailure (displayException err) (Just ingested))
                Right (Left message) -> Left (IngestFailure message (Just ingested))
                Right (Right ()) -> Right ingested

settleIngested :: Bool -> FilePath -> Eff AppEffects ()
settleIngested committedLocally path = do
    releaseConfigured <- storeReleaseConfigured
    when releaseConfigured $
        if committedLocally
            then do
                rooted <- rootStorePath path
                case rooted of
                    Left message -> liftIO $ putStrLn ("Could not register a GC root for " ++ path ++ ": " ++ message)
                    Right () -> settleUpload (T.pack path)
            else do
                settleUpload (T.pack path)
                rooted <- liftIO (storePathRooted path)
                unless rooted $ releaseDeletedStorePaths [T.pack path]

discardStaging :: IngestRequest -> IO ()
discardStaging request = case ingestRequestStaging request of
    Nothing -> pure ()
    Just directory -> discardDirectory directory

discardDirectory :: FilePath -> IO ()
discardDirectory directory = removeDirectoryRecursive directory `catchIOError` \_ -> pure ()

updateStepNixFile :: (Eval :> es, IOE :> es) => WriteRepoContext -> Int -> Text -> ExceptT String (Eff es) ()
updateStepNixFile ctx@(WriteRepoContext worktreePath) stepId hash =
    rewriteNixFile ctx (stepFilePath worktreePath stepId) $
        "orig // { args = orig.args // { uploaded = (orig.args.uploaded or {}) // { hash = \"" <> hash <> "\"; }; }; }"
