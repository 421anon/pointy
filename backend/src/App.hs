{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

module App (serveApp, runServer, runServerWithDrain, server, stripBackendPrefix) where

import Agent.Runner (awaitRunnersDrain, beginDrainingRunners)
import Api (API)

import Effectful (Eff)
import Effects (AppEffects, AppM, toHandler)
import qualified EffectRunner
import EffectRunner (installRunner)
import Handlers.Agent (applyChangesHandler, archiveSessionHandler, autoApplyHandler, compactSessionHandler, createSessionHandler, discardSessionHandler, getSessionHandler, listSessionsHandler, postTurnHandler, purgeSessionHandler, renameSessionHandler, steerTurnHandler, stopTurnHandler, turnImageHandler, turnLogStreamHandler, turnShownImageHandler, usageHandler)
import Handlers.ArtifactRdf (artifactRdfHandler)
import Handlers.Autocomplete (autocompleteHandler)
import Handlers.Cold (coldStatusHandler, onloadHandler)
import Handlers.Settings (saveSettingsHandler, settingsHandler)
import Handlers.TokenAuth (tokenAuthHandler, tokenLoginHandler, tokenLogoutHandler, tokenSessionHandler)
import Handlers.CommitHash (getCommitHashHandler)
import Handlers.Events (eventsHandler)
import Handlers.Presets (getPresetsHandler)
import Handlers.History (stepHistoryHandler)
import Handlers.RevisionRestore (restoreStepHandler, revisionDiffHandler)
import Handlers.ProjectReads (projectRollupHandler)
import Handlers.Projects (batchProjectOpsHandler, getProjectsHandler, patchProjectHandler, postProjectHandler)
import Handlers.RunStep (runStepHandler, stepLogHandler, stopStepHandler)
import Handlers.StepInputs (coldInputsHandler, coldInputsOnloadHandler)
import Handlers.Scratch (scratchListHandler, scratchRootHandler, scratchWrapHandler)
import Handlers.SrcFiles (createSrcFileHandler, deleteSrcFileHandler, downloadSrcFilesHandler, getUserRepoInfoHandler, listSrcFilesHandler, saveSrcFileHandler, seekSrcFilesHandler, srcRawHandler)
import Handlers.ProjectStatus (projectStatusHandler)
import Handlers.StepConfig (getStepConfigHandler)
import Handlers.StepReview (getProjectReviewHandler, removeReviewHandler, reviewDiffHandler, reviewStepHandler, stepComparisonHandler)
import Handlers.StepSearch (stepSearchHandler, stepSearchInfoHandler)
import Handlers.ChatSearch (chatSearchHandler)
import Handlers.Steps (noticesHandler, patchStepHandler, postStepHandler)
import Control.Concurrent (forkIO)
import Control.Monad (void)
import Handlers.Storage (deleteRevisionHandler, deleteRevisionsHandler, offloadHandler, offloadRevisionsHandler, offloadStepHandler, onloadRevisionHandler, onloadStepHandler, runStorageCenter, storageHandler)
import Handlers.Store (stepArtifactStatusHandler, stepBundleHandler, stepDownloadHandler, stepExtrasHandler, stepListHandler, stepRawHandler, stepSeekHandler)
import Handlers.Upload (uploadHandler)
import IngestBus (awaitIngestsDrain, beginDrainingIngests)
import Data.Aeson ((.=))
import qualified Data.ByteString.Char8 as BC
import Data.String (fromString)
import GHC.Clock (getMonotonicTimeNSec)
import Logging (logEvent)
import Network.HTTP.Types (statusCode)
import Network.Wai (Application, Middleware, Request, pathInfo, rawPathInfo, rawQueryString, requestMethod, responseStatus)
import Network.Wai.Handler.Warp (Settings, defaultSettings, runSettings, setBeforeMainLoop, setGracefulShutdownTimeout, setHost, setInstallShutdownHandler, setPort)
import Network.Wai.Middleware.Cors (CorsResourcePolicy (..), cors, simpleCorsResourcePolicy)

import Control.Monad.Except (mapExceptT)
import Control.Monad.IO.Class (liftIO)
import Servant (Context (..), Handler (..), Proxy (..), ServerT, hoistServer, serveWithContext, (:<|>) (..))
import Network.Wai.Parse (setMaxRequestNumFiles)
import Servant.Multipart (MultipartOptions, Tmp, TmpBackendOptions (..), backendOptions, defaultMultipartOptions, generalOptions)
import Storage (uploadStagingRoot)
import System.Posix.Signals (installHandler, sigTERM)
import qualified System.Posix.Signals as Signals
import System.Timeout (timeout)

server :: ServerT API AppM
server =
    liftHandler getCommitHashHandler
        :<|> getUserRepoInfoHandler
        :<|> stepListHandler
        :<|> coldStatusHandler
        :<|> onloadHandler
        :<|> stepDownloadHandler
        :<|> stepSeekHandler
        :<|> stepRawHandler
        :<|> stepBundleHandler
        :<|> stepExtrasHandler
        :<|> stepArtifactStatusHandler
        :<|> listSrcFilesHandler
        :<|> downloadSrcFilesHandler
        :<|> seekSrcFilesHandler
        :<|> srcRawHandler
        :<|> saveSrcFileHandler
        :<|> createSrcFileHandler
        :<|> deleteSrcFileHandler
        :<|> getProjectsHandler
        :<|> projectRollupHandler
        :<|> postProjectHandler
        :<|> patchProjectHandler
        :<|> batchProjectOpsHandler
        :<|> eventsHandler
        :<|> projectStatusHandler
        :<|> getStepConfigHandler
        :<|> getPresetsHandler
        :<|> autocompleteHandler
        :<|> patchStepHandler
        :<|> postStepHandler
        :<|> getProjectReviewHandler
        :<|> stepComparisonHandler
        :<|> reviewStepHandler
        :<|> removeReviewHandler
        :<|> reviewDiffHandler
        :<|> noticesHandler
        :<|> runStepHandler
        :<|> stopStepHandler
        :<|> stepLogHandler
        :<|> (stepHistoryHandler :<|> revisionDiffHandler :<|> restoreStepHandler)
        :<|> coldInputsHandler
        :<|> coldInputsOnloadHandler
        :<|> uploadHandler
        :<|> scratchRootHandler
        :<|> scratchListHandler
        :<|> scratchWrapHandler
        :<|> liftHandler createSessionHandler
        :<|> liftHandler listSessionsHandler
        :<|> (\sessionId -> liftHandler (getSessionHandler sessionId))
        :<|> (\request -> liftHandler (postTurnHandler request))
        :<|> (\request -> liftHandler (stopTurnHandler request))
        :<|> (\request -> liftHandler (steerTurnHandler request))
        :<|> (\request -> liftHandler (compactSessionHandler request))
        :<|> (\turnId lastEventId offset -> liftHandler (turnLogStreamHandler turnId lastEventId offset))
        :<|> turnImageHandler
        :<|> turnShownImageHandler
        :<|> (\request -> liftHandler (applyChangesHandler request))
        :<|> (\request -> liftHandler (autoApplyHandler request))
        :<|> (\request -> liftHandler (discardSessionHandler request))
        :<|> (\request -> liftHandler (archiveSessionHandler request))
        :<|> (\request -> liftHandler (renameSessionHandler request))
        :<|> (\request -> liftHandler (purgeSessionHandler request))
        :<|> liftHandler usageHandler
        :<|> chatSearchHandler
        :<|> (\cookies -> liftHandler (tokenAuthHandler cookies))
        :<|> (\cookies -> liftHandler (tokenSessionHandler cookies))
        :<|> (liftHandler settingsHandler :<|> liftHandler . saveSettingsHandler)
        :<|> (\form -> liftHandler (tokenLoginHandler form))
        :<|> liftHandler tokenLogoutHandler
        :<|> (stepSearchInfoHandler :<|> (\commit request -> stepSearchHandler commit request))
        :<|> artifactRdfHandler
        :<|> storageHandler
        :<|> offloadHandler
        :<|> offloadStepHandler
        :<|> offloadRevisionsHandler
        :<|> onloadStepHandler
        :<|> onloadRevisionHandler
        :<|> deleteRevisionHandler
        :<|> deleteRevisionsHandler

corsPolicy :: Request -> Maybe CorsResourcePolicy
corsPolicy req = case pathInfo req of
    ("agent" : _) ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type", "Last-Event-ID"]
                , corsMethods = ["GET", "POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["events"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type", "Last-Event-ID"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Just (["http://localhost:3000"], True)
                }
    ["src-files"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "POST", "PUT", "DELETE", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["user-repo-info"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["src-files", "raw"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["src-files", "download"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["step-files"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["step-files", "download"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["step-files", "cold"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["step-files", "onload"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ("step-files" : _) ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["projects"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "POST", "PATCH", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["commit-hash"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["step-config"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["presets"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["autocomplete"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ("step" : _) ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["POST", "PATCH", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["run-step"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["stop-step"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["step-log"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ["upload"] ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    ("scratch" : _) ->
        Just $
            simpleCorsResourcePolicy
                { corsRequestHeaders = ["Content-Type"]
                , corsMethods = ["GET", "POST", "OPTIONS"]
                , corsOrigins = Nothing
                }
    _ -> Nothing

multipartOptions :: MultipartOptions Tmp
multipartOptions =
    let opts = defaultMultipartOptions (Proxy :: Proxy Tmp)
        parserOpts = setMaxRequestNumFiles 1000 (generalOptions opts)
        backendOpts = backendOptions opts
     in opts{generalOptions = parserOpts, backendOptions = backendOpts{getTmpDir = uploadStagingRoot}}

stripBackendPrefix :: Application -> Application
stripBackendPrefix application request respond =
    case pathInfo request of
        ("backend" : rest) -> application request{pathInfo = rest} respond
        _ -> application request respond

liftHandler :: Handler a -> AppM a
liftHandler (Handler action) = mapExceptT liftIO action

serveApp :: (forall x. Eff AppEffects x -> IO x) -> (Application -> Application) -> Application
serveApp runEffects middleware =
    middleware $
        requestLogging $
            cors corsPolicy $
                serveWithContext
                    (Proxy :: Proxy API)
                    (multipartOptions :. EmptyContext)
                    (hoistServer (Proxy :: Proxy API) (toHandler runEffects) server)

requestLogging :: Middleware
requestLogging application request respond = do
    let method = BC.unpack (requestMethod request)
        path = BC.unpack (rawPathInfo request)
        query = BC.unpack (rawQueryString request)
    logEvent
        "http.request"
        [ "method" .= method
        , "path" .= path
        , "query" .= query
        ]
    started <- getMonotonicTimeNSec
    application request $ \response -> do
        finished <- getMonotonicTimeNSec
        logEvent
            "http.response"
            [ "method" .= method
            , "path" .= path
            , "query" .= query
            , "status" .= statusCode (responseStatus response)
            , "duration_ms" .= ((finished - started) `div` 1000000)
            ]
        respond response

runServer :: (forall x. Eff AppEffects x -> IO x) -> (Application -> Application) -> String -> Int -> IO () -> IO ()
runServer = runServerWithSettings id

runServerWithDrain :: (forall x. Eff AppEffects x -> IO x) -> (Application -> Application) -> String -> Int -> IO () -> IO ()
runServerWithDrain = runServerWithSettings (setInstallShutdownHandler installDrainShutdown)

runServerWithSettings :: (Settings -> Settings) -> (forall x. Eff AppEffects x -> IO x) -> (Application -> Application) -> String -> Int -> IO () -> IO ()
runServerWithSettings adjustShutdown runEffects middleware host port warm = do
    installRunner (EffectRunner.Runner runEffects)
    _ <- forkIO runStorageCenter
    runSettings (adjustShutdown (baseSettings host port warm)) (serveApp runEffects middleware)

baseSettings :: String -> Int -> IO () -> Settings
baseSettings host port warm =
    setHost (fromString host) $
        setPort port $
            setBeforeMainLoop warm $
                setGracefulShutdownTimeout (Just gracefulShutdownSeconds) defaultSettings

installDrainShutdown :: IO () -> IO ()
installDrainShutdown closeSocket = do
    _ <- installHandler sigTERM (Signals.Catch (drainThenClose closeSocket)) Nothing
    return ()

drainThenClose :: IO () -> IO ()
drainThenClose closeSocket = do
    beginDrainingRunners
    beginDrainingIngests
    void $ timeout drainTimeoutMicros (awaitRunnersDrain >> awaitIngestsDrain)
    closeSocket

drainTimeoutMicros :: Int
drainTimeoutMicros = 270 * 1000000

gracefulShutdownSeconds :: Int
gracefulShutdownSeconds = 5
