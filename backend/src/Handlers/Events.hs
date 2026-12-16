{-# LANGUAGE OverloadedStrings #-}

module Handlers.Events (eventsHandler, eventsStream) where

import qualified Bus
import qualified ClusterBus
import ClusterStatusReport (encodeSnapshot)
import Control.Concurrent.STM (newTVarIO, orElse, readTChan, readTVar, writeTVar)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Effects (AppM)
import qualified IngestBus
import qualified Servant.Types.SourceT as S
import Sse (SseResponse, broadcastLoop, sseEvent, sseResponse)
import qualified StorageBus

eventsHandler :: Maybe Int -> AppM SseResponse
eventsHandler storagePatch = liftIO (sseResponse <$> eventsStream (storagePatch == Just 1))

eventsStream :: Bool -> IO (S.StepT IO BS.ByteString)
eventsStream storagePatches = do
    stepStatuses <- Bus.subscribe
    (cluster, clusterUpdates) <- ClusterBus.snapshotAndSubscribe
    (ingestJobs, ingestUpdates) <- IngestBus.snapshotAndSubscribe
    (storage, storageUpdates) <- StorageBus.viewAndSubscribe
    lastStorage <- newTVarIO storage
    let nextEvent =
            (stepStatusEvent <$> readTChan stepStatuses)
                `orElse` (clusterStatusEvent <$> readTChan clusterUpdates)
                `orElse` (ingestJobsEvent <$> readTChan ingestUpdates)
                `orElse` (readTChan storageUpdates >>= storageUpdateEvent lastStorage)
    pure $
        foldr
            (S.Yield . uncurry sseEvent)
            (S.Effect (broadcastLoop nextEvent))
            ([clusterStatusEvent cluster, ingestJobsEvent ingestJobs] ++ map storageEvent (maybe [] pure storage))
  where
    stepStatusEvent snapshot = ("step-status", Bus.encoded snapshot)
    clusterStatusEvent snapshot = ("cluster-status", encodeSnapshot snapshot)
    ingestJobsEvent jobs = ("ingest-jobs", IngestBus.encodeJobs jobs)
    storageEvent view = StorageBus.encodeStorageUpdate Nothing view
    storageUpdateEvent lastStorage view = do
        previous <- readTVar lastStorage
        writeTVar lastStorage (Just view)
        pure (StorageBus.encodeStorageUpdate (if storagePatches then previous else Nothing) view)
