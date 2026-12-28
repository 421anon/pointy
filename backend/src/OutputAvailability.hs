{-# LANGUAGE OverloadedStrings #-}

module OutputAvailability (outputAvailability, pathInfoChunks) where

import BuildLog (validPaths)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Effectful (Eff, IOE, liftIO, (:>))
import Effects (ColdStorage, Nix, coldStorageConfigured)
import Handlers.Cold (coldStatusFor, mapColdProvider)
import qualified Released
import StorageBus (OffloadState (..), coldWatchConnected, knownColdStatuses, offloadStates)
import StorageHistory (ColdSummary (..), summarizeCold)

pathInfoChunks :: [a] -> [[a]]
pathInfoChunks [] = []
pathInfoChunks paths = chunk : pathInfoChunks rest
  where
    (chunk, rest) = splitAt 200 paths

outputAvailability :: (Nix :> es, ColdStorage :> es, IOE :> es) => Set Text -> Eff es (Map Text Text)
outputAvailability paths = Map.unions <$> mapM check (pathInfoChunks (Set.toAscList paths))
  where
    check batch = do
        validity <- validPaths (map T.unpack batch)
        case validity of
            Nothing -> do
                released <- liftIO Released.releasedPaths
                pure $ Map.fromList [(path, if Set.member (T.unpack path) released then "unavailable" else "unknown") | path <- batch]
            Just valid -> do
                let present = Set.map T.pack valid
                states <- coldAvailability (Set.toList present)
                pure $ Map.fromList [(path, Map.findWithDefault "unavailable" path states) | path <- batch]

coldAvailability :: (ColdStorage :> es, IOE :> es) => [Text] -> Eff es (Map Text Text)
coldAvailability [] = pure Map.empty
coldAvailability paths = do
    configured <- coldStorageConfigured
    if not configured
        then pure $ Map.fromList [(path, "available") | path <- paths]
        else do
            watching <- liftIO coldWatchConnected
            known <- if watching then liftIO knownColdStatuses else pure Map.empty
            offloads <- liftIO offloadStates
            let check path = case Map.lookup path offloads of
                    Just (OffloadRunning _) -> pure (path, "freezing")
                    _ -> do
                        status <- case Map.lookup path known of
                            Just (Just value) -> pure (Just value)
                            _ -> either (const Nothing) Just <$> coldStatusFor path
                        pure (path, label (coldSummaryState (summarizeCold 0 status)))
            Map.fromList <$> mapColdProvider check paths
  where
    label "local" = "available"
    label "offloading" = "freezing"
    label "onloading" = "rewarming"
    label state = state
