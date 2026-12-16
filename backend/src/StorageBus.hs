{-# LANGUAGE OverloadedStrings #-}

module StorageBus (
    StorageView (..),
    StorageCapacity (..),
    parseStorageCapacity,
    StorageBlocker (..),
    StorageRevision (..),
    RevisionBatch (..),
    RevisionRefusal (..),
    Invalidation (..),
    ColdRecheck (..),
    OffloadState (..),
    invalidate,
    takeInvalidation,
    headMoved,
    outputsBuilt,
    recheckCold,
    viewInputsChanged,
    trackPaths,
    trackedPathsSnapshot,
    awaitTrackedPathsChange,
    setColdWatchConnected,
    coldWatchConnected,
    coldStatusPathsToCheck,
    recordColdStatus,
    clearOffloadError,
    knownColdStatuses,
    knownColdDatasets,
    knownColdCapacity,
    beginOffload,
    recordOffloadProgress,
    endOffload,
    offloadStates,
    recordDeletionRefusals,
    clearDeletionRefusals,
    deletionRefusals,
    publishView,
    currentView,
    viewAndSubscribe,
    encodeView,
    StoragePatch (..),
    changedStorageRevisions,
    buildStoragePatch,
    encodeStoragePatch,
    encodeStorageUpdate,
    revisionMovable,
) where

import ColdProvider (ColdFile (..), ColdFileState (..), ColdStatus (..), OffloadProgress (..))
import Control.Concurrent.STM (STM, TChan, TVar, atomically, check, dupTChan, modifyTVar', newBroadcastTChanIO, newTVarIO, readTVar, readTVarIO, stateTVar, writeTChan, writeTVar)
import Control.Monad (join, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecode, encode, object, withObject, (.:), (.:?), (.!=), (.=))
import Data.Aeson.Types (Pair, Parser)
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import ReclaimWake (wakeReclaimer)
import System.IO.Unsafe (unsafePerformIO)

data StorageBlocker
    = StorageBlockerStep
        { blockerStep :: Int
        , blockerName :: Text
        , blockerState :: Text
        }
    | StorageBlockerError
        { blockerMessage :: Text
        }
    deriving (Eq, Show)

instance ToJSON StorageBlocker where
    toJSON blocker = case blocker of
        StorageBlockerStep step name state ->
            object
                [ "kind" .= ("step" :: Text)
                , "step" .= step
                , "name" .= name
                , "state" .= state
                ]
        StorageBlockerError message ->
            object
                [ "kind" .= ("error" :: Text)
                , "message" .= message
                ]

data StorageRevision = StorageRevision
    { revisionStep :: Int
    , revisionName :: Text
    , revisionCurrentName :: Maybe Text
    , revisionCurrent :: Bool
    , revisionKind :: Text
    , revisionCommit :: Text
    , revisionCommittedAt :: UTCTime
    , revisionLocal :: Integer
    , revisionCold :: Integer
    , revisionFrees :: Integer
    , revisionState :: Text
    , revisionDone :: Integer
    , revisionTotal :: Integer
    , revisionError :: Maybe Text
    , revisionBlocked :: Maybe StorageBlocker
    }
    deriving (Eq, Show)

instance ToJSON StorageRevision where
    toJSON revision =
        object
            [ "step" .= revisionStep revision
            , "name" .= revisionName revision
            , "currentName" .= revisionCurrentName revision
            , "current" .= revisionCurrent revision
            , "kind" .= revisionKind revision
            , "revision" .= revisionCommit revision
            , "committedAt" .= revisionCommittedAt revision
            , "local" .= revisionLocal revision
            , "cold" .= revisionCold revision
            , "frees" .= revisionFrees revision
            , "state" .= revisionState revision
            , "done" .= revisionDone revision
            , "total" .= revisionTotal revision
            , "error" .= revisionError revision
            , "blocked" .= revisionBlocked revision
            ]

revisionMovable :: StorageRevision -> Bool
revisionMovable revision = revisionState revision == "local"

data RevisionRefusal = RevisionRefusal
    { refusedCommit :: Text
    , refusedReason :: Text
    }
    deriving (Eq, Show)

instance ToJSON RevisionRefusal where
    toJSON refusal =
        object
            [ "revision" .= refusedCommit refusal
            , "message" .= refusedReason refusal
            ]

data RevisionBatch = RevisionBatch
    { batchApplied :: [Text]
    , batchRefused :: [RevisionRefusal]
    }
    deriving (Eq, Show)

instance ToJSON RevisionBatch where
    toJSON batch =
        object
            [ "applied" .= batchApplied batch
            , "refused" .= batchRefused batch
            ]

data StorageCapacity = StorageCapacity
    { capacityKind :: Text
    , capacityLabel :: Text
    , capacityTotalBytes :: Integer
    , capacityUsedBytes :: Maybe Integer
    , capacityAvailableBytes :: Integer
    }
    deriving (Eq, Show)

instance ToJSON StorageCapacity where
    toJSON capacity =
        object
            [ "kind" .= capacityKind capacity
            , "label" .= capacityLabel capacity
            , "totalBytes" .= capacityTotalBytes capacity
            , "usedBytes" .= maybe (max 0 (capacityTotalBytes capacity - capacityAvailableBytes capacity)) id (capacityUsedBytes capacity)
            , "availableBytes" .= capacityAvailableBytes capacity
            ]

instance FromJSON StorageCapacity where
    parseJSON = withObject "storage capacity" $ \fields -> do
        totalBytes <- fields .: "totalBytes"
        unless (totalBytes > 0) $ fail "totalBytes must be positive"
        kind <- fields .: "kind"
        unless (kind `elem` (["filesystem", "quota"] :: [Text])) $ fail "kind must be filesystem or quota"
        used <- fields .:? "usedBytes" :: Parser (Maybe Integer)
        available <- fields .:? "availableBytes" :: Parser (Maybe Integer)
        (usedBytes, availableBytes) <- case kind of
            "quota" -> case (used, available) of
                (Nothing, Nothing) -> pure (Nothing, totalBytes)
                (Just value, Nothing) ->
                    let usedValue = max 0 value
                     in pure (Just usedValue, max 0 (totalBytes - usedValue))
                _ -> fail "a quota reports only totalBytes and optionally usedBytes"
            _ -> case (used, available) of
                (Just value, Nothing) ->
                    let usedValue = max 0 value
                     in pure (Just usedValue, max 0 (totalBytes - usedValue))
                (Nothing, Just value) ->
                    let availableValue = max 0 (min totalBytes value)
                     in pure (Just (totalBytes - availableValue), availableValue)
                _ -> fail "a filesystem requires exactly one of usedBytes and availableBytes"
        label <- fields .:? "label" .!= (if kind == "filesystem" then "disk" else "quota")
        pure
            StorageCapacity
                { capacityKind = kind
                , capacityLabel = label
                , capacityTotalBytes = totalBytes
                , capacityUsedBytes = usedBytes
                , capacityAvailableBytes = availableBytes
                }

parseStorageCapacity :: LBS.ByteString -> Either String StorageCapacity
parseStorageCapacity = eitherDecode

data StorageView = StorageView
    { storageColdConfigured :: Bool
    , storageLocal :: Integer
    , storageCold :: Integer
    , storageCapacity :: Maybe StorageCapacity
    , storageColdCapacity :: Maybe StorageCapacity
    , storageScanning :: Bool
    , storageScanned :: Int
    , storageHistory :: Int
    , storageRevisionCount :: Int
    , storageRevisions :: [StorageRevision]
    , storageError :: Maybe Text
    , storageUpdatedAt :: UTCTime
    }
    deriving (Eq, Show)

instance ToJSON StorageView where
    toJSON = object . storageViewPairs

storageViewPairs :: StorageView -> [Pair]
storageViewPairs view =
    [ "coldConfigured" .= storageColdConfigured view
    , "local" .= storageLocal view
    , "cold" .= storageCold view
    , "capacity" .= storageCapacity view
    , "coldCapacity" .= storageColdCapacity view
    , "scanning" .= storageScanning view
    , "scanned" .= storageScanned view
    , "history" .= storageHistory view
    , "revisionCount" .= storageRevisionCount view
    , "revisions" .= storageRevisions view
    , "error" .= storageError view
    , "updatedAt" .= storageUpdatedAt view
    ]

data ColdRecheck = RecheckNone | RecheckPaths (Set Text)
    deriving (Eq, Show)

instance Semigroup ColdRecheck where
    RecheckNone <> other = other
    other <> RecheckNone = other
    RecheckPaths left <> RecheckPaths right = RecheckPaths (Set.union left right)

instance Monoid ColdRecheck where
    mempty = RecheckNone

data Invalidation = Invalidation
    { invalidHead :: Bool
    , invalidOutputs :: Bool
    , invalidCold :: ColdRecheck
    , invalidView :: Bool
    , invalidBroadcast :: Bool
    }
    deriving (Eq, Show)

instance Semigroup Invalidation where
    Invalidation headA outputsA coldA viewA broadcastA <> Invalidation headB outputsB coldB viewB broadcastB =
        Invalidation (headA || headB) (outputsA || outputsB) (coldA <> coldB) (viewA || viewB) (broadcastA || broadcastB)

instance Monoid Invalidation where
    mempty = Invalidation False False RecheckNone False False

data OffloadState = OffloadRunning OffloadProgress | OffloadFailed Text
    deriving (Eq, Show)

{-# NOINLINE pendingVar #-}
pendingVar :: TVar Invalidation
pendingVar = unsafePerformIO (newTVarIO mempty)

{-# NOINLINE trackedVar #-}
trackedVar :: TVar (Set Text)
trackedVar = unsafePerformIO (newTVarIO Set.empty)

{-# NOINLINE trackedVersionVar #-}
trackedVersionVar :: TVar Int
trackedVersionVar = unsafePerformIO (newTVarIO 0)

{-# NOINLINE coldWatchConnectedVar #-}
coldWatchConnectedVar :: TVar Bool
coldWatchConnectedVar = unsafePerformIO (newTVarIO False)

{-# NOINLINE coldVar #-}
coldVar :: TVar (Map Text (Maybe ColdStatus))
coldVar = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE coldDatasetsVar #-}
coldDatasetsVar :: TVar (Map Text Text)
coldDatasetsVar = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE coldCapacityVar #-}
coldCapacityVar :: TVar (Maybe StorageCapacity)
coldCapacityVar = unsafePerformIO (newTVarIO Nothing)

{-# NOINLINE offloadsVar #-}
offloadsVar :: TVar (Map Text OffloadState)
offloadsVar = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE deletionRefusalsVar #-}
deletionRefusalsVar :: TVar (Map Text Text)
deletionRefusalsVar = unsafePerformIO (newTVarIO Map.empty)

{-# NOINLINE viewVar #-}
viewVar :: TVar (Maybe StorageView)
viewVar = unsafePerformIO (newTVarIO Nothing)

{-# NOINLINE viewChan #-}
viewChan :: TChan StorageView
viewChan = unsafePerformIO newBroadcastTChanIO

invalidate :: Invalidation -> IO ()
invalidate = atomically . invalidateSTM

invalidateSTM :: Invalidation -> STM ()
invalidateSTM change = modifyTVar' pendingVar (<> change)

takeInvalidation :: STM Invalidation
takeInvalidation = stateTVar pendingVar (\pending -> (pending, mempty))

headMoved :: IO ()
headMoved = invalidate mempty{invalidHead = True}

outputsBuilt :: IO ()
outputsBuilt = invalidate mempty{invalidOutputs = True}

recheckCold :: Text -> IO ()
recheckCold path = invalidate mempty{invalidCold = RecheckPaths (Set.singleton path)}

viewInputsChanged :: IO ()
viewInputsChanged = invalidate mempty{invalidView = True}

trackPaths :: Set Text -> IO ()
trackPaths paths = atomically $ do
    previous <- readTVar trackedVar
    writeTVar trackedVar paths
    when (previous /= paths) $ modifyTVar' trackedVersionVar (+ 1)
    modifyTVar' coldVar (`Map.restrictKeys` paths)
    modifyTVar' coldDatasetsVar (`Map.restrictKeys` paths)

trackedPathsSnapshot :: IO (Set Text, Int)
trackedPathsSnapshot = atomically $ (,) <$> readTVar trackedVar <*> readTVar trackedVersionVar

awaitTrackedPathsChange :: Int -> IO (Set Text, Int)
awaitTrackedPathsChange version = atomically $ do
    current <- readTVar trackedVersionVar
    check (current /= version)
    (,) <$> readTVar trackedVar <*> pure current

setColdWatchConnected :: Bool -> IO ()
setColdWatchConnected connected = atomically $ do
    previous <- readTVar coldWatchConnectedVar
    writeTVar coldWatchConnectedVar connected
    when (previous /= connected) $ invalidateSTM mempty{invalidView = True}

coldWatchConnected :: IO Bool
coldWatchConnected = readTVarIO coldWatchConnectedVar

coldStatusPathsToCheck :: Bool -> Set Text -> Map Text (Maybe ColdStatus) -> ColdRecheck -> Set Text
coldStatusPathsToCheck watching tracked known invalidation =
    Set.unions [recheck, unchecked, unknownOnColdWork]
  where
    recheck = case invalidation of
        RecheckNone -> Set.empty
        RecheckPaths paths -> Set.intersection paths tracked
    unchecked = if watching then Set.empty else Set.difference tracked (Map.keysSet known)
    unknownOnColdWork = case invalidation of
        RecheckNone -> Set.empty
        RecheckPaths _ -> Set.intersection tracked (Map.keysSet (Map.filter isNothing known))
    isNothing Nothing = True
    isNothing (Just _) = False

recordColdStatus :: Text -> Maybe Text -> Maybe ColdStatus -> IO ()
recordColdStatus path dataset status = do
    transfersEnded <- atomically $ do
        tracked <- Set.member path <$> readTVar trackedVar
        known <- Map.lookup path <$> readTVar coldVar
        knownDataset <- Map.lookup path <$> readTVar coldDatasetsVar
        previousCapacity <- readTVar coldCapacityVar
        let changed = tracked && (known /= Just status || knownDataset /= dataset)
            nextCapacity = case status of
                Just cold
                    | Just available <- coldStatusAvailableBytes cold
                    , available >= 0 ->
                        Just
                            StorageCapacity
                                { capacityKind = "filesystem"
                                , capacityLabel = "cold storage"
                                , capacityTotalBytes = fromMaybe 0 (coldStatusCapacityBytes cold)
                                , capacityUsedBytes =
                                    case coldStatusCapacityBytes cold of
                                        Just total | total >= available -> Just (total - available)
                                        _ -> Nothing
                                , capacityAvailableBytes = available
                                }
                _ -> previousCapacity
            capacityChanged = nextCapacity /= previousCapacity
            alreadyCold = case status of
                Just cold -> any (not . isOffloadingState . coldFileState) (coldStatusFiles cold)
                Nothing -> False
        when capacityChanged $ writeTVar coldCapacityVar nextCapacity
        when changed $ do
            modifyTVar' coldVar (Map.insert path status)
            case dataset of
                Just value -> modifyTVar' coldDatasetsVar (Map.insert path value)
                Nothing -> modifyTVar' coldDatasetsVar (Map.delete path)
        clearedOffload <- if alreadyCold then clearOffloadFailedSTM path else pure False
        when (capacityChanged || clearedOffload || changed) $
            invalidateSTM mempty{invalidView = True}
        pure (hasTransfers (join known) && not (hasTransfers status))
    when transfersEnded wakeReclaimer
  where
    hasTransfers = maybe False (any (transferInProgress . coldFileState) . coldStatusFiles)

transferInProgress :: ColdFileState -> Bool
transferInProgress state = case state of
    Onloading _ _ -> True
    Offloading _ _ -> True
    _ -> False

isOffloadingState :: ColdFileState -> Bool
isOffloadingState state = case state of
    Offloading _ _ -> True
    _ -> False

clearOffloadFailedSTM :: Text -> STM Bool
clearOffloadFailedSTM path = do
    offloads <- readTVar offloadsVar
    case Map.lookup path offloads of
        Just (OffloadFailed _) -> do
            writeTVar offloadsVar (Map.delete path offloads)
            pure True
        _ -> pure False

clearOffloadError :: Text -> IO ()
clearOffloadError path = atomically $ do
    cleared <- clearOffloadFailedSTM path
    when cleared $ invalidateSTM mempty{invalidView = True}

knownColdStatuses :: IO (Map Text (Maybe ColdStatus))
knownColdStatuses = readTVarIO coldVar

knownColdDatasets :: IO (Map Text Text)
knownColdDatasets = readTVarIO coldDatasetsVar

knownColdCapacity :: IO (Maybe StorageCapacity)
knownColdCapacity = readTVarIO coldCapacityVar

beginOffload :: Text -> IO Bool
beginOffload path = atomically $ do
    offloads <- readTVar offloadsVar
    case Map.lookup path offloads of
        Just (OffloadRunning _) -> pure False
        _ -> do
            writeTVar offloadsVar (Map.insert path (OffloadRunning (OffloadProgress 0 0)) offloads)
            invalidateSTM mempty{invalidView = True}
            pure True

recordOffloadProgress :: Text -> OffloadProgress -> IO ()
recordOffloadProgress path progress = atomically $ do
    modifyTVar' offloadsVar (Map.insert path (OffloadRunning progress))
    invalidateSTM mempty{invalidView = True}

endOffload :: Text -> Either Text () -> IO ()
endOffload path outcome = do
    atomically $ do
        modifyTVar' offloadsVar (Map.alter (const (either (Just . OffloadFailed) (const Nothing) outcome)) path)
        invalidateSTM mempty{invalidCold = RecheckPaths (Set.singleton path)}
    wakeReclaimer

offloadStates :: IO (Map Text OffloadState)
offloadStates = readTVarIO offloadsVar

recordDeletionRefusals :: Map Text Text -> IO ()
recordDeletionRefusals refusals = unless (Map.null refusals) $ atomically $ do
    modifyTVar' deletionRefusalsVar (Map.union refusals)
    invalidateSTM mempty{invalidView = True}

clearDeletionRefusals :: Set Text -> IO ()
clearDeletionRefusals outputs = atomically $ do
    refusals <- readTVar deletionRefusalsVar
    let remaining = Map.withoutKeys refusals outputs
    when (Map.size remaining /= Map.size refusals) $ do
        writeTVar deletionRefusalsVar remaining
        invalidateSTM mempty{invalidView = True}

deletionRefusals :: IO (Map Text Text)
deletionRefusals = readTVarIO deletionRefusalsVar

publishView :: Bool -> StorageView -> IO ()
publishView broadcast view = atomically $ do
    previous <- readTVar viewVar
    let changed = fmap withoutTime previous /= Just (withoutTime view)
    writeTVar viewVar (Just view)
    when (broadcast || changed) (writeTChan viewChan view)
  where
    withoutTime snapshot = snapshot{storageUpdatedAt = storageUpdatedAt view}

currentView :: STM (Maybe StorageView)
currentView = readTVar viewVar

viewAndSubscribe :: IO (Maybe StorageView, TChan StorageView)
viewAndSubscribe = atomically $ (,) <$> readTVar viewVar <*> dupTChan viewChan

encodeView :: StorageView -> LBS.ByteString
encodeView = encode

data StoragePatch = StoragePatch
    { patchView :: StorageView
    , patchChanged :: [(Int, StorageRevision)]
    }
    deriving (Eq, Show)

changedStorageRevisions :: [StorageRevision] -> [StorageRevision] -> [(Int, StorageRevision)]
changedStorageRevisions previous revisions =
    [ (index, revision)
    | (index, previousRevision, revision) <- zip3 [0 ..] (map Just previous ++ repeat Nothing) revisions
    , previousRevision /= Just revision
    ]

buildStoragePatch :: StorageView -> StorageView -> StoragePatch
buildStoragePatch previous view =
    StoragePatch view (changedStorageRevisions (storageRevisions previous) (storageRevisions view))

encodeStoragePatch :: StoragePatch -> LBS.ByteString
encodeStoragePatch patch =
    encode $
        object $
            filter ((/= "revisions") . fst) (storageViewPairs view)
                ++ [ "length" .= length (storageRevisions view)
                   , "changed" .= changed
                   ]
  where
    view = patchView patch
    changed = map (\(index, revision) -> [toJSON index, toJSON revision]) (patchChanged patch)

encodeStorageUpdate :: Maybe StorageView -> StorageView -> (Text, LBS.ByteString)
encodeStorageUpdate previous view =
    case previous of
        Nothing -> fullEvent
        Just lastSent
            | 2 * length changed > length revisions -> fullEvent
            | otherwise -> ("storage-patch", encodeStoragePatch (StoragePatch view changed))
          where
            revisions = storageRevisions view
            changed = changedStorageRevisions (storageRevisions lastSent) revisions
  where
    fullEvent = ("storage", encodeView view)
