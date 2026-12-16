{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Bus (broadcastSnapshot)
import Certificates (ProjectDef (..), decodeProjectDefinitions)
import Control.Monad (foldM, unless, void)
import Data.Aeson (FromJSON, Value (..), eitherDecode, toJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Handlers.Events (eventsStream)
import Handlers.Statuses (projectContainsStep)
import IngestBus (reserveJob)
import Servant.Types.SourceT (StepT (..))
import StorageBus (StorageBlocker (..), StorageCapacity (..), StoragePatch (..), StorageRevision (..), StorageView (..), buildStoragePatch, changedStorageRevisions, encodeStoragePatch, encodeStorageUpdate, encodeView, publishView)
import System.Timeout (timeout)

main :: IO ()
main = do
    projects <- either fail pure (eitherDecode projectsJson >>= decodeProjectDefinitions)
    assertEqual
        "step updates reach every project listing the step, hidden or not, and no project listing a project with the step's id"
        [1, 2]
        [projectDefId p | p <- Map.elems projects, projectContainsStep 7 p]

    early <- pure <$> eventsStream False
    (clusterOnConnect, afterCluster) <- nextEvent "cluster status on connect" early
    assertBool "a connection opens with the cluster status" ("event: cluster-status" `BS.isInfixOf` clusterOnConnect)
    (ingestOnConnect, afterIngest) <- nextEvent "ingest jobs on connect" afterCluster
    assertBool "a connection then sends the ingest jobs" ("event: ingest-jobs" `BS.isInfixOf` ingestOnConnect)
    silent <- timeout 1000000 (pullStep afterIngest)
    assertEqual "no event without a change" Nothing (void silent)

    void (reserveJob 7 "scratch" (Just "reads"))
    (ingestUpdate, afterIngestUpdate) <- nextEvent "ingest job update" afterIngest
    assertBool "a started ingest job reaches an open connection" ("event: ingest-jobs" `BS.isInfixOf` ingestUpdate && "\"stepId\":7" `BS.isInfixOf` ingestUpdate)

    broadcastSnapshot 1 "abc123" (Map.singleton 1 "/nix/store/abc-certificate") (Map.singleton 1 ("success", Nothing))
    (statusUpdate, _) <- nextEvent "step status update" afterIngestUpdate
    assertBool "a step status reaches the same connection" ("event: step-status" `BS.isInfixOf` statusUpdate && "\"projectId\":1" `BS.isInfixOf` statusUpdate)
    assertBool "a step status carries the certificate clients compare across commits" ("\"certificate\":\"/nix/store/abc-certificate\"" `BS.isInfixOf` statusUpdate)

    broadcastSnapshot 2 "def456" Map.empty (Map.singleton 2 ("running", Nothing))
    late <- pure <$> eventsStream False
    (_, lateAfterCluster) <- nextEvent "cluster status on a later connect" late
    (lateIngest, lateAfterIngest) <- nextEvent "ingest jobs on a later connect" lateAfterCluster
    assertBool "a later connection receives the running ingest job" ("\"stepId\":7" `BS.isInfixOf` lateIngest)
    (firstReplay, afterFirstReplay) <- nextEvent "first replayed step status" lateAfterIngest
    assertBool "a later connection replays the first step status" ("event: step-status" `BS.isInfixOf` firstReplay && "\"projectId\":1" `BS.isInfixOf` firstReplay)
    (secondReplay, _) <- nextEvent "second replayed step status" afterFirstReplay
    assertBool "a later connection replays step statuses in order" ("\"projectId\":2" `BS.isInfixOf` secondReplay)

    storagePatchUnitTests
    storageStreamTests

projectsJson :: LBS.ByteString
projectsJson =
    mconcat
        [ "{"
        , "\"1\":{\"id\":1,\"children\":[{\"step\":{\"id\":7,\"hidden\":true,\"sortKey\":null,\"def\":{\"id\":7}}}]},"
        , "\"2\":{\"id\":2,\"children\":[{\"project\":{\"id\":1,\"hidden\":false,\"sortKey\":null}},{\"step\":{\"id\":7,\"hidden\":false,\"sortKey\":null,\"def\":{\"id\":7}}}]},"
        , "\"3\":{\"id\":3,\"children\":[{\"step\":{\"id\":8,\"hidden\":false,\"sortKey\":null,\"def\":{\"id\":8}}},{\"project\":{\"id\":7,\"hidden\":false,\"sortKey\":null}}]}"
        , "}"
        ]

nextEvent :: String -> IO (StepT IO BS.ByteString) -> IO (BS.ByteString, IO (StepT IO BS.ByteString))
nextEvent label stream = do
    pulled <- timeout 2000000 (pullStep stream)
    case pulled of
        Nothing -> fail (label ++ " did not arrive")
        Just Nothing -> fail ("stream ended before " ++ label)
        Just (Just event) -> pure event

pullStep :: IO (StepT IO BS.ByteString) -> IO (Maybe (BS.ByteString, IO (StepT IO BS.ByteString)))
pullStep mstep = do
    step <- mstep
    case step of
        Yield bs rest -> pure (Just (bs, pure rest))
        Skip rest -> pullStep (pure rest)
        Effect m -> pullStep m
        Stop -> pure Nothing
        Error e -> fail ("stream error: " ++ show e)

assertBool :: String -> Bool -> IO ()
assertBool label ok = unless ok (fail label)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
    | actual == expected = pure ()
    | otherwise = fail $ label ++ ": expected " ++ show expected ++ ", got " ++ show actual

storagePatchUnitTests :: IO ()
storagePatchUnitTests = do
    let a = sampleRevision 1
        b = sampleRevision 2
        c = sampleRevision 3
        d = sampleRevision 4
        e = sampleRevision 5
        f = sampleRevision 6
        g = sampleRevision 7
        h = sampleRevision 8
        x = sampleRevision 9
        y = sampleRevision 10
        z = sampleRevision 11
        unitCases =
            [ ("growth keeps the shared prefix", sampleView [a, b, c, d, e], updatedView (sampleView [a, b, c, d, e, f]), [(5, f)])
            , ("dense growth sends a full view", sampleView [a], updatedView (sampleView [a, b, c]), [(1, b), (2, c)])
            , ("shrink truncates the tail", sampleView [a, b, c, d], updatedView (sampleView [a, b, c]), [])
            , ("shrink with an interior change", sampleView [a, b, c, d], updatedView (sampleView [a, x, c]), [(1, x)])
            , ("dense shrink sends a full view", sampleView [a, b, c, d, e], updatedView (sampleView [x, y]), [(0, x), (1, y)])
            , ("reorder within the patch threshold", sampleView [a, b, c, d, e, f, g, h], updatedView (sampleView [a, c, b, d, e, f, g, h]), [(1, c), (2, b)])
            , ("full reorder sends a full view", sampleView [a, b, c, d, e], updatedView (sampleView [e, d, c, b, a]), [(0, e), (1, d), (3, b), (4, a)])
            , ("identical revisions carry changed top-level fields", sampleView [a, b, c], updatedView (sampleView [a, b, c]), [])
            , ("empty lists produce an empty patch", sampleView [], updatedView (sampleView []), [])
            , ("empty old list sends a full view", sampleView [], updatedView (sampleView [a]), [(0, a)])
            , ("new empty list truncates by patch", sampleView [a], updatedView (sampleView []), [])
            , ("half of four changed stays a patch", sampleView [a, b, c, d], updatedView (sampleView [x, y, c, d]), [(0, x), (1, y)])
            , ("more than half of four changed sends a full view", sampleView [a, b, c, d], updatedView (sampleView [x, y, z, d]), [(0, x), (1, y), (2, z)])
            , ("one of three changed stays a patch", sampleView [a, b, c], updatedView (sampleView [x, b, c]), [(0, x)])
            , ("two of three changed sends a full view", sampleView [a, b, c], updatedView (sampleView [x, y, c]), [(0, x), (1, y)])
            , ("the only revision changing sends a full view", sampleView [a], updatedView (sampleView [x]), [(0, x)])
            , ("half of six changed stays a patch", sampleView [a, b, c, d, e], updatedView (sampleView [a, b, c, x, f, g]), [(3, x), (4, f), (5, g)])
            , ("two of four extending from a shorter old list stays a patch", sampleView [a, b], updatedView (sampleView [a, b, c, d]), [(2, c), (3, d)])
            , ("one revised and one appended of four stays a patch", sampleView [a, b, c, d], updatedView (sampleView [a, x, c, d, e]), [(1, x), (4, e)])
            , ("revisions ignore metadata-only top-level changes", sampleView [a, b, c], (sampleView [a, b, c]){storageUpdatedAt = sampleTime 1767399999}, [])
            ]
    mapM_ (\(label, previous, view, expectedChanged) -> checkStorageUpdate label previous view expectedChanged) unitCases
    let freshView = updatedView (sampleView [a, b, c])
        (freshEvent, freshPayload) = encodeStorageUpdate Nothing freshView
    assertEqual "first storage event is full" "storage" freshEvent
    freshJson <- decodeJson "first storage payload" freshPayload
    assertEqual "first storage payload matches the view" (toJSON freshView) freshJson
    randomStoragePatchChecks 200 (Rng 20261216)

storageStreamTests :: IO ()
storageStreamTests = do
    let a = sampleRevision 1
        b = sampleRevision 2
        c = sampleRevision 3
        d = sampleRevision 4
        x = sampleRevision 9
        y = sampleRevision 10
        z = sampleRevision 11
        w = sampleRevision 12
        initial = updatedView (sampleView [a, b, c, d])
        patched =
            (sampleView [a, x, c, d])
                { storageUpdatedAt = sampleTime 1767400001
                , storageLocal = 123456
                }
        dense = updatedView (sampleView [y, z, w, d])
        finalPatch =
            (sampleView [y, z, w, d])
                { storageUpdatedAt = sampleTime 1767400004
                , storageLocal = storageLocal dense + 3
                , storageError = Just "metadata-only change"
                }
    publishView True initial
    stream <- pure <$> eventsStream True
    (storageOnConnect, afterStorage) <- nextStorageEvent "storage view on connect" stream
    assertBool "a storage connection opens with the full storage view" ("event: storage\n" `BS.isInfixOf` storageOnConnect)
    connectJson <- decodeJson "storage on connect payload" (ssePayload storageOnConnect)
    initialJson <- decodeJson "encoded initial storage view" (encodeView initial)
    assertEqual "storage on connect carries the full initial view" initialJson connectJson

    publishView False patched
    (patchedEvent, afterPatched) <- nextStorageEvent "storage patch update" afterStorage
    assertBool "a small storage change streams as a patch" ("event: storage-patch\n" `BS.isInfixOf` patchedEvent)
    patchedJson <- decodeJson "storage patch payload" (ssePayload patchedEvent)
    patchedViewJson <- decodeJson "encoded patched view" (encodeView patched)
    appliedPatch <- either fail pure (applyStoragePatch initialJson patchedJson)
    assertEqual "a streamed patch applies to the previous streamed view" patchedViewJson appliedPatch

    publishView False dense
    (denseEvent, afterDense) <- nextStorageEvent "dense storage update" afterPatched
    assertBool "a dense storage change streams as a full view" ("event: storage\n" `BS.isInfixOf` denseEvent)
    denseJson <- decodeJson "dense storage payload" (ssePayload denseEvent)
    denseViewJson <- decodeJson "encoded dense view" (encodeView dense)
    assertEqual "a streamed full view carries all fields" denseViewJson denseJson

    publishView False finalPatch
    (finalEvent, _) <- nextStorageEvent "storage metadata update" afterDense
    assertBool "a metadata-only storage change after a full view streams as a patch" ("event: storage-patch\n" `BS.isInfixOf` finalEvent)
    finalJson <- decodeJson "final storage patch payload" (ssePayload finalEvent)
    finalViewJson <- decodeJson "encoded final view" (encodeView finalPatch)
    appliedFinal <- either fail pure (applyStoragePatch denseJson finalJson)
    assertEqual "a patch after a full view applies to the full view" finalViewJson appliedFinal

    reconnected <- pure <$> eventsStream True
    (reconnectStorage, _) <- nextStorageEvent "reconnected storage view" reconnected
    assertBool "a reconnecting client receives a full storage view" ("event: storage\n" `BS.isInfixOf` reconnectStorage)

    fullStream <- pure <$> eventsStream False
    (fullConnect, afterFullConnect) <- nextStorageEvent "full-mode storage view on connect" fullStream
    assertBool "a client without storagePatch receives the full storage view on connect" ("event: storage\n" `BS.isInfixOf` fullConnect)
    fullConnectJson <- decodeJson "full-mode connect payload" (ssePayload fullConnect)
    currentViewJson <- decodeJson "encoded current storage view" (encodeView finalPatch)
    assertEqual "full-mode connect carries the full current view" currentViewJson fullConnectJson

    let fullModeMetadata =
            (sampleView [y, z, w, d])
                { storageUpdatedAt = sampleTime 1767400010
                , storageLocal = storageLocal finalPatch + 29
                }
        fullModeRevision =
            (sampleView [y, z, x, d])
                { storageUpdatedAt = sampleTime 1767400011
                , storageError = Nothing
                }
    publishView False fullModeMetadata
    (fullMetadataEvent, afterFullMetadata) <- nextStorageEvent "full-mode metadata update" afterFullConnect
    assertBool
        "a client without storagePatch receives a metadata-only update as a full storage event"
        ("event: storage\n" `BS.isInfixOf` fullMetadataEvent && not ("event: storage-patch" `BS.isInfixOf` fullMetadataEvent))
    fullMetadataJson <- decodeJson "full-mode metadata payload" (ssePayload fullMetadataEvent)
    fullMetadataViewJson <- decodeJson "encoded full-mode metadata view" (encodeView fullModeMetadata)
    assertEqual "full-mode metadata update carries the whole view" fullMetadataViewJson fullMetadataJson

    publishView False fullModeRevision
    (fullRevisionEvent, _) <- nextStorageEvent "full-mode revision update" afterFullMetadata
    assertBool
        "a client without storagePatch receives a revision update as a full storage event"
        ("event: storage\n" `BS.isInfixOf` fullRevisionEvent && not ("event: storage-patch" `BS.isInfixOf` fullRevisionEvent))
    fullRevisionJson <- decodeJson "full-mode revision payload" (ssePayload fullRevisionEvent)
    fullRevisionViewJson <- decodeJson "encoded full-mode revision view" (encodeView fullModeRevision)
    assertEqual "full-mode revision update carries the whole view" fullRevisionViewJson fullRevisionJson

nextStorageEvent :: String -> IO (StepT IO BS.ByteString) -> IO (BS.ByteString, IO (StepT IO BS.ByteString))
nextStorageEvent label stream = go stream
  where
    go current = do
        (event, rest) <- nextEvent label current
        if "event: storage" `BS.isInfixOf` event
            then pure (event, rest)
            else go rest

sampleTime :: Integer -> UTCTime
sampleTime = posixSecondsToUTCTime . fromIntegral

sampleCommit :: Int -> Text
sampleCommit index =
    T.pack $
        map
            (\offset -> hexDigit ((index * 37 + offset * 13) `mod` 16))
            [0 .. 39]
  where
    hexDigit digit = "0123456789abcdef" !! digit

sampleRevision :: Int -> StorageRevision
sampleRevision index =
    StorageRevision
        { revisionStep = index `mod` 7 + 1
        , revisionName = if index `mod` 4 == 0 then "Step " <> T.pack (show (index `mod` 7 + 1)) else "build-" <> T.pack (show index)
        , revisionCurrentName = if even index then Just ("current-" <> T.pack (show index)) else Nothing
        , revisionCurrent = index `mod` 5 == 0
        , revisionKind = case index `mod` 3 of
            0 -> "upload"
            1 -> "download"
            _ -> "derived"
        , revisionCommit = sampleCommit index
        , revisionCommittedAt = sampleTime (1767225600 + fromIntegral index * 600)
        , revisionLocal = fromIntegral (index * 4096 + 7)
        , revisionCold = fromIntegral (index * 1024)
        , revisionFrees = fromIntegral (index * 256)
        , revisionState = case index `mod` 6 of
            0 -> "local"
            1 -> "cold"
            2 -> "offloading"
            3 -> "onloading"
            4 -> "failed"
            _ -> "unknown"
        , revisionDone = fromIntegral (index * 10)
        , revisionTotal = fromIntegral (index * 10 + 40)
        , revisionError = if index `mod` 5 == 0 then Just "Cold storage status is unavailable." else Nothing
        , revisionBlocked = case index `mod` 11 of
            0 -> Just (StorageBlockerStep (index `mod` 7 + 1) "compile" "running")
            1 -> Just (StorageBlockerError "blocked by a policy")
            _ -> Nothing
        }

sampleCapacity :: Text -> Integer -> StorageCapacity
sampleCapacity label totalBytes =
    StorageCapacity
        { capacityKind = "filesystem"
        , capacityLabel = label
        , capacityTotalBytes = totalBytes
        , capacityUsedBytes = Just (totalBytes `div` 2)
        , capacityAvailableBytes = totalBytes - totalBytes `div` 2
        }

sampleColdCapacity :: StorageCapacity
sampleColdCapacity =
    StorageCapacity
        { capacityKind = "quota"
        , capacityLabel = "cold"
        , capacityTotalBytes = 20000000
        , capacityUsedBytes = Just 3000000
        , capacityAvailableBytes = 17000000
        }

sampleView :: [StorageRevision] -> StorageView
sampleView revisions =
    StorageView
        { storageColdConfigured = True
        , storageLocal = sum (map revisionLocal revisions)
        , storageCold = sum (map revisionCold revisions)
        , storageCapacity = Just (sampleCapacity "disk" 10000000)
        , storageColdCapacity = Just sampleColdCapacity
        , storageScanning = False
        , storageScanned = length revisions
        , storageHistory = length revisions
        , storageRevisionCount = length revisions
        , storageRevisions = revisions
        , storageError = Nothing
        , storageUpdatedAt = sampleTime 1767225600
        }

updatedView :: StorageView -> StorageView
updatedView view =
    view
        { storageLocal = storageLocal view + 11
        , storageCold = storageCold view + 5
        , storageScanning = True
        , storageHistory = storageHistory view + 2
        , storageError = Just "Some revisions could not be evaluated yet and will be retried"
        , storageUpdatedAt = sampleTime 1767300000
        }

checkStorageUpdate :: String -> StorageView -> StorageView -> [(Int, StorageRevision)] -> IO ()
checkStorageUpdate label previous view expectedChanged = do
    let changes = changedStorageRevisions (storageRevisions previous) (storageRevisions view)
        patch = buildStoragePatch previous view
        shouldBeFull = 2 * length changes > length (storageRevisions view)
        expectedEvent = if shouldBeFull then "storage" else "storage-patch"
        (event, payload) = encodeStorageUpdate (Just previous) view
        oldJson = toJSON previous
        newJson = toJSON view
    assertEqual (label ++ ": changed revisions") expectedChanged changes
    assertEqual (label ++ ": patch changed") expectedChanged (patchChanged patch)
    assertEqual (label ++ ": patch view") view (patchView patch)
    assertEqual (label ++ ": threshold picks event") expectedEvent event
    payloadJson <- decodeJson (label ++ ": payload") payload
    if event == "storage"
        then assertEqual (label ++ ": full payload is new view") newJson payloadJson
        else do
            encodedPatchJson <- decodeJson (label ++ ": encoded patch") (encodeStoragePatch patch)
            assertEqual (label ++ ": patch payload matches encoded patch") encodedPatchJson payloadJson
            checkPatchJson label newJson view changes payloadJson
            applied <- either fail pure (applyStoragePatch oldJson payloadJson)
            assertEqual (label ++ ": applying patch to old view yields new view") newJson applied

checkPatchJson :: String -> Value -> StorageView -> [(Int, StorageRevision)] -> Value -> IO ()
checkPatchJson label newJson view changes patchJson =
    case (patchJson, newJson) of
        (Object patchFields, Object newFields) -> do
            let envelope = KeyMap.delete "length" (KeyMap.delete "changed" patchFields)
                newTopLevel = KeyMap.delete "revisions" newFields
                expectedKeys = Set.insert "length" (Set.insert "changed" (Set.fromList (KeyMap.keys newTopLevel)))
            assertEqual (label ++ ": patch carries every non-revision field") newTopLevel envelope
            assertEqual (label ++ ": patch key set") expectedKeys (Set.fromList (KeyMap.keys patchFields))
            assertEqual (label ++ ": patch has no revisions field") Nothing (KeyMap.lookup "revisions" patchFields)
            assertEqual (label ++ ": patch length") (Just (toJSON (length (storageRevisions view)))) (KeyMap.lookup "length" patchFields)
            assertEqual (label ++ ": patch changed entries") (Just (changedJson changes)) (KeyMap.lookup "changed" patchFields)
        _ -> fail (label ++ ": patch and new view must be JSON objects")

changedJson :: [(Int, StorageRevision)] -> Value
changedJson = toJSON . map (\(index, revision) -> [toJSON index, toJSON revision])

applyStoragePatch :: Value -> Value -> Either String Value
applyStoragePatch oldJson patchJson = do
    oldFields <- objectFields "old view" oldJson
    patchFields <- objectFields "storage patch" patchJson
    revisionLength <- case KeyMap.lookup "length" patchFields of
        Nothing -> Left "storage patch has no length field"
        Just value -> parseJson "storage patch length" value
    changedValue <- maybe (Left "storage patch has no changed field") Right (KeyMap.lookup "changed" patchFields)
    changed <- parseChanged changedValue
    oldRevisions <- case KeyMap.lookup "revisions" oldFields of
        Just (Array revisions) -> Right (toList revisions)
        _ -> Left "old view has no revisions array"
    updated <- foldM applyChange oldRevisions changed
    pure $
        Object $
            KeyMap.insert "revisions" (toJSON (take revisionLength updated)) $
                KeyMap.delete "length" (KeyMap.delete "changed" patchFields)

applyChange :: [Value] -> (Int, Value) -> Either String [Value]
applyChange revisions (index, revision)
    | index < 0 = Left "changed index must not be negative"
    | index < length revisions = Right (take index revisions ++ [revision] ++ drop (index + 1) revisions)
    | index == length revisions = Right (revisions ++ [revision])
    | otherwise = Left ("changed index " ++ show index ++ " exceeds " ++ show (length revisions))

parseChanged :: Value -> Either String [(Int, Value)]
parseChanged (Array entries) = mapM parseEntry (toList entries)
  where
    parseEntry (Array pair) = case toList pair of
        [indexValue, revisionValue] -> do
            index <- parseJson "changed index" indexValue
            pure (index, revisionValue)
        _ -> Left "changed entry must contain an index and a revision"
    parseEntry _ = Left "changed entry must be an array"
parseChanged _ = Left "changed must be an array"

objectFields :: String -> Value -> Either String (KeyMap.KeyMap Value)
objectFields _ (Object fields) = Right fields
objectFields label _ = Left (label ++ " must be a JSON object")

parseJson :: FromJSON a => String -> Value -> Either String a
parseJson label value = case Aeson.fromJSON value of
    Aeson.Success parsed -> Right parsed
    Aeson.Error message -> Left (label ++ ": " ++ message)

decodeJson :: String -> LBS.ByteString -> IO Value
decodeJson label bytes = case eitherDecode bytes of
    Left message -> fail (label ++ ": " ++ message)
    Right value -> pure value

ssePayload :: BS.ByteString -> LBS.ByteString
ssePayload bytes =
    let (_, afterPrefix) = BS.breakSubstring "data: " bytes
        payload = BS.drop 6 afterPrefix
     in LBS.fromStrict (BS.take (BS.length payload - 2) payload)

data Rng = Rng Int

nextInt :: Int -> Rng -> (Int, Rng)
nextInt bound (Rng seed) =
    let nextSeed = (seed * 1103515245 + 12345) `mod` 2147483648
     in (nextSeed `mod` bound, Rng nextSeed)

nextBool :: Rng -> (Bool, Rng)
nextBool rng =
    let (value, next) = nextInt 2 rng
     in (value == 1, next)

randomStoragePatchChecks :: Int -> Rng -> IO ()
randomStoragePatchChecks count initial = go 0 initial
  where
    go index rng
        | index >= count = pure ()
        | otherwise = do
            let (previous, view, next) = randomViewPair rng
                expectedChanged = expectedChangedRevisions (storageRevisions previous) (storageRevisions view)
            checkStorageUpdate ("random case " ++ show index) previous view expectedChanged
            go (index + 1) next

expectedChangedRevisions :: [StorageRevision] -> [StorageRevision] -> [(Int, StorageRevision)]
expectedChangedRevisions previous revisions =
    [ (index, revision)
    | (index, revision) <- zip [0 ..] revisions
    , index >= length previous || (previous !! index) /= revision
    ]

randomViewPair :: Rng -> (StorageView, StorageView, Rng)
randomViewPair rng0 =
    let (oldLength, rng1) = nextInt 13 rng0
        (oldIds, rng2) = distinctIds oldLength [] [] rng1
        (mutationCount, rng3) = nextInt 7 rng2
        (newIds, rng4) = applyMutations mutationCount oldIds rng3
        (previous, rng5) = randomView oldIds rng4
        (view, rng6) = randomView newIds rng5
     in (previous, view, rng6)

distinctIds :: Int -> [Int] -> [Int] -> Rng -> ([Int], Rng)
distinctIds remaining taken picked rng
    | remaining <= 0 = (reverse picked, rng)
    | otherwise =
        let (candidate, next) = nextInt 64 rng
         in if candidate `elem` taken
                then distinctIds remaining taken picked next
                else distinctIds (remaining - 1) (candidate : taken) (candidate : picked) next

applyMutations :: Int -> [Int] -> Rng -> ([Int], Rng)
applyMutations remaining ids rng
    | remaining <= 0 = (ids, rng)
    | otherwise =
        let (updated, next) = mutateOnce ids rng
         in applyMutations (remaining - 1) updated next

mutateOnce :: [Int] -> Rng -> ([Int], Rng)
mutateOnce ids rng0 =
    let (operation, rng1) = nextInt 7 rng0
     in case operation of
        0 -> replaceRandom ids rng1
        1 -> removeRandom ids rng1
        2 -> insertRandom ids rng1
        3 -> swapRandom ids rng1
        4 -> appendFresh ids rng1
        5 -> if null ids then (ids, rng1) else (init ids, rng1)
        _ -> (ids, rng1)

replaceRandom :: [Int] -> Rng -> ([Int], Rng)
replaceRandom [] rng = ([], rng)
replaceRandom ids rng =
    let (position, rng1) = nextInt (length ids) rng
        (value, rng2) = freshId ids rng1
     in (replaceAt position value ids, rng2)

removeRandom :: [Int] -> Rng -> ([Int], Rng)
removeRandom [] rng = ([], rng)
removeRandom ids rng =
    let (position, rng1) = nextInt (length ids) rng
     in (removeAt position ids, rng1)

insertRandom :: [Int] -> Rng -> ([Int], Rng)
insertRandom ids rng =
    let (position, rng1) = nextInt (length ids + 1) rng
        (value, rng2) = freshId ids rng1
     in (insertAt position value ids, rng2)

swapRandom :: [Int] -> Rng -> ([Int], Rng)
swapRandom ids rng
    | length ids < 2 = (ids, rng)
    | otherwise =
        let (first, rng1) = nextInt (length ids) rng
            (second, rng2) = nextInt (length ids) rng1
         in (swapAt first second ids, rng2)

appendFresh :: [Int] -> Rng -> ([Int], Rng)
appendFresh ids rng =
    let (value, rng1) = freshId ids rng
     in (ids ++ [value], rng1)

freshId :: [Int] -> Rng -> (Int, Rng)
freshId taken rng0 =
    let (candidate, rng1) = nextInt 64 rng0
     in if candidate `elem` taken
            then freshId taken rng1
            else (candidate, rng1)

replaceAt :: Int -> a -> [a] -> [a]
replaceAt index value values =
    take index values ++ [value] ++ drop (index + 1) values

insertAt :: Int -> a -> [a] -> [a]
insertAt index value values =
    let (before, after) = splitAt index values
     in before ++ value : after

removeAt :: Int -> [a] -> [a]
removeAt index values =
    let (before, after) = splitAt index values
     in before ++ drop 1 after

swapAt :: Int -> Int -> [a] -> [a]
swapAt first second values
    | first == second = values
    | otherwise = replaceAt second (values !! first) (replaceAt first (values !! second) values)

randomView :: [Int] -> Rng -> (StorageView, Rng)
randomView ids rng0 =
    let revisions = map sampleRevision ids
        (coldConfigured, rng1) = nextBool rng0
        (scanning, rng2) = nextBool rng1
        (hasCapacity, rng3) = nextBool rng2
        (hasColdCapacity, rng4) = nextBool rng3
        (extraLocal, rng5) = nextInt 100000 rng4
        (extraCold, rng6) = nextInt 50000 rng5
        (scanned, rng7) = nextInt 50 rng6
        (history, rng8) = nextInt 50 rng7
        (hasError, rng9) = nextBool rng8
        (updatedOffset, rng10) = nextInt 1000000 rng9
        (totalBytes, rng11) = nextInt 5000000 rng10
        total = fromIntegral (totalBytes + 1) :: Integer
     in ( (sampleView revisions)
            { storageColdConfigured = coldConfigured
            , storageLocal = sum (map revisionLocal revisions) + fromIntegral extraLocal
            , storageCold = sum (map revisionCold revisions) + fromIntegral extraCold
            , storageCapacity = if hasCapacity then Just (sampleCapacity "disk" total) else Nothing
            , storageColdCapacity = if hasColdCapacity then Just sampleColdCapacity else Nothing
            , storageScanning = scanning
            , storageScanned = scanned
            , storageHistory = history
            , storageRevisionCount = length revisions
            , storageError = if hasError then Just "Some revisions could not be evaluated yet and will be retried" else Nothing
            , storageUpdatedAt = sampleTime (1767225600 + fromIntegral updatedOffset)
            }
        , rng11
        )
