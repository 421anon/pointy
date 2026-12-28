{-# LANGUAGE OverloadedStrings #-}

module StepEvaluations (
    RevisionKind (..),
    kindLabel,
    CachedStep (..),
    KeyedSteps,
    evaluateKeyedSteps,
    StepEvaluations,
    CommitEntries,
    EvaluationRecord,
    emptyStepEvaluations,
    recordEvaluation,
    evaluatedCommit,
    evaluatedCommitCount,
    commitEvaluation,
    internedStep,
    stepAtCommit,
    stepRevisionRoots,
    encodeEvaluationRecords,
    decodeEvaluationLog,
    loadStepEvaluations,
    appendEvaluationRecords,
) where

import Control.Exception (onException)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), withText)
import Data.Binary.Get (Get, getByteString, getInt32le, getWord32le, getWord8, runGetOrFail)
import Data.Binary.Put (Put, putByteString, putInt32le, putWord32le, putWord8, runPut)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int32, Int64)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (mapAccumL, sortOn)
import qualified Data.Map.Merge.Strict as Merge
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector.Unboxed as VU
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadWriteMode), SeekMode (SeekFromEnd), hFileSize, hSeek, hSetFileSize, withBinaryFile)

data RevisionKind = Upload | Download | Derived
    deriving (Eq, Ord, Show)

kindLabel :: RevisionKind -> Text
kindLabel Upload = "upload"
kindLabel Download = "download"
kindLabel Derived = "derived"

kindFromLabel :: Text -> Maybe RevisionKind
kindFromLabel label = lookup label [(kindLabel kind, kind) | kind <- [Upload, Download, Derived]]

instance FromJSON RevisionKind where
    parseJSON = withText "revision kind" $ \label ->
        maybe (fail ("unknown revision kind " ++ T.unpack label)) pure (kindFromLabel label)

data CachedStep = CachedStep
    { cachedStepName :: !Text
    , cachedStepPath :: !(Maybe Text)
    , cachedStepKind :: !RevisionKind
    , cachedStepCertificate :: !(Maybe Text)
    , cachedStepExtras :: !(Maybe Text)
    }
    deriving (Eq, Ord, Show)

type KeyedSteps = Map Int (Text, CachedStep)

evaluateKeyedSteps :: Monad m => KeyedSteps -> Map Int (Maybe Text) -> ([Int] -> m (Map Int CachedStep)) -> m (Map Int CachedStep, KeyedSteps)
evaluateKeyedSteps previous keys evaluateMissing = do
    let hits = matchKeys reuse previous
    fresh <- evaluateMissing (Map.keys (Map.difference keys hits))
    let steps = Map.union hits fresh
    pure (steps, matchKeys remember steps)
  where
    matchKeys match = Merge.merge Merge.dropMissing Merge.dropMissing (Merge.zipWithMaybeMatched (\_ -> match)) keys
    reuse (Just key) (oldKey, step) | key == oldKey = Just step
    reuse _ _ = Nothing
    remember (Just key) step | Just _ <- cachedStepPath step, Just _ <- cachedStepCertificate step = Just (key, step)
    remember _ _ = Nothing

type CommitEntries = VU.Vector (Int32, Int32)

data StepEvaluations = StepEvaluations
    { internedSteps :: !(IntMap CachedStep)
    , internedStepIds :: !(Map CachedStep Int)
    , commitEvaluations :: !(Map Text CommitEntries)
    }
    deriving (Eq, Show)

data EvaluationRecord
    = InternedStep !CachedStep
    | EvaluatedCommit !Text !CommitEntries
    deriving (Eq, Show)

emptyStepEvaluations :: StepEvaluations
emptyStepEvaluations = StepEvaluations IntMap.empty Map.empty Map.empty

recordEvaluation :: Text -> Map Int CachedStep -> StepEvaluations -> (StepEvaluations, [EvaluationRecord])
recordEvaluation commit steps evaluations = (foldl' applyRecord evaluations records, records)
  where
    firstFresh = nextStepRef evaluations
    (newSteps, entries) = mapAccumL intern Map.empty
        [ (fromIntegral sid, step)
        | (sid, step) <- Map.toAscList steps
        , sid >= fromIntegral (minBound :: Int32), sid <= fromIntegral (maxBound :: Int32)
        ]
    intern pending (stepId, step) = case Map.lookup step (internedStepIds evaluations) of
        Just existing -> (pending, (stepId, fromIntegral existing))
        Nothing -> case Map.lookup step pending of
            Just fresh -> (pending, (stepId, fromIntegral fresh))
            Nothing ->
                let fresh = firstFresh + Map.size pending
                 in (Map.insert step fresh pending, (stepId, fromIntegral fresh))
    records =
        map (InternedStep . fst) (sortOn snd (Map.toList newSteps))
            ++ [EvaluatedCommit commit (VU.fromList entries)]

nextStepRef :: StepEvaluations -> Int
nextStepRef = maybe 0 ((+ 1) . fst) . IntMap.lookupMax . internedSteps

applyRecord :: StepEvaluations -> EvaluationRecord -> StepEvaluations
applyRecord evaluations record = case record of
    InternedStep step ->
        let fresh = nextStepRef evaluations
         in evaluations
                { internedSteps = IntMap.insert fresh step (internedSteps evaluations)
                , internedStepIds = Map.insert step fresh (internedStepIds evaluations)
                }
    EvaluatedCommit commit entries -> evaluations{commitEvaluations = Map.insert commit entries (commitEvaluations evaluations)}

evaluatedCommitCount :: StepEvaluations -> Int
evaluatedCommitCount = Map.size . commitEvaluations

evaluatedCommit :: Text -> StepEvaluations -> Bool
evaluatedCommit commit = Map.member commit . commitEvaluations

commitEvaluation :: Text -> StepEvaluations -> Maybe CommitEntries
commitEvaluation commit = Map.lookup commit . commitEvaluations

internedStep :: StepEvaluations -> Int32 -> CachedStep
internedStep evaluations stepRef = internedSteps evaluations IntMap.! fromIntegral stepRef

stepAtCommit :: Text -> Int -> StepEvaluations -> Maybe CachedStep
stepAtCommit commit stepId evaluations = do
    entries <- commitEvaluation commit evaluations
    stepRef <- lookupStepRef stepId entries
    pure (internedStep evaluations stepRef)

lookupStepRef :: Int -> CommitEntries -> Maybe Int32
lookupStepRef target entries = go 0 (VU.length entries - 1)
  where
    go low high
        | low > high = Nothing
        | otherwise =
            let middle = low + (high - low) `div` 2
                (stepId, stepRef) = entries VU.! middle
             in case compare target (fromIntegral stepId) of
                    LT -> go low (middle - 1)
                    GT -> go (middle + 1) high
                    EQ -> Just stepRef

stepRevisionRoots :: Int -> StepEvaluations -> Map Text (Set Text)
stepRevisionRoots stepId evaluations =
    Map.fromListWith
        Set.union
        [ (path, Set.fromList (catMaybes [cachedStepCertificate step, cachedStepExtras step]))
        | stepRef <- IntSet.toList stepRefs
        , let step = internedSteps evaluations IntMap.! stepRef
        , Just path <- [cachedStepPath step]
        ]
  where
    stepRefs = IntSet.fromList [fromIntegral ref | entries <- Map.elems (commitEvaluations evaluations), Just ref <- [lookupStepRef stepId entries]]

encodeEvaluationRecords :: [EvaluationRecord] -> BL.ByteString
encodeEvaluationRecords = runPut . mapM_ putRecord

putRecord :: EvaluationRecord -> Put
putRecord record = case record of
    InternedStep step -> do
        putWord8 0
        putText (cachedStepName step)
        putOptionalText (cachedStepPath step)
        putText (kindLabel (cachedStepKind step))
        putOptionalText (cachedStepCertificate step)
        putOptionalText (cachedStepExtras step)
    EvaluatedCommit commit entries -> do
        putWord8 1
        putText commit
        putWord32le (fromIntegral (VU.length entries))
        VU.mapM_ (\(stepId, stepRef) -> putInt32le stepId >> putInt32le stepRef) entries

putText :: Text -> Put
putText text = do
    let bytes = TE.encodeUtf8 text
    putWord32le (fromIntegral (BS.length bytes))
    putByteString bytes

putOptionalText :: Maybe Text -> Put
putOptionalText = maybe (putWord8 0) (\text -> putWord8 1 >> putText text)

getRecord :: Get EvaluationRecord
getRecord = do
    tag <- getWord8
    case tag of
        0 -> InternedStep <$> getStep
        1 -> do
            commit <- getText
            count <- fromIntegral <$> getWord32le
            entries <- VU.replicateM count ((,) <$> getInt32le <*> getInt32le)
            pure $! EvaluatedCommit commit entries
        _ -> fail "invalid record tag"

getStep :: Get CachedStep
getStep = do
    name <- getText
    path <- getOptionalText
    label <- getText
    kind <- maybe (fail "invalid step kind") pure (kindFromLabel label)
    certificate <- getOptionalText
    extras <- getOptionalText
    pure (CachedStep name path kind certificate extras)

getOptionalText :: Get (Maybe Text)
getOptionalText = do
    marker <- getWord8
    case marker of
        0 -> pure Nothing
        1 -> Just <$> getText
        _ -> fail "invalid optional text marker"

getText :: Get Text
getText = do
    size <- fromIntegral <$> getWord32le
    either (fail . show) pure . TE.decodeUtf8' =<< getByteString size

decodeEvaluationLog :: BL.ByteString -> (StepEvaluations, Int64)
decodeEvaluationLog = go emptyStepEvaluations 0
  where
    go evaluations consumed remaining
        | BL.null remaining = (evaluations, consumed)
        | otherwise = case runGetOrFail getRecord remaining of
            Left _ -> (evaluations, consumed)
            Right (rest, used, record) ->
                let next = applyRecord evaluations record
                 in next `seq` go next (consumed + used) rest

stepEvaluationsPath :: IO FilePath
stepEvaluationsPath = do
    home <- getHomeDirectory
    pure (home </> ".local" </> "state" </> "pointy" </> "storage" </> "evaluations.bin")

loadStepEvaluations :: IO StepEvaluations
loadStepEvaluations = do
    path <- stepEvaluationsPath
    present <- doesFileExist path
    if not present
        then pure emptyStepEvaluations
        else do
            bytes <- BS.readFile path
            let (evaluations, valid) = decodeEvaluationLog (BL.fromStrict bytes)
            unless (valid == fromIntegral (BS.length bytes)) $
                withBinaryFile path ReadWriteMode (`hSetFileSize` fromIntegral valid)
            pure evaluations

appendEvaluationRecords :: [EvaluationRecord] -> IO ()
appendEvaluationRecords records = do
    path <- stepEvaluationsPath
    createDirectoryIfMissing True (takeDirectory path)
    withBinaryFile path ReadWriteMode $ \handle -> do
        size <- hFileSize handle
        hSeek handle SeekFromEnd 0
        BL.hPut handle (encodeEvaluationRecords records) `onException` hSetFileSize handle size
