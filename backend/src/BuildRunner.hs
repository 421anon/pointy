{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module BuildRunner (
    BuildState (..),
    StepRequirements (..),
    defaultStepRequirements,
    effectiveRam,
    requirementSlurmArgs,
    BuildKey (..),
    JobId (..),
    SlurmJob (..),
    JobComment (..),
    buildKeyForOutPath,
    SubmissionSlot,
    withBuildSubmission,
    submissionJobIds,
    rememberSubmissionJobIds,
    submitAndWait,
    submitJob,
    queryJobIds,
    queryState,
    querySlurmJobs,
    parseSlurmJobLine,
    encodeJobComment,
    decodeJobComment,
    waitForCompletion,
    cancel,
    isRunningState,
    runningJobNames,
    isDerivationPath,
    realiseCommand,
    shellCommand,
) where

import Compat (LegacyStepRequirements (..), clampZeroSlurmRamToMinimum, defaultStepRequirementsForLegacyKind)
import Config (Config (..), SlurmConfig (..), loadConfig, resolveConfigPath)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), decode, encode, object, withObject, (.:), (.=))
import Data.Bits (xor)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Char (isAlphaNum, isDigit)
import Data.List (isSuffixOf, nub, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word64)
import Effectful (Eff, IOE, (:>))
import Effectful.Exception (bracket, finally)
import Effects (Slurm, SlurmQuery (..), SubmitRequest (..), cancelJob, querySlurm)
import JobOutcome (recordSubmittedJob)
import JobWatch (awaitJobEnded, unwatchJob, watchJob)
import qualified Effects as Effects
import Numeric (showHex)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO.Unsafe (unsafePerformIO)

data StepRequirements = StepRequirements
    { ram :: T.Text
    , cpu :: Int
    , ior :: T.Text
    , iow :: T.Text
    }
    deriving (Eq, Show)

instance FromJSON StepRequirements where
    parseJSON = withObject "StepRequirements" $ \obj ->
        StepRequirements
            <$> obj .: "ram"
            <*> obj .: "cpu"
            <*> obj .: "ior"
            <*> obj .: "iow"

defaultStepRequirements :: T.Text -> StepRequirements
defaultStepRequirements kind =
    StepRequirements
        { ram = legacyReqRam req
        , cpu = legacyReqCpu req
        , ior = legacyReqIor req
        , iow = legacyReqIow req
        }
  where
    req = defaultStepRequirementsForLegacyKind kind

data BuildState = BRunning | BSucceeded | BFailed | BAbsent deriving (Eq, Show)

newtype BuildKey = BuildKey {unBuildKey :: String} deriving (Eq, Ord, Show)

newtype JobId = JobId {unJobId :: String} deriving (Eq, Show)

data SubmissionSlot = SubmissionSlot
    { submissionLock :: MVar ()
    , submissionIds :: TVar [JobId]
    , submissionWaiters :: TVar Int
    }

{-# NOINLINE submissionSlotsVar #-}
submissionSlotsVar :: MVar (Map.Map BuildKey SubmissionSlot)
submissionSlotsVar = unsafePerformIO (newMVar Map.empty)

withBuildSubmission :: (IOE :> es) => BuildKey -> (SubmissionSlot -> Eff es a) -> Eff es a
withBuildSubmission key action = do
    slot <- liftIO (enterSubmission key)
    action slot `finally` liftIO (leaveSubmission key slot)

submissionJobIds :: SubmissionSlot -> IO [JobId]
submissionJobIds slot = readTVarIO (submissionIds slot)

rememberSubmissionJobIds :: SubmissionSlot -> [JobId] -> IO ()
rememberSubmissionJobIds slot jobIds =
    atomically $ modifyTVar' (submissionIds slot) (nub . (jobIds ++))

enterSubmission :: BuildKey -> IO SubmissionSlot
enterSubmission key = do
    slot <-
        modifyMVar submissionSlotsVar $ \slots -> case Map.lookup key slots of
            Just slot -> do
                atomically $ modifyTVar' (submissionWaiters slot) (+ 1)
                pure (slots, slot)
            Nothing -> do
                slot <- SubmissionSlot <$> newMVar () <*> newTVarIO [] <*> newTVarIO 1
                pure (Map.insert key slot slots, slot)
    takeMVar (submissionLock slot)
    pure slot

leaveSubmission :: BuildKey -> SubmissionSlot -> IO ()
leaveSubmission key slot = do
    putMVar (submissionLock slot) ()
    lastWaiter <- atomically $ do
        remaining <- subtract 1 <$> readTVar (submissionWaiters slot)
        writeTVar (submissionWaiters slot) remaining
        pure (remaining == 0)
    when lastWaiter $
        modifyMVar_ submissionSlotsVar $ \slots -> case Map.lookup key slots of
            Just current -> do
                remaining <- readTVarIO (submissionWaiters current)
                pure $ if remaining == 0 then Map.delete key slots else slots
            Nothing -> pure slots

data SlurmJob = SlurmJob
    { slurmJobId :: JobId
    , slurmJobName :: String
    , slurmJobComment :: Maybe String
    , slurmJobState :: String
    , slurmJobElapsed :: Maybe Int
    , slurmJobReason :: Maybe String
    }
    deriving (Eq, Show)

data JobComment = JobComment
    { jobCommentKind :: String
    , jobCommentStep :: Int
    , jobCommentCommit :: String
    , jobCommentOutPath :: String
    }
    deriving (Eq, Show)

instance FromJSON JobComment where
    parseJSON = withObject "JobComment" $ \obj ->
        JobComment
            <$> obj .: "kind"
            <*> obj .: "step"
            <*> obj .: "commit"
            <*> obj .: "outPath"

instance ToJSON JobComment where
    toJSON (JobComment kind step commit outPath) =
        object
            [ "kind" .= kind
            , "step" .= step
            , "commit" .= commit
            , "outPath" .= outPath
            ]

encodeJobComment :: JobComment -> String
encodeJobComment = LBS.unpack . encode

decodeJobComment :: String -> Maybe JobComment
decodeJobComment = decode . LBS.pack

buildKeyForOutPath :: FilePath -> BuildKey
buildKeyForOutPath outPath =
    BuildKey $ jobNamePrefix ++ take stemLength sanitizedPath ++ hashSuffix
  where
    sanitizedPath = map sanitizeJobNameChar (dropWhile (== '/') outPath)
    hashSuffix = "-" ++ padLeft 16 '0' (showHex (fnv1a outPath) "")
    stemLength = max 0 (maxJobNameLength - length jobNamePrefix - length hashSuffix)

maxJobNameLength :: Int
maxJobNameLength = 128

fnv1a :: String -> Word64
fnv1a = foldl' step 14695981039346656037
  where
    step hash char = (hash `xor` fromIntegral (fromEnum char)) * 1099511628211

padLeft :: Int -> Char -> String -> String
padLeft width fill value = replicate (max 0 (width - length value)) fill ++ value

jobNamePrefix :: String
jobNamePrefix = "pointy-nix-build-"

sanitizeJobNameChar :: Char -> Char
sanitizeJobNameChar '/' = '-'
sanitizeJobNameChar c
    | isAlphaNum c = c
    | c == '-' = c
    | c == '_' = c
    | c == '.' = c
    | otherwise = '-'

submitAndWait :: (Slurm :> es, IOE :> es) => StepRequirements -> BuildKey -> String -> [String] -> Eff es (ExitCode, [JobId])
submitAndWait requirements key comment command =
    withBuildSubmission key $ \slot -> do
        shared <- liftIO (submissionJobIds slot)
        state <- queryState key
        case state of
            BSucceeded | null shared -> pure (ExitSuccess, [])
            BFailed | null shared -> pure (ExitFailure 1, [])
            _ -> do
                queried <- queryJobIds key
                let jobIds = nub (shared ++ queried)
                if null jobIds
                    then case state of
                        BAbsent -> submitNewJob slot requirements key comment command
                        _ -> pure (ExitSuccess, [])
                    else do
                        waitForCompletion key jobIds
                        pure (ExitSuccess, jobIds)

queryState :: (Slurm :> es) => BuildKey -> Eff es BuildState
queryState (BuildKey key) = do
    result <- querySlurm (JobStatesByName key)
    pure $ case result of
        Right stdout
            | any isRunningState (lines stdout) -> BRunning
            | null (lines stdout) -> BAbsent
            | otherwise -> BRunning
        Left _ -> BAbsent

queryJobIds :: (Slurm :> es) => BuildKey -> Eff es [JobId]
queryJobIds (BuildKey key) = do
    result <- querySlurm (JobIdsByName key)
    pure $ case result of
        Right stdout -> map JobId (filter (not . null) (lines stdout))
        Left _ -> []

querySlurmJobs :: (Slurm :> es) => Eff es [SlurmJob]
querySlurmJobs = do
    result <- querySlurm AllJobs
    pure $ case result of
        Right stdout -> mapMaybe parseSlurmJobLine (lines stdout)
        Left _ -> []

parseSlurmJobLine :: String -> Maybe SlurmJob
parseSlurmJobLine line = case splitOn '|' line of
    [jobId, name, comment, state, elapsed, reason] | not (null jobId) && not (null name) ->
        Just $ SlurmJob (JobId jobId) name (presentField comment) state (parseElapsed elapsed) (presentReason reason)
    _ -> Nothing
  where
    presentField c
        | null c || c == "(null)" = Nothing
        | otherwise = Just c
    presentReason r
        | r == "None" = Nothing
        | otherwise = presentField r

parseElapsed :: String -> Maybe Int
parseElapsed text = case splitOn '-' text of
    [clock] -> clockSeconds clock
    [days, clock] -> (+) <$> ((* 86400) <$> readNumber days) <*> clockSeconds clock
    _ -> Nothing
  where
    clockSeconds clock = case traverse readNumber (splitOn ':' clock) of
        Just [minutes, seconds] -> Just (minutes * 60 + seconds)
        Just [hours, minutes, seconds] -> Just (hours * 3600 + minutes * 60 + seconds)
        _ -> Nothing
    readNumber digits
        | not (null digits) && all isDigit digits = Just (read digits)
        | otherwise = Nothing

splitOn :: Char -> String -> [String]
splitOn sep = go []
  where
    go acc [] = [reverse acc]
    go acc (c : rest)
        | c == sep = reverse acc : go [] rest
        | otherwise = go (c : acc) rest

cancel :: (Slurm :> es) => BuildKey -> Eff es ()
cancel (BuildKey key) = cancelJob key

submitNewJob :: (Slurm :> es, IOE :> es) => SubmissionSlot -> StepRequirements -> BuildKey -> String -> [String] -> Eff es (ExitCode, [JobId])
submitNewJob slot requirements (BuildKey key) comment command = do
    slurm <- liftIO $ configSlurm <$> (resolveConfigPath >>= loadConfig)
    result <-
        Effects.submitJob
            SubmitRequest
                { submitJobName = key
                , submitComment = comment
                , submitOptions = requirementSlurmArgs slurm requirements ++ slurmArgs slurm
                , submitDependencies = []
                , submitCommand = command
                , submitWait = True
                }
    case result of
        Right stdout -> do
            let jobIds = maybe [] pure (parseJobId stdout)
            liftIO $ do
                mapM_ (recordSubmittedJob key . unJobId) jobIds
                rememberSubmissionJobIds slot jobIds
            pure (ExitSuccess, jobIds)
        Left _ -> pure (ExitFailure 1, [])

submitJob :: (Slurm :> es, IOE :> es) => StepRequirements -> BuildKey -> [JobId] -> String -> [String] -> Eff es (Either String JobId)
submitJob requirements (BuildKey key) depJobIds comment command = do
    slurm <- liftIO $ configSlurm <$> (resolveConfigPath >>= loadConfig)
    result <-
        Effects.submitJob
            SubmitRequest
                { submitJobName = key
                , submitComment = comment
                , submitOptions = requirementSlurmArgs slurm requirements ++ slurmArgs slurm
                , submitDependencies = map unJobId depJobIds
                , submitCommand = command
                , submitWait = False
                }
    case result of
        Right stdout ->
            case parseJobId stdout of
                Just jobId -> do
                    liftIO (recordSubmittedJob key (unJobId jobId))
                    pure (Right jobId)
                Nothing -> pure (Left ("sbatch produced no job id: " ++ show stdout))
        Left err -> pure (Left err)

parseJobId :: String -> Maybe JobId
parseJobId out =
    case lines out of
        (first : _) ->
            let jobId = takeWhile (/= ';') first
             in if null jobId then Nothing else Just (JobId jobId)
        [] -> Nothing

waitForCompletion :: (Slurm :> es, IOE :> es) => BuildKey -> [JobId] -> Eff es ()
waitForCompletion (BuildKey name) jobIds =
    bracket (liftIO $ watchJob name (map unJobId jobIds)) (liftIO . unwatchJob name) $ \ended -> do
        active <- jobActive name
        when active $ liftIO $ awaitJobEnded ended

jobActive :: (Slurm :> es) => String -> Eff es Bool
jobActive name = either (const True) (any isRunningState . lines) <$> querySlurm (JobStatesByName name)

realiseCommand :: IO FilePath
realiseCommand = fromMaybe "pointy-realise" <$> lookupEnv "POINTY_REALISE_COMMAND"

requirementSlurmArgs :: SlurmConfig -> StepRequirements -> [String]
requirementSlurmArgs slurm requirements =
    enforcedResourceArgs slurm requirements
        ++ [ "--export=POINTY_REQ_CPU="
                ++ show (cpu requirements)
                ++ ",POINTY_REQ_RAM="
                ++ ramValue
                ++ ",POINTY_REQ_IOR="
                ++ T.unpack (ior requirements)
                ++ ",POINTY_REQ_IOW="
                ++ T.unpack (iow requirements)
           ]
  where
    ramValue = T.unpack (effectiveRam requirements)

enforcedResourceArgs :: SlurmConfig -> StepRequirements -> [String]
enforcedResourceArgs slurm requirements
    | slurmEnforcement slurm == "metadata-only" = []
    | otherwise = ["--cpus-per-task=" ++ show (cpu requirements)] ++ memArg
  where
    ramValue = T.unpack (effectiveRam requirements)
    memArg = ["--mem=" ++ ramValue | not (null ramValue)]

effectiveRam :: StepRequirements -> T.Text
effectiveRam = clampZeroSlurmRamToMinimum . ram

slurmArgs :: SlurmConfig -> [String]
slurmArgs slurm =
    partitionArg ++ accountArg ++ timeLimitArg ++ map T.unpack (slurmExtra slurm)
  where
    partition = T.unpack $ slurmPartition slurm
    partitionArg = ["--partition=" ++ partition | not (null partition)]
    accountArg = maybeTextArg "--account=" (slurmAccount slurm)
    timeLimitArg = maybeTextArg "--time=" (slurmTimeLimit slurm)

maybeTextArg :: String -> Maybe T.Text -> [String]
maybeTextArg prefix value = [prefix ++ unpacked | Just text <- [value], let unpacked = T.unpack text, not (null unpacked)]

shellCommand :: [String] -> String
shellCommand = unwords . map shellQuote

shellQuote :: String -> String
shellQuote s = "'" ++ concatMap quoteChar s ++ "'"
  where
    quoteChar '\'' = "'\\''"
    quoteChar c = [c]

isRunningState :: String -> Bool
isRunningState state =
    state
        `elem` [ "PENDING"
               , "CONFIGURING"
               , "RUNNING"
               , "SUSPENDED"
               , "RESIZING"
               , "STAGE_OUT"
               , "COMPLETING"
               , "SAVING"
               ]

runningJobNames :: (Slurm :> es) => Eff es (Maybe (Set.Set String))
runningJobNames = do
    squeued <- querySlurm AllJobs
    accounted <- querySlurm AllAccountingJobs
    let squeueNames = case squeued of
            Right stdout ->
                Just $
                    Set.fromList
                        [ slurmJobName job
                        | job <- mapMaybe parseSlurmJobLine (lines stdout)
                        , isRunningState (slurmJobState job)
                        ]
            Left _ -> Nothing
        accountingNames = case accounted of
            Right stdout ->
                Just $
                    Set.fromList
                        [ name
                        | line <- lines stdout
                        , Just (name, state) <- [parseAccountingJobLine line]
                        , isRunningState state
                        ]
            Left _ -> Nothing
    pure $ case (squeueNames, accountingNames) of
        (Nothing, Nothing) -> Nothing
        (Just names, Nothing) -> Just names
        (Nothing, names) -> names
        (Just squeueNames', Just accountingNames') -> Just (Set.union squeueNames' accountingNames')

parseAccountingJobLine :: String -> Maybe (String, String)
parseAccountingJobLine line = case splitOn '|' line of
    (jobId : name : state : _) | not (null jobId) && not (null name) ->
        Just (name, takeWhile (/= ' ') state)
    _ -> Nothing

isDerivationPath :: FilePath -> Bool
isDerivationPath path = case stripPrefix "/nix/store/" path of
    Just relative -> case break (== '-') relative of
        (hash, '-' : name) ->
            length hash == 32
                && all isStoreHashChar hash
                && not (null name)
                && all isStoreNameChar name
                && ".drv" `isSuffixOf` name
                && name /= ".drv"
        _ -> False
    Nothing -> False
  where
    isStoreHashChar character =
        isDigit character
            || (character >= 'a' && character <= 'z')
            || (character >= 'A' && character <= 'Z')
    isStoreNameChar character = isAlphaNum character || character `elem` ("+-._?=" :: String)
