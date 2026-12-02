{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module BuildLog (
    DrvSpec (..),
    ResolvedLog (..),
    LogAccess (..),
    decodeDrvSpecs,
    resolveBuildLog,
    validPaths,
    isStorePath,
    lookupDeriver,
    lastMeaningfulLine,
    mirrorBuildLog,
    mirrorDirectory,
    mirroredLog,
    storeMirroredLog,
    StepStore,
    buildStepStore,
    rawStatusesBatched,
    resolveStatusesBatched,
) where

import Bisect (bisectBatch)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, try)
import Control.Monad (forM_, join, unless, when, (>=>))
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), Object, Value (Array, Null, Object), eitherDecodeStrict, withObject, (.:), (.:?), (.!=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, pack, unpack)
import qualified Data.Text.Encoding as TE
import Effectful (Eff, IOE, Limit (Unlimited), Persistence (Persistent), UnliftStrategy (ConcUnlift), (:>), withEffToIO)
import Effectful.Exception (bracket_)
import Effects (LogStamp (..), Nix, localLogStamp, pathPresent, runNixStoreCli)
import qualified Released
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Unsafe (unsafePerformIO)
import UserRepo (runNix)

data LogAccess
    = LocalLogs
    | RemoteLogs
    deriving (Eq, Show)

data ResolvedLog = ResolvedLog
    { resolvedDrv :: FilePath
    , resolvedLog :: ByteString
    , resolvedVia :: [FilePath]
    }
    deriving (Eq, Show)

resolveBuildLog :: (Nix :> es, IOE :> es) => LogAccess -> FilePath -> Eff es (Maybe ResolvedLog)
resolveBuildLog access stepDrv = do
    logCache <- liftIO $ newIORef Map.empty
    nodeCache <- liftIO $ newIORef Map.empty
    mOwn <- cachedLog (fetchStepLog access) logCache stepDrv
    case mOwn of
        Just logText ->
            return (Just (ResolvedLog stepDrv logText []))
        Nothing -> do
            nodes <- fetchNodes nodeCache [stepDrv]
            bfs nodeCache logCache (Set.singleton stepDrv) [(input, []) | input <- maybe [] dnInputs (Map.lookup stepDrv nodes)]
  where
    bfs _ _ _ [] = return Nothing
    bfs nodeCache logCache visited level = do
        plan <- queryStorePlan (map fst level)
        (found, unbuilt) <- logOfFirstUnbuilt logCache plan level
        case found of
            Just resolved ->
                return (Just resolved)
            Nothing -> do
                nodes <- fetchNodes nodeCache (map fst unbuilt)
                bfs nodeCache logCache seen $
                    dedupe seen
                        [ (input, via ++ [drv])
                        | (drv, via) <- unbuilt
                        , length via + 1 < maxBfsDepth
                        , Just node <- [Map.lookup drv nodes]
                        , input <- dnInputs node
                        ]
      where
        seen = visited <> Set.fromList (map fst level)

    logOfFirstUnbuilt logCache plan level = do
        probed <-
            withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift ->
                mapConcurrently
                    ( \(drv, via) ->
                        fmap (\mLog -> (drv, via, mLog)) (unlift (cachedLog (fetchInputLog access) logCache drv))
                    )
                    [ (drv, via)
                    | (drv, via) <- level
                    , drv `Set.member` spBuild plan
                    ]
        case [(drv, via, logText) | (drv, via, Just logText) <- probed] of
            (drv, via, logText) : _ -> return (Just (ResolvedLog drv logText via), [])
            [] -> return (Nothing, [(drv, via) | (drv, via, Nothing) <- probed])

dedupe :: Set FilePath -> [(FilePath, a)] -> [(FilePath, a)]
dedupe _ [] = []
dedupe excluded ((drv, via) : rest)
    | drv `Set.member` excluded = dedupe excluded rest
    | otherwise = (drv, via) : dedupe (Set.insert drv excluded) rest

lastMeaningfulLine :: ByteString -> Maybe Text
lastMeaningfulLine = fmap TE.decodeUtf8Lenient . lastNonEmptyLine

lastNonEmptyLine :: ByteString -> Maybe ByteString
lastNonEmptyLine output = findLine (stripTrailingNewline output)
  where
    stripTrailingNewline s = case BS.unsnoc s of
        Just (rest, 10) -> rest
        _ -> s
    findLine s
        | BS.null s = Nothing
        | otherwise = case BS.elemIndexEnd 10 s of
            Nothing -> Just s
            Just index ->
                let line = BS.drop (index + 1) s
                 in if BS.null line then findLine (BS.take index s) else Just line

maxBfsDepth :: Int
maxBfsDepth = 6

lookupDeriver :: (Nix :> es) => String -> Eff es (Maybe FilePath)
lookupDeriver target = do
    result <- runExceptT $ runNix ["path-info", "--derivation", target]
    return $ case result of
        Right out ->
            case filter (not . BC.null) (BC.lines out) of
                (drv : _) -> Just (BC.unpack drv)
                _ -> Nothing
        Left _ -> Nothing

logArgs :: LogAccess -> [String] -> [String]
logArgs LocalLogs args = ["--option", "substituters", ""] ++ args
logArgs RemoteLogs args = args

{-# NOINLINE logSemaphore #-}
logSemaphore :: QSem
logSemaphore = unsafePerformIO (newQSem 64)

runLog :: (Nix :> es, IOE :> es) => LogAccess -> [String] -> Eff es (Either String ByteString)
runLog access args = bracket_ (liftIO (waitQSem logSemaphore)) (liftIO (signalQSem logSemaphore)) (runExceptT (runNix (logArgs access args)))

nonEmptyLog :: Either String ByteString -> Maybe ByteString
nonEmptyLog (Right output) | not (BS.null output) = Just output
nonEmptyLog _ = Nothing

logAvailable :: (Nix :> es) => LogAccess -> FilePath -> Eff es Bool
logAvailable LocalLogs drv = isJust <$> localLogStamp drv
logAvailable RemoteLogs _ = return True

fetchStepLog :: (Nix :> es, IOE :> es) => LogAccess -> FilePath -> Eff es (Maybe ByteString)
fetchStepLog access drv = case access of
    LocalLogs -> do
        mirrored <- liftIO (mirroredLog drv)
        case mirrored of
            Just buildLog -> return (Just buildLog)
            Nothing -> localStoreLog access drv ["log", drv]
    RemoteLogs -> remoteLog access drv ["log", drv]

fetchInputLog :: (Nix :> es, IOE :> es) => LogAccess -> FilePath -> Eff es (Maybe ByteString)
fetchInputLog access drv = case access of
    LocalLogs -> do
        mirrored <- liftIO (mirroredLog drv)
        case mirrored of
            Just buildLog -> return (Just buildLog)
            Nothing -> localStoreLog access drv ["--offline", "log", drv]
    RemoteLogs -> remoteLog access drv ["log", drv]

localStoreLog :: (Nix :> es, IOE :> es) => LogAccess -> FilePath -> [String] -> Eff es (Maybe ByteString)
localStoreLog access drv args = do
    available <- logAvailable access drv
    if available then nonEmptyLog <$> runLog access args else return Nothing

remoteLog :: (Nix :> es, IOE :> es) => LogAccess -> FilePath -> [String] -> Eff es (Maybe ByteString)
remoteLog access drv args = do
    fetched <- nonEmptyLog <$> runLog access args
    case fetched of
        Just buildLog -> return (Just buildLog)
        Nothing -> liftIO (mirroredLog drv)

mirrorDirectory :: IO (Maybe FilePath)
mirrorDirectory = do
    configured <- lookupEnv "POINTY_BUILD_LOG_MIRROR"
    pure $ case configured of
        Just directory | not (null directory) -> Just directory
        _ -> Nothing

mirrorLogPath :: FilePath -> FilePath -> FilePath
mirrorLogPath directory drv = directory </> takeFileName drv

mirroredLog :: FilePath -> IO (Maybe ByteString)
mirroredLog drv = do
    configured <- mirrorDirectory
    case configured of
        Nothing -> pure Nothing
        Just directory -> do
            let path = mirrorLogPath directory drv
            outcome <-
                try
                    ( do
                        exists <- doesFileExist path
                        if exists then Just <$> BS.readFile path else pure Nothing
                    ) ::
                    IO (Either IOException (Maybe ByteString))
            pure (either (const Nothing) id outcome)

storeMirroredLog :: FilePath -> ByteString -> IO ()
storeMirroredLog drv buildLog = do
    configured <- mirrorDirectory
    case configured of
        Nothing -> pure ()
        Just directory -> do
            let destination = mirrorLogPath directory drv
            outcome <-
                try
                    ( do
                        createDirectoryIfMissing True directory
                        (temporary, handle) <- openBinaryTempFile directory (takeFileName drv ++ ".tmp")
                        BS.hPut handle buildLog
                        hClose handle
                        renameFile temporary destination
                    ) ::
                    IO (Either IOException ())
            pure (either (const ()) id outcome)

mirrorBuildLog :: (Nix :> es, IOE :> es) => FilePath -> Eff es ()
mirrorBuildLog certificate = do
    configured <- liftIO mirrorDirectory
    when (isJust configured) $ do
        mDrv <- lookupDeriver certificate
        case mDrv of
            Nothing -> return ()
            Just drv -> do
                resolved <- resolveBuildLog RemoteLogs drv
                forM_ resolved $ \entry ->
                    liftIO $ storeMirroredLog (resolvedDrv entry) (resolvedLog entry)

{-# NOINLINE localLogLineCache #-}
localLogLineCache :: IORef (Map FilePath (LogStamp, Maybe (Maybe Text)))
localLogLineCache = unsafePerformIO (newIORef Map.empty)

localLogLine :: (Nix :> es, IOE :> es) => FilePath -> Eff es (Maybe (Maybe Text))
localLogLine drv = do
    mirrored <- liftIO (mirroredLog drv)
    case mirrored of
        Just buildLog -> return (Just (lastMeaningfulLine buildLog))
        Nothing -> localStoreLogLine drv

localStoreLogLine :: (Nix :> es, IOE :> es) => FilePath -> Eff es (Maybe (Maybe Text))
localStoreLogLine drv = do
    mStamp <- localLogStamp drv
    case mStamp of
        Nothing -> return Nothing
        Just stamp -> do
            cached <- Map.lookup drv <$> liftIO (readIORef localLogLineCache)
            case cached of
                Just (cachedStamp, value) | cachedStamp == stamp -> return value
                _ -> do
                    result <- runLog LocalLogs ["--offline", "log", drv]
                    case result of
                        Right logBytes -> do
                            let value = lastMeaningfulLine <$> nonEmptyLog (Right logBytes)
                            liftIO $ atomicModifyIORef' localLogLineCache (\entries -> (Map.insert drv (stamp, value) entries, ()))
                            return value
                        Left _ -> return Nothing

data DrvSpec = DrvSpec
    { drvOutputs :: Map Text (Maybe FilePath)
    , drvInputDrvs :: Map FilePath [Text]
    , drvInputSrcs :: [FilePath]
    }
    deriving (Eq, Show)

data DrvNode = DrvNode
    { dnOutputs :: [FilePath]
    , dnInputs :: [FilePath]
    }

drvSpecNode :: DrvSpec -> DrvNode
drvSpecNode spec =
    DrvNode
        { dnOutputs = catMaybes (Map.elems (drvOutputs spec))
        , dnInputs = sort (Map.keys (drvInputDrvs spec))
        }

decodeDrvSpecs :: ByteString -> Maybe (Map FilePath DrvSpec)
decodeDrvSpecs = either (const Nothing) Just . (eitherDecodeStrict >=> parseEither parseDrvSpecs)

parseDerivationShow :: Value -> Parser (Map FilePath DrvNode)
parseDerivationShow = fmap (Map.map drvSpecNode) . parseDrvSpecs

parseDrvSpecs :: Value -> Parser (Map FilePath DrvSpec)
parseDrvSpecs = withObject "nix derivation show" $ \obj -> do
    version <- obj .:? "version"
    case version :: Maybe Int of
        Just 4 -> do
            derivations <- obj .: "derivations"
            Map.mapKeys inStore <$> traverse (parseDrvSpec inStore inputDrvsV4 inputSrcsV4) (derivations :: Map FilePath Value)
        _ -> traverse (parseDrvSpec id (.:? "inputDrvs") (.:? "inputSrcs")) =<< parseJSON (Object obj)
  where
    -- Nix 2.33 nests derivations under "derivations", moves inputDrvs to inputs.drvs and names paths by base name: https://releases.nixos.org/nix/nix-2.33.0/manual/release-notes/rl-2.33.html
    inStore name
        | isStorePath name = name
        | otherwise = "/nix/store/" ++ name
    inputDrvsV4 obj = fmap join . traverse (.:? "drvs") =<< obj .:? "inputs"
    inputSrcsV4 obj = fmap join . traverse (.:? "srcs") =<< obj .:? "inputs"

parseDrvSpec :: (FilePath -> FilePath) -> (Object -> Parser (Maybe (Map FilePath Value))) -> (Object -> Parser (Maybe [FilePath])) -> Value -> Parser DrvSpec
parseDrvSpec toStorePath inputDrvsOf inputSrcsOf = withObject "derivation" $ \obj -> do
    outputs <- obj .:? "outputs" .!= (Map.empty :: Map Text (Maybe OutputInfo))
    inputs <- inputDrvsOf obj .!= Map.empty
    srcs <- inputSrcsOf obj .!= []
    parsedInputs <- traverse parseInputOutputs inputs
    return
        DrvSpec
            { drvOutputs = Map.map (fmap toStorePath . (>>= outputInfoPath)) outputs
            , drvInputDrvs = Map.mapKeys toStorePath parsedInputs
            , drvInputSrcs = map toStorePath srcs
            }

parseInputOutputs :: Value -> Parser [Text]
parseInputOutputs (Array values) = parseJSON (Array values)
parseInputOutputs (Object obj) = fromMaybe ["out"] <$> (obj .:? "outputs")
parseInputOutputs _ = pure ["out"]

newtype OutputInfo = OutputInfo {outputInfoPath :: Maybe FilePath}

instance FromJSON OutputInfo where
    parseJSON = withObject "derivation output" $ \obj -> OutputInfo <$> obj .:? "path"

data StorePlan = StorePlan
    { spBuild :: Set FilePath
    , spFetch :: Set FilePath
    }
    deriving (Show)

instance Semigroup StorePlan where
    StorePlan build fetch <> StorePlan build' fetch' = StorePlan (build <> build') (fetch <> fetch')

instance Monoid StorePlan where
    mempty = StorePlan Set.empty Set.empty

data StepStore = StepStore
    { ssDrvOf :: Map Int FilePath
    , ssBuilt :: Maybe (Set FilePath)
    , ssOutputs :: Map Int FilePath
    , ssCache :: IORef (Map FilePath DrvNode)
    }

isStorePath :: FilePath -> Bool
isStorePath path = "/nix/store/" `isPrefixOf` path

validPaths :: (Nix :> es, IOE :> es) => [FilePath] -> Eff es (Maybe (Set FilePath))
validPaths paths
    | null storePaths = return (Just Set.empty)
    | otherwise = do
        result <- runExceptT $ runNix (["path-info", "--offline", "--json"] ++ storePaths)
        case result of
            Right output -> parsedValidity output
            Left _ -> return Nothing
  where
    storePaths = filter isStorePath paths
    parsedValidity output =
        case decodeValidity output of
            Nothing -> return Nothing
            Just entries
                | not (Set.fromList (map pack storePaths) `Set.isSubsetOf` Map.keysSet entries) -> return Nothing
                | otherwise -> do
                    released <- liftIO Released.releasedPaths
                    return $ Just (Set.fromList (map unpack (Map.keys (Map.filter (/= Null) entries))) `Set.difference` released)

decodeValidity :: ByteString -> Maybe (Map Text Value)
decodeValidity = either (const Nothing) Just . eitherDecodeStrict

buildStepStore :: (Nix :> es, IOE :> es) => Map Int Text -> Map Int FilePath -> Eff es StepStore
buildStepStore certificates outputs = do
    let
        storeCertificates = Map.filter isStorePath (Map.map unpack certificates)
    built <- validPaths (Set.toList (Set.fromList (Map.elems storeCertificates ++ Map.elems outputs)))
    let unbuilt = maybe storeCertificates (\valid -> Map.filter (`Set.notMember` valid) storeCertificates) built
    nodes <- queryDerivations (Set.toList (Set.fromList (Map.elems unbuilt)))
    let byOutput =
            Map.fromList
                [ (output, drv)
                | (drv, node) <- Map.toList nodes
                , output <- dnOutputs node
                ]
        drvOf = Map.mapMaybe (`Map.lookup` byOutput) unbuilt
    cache <- liftIO $ newIORef nodes
    return StepStore{ssDrvOf = drvOf, ssBuilt = built, ssOutputs = outputs, ssCache = cache}

rawStatusesBatched :: (Nix :> es, IOE :> es) => StepStore -> (Text -> Bool) -> Map Int Text -> Eff es (Map Int (Text, Maybe Text))
rawStatusesBatched store isRunning = Map.traverseWithKey classify
  where
    classify sid certificate = do
        certified <- isBuilt sid (unpack certificate)
        return $
            if certified
                then ("success", Nothing)
                else
                    if isRunning certificate
                        then ("running", Nothing)
                        else ("not-started", Nothing)

    isBuilt sid certificate
        | not (isStorePath certificate) = return False
        | otherwise = case ssBuilt store of
            Just valid -> pure (Set.member certificate valid && maybe True (`Set.member` valid) (Map.lookup sid (ssOutputs store)))
            Nothing -> do
                certificateValid <- pathPresent certificate
                case Map.lookup sid (ssOutputs store) of
                    Just output | output /= certificate -> (certificateValid &&) <$> pathPresent output
                    _ -> pure certificateValid

resolveStatusesBatched :: (Nix :> es, IOE :> es) => StepStore -> Map Int (Text, Maybe Text) -> Eff es (Map Int (Text, Maybe Text))
resolveStatusesBatched store statuses = do
    let seeds =
            [ (sid, drv)
            | (sid, (state, _)) <- Map.toList statuses
            , state == "failure" || state == "not-started"
            , Just drv <- [Map.lookup sid (ssDrvOf store)]
            ]
    ownLogs <-
        withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift ->
            mapConcurrently (unlift . seedFailureLog) seeds
    let ownResolved = Map.fromList (catMaybes ownLogs)
    resolved <- liftIO $ newIORef ownResolved
    plan <- queryStorePlan (Set.toList (Set.fromList [drv | (sid, drv) <- seeds, Map.notMember sid ownResolved]))
    seedNodes <- fetchNodes (ssCache store) (map snd seeds)
    visited <- liftIO $ newIORef (Map.fromList [(sid, Set.singleton drv) | (sid, drv) <- seeds])
    frontierRef <-
        liftIO $
            newIORef $
                Map.fromList
                    [ (sid, [(input, 1) | input <- dnInputs node])
                    | (sid, drv) <- seeds
                    , Just node <- [Map.lookup drv seedNodes]
                    ]
    let levelLoop = do
            frontier <- liftIO $ readIORef frontierRef
            let levelNodes = Set.fromList [drv | queue <- Map.elems frontier, (drv, _) <- queue]
            unless (Set.null levelNodes) $ do
                level <- fetchNodes (ssCache store) (Set.toList levelNodes)
                done <- liftIO $ readIORef resolved
                seen <- liftIO $ readIORef visited
                walked <-
                    withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift ->
                        mapConcurrently
                            ( \(sid, queue) ->
                                fmap ((,) sid) (unlift (walkQueue plan level (Map.findWithDefault Set.empty sid seen) queue))
                            )
                            [ (sid, queue)
                            | (sid, queue) <- Map.toList frontier
                            , not (Map.member sid done)
                            ]
                nextFrontier <- liftIO $ newIORef Map.empty
                forM_ walked $ \(sid, (mLine, seen', expanded)) -> do
                    liftIO $ modifyIORef' visited (Map.insert sid seen')
                    case mLine of
                        Just line ->
                            liftIO $ modifyIORef' resolved (Map.insert sid ("failure", line))
                        Nothing ->
                            unless (null expanded) $
                                liftIO $ modifyIORef' nextFrontier (Map.insert sid expanded)
                liftIO $ writeIORef frontierRef =<< readIORef nextFrontier
                levelLoop
    levelLoop
    resolvedMap <- liftIO $ readIORef resolved
    return $ Map.union resolvedMap statuses
  where
    seedFailureLog (sid, drv) = do
        mLine <- localLogLine drv
        return $ fmap (\line -> (sid, ("failure", line))) mLine

walkQueue :: (Nix :> es, IOE :> es) => StorePlan -> Map FilePath DrvNode -> Set FilePath -> [(FilePath, Int)] -> Eff es (Maybe (Maybe Text), Set FilePath, [(FilePath, Int)])
walkQueue plan level seen queue = go seen [] queue
  where
    go visited expanded [] = return (Nothing, visited, expanded)
    go visited expanded ((drv, depth) : rest)
        | drv `Set.member` visited = go visited expanded rest
        | depth > maxBfsDepth = go (Set.insert drv visited) expanded rest
        | not (Set.member drv (spBuild plan)) =
            go (Set.insert drv visited) expanded rest
        | otherwise = case Map.lookup drv level of
            Nothing -> go (Set.insert drv visited) expanded rest
            Just node -> do
                mLine <- localLogLine drv
                case mLine of
                    Just line -> do
                        allInvalid <- outputsAllInvalid node
                        if allInvalid
                            then return (Just line, Set.insert drv visited, expanded)
                            else go (Set.insert drv visited) expanded rest
                    Nothing ->
                        go
                            (Set.insert drv visited)
                            ( expanded
                                ++ [ (input, depth + 1)
                                   | input <- dnInputs node
                                   , depth < maxBfsDepth
                                   , input `Set.notMember` visited
                                   ]
                            )
                            rest

outputsAllInvalid :: (Nix :> es, IOE :> es) => DrvNode -> Eff es Bool
outputsAllInvalid node = case dnOutputs node of
    [] -> return False
    [_] -> return True
    outputs -> and <$> mapM (fmap not . pathPresent) outputs

cachedLog :: (Nix :> es, IOE :> es) => (FilePath -> Eff es (Maybe ByteString)) -> IORef (Map FilePath (Maybe ByteString)) -> FilePath -> Eff es (Maybe ByteString)
cachedLog fetch cacheRef drv = do
    cached <- Map.lookup drv <$> liftIO (readIORef cacheRef)
    case cached of
        Just result -> return result
        Nothing -> do
            result <- fetch drv
            liftIO $ atomicModifyIORef' cacheRef (\entries -> (Map.insert drv result entries, ()))
            return result

fetchNodes :: (Nix :> es, IOE :> es) => IORef (Map FilePath DrvNode) -> [FilePath] -> Eff es (Map FilePath DrvNode)
fetchNodes cacheRef paths = do
    cached <- liftIO $ readIORef cacheRef
    let wanted = Set.fromList paths
        missing = Set.toList (wanted `Set.difference` Map.keysSet cached)
    fetched <-
        if null missing
            then return Map.empty
            else do
                nodes <- queryDerivations missing
                liftIO $ modifyIORef' cacheRef (Map.union nodes)
                return nodes
    return $ Map.union fetched (Map.restrictKeys cached wanted)

queryDerivations :: (Nix :> es) => [FilePath] -> Eff es (Map FilePath DrvNode)
queryDerivations = bisectBatch showDerivations (\_ _ -> return Map.empty)
  where
    showDerivations paths = do
        result <- runExceptT $ runNix (["derivation", "show"] ++ paths)
        return $ maybe (Left ()) Right (either (const Nothing) decodeDrvNodes result)

decodeDrvNodes :: ByteString -> Maybe (Map FilePath DrvNode)
decodeDrvNodes = either (const Nothing) Just . (eitherDecodeStrict >=> parseEither parseDerivationShow)

queryStorePlan :: (Nix :> es) => [FilePath] -> Eff es StorePlan
queryStorePlan = bisectBatch dryRun (\_ path -> return (StorePlan (Set.singleton path) Set.empty))
  where
    dryRun paths = do
        (code, out, err) <- runNixStoreCli (["--realise", "--dry-run"] ++ paths)
        return $ case code of
            ExitSuccess -> Right (parseStorePlan (out <> err))
            ExitFailure _ -> Left ()

parseStorePlan :: ByteString -> StorePlan
parseStorePlan = go False (StorePlan Set.empty Set.empty) . BC.lines
  where
    go _ plan [] = plan
    go building plan (line : rest)
        | BC.isSuffixOf ":" line = go ("will be built:" `BC.isSuffixOf` line) plan rest
        | Just path <- entryOf line =
            go
                building
                ( if building
                    then plan{spBuild = Set.insert path (spBuild plan)}
                    else plan{spFetch = Set.insert path (spFetch plan)}
                )
                rest
        | otherwise = go building plan rest

    entryOf line = case BC.words line of
        [path] | "/nix/store/" `BC.isPrefixOf` path -> Just (BC.unpack path)
        _ -> Nothing

