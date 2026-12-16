{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Handlers.Store (listHandler, downloadHandler, seekHandler, storeFilesHandler, stepListHandler, stepDownloadHandler, stepSeekHandler, stepRawHandler, fromRawBase, stepBundleHandler, stepExtrasHandler, stepArtifactStatusHandler, resolveStepOutPath, ArtifactStatus (..), DirEntry (..), FileChunk, LineOffset, ByteOffset, fileChunkSize, maxViewableSize, checkViewableAndMime, parseSeekOffset) where

import ApiTypes (DynamicJson (..))

import Certificates (friendlyEvalError)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (mapConcurrently)
import Control.Monad (unless, void, when)
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Aeson (ToJSON (..), Value (Object), eitherDecode, eitherDecodeStrict')
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.Either (isRight)
import Data.List (intercalate, isPrefixOf)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE

import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, unpack)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Effectful (Eff, IOE, (:>))
import EffectRunner (runAppEffects)
import Effects (AppM, Nix, pathPresent, probeMimeType)
import GHC.Generics (Generic)
import Handlers.Cold (coldFilesFor, offloadedEnclosing, refuseColdFile, refuseOffloadedIn, requireColdFiles)
import Handlers.RunStep (buildExtras)
import Handlers.StepOutput (resolveStepOutPath, resolveStepOutPathEither)

import qualified Handlers.Zip as Zip
import Network.HTTP.Types (mkStatus, status200)
import Network.Wai (Application, Response, ResponseReceived, responseFile, responseLBS)
import NixStore (resolveStorePath)
import Servant (
    Header,
    Headers,
    ServerError (..),
    Tagged (..),
    addHeader,
    err400,
    err404,
    err500,
    throwError,
 )
import qualified Servant.Types.SourceT as S
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory)
import System.FilePath (joinPath, normalise, splitDirectories, splitPath, takeExtension, takeFileName, (</>))
import UserRepo (ReadRepoContext (..), runNixEvalJsonApplyInRepo, userRepoPath, withReadRepoTransaction)

import System.IO (IOMode (..), SeekMode (..), hSeek, withBinaryFile)

data DirEntry = DirEntry
    { name :: Text
    , isDir :: Bool
    , size :: Integer
    , viewable :: Bool
    , seekable :: Bool
    , mimeType :: Maybe Text
    , cold :: Bool
    }
    deriving (Generic, Show, ToJSON)

data ArtifactStatus = ArtifactStatus
    { artifactState :: Text
    , artifactMessage :: Maybe Text
    }
    deriving (Generic, Show, ToJSON)

stepArtifactStatusHandler :: Int -> Maybe Text -> FilePath -> AppM ArtifactStatus
stepArtifactStatusHandler stepId mCommit rel = do
    eOutPath <- lift (resolveStepOutPathEither stepId mCommit)
    case eOutPath of
        Left err -> pure (ArtifactStatus "unresolvable" (Just (T.pack err)))
        Right outPath -> do
            let basePath = T.unpack outPath
            assertNixStorePath basePath
            let absPath = normalise (basePath </> rel)
            assertInside absPath basePath
            present <- lift (pathPresent basePath)
            if not present
                then pure (ArtifactStatus "not-built" Nothing)
                else do
                    coldFiles <- requireColdFiles =<< lift (coldFilesFor outPath)
                    if isJust (offloadedEnclosing coldFiles rel)
                        then pure (ArtifactStatus "cold" (Just "This artifact is frozen in cold storage."))
                        else do
                            exists <- liftIO (stepFileExists basePath absPath rel)
                            if exists
                                then pure (ArtifactStatus "ready" Nothing)
                                else pure (ArtifactStatus "missing-file" (Just ("'" <> T.pack rel <> "' was not found in this revision's built output.")))

stepFileExists :: FilePath -> FilePath -> FilePath -> IO Bool
stepFileExists basePath absPath rel = do
    mZip <- resolveZipPath basePath rel
    case mZip of
        Just (zipPath, internalPath)
            | null internalPath -> doesFileExist =<< resolveStorePath zipPath
            | otherwise -> isRight <$> Zip.readZipFile zipPath internalPath
        Nothing -> doesFileExist =<< resolveStorePath absPath

stepListHandler :: Int -> Maybe Text -> Maybe FilePath -> AppM [DirEntry]
stepListHandler stepId mCommit mRel = do
    outPath <- resolveStepOutPath stepId mCommit
    requirePresent outPath
    coldFiles <- lift (coldFilesFor outPath)
    listHandler coldFiles outPath mRel

requirePresent :: Text -> AppM ()
requirePresent outPath = do
    present <- lift (pathPresent (T.unpack outPath))
    unless present $ throwError err404{errBody = "The step output at this revision is not built."}

stepDownloadHandler :: Int -> Maybe Text -> FilePath -> AppM (Headers '[Header "Content-Disposition" Text, Header "Content-Length" Integer] (S.SourceT IO BS.ByteString))
stepDownloadHandler stepId mCommit rel = do
    outPath <- resolveStepOutPath stepId mCommit
    requirePresent outPath
    refuseColdFile outPath rel
    downloadHandler outPath rel

fromRawBase :: FilePath -> [String] -> Application
fromRawBase basePath segments _ respond = do
    let baseSegments = drop 1 (splitPath basePath)
        allSegments = baseSegments ++ segments
    storeFilesHandler' allSegments respond


stepRawHandler :: Int -> Maybe Text -> [String] -> Tagged AppM Application
stepRawHandler stepId mCommit segments = Tagged $ \request respond -> do
    resolution <- runAppEffects $ runExceptT $ do
        outPath <- resolveStepOutPath stepId mCommit
        requirePresent outPath
        refuseColdFile outPath (joinPath segments)
        pure outPath
    case resolution of
        Left err -> respond $ responseLBS (mkStatus (errHTTPCode err) (TE.encodeUtf8 (T.pack (errReasonPhrase err)))) (errHeaders err) (errBody err)
        Right basePath -> fromRawBase (T.unpack basePath) segments request respond

stepBundleHandler :: Int -> Text -> [String] -> Tagged AppM Application
stepBundleHandler stepId commit = stepRawHandler stepId (Just commit)

storeFilesHandler' :: [String] -> (Response -> IO ResponseReceived) -> IO ResponseReceived
storeFilesHandler' segments respond = do
    result <- runAppEffects $ runExceptT $ do
        unless (length segments >= 3) $
            throwError err400{errBody = "Invalid store path"}
        let absPath = normalise $ "/" ++ intercalate "/" segments
            basePath = normalise $ "/" ++ intercalate "/" (take 3 segments)
            rel = joinPath (drop 3 segments)
        assertNixStorePath absPath
        assertInside absPath basePath
        mZip <- liftIO $ resolveZipPath basePath rel
        case mZip of
            Just (zipPath, internalPath)
                | null internalPath -> throwError err404
                | otherwise -> do
                    (_, lbs) <- liftZip err404 $ Zip.readZipFile zipPath internalPath
                    pure $ Right (lbs, fromMaybe "application/octet-stream" (mimeTypeByExtension internalPath))
            Nothing -> do
                realPath <- liftIO $ resolveStorePath absPath
                exists <- liftIO $ doesFileExist realPath
                unless exists $ throwError err404
                mime <- lift $ resolvedMimeType absPath realPath
                pure $ Left (realPath, mime)
    case result of
        Left err -> respond $ responseLBS (mkStatus (errHTTPCode err) (TE.encodeUtf8 (T.pack (errReasonPhrase err)))) (errHeaders err) (errBody err)
        Right (Left (path, mime)) -> do
            let headers = [("Content-Type", TE.encodeUtf8 mime)]
            respond $ responseFile status200 headers path Nothing
        Right (Right (lbs, mime)) -> do
            let headers = [("Content-Type", TE.encodeUtf8 mime)]
            respond $ responseLBS status200 headers lbs

listHandler :: Either Text (Set Text) -> Text -> Maybe FilePath -> AppM [DirEntry]
listHandler mColdFiles outPathText mRel = do
    let basePath = T.unpack outPathText
    assertNixStorePath basePath
    let rel = fromMaybe "" mRel
        absPath = normalise (basePath </> rel)
    assertInside absPath basePath
    mZipResult <- liftIO $ resolveZipPath basePath rel
    case mZipResult of
        Just (zipPath, internalPath) -> do
            coldFiles <- requireColdFiles mColdFiles
            refuseOffloadedIn coldFiles rel
            map zipItemToDirEntry <$> liftZip err400 (Zip.listZipDirectory zipPath internalPath)
        Nothing -> do
            names <- liftIO $ listDirectory =<< resolveStorePath absPath
            liftIO $ mapConcurrently (runAppEffects . buildDirEntry (either (const Nothing) Just mColdFiles) rel absPath) names

buildDirEntry :: (Nix :> es, IOE :> es) => Maybe (Set Text) -> FilePath -> FilePath -> FilePath -> Eff es DirEntry
buildDirEntry mColdFiles rel absPath n = do
    let logical = absPath </> n
        entryPath = T.pack (normalise (rel </> n))
        isCold = maybe False (Set.member entryPath) mColdFiles
        mayBeOffloaded = maybe True (Set.member entryPath) mColdFiles
    p <- liftIO $ resolveStorePath logical
    isD <- liftIO $ doesDirectoryExist p
    if isD
        then pure $ DirEntry (T.pack n) True 0 False False Nothing isCold
        else do
            isZipFile <- liftIO $ if isZipPath logical then doesFileExist p else pure False
            if isZipFile
                then do
                    sz <- liftIO $ getFileSize p
                    pure $ DirEntry (T.pack n) True sz False False (Just "application/zip") isCold
                else do
                    sz <- liftIO $ getFileSize p
                    (isViewable, isSeekable, mime) <-
                        if mayBeOffloaded
                            then pure (viewability sz (mimeTypeByExtension logical))
                            else checkViewableAndMime logical p sz
                    pure $ DirEntry (T.pack n) False sz isViewable isSeekable mime isCold

isZipPath :: FilePath -> Bool
isZipPath p = map toLower (takeExtension p) == ".zip"

liftZip :: ServerError -> IO (Either String a) -> AppM a
liftZip serverError action =
    either (\message -> throwError serverError{errBody = TLE.encodeUtf8 $ TL.pack message}) pure =<< liftIO action

resolveZipPath :: FilePath -> FilePath -> IO (Maybe (FilePath, FilePath))
resolveZipPath basePath rel = do
    let comps = splitDirectories rel
    if any (`elem` [".", ".."]) comps
        then pure Nothing
        else findZipPrefix comps 1
  where
    findZipPrefix _ k | k < 1 = pure Nothing
    findZipPrefix comps k
        | k > length comps = pure Nothing
        | otherwise = do
            let prefix = joinPath (take k comps)
            if isZipPath prefix
                then do
                    fullPath <- resolveStorePath (basePath </> prefix)
                    exists <- doesFileExist fullPath
                    if exists
                        then pure $ Just (fullPath, joinPath (drop k comps))
                        else findZipPrefix comps (k + 1)
                else findZipPrefix comps (k + 1)

zipItemToDirEntry :: Zip.ZipItem -> DirEntry
zipItemToDirEntry item
    | Zip.zipItemIsDirectory item = DirEntry itemName True 0 False False Nothing False
    | otherwise = DirEntry itemName False itemSize viewable' False mime False
  where
    itemName = T.pack $ Zip.zipItemName item
    itemSize = Zip.zipItemSize item
    mime = mimeTypeByExtension $ Zip.zipItemName item
    viewable' = maybe False (\m -> isReadableMimeType m && itemSize <= maxViewableSize) mime

downloadHandler :: Text -> FilePath -> AppM (Headers '[Header "Content-Disposition" Text, Header "Content-Length" Integer] (S.SourceT IO BS.ByteString))
downloadHandler outPathText rel = do
    let basePath = T.unpack outPathText
    assertNixStorePath basePath
    let absPath = normalise (basePath </> rel)
        filename = T.pack $ takeFileName rel
        disposition = "attachment; filename=\"" <> filename <> "\""
    assertInside absPath basePath
    let serveFile path = do
            fileSize <- liftIO $ getFileSize path
            let source = readFileChunked path
            return $ addHeader disposition $ addHeader fileSize source
    mZip <- liftIO $ resolveZipPath basePath rel
    case mZip of
        Just (zipPath, internalPath)
            | null internalPath -> serveFile zipPath
            | otherwise -> do
                (size, lbs) <- liftZip err404 $ Zip.readZipFile zipPath internalPath
                let source = S.source (LBS.toChunks lbs)
                return $ addHeader disposition $ addHeader size source
        Nothing -> do
            realPath <- liftIO $ resolveStorePath absPath
            isFile <- liftIO $ doesFileExist realPath
            unless isFile $ throwError err404
            serveFile realPath

fileChunkSize :: Int
fileChunkSize = 2 * 1024 * 1024

maxViewableSize :: Integer
maxViewableSize = 5 * 1024 * 1024

readFileChunked :: FilePath -> S.SourceT IO BS.ByteString
readFileChunked path = S.SourceT $ \k ->
    withBinaryFile path ReadMode $ \h ->
        k $ readChunks h
  where
    readChunks h = S.fromActionStep BS.null (BS.hGet h fileChunkSize)

mimeTypeByExtension :: FilePath -> Maybe Text
mimeTypeByExtension path = case map toLower (takeExtension path) of
    ".txt" -> Just "text/plain"
    ".css" -> Just "text/css"
    ".js" -> Just "application/javascript"
    ".mjs" -> Just "application/javascript"
    ".svg" -> Just "image/svg+xml"
    ".woff" -> Just "font/woff"
    ".woff2" -> Just "font/woff2"
    ".ttf" -> Just "font/ttf"
    ".eot" -> Just "application/vnd.ms-fontobject"
    ".json" -> Just "application/json"
    ".xml" -> Just "application/xml"
    ".html" -> Just "text/html"
    ".htm" -> Just "text/html"
    ".csv" -> Just "text/csv"
    ".tsv" -> Just "text/tab-separated-values"
    ".pdb" -> Just "chemical/x-pdb"
    ".zip" -> Just "application/zip"
    _ -> Nothing

resolvedMimeType :: (Nix :> es) => FilePath -> FilePath -> Eff es Text
resolvedMimeType namePath contentPath = case mimeTypeByExtension namePath of
    Just mime -> pure mime
    Nothing -> do
        detected <- probeMimeType contentPath
        pure $ fromMaybe "application/octet-stream" detected

storeFilesHandler :: [String] -> Tagged AppM Application
storeFilesHandler segments = Tagged $ \_ respond -> do
    result <- runAppEffects $ runExceptT $ do
        unless (length segments >= 3) $
            throwError err400{errBody = "Invalid store path"}
        let absPath = normalise $ "/" ++ intercalate "/" segments
            basePath = normalise $ "/" ++ intercalate "/" (take 3 segments)
        assertNixStorePath absPath
        assertInside absPath basePath
        realPath <- liftIO $ resolveStorePath absPath
        exists <- liftIO $ doesFileExist realPath
        unless exists $ throwError err404
        mime <- lift $ resolvedMimeType absPath realPath
        pure (realPath, mime)
    case result of
        Left err -> respond $ responseLBS (mkStatus (errHTTPCode err) (TE.encodeUtf8 $ T.pack $ errReasonPhrase err)) (errHeaders err) (errBody err)
        Right (path, mime) -> do
            let headers = [("Content-Type", TE.encodeUtf8 mime)]
            respond $ responseFile status200 headers path Nothing

checkViewableAndMime :: (Nix :> es) => FilePath -> FilePath -> Integer -> Eff es (Bool, Bool, Maybe Text)
checkViewableAndMime namePath contentPath sz = do
    mType <-
        if sz == 0 then
            pure (Just "text/plain")

        else
            maybe (probeMimeType contentPath) (pure . Just) (mimeTypeByExtension namePath)
    pure (viewability sz mType)

viewability :: Integer -> Maybe Text -> (Bool, Bool, Maybe Text)
viewability sz mType = (isReadable && sz <= maxViewableSize, isReadable && sz > maxViewableSize, mType)
  where
    isReadable = maybe False isReadableMimeType mType

isReadableMimeType :: Text -> Bool
isReadableMimeType mimeType =
    any
        (`T.isPrefixOf` mimeType)
        [ "text/"
        , "chemical/x-pdb"
        , "application/json"
        , "application/xml"
        , "application/javascript"
        , "application/x-javascript"
        , "application/typescript"
        , "application/x-httpd-php"
        , "application/x-sh"
        , "application/x-shellscript"
        ]

assertNixStorePath :: FilePath -> AppM ()
assertNixStorePath path =
    unless ("/nix/store/" `isPrefixOf` path) $
        throwError err400{errBody = "Invalid store path"}

assertInside :: FilePath -> FilePath -> AppM ()
assertInside path base =
    unless (".." `notElem` pathSegments && splitDirectories (normalise base) `isPrefixOf` pathSegments) $
        throwError err400{errBody = "Path traversal not allowed"}
  where
    pathSegments = splitDirectories (normalise path)

stepExtrasHandler :: Int -> Maybe Text -> Maybe FilePath -> AppM DynamicJson
stepExtrasHandler stepId mCommit mDirPath = do
    repoPath <- liftIO userRepoPath
    commitHash <- resolveCommitHash mCommit
    let ctx = ReadRepoContext repoPath commitHash
        stepAttr = "#pointy.steps." ++ show stepId
        applyExpr = "(s: if s ? meta.pointy.extras.outPath then s.meta.pointy.extras.outPath else null)"
    extrasResult <- lift $ runExceptT $ runNixEvalJsonApplyInRepo ctx applyExpr stepAttr
    extrasPath <- case extrasResult of
        Left err ->
            throwError err500{errBody = TLE.encodeUtf8 (TL.pack (friendlyEvalError "Cannot evaluate extras at this revision" err))}
        Right output ->
            case eitherDecodeStrict' output :: Either String (Maybe FilePath) of
                Left err ->
                    throwError err500{errBody = TLE.encodeUtf8 (TL.pack ("Failed to decode extras outPath: " ++ err))}
                Right Nothing ->
                    return Nothing
                Right (Just path) -> do
                    present <- lift (pathPresent path)
                    return (if present then Just path else Nothing)
    case extrasPath of
        Nothing -> return (DynamicJson "{}")
        Just extrasPath_ -> do
            assertNixStorePath extrasPath_
            let dirPath = fromMaybe "" mDirPath
                metaPath = normalise (extrasPath_ </> dirPath </> "meta.json")
            assertInside metaPath extrasPath_
            metaReal <- liftIO $ resolveStorePath metaPath
            exists <- liftIO $ doesFileExist metaReal
            if not exists
                then do
                    liftIO $ void $ forkIO $ runAppEffects $ buildExtras ctx stepId
                    return (DynamicJson "{}")
                else do
                    sz <- liftIO $ getFileSize metaReal
                    when (sz > maxExtrasJsonBytes) $
                        throwError err400{errBody = "extras meta.json exceeds 10 MiB size limit"}
                    content <- liftIO $ LBS.readFile metaReal
                    case eitherDecode content of
                        Left err ->
                            throwError err500{errBody = TLE.encodeUtf8 (TL.pack ("extras meta.json parse error: " ++ err))}
                        Right (Object _) -> return (DynamicJson content)
                        Right _ ->
                            throwError err500{errBody = "extras meta.json is not a JSON object"}
  where
    maxExtrasJsonBytes = 10 * 1024 * 1024 

resolveCommitHash :: Maybe Text -> AppM String
resolveCommitHash mCommit = case mCommit of
    Just c -> return (unpack c)
    Nothing -> do
        result <- lift $ withReadRepoTransaction $ \(ReadRepoContext _ h) -> return h
        case result of
            Left err -> throwError err500{errBody = TLE.encodeUtf8 (TL.pack ("resolveCommitHash: " ++ err))}
            Right h -> return h

newtype LineOffset = LineOffset Int

instance ToJSON LineOffset where
    toJSON (LineOffset offset) = toJSON offset

newtype ByteOffset = ByteOffset Int

instance ToJSON ByteOffset where
    toJSON (ByteOffset offset) = toJSON offset

data FileChunk = FileChunk
    { content :: Text
    , startOffset :: ByteOffset
    , endOffset :: ByteOffset
    , startLine :: LineOffset
    , endLine :: LineOffset
    , eof :: Bool
    }
    deriving (Generic, ToJSON)

parseSeekOffset :: Maybe Int -> Maybe Int -> Int -> AppM (Either LineOffset ByteOffset)
parseSeekOffset line byteOffset bytes = do
    when (bytes == 0) $
        throwError err400{errBody = "bytes must not be zero"}
    when (bytes < -fileChunkSize || bytes > fileChunkSize) $
        throwError err400{errBody = TLE.encodeUtf8 (TL.pack ("abs(bytes) must be <= " ++ show fileChunkSize))}
    case (line, byteOffset) of
        (Just value, Nothing)
            | value < 1 -> throwError err400{errBody = "line must be >= 1"}
            | otherwise -> return (Left (LineOffset value))
        (Nothing, Just value)
            | value < 0 -> throwError err400{errBody = "offset must be >= 0"}
            | otherwise -> return (Right (ByteOffset value))
        _ -> throwError err400{errBody = "Specify exactly one of line or offset"}

stepSeekHandler :: Int -> Maybe Text -> FilePath -> Maybe Int -> Maybe Int -> Int -> AppM FileChunk
stepSeekHandler stepId mCommit rel line byteOffset bytes = do
    offset <- parseSeekOffset line byteOffset bytes
    outPath <- resolveStepOutPath stepId mCommit
    requirePresent outPath
    refuseColdFile outPath rel
    seekHandler outPath rel offset bytes

seekHandler :: Text -> FilePath -> Either LineOffset ByteOffset -> Int -> AppM FileChunk
seekHandler basePathText rel offset bytes = do
    let basePath = T.unpack basePathText
    assertNixStorePath basePath
    let absPath = normalise (basePath </> rel)
    assertInside absPath basePath
    realPath <- liftIO $ resolveStorePath absPath
    isFile <- liftIO $ doesFileExist realPath
    unless isFile $ throwError err404
    fileSize <- liftIO $ getFileSize realPath
    case offset of
        Right (ByteOffset value)
            | fromIntegral value > fileSize ->
                throwError err400{errBody = "seek offset beyond end of file"}
        _ -> return ()
    liftIO $ seekFileChunk realPath offset bytes fileSize

seekFileChunk :: FilePath -> Either LineOffset ByteOffset -> Int -> Integer -> IO FileChunk
seekFileChunk path offset bytes fileSize = do
    (anchorOffset, anchorLine) <- case offset of
        Left line -> do
            (resolvedOffset, resolvedLine) <- findLineOffset path line fileSize
            return (resolvedOffset, Just resolvedLine)
        Right byteOffset -> return (byteOffset, Nothing)
    let ByteOffset anchorValue = anchorOffset
        rawStartOffset = ByteOffset (if bytes > 0 then anchorValue else max 0 (anchorValue + bytes))
    alignedStartOffset@(ByteOffset startValue) <- alignUTF8Start path rawStartOffset fileSize
    let requestedBytes =
            if bytes > 0 then bytes else anchorValue - startValue
        knownStartLine =
            if bytes > 0 then anchorLine else Nothing
    readSeekChunk path alignedStartOffset requestedBytes fileSize knownStartLine

findLineOffset :: FilePath -> LineOffset -> Integer -> IO (ByteOffset, LineOffset)
findLineOffset path (LineOffset targetLine) fileSize =
    withBinaryFile path ReadMode $ \h -> do
        let go currentOffset currentLine
                | currentLine >= targetLine = return (ByteOffset currentOffset, LineOffset currentLine)
                | currentOffset >= fromIntegral fileSize = return (ByteOffset (fromIntegral fileSize), LineOffset currentLine)
                | otherwise = do
                    let bufSize = min fileChunkSize (fromIntegral fileSize - currentOffset)
                    bs <- BS.hGet h bufSize
                    if BS.null bs
                        then return (ByteOffset currentOffset, LineOffset currentLine)
                        else do
                            let newlineCount = BS.count 10 bs
                            if currentLine + newlineCount >= targetLine
                                then do
                                    let targetNewline = targetLine - currentLine
                                        indices = BS.elemIndices 10 bs
                                        position = case drop (targetNewline - 1) indices of
                                            (index : _) -> currentOffset + index + 1
                                            [] -> currentOffset
                                    return (ByteOffset position, LineOffset targetLine)
                                else go (currentOffset + BS.length bs) (currentLine + newlineCount)
        go 0 1

lineNumberAtOffset :: FilePath -> ByteOffset -> IO LineOffset
lineNumberAtOffset path (ByteOffset targetOffset)
    | targetOffset <= 0 = return (LineOffset 1)
    | otherwise = withBinaryFile path ReadMode $ \h -> do
        let go offset lineNumber
                | offset <= 0 = return (LineOffset lineNumber)
                | otherwise = do
                    let bufSize = min offset fileChunkSize
                        startRead = offset - bufSize
                    hSeek h AbsoluteSeek (fromIntegral startRead)
                    bs <- BS.hGet h bufSize
                    go startRead (lineNumber + BS.count 10 bs)
        go targetOffset 1

alignUTF8Start :: FilePath -> ByteOffset -> Integer -> IO ByteOffset
alignUTF8Start path offset@(ByteOffset requested) fileSize
    | requested <= 0 || fromIntegral requested >= fileSize = return offset
    | otherwise =
        withBinaryFile path ReadMode $ \h -> do
            hSeek h AbsoluteSeek (fromIntegral requested)
            prefix <- BS.hGet h 3
            return $ ByteOffset (requested + BS.length (BS.takeWhile (\byte -> byte >= 0x80 && byte < 0xC0) prefix))

readSeekChunk :: FilePath -> ByteOffset -> Int -> Integer -> Maybe LineOffset -> IO FileChunk
readSeekChunk path startOffset@(ByteOffset startValue) requestedBytes fileSize knownStartLine = do
    withBinaryFile path ReadMode $ \h -> do
        hSeek h AbsoluteSeek (fromIntegral startValue)
        bs <- BS.hGet h (min fileChunkSize (max 0 requestedBytes))
        let trimmed = if startValue + BS.length bs < fromIntegral fileSize then trimToValidUTF8 bs else bs
            content' = TE.decodeUtf8With lenientDecode trimmed
            endOffset = ByteOffset (startValue + BS.length trimmed)
            eof' = startValue + BS.length trimmed >= fromIntegral fileSize
        resolvedStartLine@(LineOffset startLineValue) <- maybe (lineNumberAtOffset path startOffset) return knownStartLine
        let resolvedEndLine = LineOffset (startLineValue + BS.count 10 trimmed)
        return
            FileChunk
                { content = content'
                , startOffset = startOffset
                , endOffset = endOffset
                , startLine = resolvedStartLine
                , endLine = resolvedEndLine
                , eof = eof'
                }

trimToValidUTF8 :: BS.ByteString -> BS.ByteString
trimToValidUTF8 bs
    | BS.null bs = bs
    | otherwise =
        let lastB = BS.last bs
         in case () of
                _
                    | lastB < 0x80 -> bs
                    | lastB >= 0xC0 -> BS.init bs
                    | otherwise ->
                        let (prefix, trail) = BS.spanEnd (\b -> b >= 0x80 && b < 0xC0) bs
                            trailLen = BS.length trail
                         in if BS.null prefix
                                then bs
                                else
                                    let startB = BS.last prefix
                                        needed = case () of
                                            _
                                                | startB >= 0xF0 -> 3
                                                | startB >= 0xE0 -> 2
                                                | startB >= 0xC0 -> 1
                                                | otherwise -> 0
                                     in if trailLen >= needed
                                            then bs
                                            else BS.take (BS.length prefix - 1) bs
