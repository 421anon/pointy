{-# LANGUAGE OverloadedStrings #-}

module Fixture.Document (
    FixtureDocument (..),
    FixtureAgent (..),
    FixtureAgentEdit (..),
    FixtureAgentQuestion (..),
    loadDocument,
    jsonAnswer,
    rawAnswer,
    appliedAnswer,
    derivationAnswer,
    derivationOutputs,
    logAnswer,
    coldStorageStatus,
    forPriorCommit,
    narSizeFor,
    pseudoHash,
) where

import Control.Applicative ((<|>))
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecode, object, toJSON, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit, ord)
import Data.List (isInfixOf, nub, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as Vector
import ProjectTree (stepEntries)
import System.Directory (doesFileExist)
import Text.Read (readMaybe)

data FixtureDocument = FixtureDocument
    { documentBranch :: Text
    , documentJson :: Map.Map String Value
    , documentRaw :: Map.Map String Text
    , documentPresets :: Value
    , documentOutPaths :: Map.Map String Text
    , documentCertificates :: Map.Map String Text
    , documentExtrasOutPaths :: Map.Map String (Maybe Text)
    , documentNotices :: Map.Map String Value
    , documentReviews :: Map.Map String Value
    , documentProjectStepIds :: Map.Map String Value
    , documentValidPaths :: [FilePath]
    , documentDerivations :: Map.Map FilePath FilePath
    , documentLogs :: Map.Map FilePath FilePath
    , documentReferences :: Map.Map FilePath [FilePath]
    , documentOutputs :: Map.Map FilePath [FilePath]
    , documentAgent :: Maybe FixtureAgent
    , documentColdStorage :: Maybe (Map.Map String Value)
    , documentNarSizes :: Map.Map FilePath Integer
    , documentPriorOutPaths :: Map.Map String Text
    , documentPriorCertificates :: Map.Map String Text
    }

data FixtureAgent = FixtureAgent
    { agentTitle :: Maybe Text
    , agentReply :: Maybe Text
    , agentEdits :: [FixtureAgentEdit]
    , agentQuestion :: Maybe FixtureAgentQuestion
    }

data FixtureAgentQuestion = FixtureAgentQuestion
    { questionPromptMatch :: Text
    , questionTitle :: Text
    , questionOptions :: [Text]
    }

data FixtureAgentEdit = FixtureAgentEdit
    { editPath :: FilePath
    , editContent :: Maybe Text
    , editFind :: Maybe Text
    , editReplace :: Maybe Text
    }

instance FromJSON FixtureAgentQuestion where
    parseJSON = withObject "FixtureAgentQuestion" $ \obj ->
        FixtureAgentQuestion
            <$> obj .: "promptMatch"
            <*> obj .: "title"
            <*> obj .: "options"

instance ToJSON FixtureAgentQuestion where
    toJSON question =
        object
            [ "promptMatch" .= questionPromptMatch question
            , "title" .= questionTitle question
            , "options" .= questionOptions question
            ]

instance FromJSON FixtureAgent where
    parseJSON = withObject "FixtureAgent" $ \obj ->
        FixtureAgent
            <$> obj .:? "title"
            <*> obj .:? "reply"
            <*> (obj .:? "edits" .!= Object KeyMap.empty >>= parseAgentEdits)
            <*> obj .:? "question"

instance ToJSON FixtureAgent where
    toJSON agent =
        object $
            [ "title" .= agentTitle agent
            , "reply" .= agentReply agent
            , "edits" .= agentEdits agent
            ]
                ++ maybe [] (\question -> ["question" .= question]) (agentQuestion agent)

instance FromJSON FixtureAgentEdit where
    parseJSON = withObject "FixtureAgentEdit" $ \obj ->
        FixtureAgentEdit
            <$> obj .: "path"
            <*> obj .:? "content"
            <*> obj .:? "find"
            <*> obj .:? "replace"

instance ToJSON FixtureAgentEdit where
    toJSON edit =
        object $
            ["path" .= editPath edit]
                ++ maybe [] (\content -> ["content" .= content]) (editContent edit)
                ++ maybe [] (\find -> ["find" .= find]) (editFind edit)
                ++ maybe [] (\replace -> ["replace" .= replace]) (editReplace edit)

parseAgentEdits :: Value -> Parser [FixtureAgentEdit]
parseAgentEdits (Object edits) = mapM (uncurry parseNamedEdit) (KeyMap.toList edits)
  where
    parseNamedEdit name = parseEditValue (Key.toText name)
parseAgentEdits (Array edits) = mapM parseJSON (Vector.toList edits)
parseAgentEdits value = fail ("agent.edits must be an object or array of edits, not " ++ show value)

parseEditValue :: Text -> Value -> Parser FixtureAgentEdit
parseEditValue path (String content) = pure (FixtureAgentEdit (T.unpack path) (Just content) Nothing Nothing)
parseEditValue path (Object fields) =
    FixtureAgentEdit (T.unpack path)
        <$> fields .:? "content"
        <*> fields .:? "find"
        <*> fields .:? "replace"
parseEditValue path value = fail ("agent edit for " ++ T.unpack path ++ " must be a string or object, not " ++ show value)

instance FromJSON FixtureDocument where
    parseJSON = withObject "FixtureDocument" $ \obj ->
        FixtureDocument
            <$> obj .:? "branch" .!= "screenshots"
            <*> (Map.mapKeys T.unpack <$> obj .:? "json" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "raw" .!= Map.empty)
            <*> obj .:? "presets" .!= Null
            <*> (Map.mapKeys T.unpack <$> obj .:? "outPaths" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "certificates" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "extrasOutPaths" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "notices" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "reviews" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "projectStepIds" .!= Map.empty)
            <*> obj .:? "valid" .!= []
            <*> (Map.mapKeys T.unpack <$> obj .:? "derivations" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "logs" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "references" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "outputs" .!= Map.empty)
            <*> obj .:? "agent"
            <*> obj .:? "coldStorage"
            <*> (Map.mapKeys T.unpack <$> obj .:? "narSizes" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "priorOutPaths" .!= Map.empty)
            <*> (Map.mapKeys T.unpack <$> obj .:? "priorCertificates" .!= Map.empty)

loadDocument :: FilePath -> IO (Either String FixtureDocument)
loadDocument path = eitherDecode <$> LBS.readFile path

jsonAnswer :: FixtureDocument -> String -> Either String String
jsonAnswer document attr =
    maybe (Left ("fixture has no answer for " ++ attr)) (Right . encodeValue) (Map.lookup attr (documentJson document))

rawAnswer :: FixtureDocument -> String -> Either String String
rawAnswer document attr =
    maybe (Left ("fixture has no raw answer for " ++ attr)) (Right . T.unpack) (Map.lookup attr (documentRaw document))

appliedAnswer :: FixtureDocument -> String -> String -> Either String String
appliedAnswer document applyExpr attr
    | "pointy.root or null" `isInfixOf` applyExpr = Right (encodeValue (object ["missing" .= ("linked-data" :: Text)]))
    | "flake.outPath + \"/steps\"" `isInfixOf` applyExpr = Right (encodeValue (object []))
    | "attrNames" `isInfixOf` applyExpr, attr == "#pointy.projects" = Right (encodeValue (toJSON (projectIds document)))
    | "builtins.tryEval (s.key or null)" `isInfixOf` applyExpr, attr == "#pointy" =
        Right (encodeValue (toJSON (Map.mapWithKey (\stepId _ -> fixtureKey document stepId) (documentOutPaths document))))
    | "builtins.mapAttrs (id: s:" `isInfixOf` applyExpr = Right (encodeValue (headStepsValue document))
    | "attrNames" `isInfixOf` applyExpr, attr == "#pointy.steps", "builtins.tryEval (toString s.outPath)" `isInfixOf` applyExpr = Right (encodeValue (stepEvaluationsValue document (Map.keys (documentOutPaths document))))
    | "builtins.tryEval (toString s.outPath)" `isInfixOf` applyExpr = Right (encodeValue (stepEvaluationsValue document (idsIn applyExpr)))
    | "attrNames" `isInfixOf` applyExpr, attr == "#pointy.steps", "uploaded.hash" `isInfixOf` applyExpr = Right (encodeValue (stepEvaluationsValue document (Map.keys (documentOutPaths document))))
    | "uploaded.hash" `isInfixOf` applyExpr = Right (encodeValue (stepEvaluationsValue document (idsIn applyExpr)))
    | applyExpr == "steps: builtins.attrNames steps", attr == "#pointy.steps" = Right (encodeValue (toJSON (Map.keys (documentOutPaths document))))
    | "stepRefsOf" `isInfixOf` applyExpr, "genericClosure" `isInfixOf` applyExpr = Right (encodeValue (toJSON (inputGraphValue document (take 1 (idsIn applyExpr)))))
    | "stepRefsOf" `isInfixOf` applyExpr = Right (encodeValue (headStepsValue document))
    | "removeAttrs" `isInfixOf` applyExpr = jsonAnswer document attr
    | "project.certificates or project.outPaths" `isInfixOf` applyExpr = Right (encodeValue (projectStatusPaths document key))
    | "genericClosure" `isInfixOf` applyExpr = Right (encodeValue (toJSON [stepBuildValue stepId path | stepId <- Map.keys (documentOutPaths document), Just path <- [statusPathOf document stepId]]))
    | "step.meta.pointy.extras.outPath or null" `isInfixOf` applyExpr = maybe (Left ("fixture has no output for " ++ attr)) (Right . encodeValue . revisionRootsValue) (Map.lookup key (documentOutPaths document))
    | "step.certificate or step" `isInfixOf` applyExpr, attr == "#pointy.steps" = maybe (Left "fixture has no build target for one of the steps") (Right . encodeValue . toJSON . map stepTarget) (traverse (statusPathOf document) (idsIn applyExpr))
    | "step.certificate or step" `isInfixOf` applyExpr = maybe (Left ("fixture has no build target for " ++ attr)) (Right . encodeValue . stepTarget) (statusPathOf document key)
    | "srcFiles" `isInfixOf` applyExpr = Right (either (const (encodeValue Null)) id (jsonAnswer document ("#pointy.steps." ++ fromMaybe "" (listToMaybe (idsIn applyExpr)) ++ ".srcFiles")))
    | "presets" `isInfixOf` applyExpr = Right (encodeValue (documentPresets document))
    | "notices" `isInfixOf` applyExpr = Right (encodeValue (entry (documentNotices document)))
    | "extras.drvPath" `isInfixOf` applyExpr = Right (encodeValue extrasTargetValue)
    | "extras.outPath" `isInfixOf` applyExpr = Right (encodeValue extrasValue)
    | stepEntries "p" `isInfixOf` applyExpr = Right (encodeValue (projectStepIdsAnswer (toJSON (map stepIdNumber (projectStepIds document (fromMaybe "" (listToMaybe (idsIn applyExpr))))))))
    | "reviewedRevision" `isInfixOf` applyExpr = Right (encodeValue (toJSON (map (\id_ -> [entryOf (documentReviews document) id_]) (idsIn applyExpr))))
    | "isProject" `isInfixOf` applyExpr = Right (encodeValue (rawProjectFiles document))
    | "toString id" `isInfixOf` applyExpr = Right (encodeValue (versioned (toJSON (Map.fromList [(stepId, fixtureKey document stepId) | stepId <- idsIn applyExpr]))))
    | ".key); in if t.success" `isInfixOf` applyExpr = Right (encodeValue (versioned (maybe Null (fixtureKey document) (listToMaybe (idsIn applyExpr)))))
    | "certificate.success" `isInfixOf` applyExpr = Right (encodeValue (toJSON (map (stepPathsValue document) (idsIn applyExpr))))
    | "certificate" `isInfixOf` applyExpr = Right (encodeValue (toJSON (map (maybe Null String . statusPathOf document) (idsIn applyExpr))))
    | "tryEval" `isInfixOf` applyExpr = Right (encodeValue (toJSON (map (pathOf (documentOutPaths document)) (idsIn applyExpr))))
    | otherwise = Left ("fixture has no answer for " ++ applyExpr ++ " on " ++ attr)
  where
    key = lastSegment attr
    versioned value = object ["version" .= (1 :: Int), "value" .= value]
    projectStepIdsAnswer
        | "inherit version" `isInfixOf` applyExpr = versioned
        | otherwise = id
    stepIdNumber :: String -> Int
    stepIdNumber stepId = fromMaybe 0 (readMaybe stepId)
    entry mapping = fromMaybe Null (Map.lookup key mapping)
    entryOf mapping id_ = fromMaybe Null (Map.lookup id_ mapping)
    pathOf mapping id_ = maybe Null String (Map.lookup id_ mapping)
    extrasValue = case Map.lookup key (documentExtrasOutPaths document) of
        Just (Just path) -> String path
        _ -> Null
    revisionRootsValue output =
        object
            [ "output" .= output
            , "certificate" .= fromMaybe output (statusPathOf document key)
            , "extras" .= extrasValue
            ]
    extrasTargetValue = case Map.lookup key (documentExtrasOutPaths document) of
        Just (Just path) ->
            object
                [ "path" .= path
                , "drv" .= maybe (path <> ".drv") T.pack (derivationAnswer document (T.unpack path))
                ]
        _ -> Null
    stepTarget path = object ["certified" .= certified document, "path" .= path, "drv" .= drvOf path, "output" .= outputOf path, "outputDrv" .= drvOf (outputOf path)]
    outputOf path = Map.findWithDefault path path (Map.fromList [(certificate, output) | (stepId, output) <- Map.toList (documentOutPaths document), Just certificate <- [statusPathOf document stepId]])
    stepBuildValue stepId statusPath =
        object
            [ "id" .= stepId
            , "name" .= fromMaybe "" (stepDefName =<< Map.lookup ("#pointy.steps." ++ stepId ++ ".def") (documentJson document))
            , "build" .= drvOf statusPath
            , "check" .= Null
            , "phases" .= ["installPhase" :: Text]
            ]
    stepDefName (Object def) = case KeyMap.lookup "name" def of
        Just (String name) -> Just name
        _ -> Nothing
    stepDefName _ = Nothing
    drvOf path = maybe (path <> ".drv") T.pack (derivationAnswer document (T.unpack path))

fixtureKey :: FixtureDocument -> String -> Value
fixtureKey document stepId =
    String (T.pack (show (hashlazy (A.encode (stepEvaluationsValue document [stepId])) :: Digest SHA256)))

projectStepIds :: FixtureDocument -> String -> [String]
projectStepIds document pid =
    [ stepId | stepValue <- projectStepValues document pid, Just stepId <- [valueId stepValue] ]

rawProjectFiles :: FixtureDocument -> Value
rawProjectFiles document =
    toJSON
        [ object ["id" .= projectId, "payload" .= encodeValue project]
        | (attr, project) <- Map.toList (documentJson document)
        , Just projectId <- [readMaybe =<< stripPrefix "#pointy.projects." attr :: Maybe Int]
        ]

projectIds :: FixtureDocument -> [String]
projectIds document =
    [ name
    | attr <- Map.keys (documentJson document)
    , Just name <- [stripPrefix "#pointy.projects." attr]
    , all isDigit name
    ]

certified :: FixtureDocument -> Bool
certified = not . Map.null . documentCertificates

statusPathOf :: FixtureDocument -> String -> Maybe Text
statusPathOf document stepId =
    Map.lookup stepId (if certified document then documentCertificates document else documentOutPaths document)

stepPathsValue :: FixtureDocument -> String -> Value
stepPathsValue document stepId = case statusPathOf document stepId of
    Nothing -> Null
    Just certificate -> object ["certificate" .= certificate, "output" .= Map.findWithDefault certificate stepId (documentOutPaths document)]

projectStatusPaths :: FixtureDocument -> String -> Value
projectStatusPaths document pid =
    toJSON $
        Map.fromList
            [ (stepId, stepPathsValue document stepId)
            | stepValue <- projectStepValues document pid
            , Just stepId <- [valueId stepValue]
            ]

projectStepValues :: FixtureDocument -> String -> [Value]
projectStepValues document pid =
    case Map.lookup pid (documentProjectStepIds document) of
        Just (Array values) -> Vector.toList values
        Just value -> [value]
        Nothing -> []

valueId :: Value -> Maybe String
valueId (String text) = Just (T.unpack text)
valueId (Number number) = Just (show (floor number :: Integer))
valueId _ = Nothing

lastSegment :: String -> String
lastSegment attr = case break (== '.') (reverse attr) of
    (segment, _ : _) -> reverse segment
    (segment, []) -> reverse segment

idsIn :: String -> [String]
idsIn expression = filter isIdentifier (quotedTokens expression)
  where
    isIdentifier token = not (null token) && all isDigit token

quotedTokens :: String -> [String]
quotedTokens value = case break (== '"') value of
    (_, []) -> []
    (_, _ : rest) -> case break (== '"') rest of
        (token, _ : after) -> token : quotedTokens after
        (_, []) -> []

derivationAnswer :: FixtureDocument -> FilePath -> Maybe FilePath
derivationAnswer document path = Map.lookup path (documentDerivations document)

derivationOutputs :: FixtureDocument -> FilePath -> [FilePath]
derivationOutputs document drv = [path | (path, deriver) <- Map.toList (documentDerivations document), deriver == drv]

coldStorageStatus :: FixtureDocument -> Text -> Value
coldStorageStatus document outPath =
    fromMaybe (object ["files" .= ([] :: [Value])]) (documentColdStorage document >>= Map.lookup (T.unpack outPath))

forPriorCommit :: FixtureDocument -> FixtureDocument
forPriorCommit document =
    document
        { documentOutPaths = Map.union (documentPriorOutPaths document) (documentOutPaths document)
        , documentCertificates = Map.union (documentPriorCertificates document) (documentCertificates document)
        , documentRaw = Map.union priorRawOutPaths (documentRaw document)
        }
  where
    priorRawOutPaths =
        Map.fromList
            [ ("#pointy.steps." ++ stepId ++ ".outPath", path)
            | (stepId, path) <- Map.toList (documentPriorOutPaths document)
            ]

narSizeFor :: FixtureDocument -> FilePath -> Integer
narSizeFor document path = Map.findWithDefault 16384 path (documentNarSizes document)

stepDirectInputs :: FixtureDocument -> String -> [String]
stepDirectInputs document stepId =
    nub [ref | ref <- defRefs, ref `elem` upstream]
  where
    upstream = case Map.lookup ("#pointy.steps." ++ stepId ++ ".dependencies") (documentJson document) of
        Just (Array values) -> mapMaybe valueId (Vector.toList values)
        _ -> []
    defRefs = case Map.lookup ("#pointy.steps." ++ stepId ++ ".def") (documentJson document) of
        Just (Object def) -> maybe [] collectStepRefs (KeyMap.lookup "args" def)
        _ -> []

collectStepRefs :: Value -> [String]
collectStepRefs (Object obj)
    | KeyMap.lookup "type" obj == Just (String "derivation") = []
    | otherwise =
        maybe [] (\v -> maybe [] (: []) (valueId v)) (KeyMap.lookup "step" obj)
            ++ concatMap collectStepRefs (KeyMap.elems obj)
collectStepRefs (Array values) = concatMap collectStepRefs (Vector.toList values)
collectStepRefs _ = []

inputGraphValue :: FixtureDocument -> [String] -> [(Int, [Int])]
inputGraphValue document = go Set.empty []
  where
    go _ acc [] = reverse acc
    go seen acc (stepId : rest)
        | Set.member stepId seen = go seen acc rest
        | otherwise =
            let inputs = stepDirectInputs document stepId
                entry = (fromMaybe 0 (readMaybe stepId), mapMaybe readMaybe inputs)
             in go (Set.insert stepId seen) (entry : acc) (rest ++ inputs)

headStepsValue :: FixtureDocument -> Value
headStepsValue document =
    object
        [ Key.fromString stepId
            .= object
                [ "name" .= stepNameFromJson document stepId
                , "inputs" .= (mapMaybe readMaybe (stepDirectInputs document stepId) :: [Int])
                , "output" .= output
                , "certificate" .= fromMaybe output (statusPathOf document stepId)
                ]
        | (stepId, output) <- Map.toList (documentOutPaths document)
        ]

stepEvaluationsValue :: FixtureDocument -> [String] -> Value
stepEvaluationsValue document stepIds =
    toJSON
        [ object
            [ "id" .= (fromMaybe 0 (readMaybe stepId) :: Int)
            , "name" .= stepNameFromJson document stepId
            , "kind" .= stepKindFromJson document stepId
            , "path" .= Map.lookup stepId (documentOutPaths document)
            , "certificate" .= (statusPathOf document stepId <|> Map.lookup stepId (documentOutPaths document))
            , "extras" .= Map.findWithDefault Nothing stepId (documentExtrasOutPaths document)
            ]
        | stepId <- stepIds
        ]

stepNameFromJson :: FixtureDocument -> String -> Text
stepNameFromJson document stepId = case Map.lookup ("#pointy.steps." ++ stepId ++ ".def") (documentJson document) of
    Just (Object def) -> case KeyMap.lookup "name" def of
        Just (String name) -> name
        _ -> ""
    _ -> ""

stepKindFromJson :: FixtureDocument -> String -> Text
stepKindFromJson document stepId = case Map.lookup ("#pointy.steps." ++ stepId ++ ".def") (documentJson document) of
    Just (Object def) -> case KeyMap.lookup "args" def of
        Just (Object args)
            | hasHash "uploaded" args -> "upload"
            | hasHash "downloaded" args -> "download"
        _ -> "derived"
    _ -> "derived"
  where
    hasHash field args = case KeyMap.lookup field args of
        Just (Object nested) -> case KeyMap.lookup "hash" nested of
            Just Null -> False
            Just _ -> True
            Nothing -> False
        _ -> False

logAnswer :: FixtureDocument -> FilePath -> IO (Maybe String)
logAnswer document drv = case Map.lookup drv (documentLogs document) of
    Nothing -> pure Nothing
    Just path -> do
        exists <- doesFileExist path
        if exists then Just <$> readFile path else pure Nothing
encodeValue :: Value -> String
encodeValue = T.unpack . TE.decodeUtf8 . LBS.toStrict . A.encode

pseudoHash :: FilePath -> Text
pseudoHash path = "sha256-" <> T.pack (take 52 (map digit (drop 1 (iterate next (seed path)))))
  where
    seed = foldl (\acc char -> (acc * 31 + ord char) `mod` 2147483647) 7
    next value = (value * 1103515245 + 12345) `mod` 2147483648
    digit value = alphabet !! fromIntegral (value `mod` 32)
    alphabet = "0123456789abcdfghijklmnpqrsvwxyz"
