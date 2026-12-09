{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}

module Handlers.Settings (SettingsDocument, settingsHandler, saveSettingsHandler, settingsValues, settingsFromValues) where

import Control.Exception (IOException, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON, ToJSON, Value (..), eitherDecodeStrict', encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Foldable (toList)
import qualified Data.HashMap.Strict as HashMap
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as Vector
import Servant (Handler, ServerError (..), err400, err500, throwError)
import System.Directory (renameFile)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((<.>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import qualified Toml
import Toml.Type.AnyValue (AnyValue (..))
import Toml.Type.Key (Key (..), Piece (..))
import Toml.Type.PrefixTree (PrefixTree (..))
import Toml.Type.Printer (prettyKey)
import Toml.Type.TOML (TOML (..), insertKeyAnyVal, insertTable, insertTableArrays)
import qualified Toml.Type.Value as TomlValue
import Web.Cookie (parseCookies)

import Config (Settings, configProblems, configSettings, loadConfig, readConfigFile, resolveConfigPath, resolveSettingsPath, settingsCodec, withSettings)

newtype SettingsDocument = SettingsDocument Value
    deriving newtype (FromJSON, ToJSON)

settingsHandler :: Maybe Text -> Handler SettingsDocument
settingsHandler cookies =
    fmap SettingsDocument $
        liftIO settingsCommand >>= \command -> case command of
            Just program -> runSettingsCommand program "get" cookies ""
            Nothing -> do
                config <- liftIO (resolveConfigPath >>= loadConfig)
                pure (object ["form" .= standaloneForm, "values" .= settingsValues (configSettings config), "version" .= ("" :: Text)])

saveSettingsHandler :: Maybe Text -> SettingsDocument -> Handler SettingsDocument
saveSettingsHandler cookies (SettingsDocument request) =
    fmap SettingsDocument $
        liftIO settingsCommand >>= \command -> case command of
            Just program -> runSettingsCommand program "put" cookies (BL8.unpack (encode request))
            Nothing -> saveStandalone request

saveStandalone :: Value -> Handler Value
saveStandalone request = do
    values <- case request of
        Object fields | Just (Object current) <- KeyMap.lookup "values" fields -> pure current
        _ -> rejectWith "The request needs a values object."
    settings <- either rejectWith pure (settingsFromValues values)
    configPath <- liftIO resolveConfigPath
    config <- liftIO (readConfigFile configPath)
    case configProblems (withSettings settings config) of
        problem : _ -> rejectWith problem
        [] -> do
            path <- liftIO (resolveSettingsPath configPath)
            liftIO $ do
                TIO.writeFile (path <.> "new") (Toml.encode settingsCodec settings)
                renameFile (path <.> "new") path
            pure (object ["restart" .= False])
  where
    rejectWith message = throwError err400{errBody = BL8.pack message}

settingsValues :: Settings -> Value
settingsValues = settingsToJson . Toml.execTomlCodec settingsCodec

settingsFromValues :: KeyMap.KeyMap Value -> Either String Settings
settingsFromValues = either (Left . intercalate "\n" . map describe) Right . Toml.decode settingsCodec . Toml.pretty . jsonToSettingsToml
  where
    describe problem = case problem of
        Toml.KeyNotFound key -> T.unpack (prettyKey key) ++ " is required."
        Toml.TableNotFound key -> T.unpack (prettyKey key) ++ " is required."
        Toml.BiMapError key _ -> T.unpack (prettyKey key) ++ " has an invalid value."
        other -> T.unpack (Toml.prettyTomlDecodeError other)

settingsCommand :: IO (Maybe FilePath)
settingsCommand = (>>= \command -> if null command then Nothing else Just command) <$> lookupEnv "POINTY_SETTINGS_COMMAND"

runSettingsCommand :: FilePath -> String -> Maybe Text -> String -> Handler Value
runSettingsCommand program action cookies input = do
    environment <- liftIO getEnvironment
    let token = maybe "" (T.unpack . TE.decodeUtf8) (lookup "pointy-session" . parseCookies . TE.encodeUtf8 =<< cookies)
    result <-
        liftIO
            ( try (readCreateProcessWithExitCode (proc program [action]){env = Just (("POINTY_SESSION_TOKEN", token) : environment)} input) ::
                IO (Either IOException (ExitCode, String, String))
            )
    case result of
        Left problem -> throwError err500{errBody = BL8.pack (show problem)}
        Right (ExitSuccess, out, _) -> either (\problem -> throwError err500{errBody = BL8.pack problem}) pure (eitherDecodeStrict' (TE.encodeUtf8 (T.pack out)))
        Right (ExitFailure code, out, err) ->
            throwError err400{errBody = BL8.pack (fromMaybe ("settings command exited with code " ++ show code) (firstNonBlank [out, err]))}
  where
    firstNonBlank = fmap T.unpack . foldr (\text found -> if T.null (T.strip text) then found else Just (T.strip text)) Nothing . map T.pack

settingsToJson :: TOML -> Value
settingsToJson toml =
    Object $
        foldr
            (uncurry insertAt)
            KeyMap.empty
            ( [(pieces key, anyValueToJson value) | (key, value) <- HashMap.toList (tomlPairs toml)]
                ++ concatMap (treeEntries []) (HashMap.elems (tomlTables toml))
                ++ [(pieces key, Array (Vector.fromList (map settingsToJson (toList tables)))) | (key, tables) <- HashMap.toList (tomlTableArrays toml)]
            )
  where
    treeEntries prefix tree = case tree of
        Leaf key table -> [(prefix ++ pieces key, settingsToJson table)]
        Branch key table children ->
            maybe [] (\value -> [(prefix ++ pieces key, settingsToJson value)]) table
                ++ concatMap (treeEntries (prefix ++ pieces key)) (HashMap.elems children)
    pieces = map (Key.fromText . unPiece) . NonEmpty.toList . unKey
    insertAt path value fields = case path of
        [name] -> KeyMap.insertWith merge name value fields
        name : rest -> KeyMap.insertWith merge name (Object (insertAt rest value KeyMap.empty)) fields
        [] -> fields
    merge (Object new) (Object old) = Object (KeyMap.unionWith merge new old)
    merge new _ = new

anyValueToJson :: AnyValue -> Value
anyValueToJson (AnyValue value) = case value of
    TomlValue.Bool flag -> Bool flag
    TomlValue.Integer number -> Number (fromInteger number)
    TomlValue.Double number -> Number (Scientific.fromFloatDigits number)
    TomlValue.Text text -> String text
    TomlValue.Array items -> Array (Vector.fromList (map (anyValueToJson . AnyValue) items))
    other -> String (T.pack (show other))

jsonToSettingsToml :: KeyMap.KeyMap Value -> TOML
jsonToSettingsToml fields = foldr (insertTables []) (tableOf fields) (KeyMap.toList fields)
  where
    tableOf = foldr insertValue mempty . KeyMap.toList
    insertValue (name, value) toml = case value of
        Object _ -> toml
        Array items | Just tables <- nonEmpty (toList items) >>= traverse asObject -> insertTableArrays (key [] name) (NonEmpty.map jsonToSettingsToml tables) toml
        _ -> maybe toml (\scalar -> insertKeyAnyVal (key [] name) scalar toml) (scalarValue value)
    insertTables prefix (name, value) toml = case value of
        Object inner -> foldr (insertTables (prefix ++ [name])) (insertTable (key prefix name) (tableOf inner) toml) (KeyMap.toList inner)
        _ -> toml
    key prefix name = Key (NonEmpty.prependList (map piece prefix) (piece name :| []))
    piece = Piece . Key.toText
    asObject value = case value of
        Object inner -> Just inner
        _ -> Nothing

scalarValue :: Value -> Maybe AnyValue
scalarValue value = case value of
    Bool flag -> Just (AnyValue (TomlValue.Bool flag))
    String text -> Just (AnyValue (TomlValue.Text text))
    Number number -> Just (either (AnyValue . TomlValue.Double) (AnyValue . TomlValue.Integer) (Scientific.floatingOrInteger number))
    Array items -> Just (AnyValue (TomlValue.Array (mapMaybe asText (toList items))))
    Null -> Nothing
    Object _ -> Nothing
  where
    asText item = case item of
        String text -> Just (TomlValue.Text text)
        _ -> Nothing

standaloneForm :: [Value]
standaloneForm =
    [ input "tables" "providers" "API endpoints the models use." `with` ["default" .= ([] :: [Value]), "fields" .= providerFields]
    , table "models" (Just "Models the agent chat uses.") [optionalTable "coder" "Model the agent runs on." chatModelFields, optionalTable "answerer" "Second model that answers questions. Needs coder and router." chatModelFields, optionalTable "router" "Reads each message the user writes and hands questions to the answerer. Needs answerer." (modelFields ["systemone"])] `with` ["default" .= object []]
    , optionalTable
        "search"
        "Semantic search over steps and chats."
        [ input "integer" "limit" "Results per search." `with` ["default" .= (10 :: Int)]
        , input "integer" "judge-candidates" "Results the judge re-ranks, at most 64." `with` ["default" .= (24 :: Int)]
        , optionalTable
            "embedding"
            "Model that embeds steps and files for semantic search."
            ( modelFields ["openai-embeddings"]
                ++ [ input "integer" "dimensions" "Embedding dimensions to request."
                   , input "text" "query-template" "Template for search queries; {query} is the search." `with` ["default" .= ("{query}" :: Text)]
                   , input "text" "chat-query-template" "Template for chat history queries." `with` ["default" .= ("{query}" :: Text)]
                   , input "text" "document-template" "Template for embedded documents; {document} is the text." `with` ["default" .= ("{document}" :: Text)]
                   , input "integer" "batch-size" "Documents per embedding request." `with` ["default" .= (128 :: Int)]
                   , input "number" "min-similarity" "Lowest similarity a result needs." `with` ["default" .= (0.4 :: Double)]
                   ]
            )
        , optionalTable
            "judge"
            "Model that ranks semantic search results. Needs embedding."
            ( modelFields ["systemone"]
                ++ [ input "text" "instructions" "Question asked about each step; {id} and {query} are filled in."
                   , input "text" "chat-instructions" "Question asked about each chat."
                   , input "number" "min-relevance" "Lowest relevance a result needs." `with` ["default" .= (0.5 :: Double)]
                   ]
            )
        ]
    ]
  where
    providerFields =
        [ required (input "text" "name" "Name the models refer to.")
        , required (input "text" "base-url" "API root, for example https://api.example.com/v1.")
        , required (input "text" "api-key-env" "Environment variable of the backend that holds the API key.")
        , input "integer" "timeout-seconds" "Timeout of embedding, judge and router calls." `with` ["default" .= (10 :: Int)]
        ]
    modelFields protocols =
        [ required (input "provider" "provider" "Provider serving the model.")
        , required (input "enum" "protocol" "API the provider speaks for this model." `with` ["values" .= (protocols :: [Text])])
        , required (input "text" "model" "Model identifier sent to the provider.")
        ]
    chatModelFields =
        modelFields ["openai-completions", "openai-responses", "anthropic-messages", "google-generative-ai"]
            ++ [ input "text" "thinking" "Reasoning effort, for example high or max."
               , input "list" "hosted-tools" "Provider-side tools. Needs protocol openai-completions."
               , table
                    "pi"
                    (Just "Model details for the agent.")
                    [ input "text" "name" "Display name."
                    , input "integer" "contextWindow" "Context window in tokens."
                    , input "integer" "maxTokens" "Maximum output tokens."
                    , input "list" "input" "Accepted inputs, for example text and image."
                    , input "bool" "reasoning" "Whether the model reasons."
                    , input "map" "thinkingLevelMap" "Pointy thinking level = the provider's level."
                    , input "list" "disabledThinkingLevels" "Thinking levels the model does not offer."
                    , optionalTable "cost" "Prices per million tokens." (map (\name -> required (input "number" name "")) ["input", "output", "cacheRead", "cacheWrite"])
                    , table
                        "compat"
                        (Just "Provider quirks; unset ones keep the agent's default.")
                        ( map (\name -> input "bool" name "") ["supportsStore", "supportsDeveloperRole", "supportsReasoningEffort", "supportsUsageInStreaming", "supportsFinishReason"]
                            ++ [input "text" "maxTokensField" ""]
                            ++ map (\name -> input "bool" name "") ["requiresToolResultName", "requiresAssistantAfterToolResult", "requiresThinkingAsText", "requiresReasoningContentOnAssistantMessages"]
                            ++ [input "text" "thinkingFormat" ""]
                        )
                        `with` ["default" .= object []]
                    , input "map" "headers" "Extra HTTP headers."
                    ]
                    `with` ["default" .= object []]
               ]
    input kind name doc = object ["kind" .= (kind :: Text), "key" .= (name :: Text), "doc" .= if T.null doc then Nothing else Just (doc :: Text), "required" .= False, "default" .= Null]
    required field = field `with` ["required" .= True]
    table name doc fields = object ["kind" .= ("table" :: Text), "key" .= (name :: Text), "doc" .= (doc :: Maybe Text), "required" .= False, "default" .= Null, "fields" .= (fields :: [Value])]
    optionalTable name doc = table name (Just doc)
    with field pairs = case (field, object pairs) of
        (Object current, Object extra) -> Object (KeyMap.union extra current)
        _ -> field
