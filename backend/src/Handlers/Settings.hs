{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}

module Handlers.Settings (SettingsDocument (..), settingsHandler, saveSettingsHandler, settingsValues, settingsFromValues) where

import Config (Settings, configProblems, configSettings, defaultProviderApiKeyEnv, loadConfig, readConfigFile, resolveConfigPath, resolveSettingsPath, withSettings)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, try)
import Control.Monad.IO.Class (liftIO)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (FromJSON (..), ToJSON, Value (..), eitherDecodeStrict', encode, object, toJSON, (.=))
import qualified Data.Aeson.Encode.Pretty as Pretty
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as Vector
import Servant (Handler, NoContent (..), ServerError (..), err400, err409, err500, throwError)
import System.Directory (doesFileExist, renameFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((<.>))
import System.IO.Unsafe (unsafePerformIO)
import System.Process (proc, readCreateProcessWithExitCode)

newtype SettingsDocument = SettingsDocument Value
    deriving newtype (FromJSON, ToJSON)

{-# NOINLINE settingsSaveLock #-}
settingsSaveLock :: MVar ()
settingsSaveLock = unsafePerformIO (newMVar ())

data SaveOutcome
    = SaveSucceeded
    | SaveInvalid String
    | SaveStale String

settingsHandler :: Handler SettingsDocument
settingsHandler =
    liftIO settingsCommand >>= \command -> case command of
        Just program -> getFromCommand program
        Nothing -> do
            configPath <- liftIO resolveConfigPath
            config <- liftIO (loadConfig configPath)
            settingsPath <- liftIO (resolveSettingsPath configPath)
            version <- liftIO (settingsFileVersion settingsPath)
            let values = settingsValues (configSettings config)
            status <- liftIO (providerKeyStatus values)
            pure (SettingsDocument (object ["form" .= settingsForm, "values" .= values, "version" .= version, "providerKeyStatus" .= status]))

saveSettingsHandler :: SettingsDocument -> Handler NoContent
saveSettingsHandler (SettingsDocument request) =
    NoContent
        <$ ( liftIO settingsCommand >>= \command -> case command of
                Just program -> saveToCommand program request
                Nothing -> saveStandalone request
           )

getFromCommand :: FilePath -> Handler SettingsDocument
getFromCommand program = do
    (exitCode, out, err) <- runSettingsCommand program "get" ""
    case exitCode of
        ExitSuccess -> case eitherDecodeStrict' (TE.encodeUtf8 (T.pack out)) of
            Right (Object fields) -> do
                let omitPaths = case KeyMap.lookup "omitPaths" fields of
                        Just (Array paths) -> [path | String path <- toList paths]
                        _ -> []
                    values = fromMaybe (Object KeyMap.empty) (KeyMap.lookup "values" fields)
                    version = fromMaybe (String "") (KeyMap.lookup "version" fields)
                status <- liftIO (providerKeyStatus values)
                pure (SettingsDocument (object ["form" .= applyOmitPaths omitPaths settingsForm, "values" .= values, "version" .= version, "providerKeyStatus" .= status]))
            Right _ -> throwError err500{errBody = BL8.pack "The settings command printed something that is not a settings object."}
            Left problem -> throwError err500{errBody = BL8.pack problem}
        ExitFailure _ -> throwError err500{errBody = BL8.pack (commandFailureMessage exitCode out err)}

saveStandalone :: Value -> Handler ()
saveStandalone request = do
    configPath <- liftIO resolveConfigPath
    config <- liftIO (readConfigFile configPath)
    settingsPath <- liftIO (resolveSettingsPath configPath)
    (version, fields) <- either rejectWith400 pure (parseRequest request)
    outcome <- liftIO $ withMVar settingsSaveLock $ \_ ->
        case settingsFromValues fields of
            Left problem -> pure (SaveInvalid problem)
            Right settings ->
                case configProblems (withSettings settings config) of
                    problem : _ -> pure (SaveInvalid problem)
                    [] -> do
                        current <- settingsFileVersion settingsPath
                        if version /= current
                            then pure (SaveStale "The settings changed since you opened them. Reopen Settings to see the current ones.")
                            else do
                                writeSettingsFile settingsPath settings
                                pure SaveSucceeded
    case outcome of
        SaveSucceeded -> pure ()
        SaveInvalid problem -> rejectWith400 problem
        SaveStale problem -> throwError err409{errBody = BL8.pack problem}

saveToCommand :: FilePath -> Value -> Handler ()
saveToCommand program request = do
    (version, fields) <- either rejectWith400 pure (parseRequest request)
    settings <- either rejectWith400 pure (settingsFromValues fields)
    configPath <- liftIO resolveConfigPath
    config <- liftIO (readConfigFile configPath)
    case configProblems (withSettings settings config) of
        problem : _ -> rejectWith400 problem
        [] -> do
            let input = encode (object ["version" .= version, "values" .= Object fields])
            (exitCode, out, err) <- runSettingsCommand program "put" (BL8.unpack input)
            case exitCode of
                ExitSuccess -> pure ()
                ExitFailure 2 -> throwError err409{errBody = BL8.pack (commandFailureMessage exitCode out err)}
                ExitFailure _ -> throwError err400{errBody = BL8.pack (commandFailureMessage exitCode out err)}

parseRequest :: Value -> Either String (Text, KeyMap.KeyMap Value)
parseRequest (Object fields) = do
    version <- case KeyMap.lookup "version" fields of
        Just (String text) -> Right text
        _ -> Left "The request needs a version string."
    values <- case KeyMap.lookup "values" fields of
        Just (Object valueFields) -> Right valueFields
        _ -> Left "The request needs a values object."
    pure (version, values)
parseRequest _ = Left "The request needs a version and a values object."

rejectWith400 :: String -> Handler a
rejectWith400 message = throwError err400{errBody = BL8.pack message}

runSettingsCommand :: FilePath -> String -> String -> Handler (ExitCode, String, String)
runSettingsCommand program action input = do
    result <- liftIO (try (readCreateProcessWithExitCode (proc program [action]) input) :: IO (Either IOException (ExitCode, String, String)))
    either (\problem -> throwError err500{errBody = BL8.pack (show problem)}) pure result

commandFailureMessage :: ExitCode -> String -> String -> String
commandFailureMessage exitCode out err =
    fromMaybe ("settings command exited with code " ++ showCode exitCode) (firstNonBlank [out, err])
  where
    showCode (ExitFailure code) = show code
    showCode ExitSuccess = "0"

firstNonBlank :: [String] -> Maybe String
firstNonBlank =
    fmap T.unpack . foldr (\text found -> if T.null (T.strip text) then found else Just (T.strip text)) Nothing . map T.pack

settingsCommand :: IO (Maybe FilePath)
settingsCommand = (>>= \command -> if null command then Nothing else Just command) <$> lookupEnv "POINTY_SETTINGS_COMMAND"

settingsFileVersion :: FilePath -> IO Text
settingsFileVersion path = do
    exists <- doesFileExist path
    if exists
        then do
            bytes <- BS.readFile path
            pure (T.pack (show (hash bytes :: Digest SHA256)))
        else pure ""

writeSettingsFile :: FilePath -> Settings -> IO ()
writeSettingsFile path settings = do
    let temporary = path <.> "new"
        pretty = Pretty.encodePretty' Pretty.defConfig{Pretty.confIndent = Pretty.Spaces 2, Pretty.confCompare = compare} settings
        bytes = LBS.toStrict pretty
    BS.writeFile temporary (if BS.isSuffixOf "\n" bytes then bytes else bytes <> "\n")
    renameFile temporary path

settingsValues :: Settings -> Value
settingsValues = toJSON

settingsFromValues :: KeyMap.KeyMap Value -> Either String Settings
settingsFromValues fields = parseEither parseJSON (Object fields)

providerKeyStatus :: Value -> IO [Value]
providerKeyStatus values = case values of
    Object fields | Just (Array providers) <- KeyMap.lookup "providers" fields ->
        concat <$> mapM providerStatus (toList providers)
    _ -> pure []
  where
    providerStatus (Object provider) = case KeyMap.lookup "name" provider of
        Just (String name) -> do
            let fallback = defaultProviderApiKeyEnv name
                env = case KeyMap.lookup "api-key-env" provider of
                    Just (String explicit) | not (T.null explicit) -> explicit
                    _ -> fallback
            set <- maybe False (not . null) <$> lookupEnv (T.unpack env)
            pure [object ["name" .= name, "env" .= env, "set" .= set]]
        _ -> pure []
    providerStatus _ = pure []

applyOmitPaths :: [Text] -> [Value] -> [Value]
applyOmitPaths paths form = foldl (flip omitPath) form (map (T.splitOn ".") paths)

omitPath :: [Text] -> [Value] -> [Value]
omitPath [] form = form
omitPath [key] form = filter (not . isField key) form
omitPath (key : rest) form = map (descendField key rest) form

isField :: Text -> Value -> Bool
isField key (Object field) = KeyMap.lookup "key" field == Just (String key)
isField _ _ = False

descendField :: Text -> [Text] -> Value -> Value
descendField key rest field@(Object fields)
    | KeyMap.lookup "key" fields == Just (String key) =
        case KeyMap.lookup "fields" fields of
            Just (Array form) -> Object (KeyMap.insert "fields" (Array (Vector.fromList (omitPath rest (toList form)))) fields)
            _ -> field
    | otherwise = field
descendField _ _ field = field

settingsForm :: [Value]
settingsForm =
    [ section
        "user-repo"
        "Repository that holds the projects of this notebook."
        [ required (input "text" "url" "Git URL of the user repository.")
        , input "text" "branch" "Branch the backend reads and writes." `with` ["default" .= ("main" :: Text)]
        ]
    , input "rows" "providers" "API endpoints the models use." `with` ["default" .= ([] :: [Value]), "fields" .= providerFields]
    , section "models" "Models the agent chat uses." [optionalSection "coder" "Model the agent runs on." chatModelFields, optionalSection "answerer" "Second model that answers questions. Needs coder and router." chatModelFields, optionalSection "router" "Reads each message the user writes and hands questions to the answerer. Needs answerer." (modelFields ["systemone"])]
    , optionalSection
        "search"
        "Semantic search over steps and chats."
        [ input "integer" "limit" "Results per search." `with` ["default" .= (10 :: Int)]
        , input "integer" "judge-candidates" "Results the judge re-ranks, at most 64." `with` ["default" .= (24 :: Int)]
        , optionalSection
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
        , optionalSection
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
               , section
                    "pi"
                    "Model details for the agent."
                    [ input "text" "name" "Display name."
                    , input "integer" "contextWindow" "Context window in tokens."
                    , input "integer" "maxTokens" "Maximum output tokens."
                    , input "list" "input" "Accepted inputs, for example text and image."
                    , input "bool" "reasoning" "Whether the model reasons."
                    , input "map" "thinkingLevelMap" "Pointy thinking level = the provider's level."
                    , input "list" "disabledThinkingLevels" "Thinking levels the model does not offer."
                    , optionalSection "cost" "Prices per million tokens." (map (\name -> required (input "number" name "")) ["input", "output", "cacheRead", "cacheWrite"])
                    , section
                        "compat"
                        "Provider quirks; unset ones keep the agent's default."
                        ( map (\name -> input "bool" name "") ["supportsStore", "supportsDeveloperRole", "supportsReasoningEffort", "supportsUsageInStreaming", "supportsFinishReason"]
                            ++ [input "text" "maxTokensField" ""]
                            ++ map (\name -> input "bool" name "") ["requiresToolResultName", "requiresAssistantAfterToolResult", "requiresThinkingAsText", "requiresReasoningContentOnAssistantMessages"]
                            ++ [input "text" "thinkingFormat" ""]
                        )
                    , input "map" "headers" "Extra HTTP headers."
                    ]
               ]
    input kind name doc = object ["kind" .= (kind :: Text), "key" .= (name :: Text), "doc" .= if T.null doc then Nothing else Just (doc :: Text), "required" .= False, "default" .= Null]
    required field = field `with` ["required" .= True]
    optionalSection name doc fields = object ["kind" .= ("section" :: Text), "key" .= (name :: Text), "doc" .= (doc :: Text), "required" .= False, "default" .= Null, "fields" .= (fields :: [Value])]
    section name doc fields = optionalSection name doc fields `with` ["default" .= object []]
    with field pairs = case (field, object pairs) of
        (Object current, Object extra) -> Object (KeyMap.union extra current)
        _ -> field
