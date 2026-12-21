{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Config (
    Config (..),
    UserRepoConfig (..),
    SlurmConfig (..),
    AgentConfig (..),
    ProviderConfig (..),
    ChatModelConfig (..),
    RouterConfig (..),
    PiModelConfig (..),
    PiCompatConfig (..),
    PiCostConfig (..),
    EmbeddingConfig (..),
    JudgeConfig (..),
    SearchConfig (..),
    ChatProtocol (..),
    EmbeddingProtocol (..),
    JudgeProtocol (..),
    defaultAgentConfig,
    agentChatModels,
    chatQualifier,
    chatProtocolName,
    loadConfig,
    readConfigFile,
    Settings (..),
    configSettings,
    withSettings,
    configProblems,
    warnMissingProviderKeys,
    defaultProviderApiKeyEnv,
    defaultConfigPath,
    resolveConfigPath,
    resolveSettingsPath,
) where

import Control.Monad (forM_, when)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), eitherDecodeStrict', object, withObject, withText, (.:), (.:?), (.!=), (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as BS
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))

data UserRepoConfig = UserRepoConfig
    { userRepoUrl :: Text
    , userRepoKeyfile :: FilePath
    , userRepoBranch :: Text
    }
    deriving (Show)

instance FromJSON UserRepoConfig where
    parseJSON = withObject "user-repo" $ \fields ->
        UserRepoConfig
            <$> fields .: "url"
            <*> fields .: "keyfile"
            <*> (fields .:? "branch" .!= "main")

data SlurmConfig = SlurmConfig
    { slurmPartition :: Text
    , slurmAccount :: Maybe Text
    , slurmTimeLimit :: Maybe Text
    , slurmExtra :: [Text]
    , slurmEnforcement :: Text
    , slurmMaxRunningBuilds :: Int
    }
    deriving (Show)

defaultSlurmConfig :: SlurmConfig
defaultSlurmConfig = SlurmConfig "" Nothing Nothing [] "scheduler" 64

instance FromJSON SlurmConfig where
    parseJSON = withObject "slurm" $ \fields -> do
        partition <- fields .:? "partition" .!= ""
        account <- fields .:? "account"
        timeLimit <- fields .:? "time-limit"
        extra <- fields .:? "extra" .!= []
        enforcement <- fields .:? "enforcement" .!= ""
        maxRunningBuilds <- fields .:? "max-running-builds" .!= 64
        pure (SlurmConfig partition account timeLimit extra (if T.null enforcement then "scheduler" else enforcement) maxRunningBuilds)

data AgentConfig = AgentConfig
    { agentSboxCommand :: FilePath
    , agentSboxArgs :: [Text]
    , agentRunnerCommand :: FilePath
    , agentRunnerArgs :: [Text]
    , agentTimeoutSeconds :: Int
    , agentOutputLimitBytes :: Int
    , agentSessionRetentionDays :: Int
    , agentTitlePrompt :: Text
    }
    deriving (Show)

defaultAgentConfig :: AgentConfig
defaultAgentConfig =
    AgentConfig
        { agentSboxCommand = "sbox"
        , agentSboxArgs = ["--network", "blocked", "--bind", "{home}", "{home}"]
        , agentRunnerCommand = "pi"
        , agentRunnerArgs = []
        , agentTimeoutSeconds = 1800
        , agentOutputLimitBytes = 1048576
        , agentSessionRetentionDays = 7
        , agentTitlePrompt = "Name the chat that opens with the request in this message. Reply with the title only: five words at most, no quotes, no punctuation, no explanation."
        }

instance FromJSON AgentConfig where
    parseJSON = withObject "agent" $ \fields ->
        AgentConfig
            <$> (fields .:? "sbox-command" .!= agentSboxCommand defaultAgentConfig)
            <*> (fields .:? "sbox-args" .!= agentSboxArgs defaultAgentConfig)
            <*> (fields .:? "runner-command" .!= agentRunnerCommand defaultAgentConfig)
            <*> (fields .:? "runner-args" .!= agentRunnerArgs defaultAgentConfig)
            <*> (fields .:? "timeout-seconds" .!= agentTimeoutSeconds defaultAgentConfig)
            <*> (fields .:? "output-limit-bytes" .!= agentOutputLimitBytes defaultAgentConfig)
            <*> (fields .:? "session-retention-days" .!= agentSessionRetentionDays defaultAgentConfig)
            <*> (fields .:? "title-prompt" .!= agentTitlePrompt defaultAgentConfig)

data ProviderConfig = ProviderConfig
    { providerName :: Text
    , providerBaseUrl :: Text
    , providerApiKeyEnv :: Text
    , providerTimeoutSeconds :: Int
    }
    deriving (Show)

defaultProviderApiKeyEnv :: Text -> Text
defaultProviderApiKeyEnv name =
    "POINTY_PROVIDER_" <> T.map replaceDash (T.toUpper name) <> "_API_KEY"
  where
    replaceDash character = if character == '-' then '_' else character

instance FromJSON ProviderConfig where
    parseJSON = withObject "provider" $ \fields -> do
        name <- fields .: "name"
        baseUrl <- fields .: "base-url"
        let fallback = defaultProviderApiKeyEnv name
        explicitEnv <- fields .:? "api-key-env"
        let apiKeyEnv = case explicitEnv of
                Just value | not (T.null value) -> value
                _ -> fallback
        timeoutSeconds <- fields .:? "timeout-seconds" .!= 10
        pure (ProviderConfig name baseUrl apiKeyEnv timeoutSeconds)

instance ToJSON ProviderConfig where
    toJSON provider =
        object $
            [ "name" .= providerName provider
            , "base-url" .= providerBaseUrl provider
            ]
                ++ ["api-key-env" .= providerApiKeyEnv provider | providerApiKeyEnv provider /= defaultProviderApiKeyEnv (providerName provider)]
                ++ ["timeout-seconds" .= providerTimeoutSeconds provider]

data ChatProtocol
    = ChatOpenAiCompletions
    | ChatOpenAiResponses
    | ChatAnthropicMessages
    | ChatGoogleGenerativeAi
    deriving (Show, Eq)

chatProtocolName :: ChatProtocol -> Text
chatProtocolName protocol = case protocol of
    ChatOpenAiCompletions -> "openai-completions"
    ChatOpenAiResponses -> "openai-responses"
    ChatAnthropicMessages -> "anthropic-messages"
    ChatGoogleGenerativeAi -> "google-generative-ai"

instance FromJSON ChatProtocol where
    parseJSON = withText "protocol" $ \name -> case name of
        "openai-completions" -> pure ChatOpenAiCompletions
        "openai-responses" -> pure ChatOpenAiResponses
        "anthropic-messages" -> pure ChatAnthropicMessages
        "google-generative-ai" -> pure ChatGoogleGenerativeAi
        other -> fail ("Unknown value: " <> T.unpack other)

instance ToJSON ChatProtocol where
    toJSON = String . chatProtocolName

data EmbeddingProtocol = EmbeddingsOpenAi
    deriving (Show, Eq)

instance FromJSON EmbeddingProtocol where
    parseJSON = withText "protocol" $ \name -> case name of
        "openai-embeddings" -> pure EmbeddingsOpenAi
        other -> fail ("Unknown value: " <> T.unpack other)

instance ToJSON EmbeddingProtocol where
    toJSON _ = String "openai-embeddings"

data JudgeProtocol = JudgeSystemOne
    deriving (Show, Eq)

instance FromJSON JudgeProtocol where
    parseJSON = withText "protocol" $ \name -> case name of
        "systemone" -> pure JudgeSystemOne
        other -> fail ("Unknown value: " <> T.unpack other)

instance ToJSON JudgeProtocol where
    toJSON _ = String "systemone"

data RouterConfig = RouterConfig
    { routerProvider :: Text
    , routerProtocol :: JudgeProtocol
    , routerModel :: Text
    }
    deriving (Show)

instance FromJSON RouterConfig where
    parseJSON = withObject "router" $ \fields ->
        RouterConfig
            <$> fields .: "provider"
            <*> fields .: "protocol"
            <*> fields .: "model"

instance ToJSON RouterConfig where
    toJSON router =
        object
            [ "provider" .= routerProvider router
            , "protocol" .= routerProtocol router
            , "model" .= routerModel router
            ]

data ChatModelConfig = ChatModelConfig
    { chatProvider :: Text
    , chatProtocol :: ChatProtocol
    , chatModel :: Text
    , chatThinking :: Maybe Text
    , chatHostedTools :: [Text]
    , chatPi :: PiModelConfig
    }
    deriving (Show)

instance FromJSON ChatModelConfig where
    parseJSON = withObject "model" $ \fields ->
        ChatModelConfig
            <$> fields .: "provider"
            <*> fields .: "protocol"
            <*> fields .: "model"
            <*> fields .:? "thinking"
            <*> (fields .:? "hosted-tools" .!= [])
            <*> (fields .:? "pi" .!= emptyPiModel)

instance ToJSON ChatModelConfig where
    toJSON chat =
        object $
            [ "provider" .= chatProvider chat
            , "protocol" .= chatProtocol chat
            , "model" .= chatModel chat
            ]
                ++ ["thinking" .= thinking | Just thinking <- [chatThinking chat]]
                ++ [ "hosted-tools" .= chatHostedTools chat
                   , "pi" .= chatPi chat
                   ]

data PiModelConfig = PiModelConfig
    { piName :: Maybe Text
    , piContextWindow :: Maybe Int
    , piMaxTokens :: Maybe Int
    , piInput :: [Text]
    , piReasoning :: Maybe Bool
    , piThinkingLevelMap :: Map Text Text
    , piHeaders :: Map Text Text
    , piDisabledThinkingLevels :: [Text]
    , piCost :: Maybe PiCostConfig
    , piCompat :: PiCompatConfig
    }
    deriving (Show)

emptyPiModel :: PiModelConfig
emptyPiModel =
    PiModelConfig
        { piName = Nothing
        , piContextWindow = Nothing
        , piMaxTokens = Nothing
        , piInput = []
        , piReasoning = Nothing
        , piThinkingLevelMap = Map.empty
        , piHeaders = Map.empty
        , piDisabledThinkingLevels = []
        , piCost = Nothing
        , piCompat = emptyPiCompat
        }

instance FromJSON PiModelConfig where
    parseJSON = withObject "pi" $ \fields ->
        PiModelConfig
            <$> fields .:? "name"
            <*> fields .:? "contextWindow"
            <*> fields .:? "maxTokens"
            <*> (fields .:? "input" .!= [])
            <*> fields .:? "reasoning"
            <*> (fields .:? "thinkingLevelMap" .!= Map.empty)
            <*> (fields .:? "headers" .!= Map.empty)
            <*> (fields .:? "disabledThinkingLevels" .!= [])
            <*> fields .:? "cost"
            <*> (fields .:? "compat" .!= emptyPiCompat)

instance ToJSON PiModelConfig where
    toJSON model =
        object $
            [ "name" .= name | Just name <- [piName model]]
                ++ ["contextWindow" .= window | Just window <- [piContextWindow model]]
                ++ ["maxTokens" .= maxTokens | Just maxTokens <- [piMaxTokens model]]
                ++ ["input" .= piInput model]
                ++ ["reasoning" .= reasoning | Just reasoning <- [piReasoning model]]
                ++ [ "thinkingLevelMap" .= piThinkingLevelMap model
                   , "headers" .= piHeaders model
                   , "disabledThinkingLevels" .= piDisabledThinkingLevels model
                   ]
                ++ ["cost" .= cost | Just cost <- [piCost model]]
                ++ ["compat" .= piCompat model]

data PiCostConfig = PiCostConfig
    { piCostInput :: Double
    , piCostOutput :: Double
    , piCostCacheRead :: Double
    , piCostCacheWrite :: Double
    }
    deriving (Show)

instance FromJSON PiCostConfig where
    parseJSON = withObject "cost" $ \fields ->
        PiCostConfig
            <$> fields .: "input"
            <*> fields .: "output"
            <*> fields .: "cacheRead"
            <*> fields .: "cacheWrite"

instance ToJSON PiCostConfig where
    toJSON cost =
        object
            [ "input" .= piCostInput cost
            , "output" .= piCostOutput cost
            , "cacheRead" .= piCostCacheRead cost
            , "cacheWrite" .= piCostCacheWrite cost
            ]

data PiCompatConfig = PiCompatConfig
    { piSupportsStore :: Maybe Bool
    , piSupportsDeveloperRole :: Maybe Bool
    , piSupportsReasoningEffort :: Maybe Bool
    , piSupportsUsageInStreaming :: Maybe Bool
    , piSupportsFinishReason :: Maybe Bool
    , piMaxTokensField :: Maybe Text
    , piRequiresToolResultName :: Maybe Bool
    , piRequiresAssistantAfterToolResult :: Maybe Bool
    , piRequiresThinkingAsText :: Maybe Bool
    , piRequiresReasoningContentOnAssistantMessages :: Maybe Bool
    , piThinkingFormat :: Maybe Text
    }
    deriving (Show)

emptyPiCompat :: PiCompatConfig
emptyPiCompat =
    PiCompatConfig
        { piSupportsStore = Nothing
        , piSupportsDeveloperRole = Nothing
        , piSupportsReasoningEffort = Nothing
        , piSupportsUsageInStreaming = Nothing
        , piSupportsFinishReason = Nothing
        , piMaxTokensField = Nothing
        , piRequiresToolResultName = Nothing
        , piRequiresAssistantAfterToolResult = Nothing
        , piRequiresThinkingAsText = Nothing
        , piRequiresReasoningContentOnAssistantMessages = Nothing
        , piThinkingFormat = Nothing
        }

instance FromJSON PiCompatConfig where
    parseJSON = withObject "compat" $ \fields ->
        PiCompatConfig
            <$> fields .:? "supportsStore"
            <*> fields .:? "supportsDeveloperRole"
            <*> fields .:? "supportsReasoningEffort"
            <*> fields .:? "supportsUsageInStreaming"
            <*> fields .:? "supportsFinishReason"
            <*> fields .:? "maxTokensField"
            <*> fields .:? "requiresToolResultName"
            <*> fields .:? "requiresAssistantAfterToolResult"
            <*> fields .:? "requiresThinkingAsText"
            <*> fields .:? "requiresReasoningContentOnAssistantMessages"
            <*> fields .:? "thinkingFormat"

instance ToJSON PiCompatConfig where
    toJSON compat =
        object $
            [ "supportsStore" .= flag | Just flag <- [piSupportsStore compat]]
                ++ ["supportsDeveloperRole" .= flag | Just flag <- [piSupportsDeveloperRole compat]]
                ++ ["supportsReasoningEffort" .= flag | Just flag <- [piSupportsReasoningEffort compat]]
                ++ ["supportsUsageInStreaming" .= flag | Just flag <- [piSupportsUsageInStreaming compat]]
                ++ ["supportsFinishReason" .= flag | Just flag <- [piSupportsFinishReason compat]]
                ++ ["maxTokensField" .= value | Just value <- [piMaxTokensField compat]]
                ++ ["requiresToolResultName" .= flag | Just flag <- [piRequiresToolResultName compat]]
                ++ ["requiresAssistantAfterToolResult" .= flag | Just flag <- [piRequiresAssistantAfterToolResult compat]]
                ++ ["requiresThinkingAsText" .= flag | Just flag <- [piRequiresThinkingAsText compat]]
                ++ ["requiresReasoningContentOnAssistantMessages" .= flag | Just flag <- [piRequiresReasoningContentOnAssistantMessages compat]]
                ++ ["thinkingFormat" .= value | Just value <- [piThinkingFormat compat]]

data EmbeddingConfig = EmbeddingConfig
    { embeddingProvider :: Text
    , embeddingProtocol :: EmbeddingProtocol
    , embeddingModel :: Text
    , embeddingDimensions :: Maybe Int
    , embeddingQueryTemplate :: Text
    , embeddingChatQueryTemplate :: Text
    , embeddingDocumentTemplate :: Text
    , embeddingBatchSize :: Int
    , embeddingMinSimilarity :: Double
    }
    deriving (Show)

emptyEmbeddingConfig :: EmbeddingConfig
emptyEmbeddingConfig =
    EmbeddingConfig
        { embeddingProvider = ""
        , embeddingProtocol = EmbeddingsOpenAi
        , embeddingModel = ""
        , embeddingDimensions = Nothing
        , embeddingQueryTemplate = "{query}"
        , embeddingChatQueryTemplate = "{query}"
        , embeddingDocumentTemplate = "{document}"
        , embeddingBatchSize = 128
        , embeddingMinSimilarity = 0.4
        }

instance FromJSON EmbeddingConfig where
    parseJSON = withObject "embedding" $ \fields ->
        EmbeddingConfig
            <$> fields .: "provider"
            <*> fields .: "protocol"
            <*> fields .: "model"
            <*> fields .:? "dimensions"
            <*> (fields .:? "query-template" .!= "{query}")
            <*> (fields .:? "chat-query-template" .!= "{query}")
            <*> (fields .:? "document-template" .!= "{document}")
            <*> (fields .:? "batch-size" .!= 128)
            <*> (fields .:? "min-similarity" .!= 0.4)

instance ToJSON EmbeddingConfig where
    toJSON embedding =
        object $
            [ "provider" .= embeddingProvider embedding
            , "protocol" .= embeddingProtocol embedding
            , "model" .= embeddingModel embedding
            ]
                ++ ["dimensions" .= dimensions | Just dimensions <- [embeddingDimensions embedding]]
                ++ [ "query-template" .= embeddingQueryTemplate embedding
                   , "chat-query-template" .= embeddingChatQueryTemplate embedding
                   , "document-template" .= embeddingDocumentTemplate embedding
                   , "batch-size" .= embeddingBatchSize embedding
                   , "min-similarity" .= embeddingMinSimilarity embedding
                   ]

data JudgeConfig = JudgeConfig
    { judgeProvider :: Text
    , judgeProtocol :: JudgeProtocol
    , judgeModel :: Text
    , judgeInstructions :: Text
    , judgeChatInstructions :: Text
    , judgeMinRelevance :: Double
    }
    deriving (Show)

instance FromJSON JudgeConfig where
    parseJSON = withObject "judge" $ \fields ->
        JudgeConfig
            <$> fields .: "provider"
            <*> fields .: "protocol"
            <*> fields .: "model"
            <*> (fields .:? "instructions" .!= "Is step {id} one of the steps the person searching for \"{query}\" wants to find?")
            <*> (fields .:? "chat-instructions" .!= "Is chat {id} one of the chats the person searching for \"{query}\" wants to find?")
            <*> (fields .:? "min-relevance" .!= 0.5)

instance ToJSON JudgeConfig where
    toJSON judge =
        object
            [ "provider" .= judgeProvider judge
            , "protocol" .= judgeProtocol judge
            , "model" .= judgeModel judge
            , "instructions" .= judgeInstructions judge
            , "chat-instructions" .= judgeChatInstructions judge
            , "min-relevance" .= judgeMinRelevance judge
            ]

data SearchConfig = SearchConfig
    { searchLimit :: Int
    , searchJudgeCandidates :: Int
    , searchEmbedding :: EmbeddingConfig
    , searchJudge :: Maybe JudgeConfig
    }
    deriving (Show)

instance FromJSON SearchConfig where
    parseJSON = withObject "search" $ \fields ->
        SearchConfig
            <$> (fields .:? "limit" .!= 10)
            <*> (fields .:? "judge-candidates" .!= 24)
            <*> (fields .:? "embedding" .!= emptyEmbeddingConfig)
            <*> fields .:? "judge"

instance ToJSON SearchConfig where
    toJSON search =
        object $
            [ "limit" .= searchLimit search
            , "judge-candidates" .= searchJudgeCandidates search
            , "embedding" .= searchEmbedding search
            ]
                ++ ["judge" .= judge | Just judge <- [searchJudge search]]

data Config where
    Config ::
        { configUserRepo :: UserRepoConfig
        , configSlurm :: SlurmConfig
        , configAgent :: AgentConfig
        , configProviders :: Map Text ProviderConfig
        , configCoder :: Maybe ChatModelConfig
        , configAnswerer :: Maybe ChatModelConfig
        , configRouter :: Maybe RouterConfig
        , configSearch :: Maybe SearchConfig
        } ->
        Config
    deriving (Show)

instance FromJSON Config where
    parseJSON = withObject "config" $ \fields -> do
        userRepo <- fields .: "user-repo"
        slurm <- fields .:? "slurm" .!= defaultSlurmConfig
        agent <- fields .:? "agent" .!= defaultAgentConfig
        settings <- parseJSON (Object fields)
        pure (withSettings settings (Config userRepo slurm agent Map.empty Nothing Nothing Nothing Nothing))

agentChatModels :: Config -> [ChatModelConfig]
agentChatModels = map snd . chatModelSections

chatModelSections :: Config -> [(String, ChatModelConfig)]
chatModelSections config = [(section, chat) | (section, Just chat) <- [("models.coder", configCoder config), ("models.answerer", configAnswerer config)]]

chatQualifier :: ChatModelConfig -> Text
chatQualifier chat = case chatThinking chat of
    Nothing -> chatProvider chat <> "/" <> chatModel chat
    Just level -> chatProvider chat <> "/" <> chatModel chat <> ":" <> level

data Settings = Settings
    { settingsUserRepoUrl :: Text
    , settingsUserRepoBranch :: Text
    , settingsProviders :: Map Text ProviderConfig
    , settingsCoder :: Maybe ChatModelConfig
    , settingsAnswerer :: Maybe ChatModelConfig
    , settingsRouter :: Maybe RouterConfig
    , settingsSearch :: Maybe SearchConfig
    }

providersFromList :: [ProviderConfig] -> Parser (Map Text ProviderConfig)
providersFromList = go Map.empty
  where
    go found [] = pure found
    go found (provider : rest)
        | Map.member (providerName provider) found =
            fail ("providers names \"" ++ T.unpack (providerName provider) ++ "\" twice")
        | otherwise = go (Map.insert (providerName provider) provider found) rest

instance FromJSON Settings where
    parseJSON = withObject "Settings" $ \fields -> do
        userRepo <- fields .: "user-repo"
        url <- userRepo .: "url"
        branch <- userRepo .:? "branch" .!= "main"
        providers <- providersFromList =<< (fields .:? "providers" .!= [])
        models <- fields .:? "models" .!= KeyMap.empty
        coder <- models .:? "coder"
        answerer <- models .:? "answerer"
        router <- models .:? "router"
        search <- fields .:? "search"
        pure (Settings url branch providers coder answerer router search)

instance ToJSON Settings where
    toJSON settings =
        object $
            [ "user-repo"
                .= object
                    [ "url" .= settingsUserRepoUrl settings
                    , "branch" .= settingsUserRepoBranch settings
                    ]
            , "providers" .= Map.elems (settingsProviders settings)
            ]
                ++ catMaybes
                    [ ("models" .=) . object <$> nonEmptyModels
                    , ("search" .=) <$> settingsSearch settings
                    ]
      where
        nonEmptyModels =
            let entries =
                    catMaybes
                        [ ("coder" .=) <$> settingsCoder settings
                        , ("answerer" .=) <$> settingsAnswerer settings
                        , ("router" .=) <$> settingsRouter settings
                        ]
             in if null entries then Nothing else Just entries

configSettings :: Config -> Settings
configSettings config =
    Settings
        { settingsUserRepoUrl = userRepoUrl (configUserRepo config)
        , settingsUserRepoBranch = userRepoBranch (configUserRepo config)
        , settingsProviders = configProviders config
        , settingsCoder = configCoder config
        , settingsAnswerer = configAnswerer config
        , settingsRouter = configRouter config
        , settingsSearch = configSearch config
        }

withSettings :: Settings -> Config -> Config
withSettings settings config =
    config
        { configUserRepo =
            (configUserRepo config)
                { userRepoUrl = settingsUserRepoUrl settings
                , userRepoBranch = settingsUserRepoBranch settings
                }
        , configProviders = settingsProviders settings
        , configCoder = settingsCoder settings
        , configAnswerer = settingsAnswerer settings
        , configRouter = settingsRouter settings
        , configSearch = settingsSearch settings
        }

applySettingsOverlay :: Config -> Value -> Either String Config
applySettingsOverlay base value = do
    fields <- case value of
        Object objectFields -> Right objectFields
        _ -> Left "settings must be a JSON object"
    settings <- parseEither parseJSON (Object (withUserRepoDefaults (configUserRepo base) fields))
    pure (withSettings settings base)

withUserRepoDefaults :: UserRepoConfig -> Object -> Object
withUserRepoDefaults userRepo fields =
    KeyMap.insert "user-repo" merged fields
  where
    merged = case KeyMap.lookup "user-repo" fields of
        Just (Object given) -> Object (fillDefault "url" (userRepoUrl userRepo) (fillDefault "branch" (userRepoBranch userRepo) given))
        _ -> Object (KeyMap.fromList [("url", String (userRepoUrl userRepo)), ("branch", String (userRepoBranch userRepo))])
    fillDefault key fallback given = case KeyMap.lookup key given of
        Just value | value /= Null -> given
        _ -> KeyMap.insert key (String fallback) given

defaultConfigPath :: FilePath
defaultConfigPath = "/home/backend/config.json"

resolveConfigPath :: IO FilePath
resolveConfigPath = fromMaybe defaultConfigPath <$> lookupEnv "POINTY_CONFIG_PATH"

resolveSettingsPath :: FilePath -> IO FilePath
resolveSettingsPath configPath = fromMaybe (takeDirectory configPath </> "settings.json") <$> lookupEnv "POINTY_SETTINGS_PATH"

readConfigFile :: FilePath -> IO Config
readConfigFile path = do
    bytes <- BS.readFile path
    either (\problem -> error ("Failed to parse config: " ++ problem)) pure (eitherDecodeStrict' bytes)

loadConfig :: FilePath -> IO Config
loadConfig path = do
    base <- readConfigFile path
    settingsPath <- resolveSettingsPath path
    hasSettings <- doesFileExist settingsPath
    config <-
        if hasSettings
            then do
                bytes <- BS.readFile settingsPath
                case eitherDecodeStrict' bytes of
                    Left problem -> error ("Failed to parse " ++ settingsPath ++ ": " ++ problem)
                    Right value ->
                        either (\problem -> error ("Failed to parse " ++ settingsPath ++ ": " ++ problem)) pure (applySettingsOverlay base value)
            else pure base
    forM_ (take 1 (configProblems config)) $ \problem -> error ("Failed to parse config: " ++ problem)
    pure config

configProblems :: Config -> [String]
configProblems config =
    ["user-repo.url must not be empty" | T.null (userRepoUrl (configUserRepo config))]
        ++ [ section ++ " names provider \"" ++ T.unpack name ++ "\", which is not in providers"
           | (name, section) <- providerReferences config
           , Map.notMember name (configProviders config)
           ]
        ++ ["search.judge-candidates must be at most 64" | maybe False ((> 64) . searchJudgeCandidates) (configSearch config)]
        ++ ["models.answerer needs models.coder" | isJust (configAnswerer config) && isNothing (configCoder config)]
        ++ ["models.answerer and models.router must be set together" | isJust (configAnswerer config) /= isJust (configRouter config)]
        ++ [ section ++ " hosted-tools needs protocol \"openai-completions\""
           | (section, chat) <- chatModelSections config
           , not (null (chatHostedTools chat))
           , chatProtocol chat /= ChatOpenAiCompletions
           ]

warnMissingProviderKeys :: Config -> IO ()
warnMissingProviderKeys config =
    forM_ (providerReferences config) $ \(name, section) ->
        forM_ (Map.lookup name (configProviders config)) $ \provider -> do
            key <- lookupEnv (T.unpack (providerApiKeyEnv provider))
            when (key == Nothing) $
                putStrLn $
                    "Warning: "
                        ++ section
                        ++ " provider \""
                        ++ T.unpack name
                        ++ "\" reads its key from "
                        ++ T.unpack (providerApiKeyEnv provider)
                        ++ ", which is not set"

providerReferences :: Config -> [(Text, String)]
providerReferences config =
    filter (not . T.null . fst) $
        [(chatProvider chat, section) | (section, chat) <- chatModelSections config]
            ++ [(routerProvider router, "models.router") | Just router <- [configRouter config]]
            ++ [ (embeddingProvider (searchEmbedding search), "search.embedding")
               | search <- mapMaybe id [configSearch config]
               ]
            ++ [ (judgeProvider judge, "search.judge")
               | search <- mapMaybe id [configSearch config]
               , judge <- mapMaybe id [searchJudge search]
               ]
