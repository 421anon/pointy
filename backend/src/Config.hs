{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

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
    settingsCodec,
    configSettings,
    withSettings,
    configProblems,
    warnMissingProviderKeys,
    defaultConfigPath,
    resolveConfigPath,
    resolveSettingsPath,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, when)
import Data.Bifunctor (first)
import qualified Data.HashMap.Strict as HashMap
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import Toml (TomlCodec, (.=))
import qualified Toml
import Toml.Codec.Types (Codec (..))
import Toml.Type.Key (KeysDiff (..), keysDiff, pattern (:||))
import Toml.Type.PrefixTree (PrefixMap, PrefixTree (..))
import qualified Toml.Type.PrefixTree as Prefix
import Toml.Type.TOML (TOML (..))

data UserRepoConfig = UserRepoConfig
    { userRepoUrl :: Text
    , userRepoKeyfile :: FilePath
    , userRepoBranch :: Text
    }
    deriving (Show)

data SlurmConfig = SlurmConfig
    { slurmPartition :: Text
    , slurmAccount :: Maybe Text
    , slurmTimeLimit :: Maybe Text
    , slurmExtra :: [Text]
    , slurmEnforcement :: Text
    }
    deriving (Show)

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

data ProviderConfig = ProviderConfig
    { providerName :: Text
    , providerBaseUrl :: Text
    , providerApiKeyEnv :: Text
    , providerTimeoutSeconds :: Int
    }
    deriving (Show)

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

data EmbeddingProtocol = EmbeddingsOpenAi
    deriving (Show, Eq)

data JudgeProtocol = JudgeSystemOne
    deriving (Show, Eq)

data RouterConfig = RouterConfig
    { routerProvider :: Text
    , routerProtocol :: JudgeProtocol
    , routerModel :: Text
    }
    deriving (Show)

data ChatModelConfig = ChatModelConfig
    { chatProvider :: Text
    , chatProtocol :: ChatProtocol
    , chatModel :: Text
    , chatThinking :: Maybe Text
    , chatHostedTools :: [Text]
    , chatPi :: PiModelConfig
    }
    deriving (Show)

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

data PiCostConfig = PiCostConfig
    { piCostInput :: Double
    , piCostOutput :: Double
    , piCostCacheRead :: Double
    , piCostCacheWrite :: Double
    }
    deriving (Show)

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

data JudgeConfig = JudgeConfig
    { judgeProvider :: Text
    , judgeProtocol :: JudgeProtocol
    , judgeModel :: Text
    , judgeInstructions :: Text
    , judgeChatInstructions :: Text
    , judgeMinRelevance :: Double
    }
    deriving (Show)

data SearchConfig = SearchConfig
    { searchLimit :: Int
    , searchJudgeCandidates :: Int
    , searchEmbedding :: EmbeddingConfig
    , searchJudge :: Maybe JudgeConfig
    }
    deriving (Show)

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

agentChatModels :: Config -> [ChatModelConfig]
agentChatModels = map snd . chatModelSections

chatModelSections :: Config -> [(String, ChatModelConfig)]
chatModelSections config = [(section, chat) | (section, Just chat) <- [("[models.coder]", configCoder config), ("[models.answerer]", configAnswerer config)]]

chatQualifier :: ChatModelConfig -> Text
chatQualifier chat = case chatThinking chat of
    Nothing -> chatProvider chat <> "/" <> chatModel chat
    Just level -> chatProvider chat <> "/" <> chatModel chat <> ":" <> level

userRepoCodec :: TomlCodec UserRepoConfig
userRepoCodec =
    UserRepoConfig
        <$> Toml.text "url" .= userRepoUrl
        <*> Toml.string "keyfile" .= userRepoKeyfile
        <*> Toml.text "branch" .= userRepoBranch

defaultSlurmConfig :: SlurmConfig
defaultSlurmConfig = SlurmConfig "" Nothing Nothing [] "scheduler"

slurmCodec :: TomlCodec SlurmConfig
slurmCodec =
    SlurmConfig
        <$> Toml.dimap nonEmptyText (fromMaybe "") (Toml.dioptional (Toml.text "partition")) .= slurmPartition
        <*> Toml.dioptional (Toml.text "account") .= slurmAccount
        <*> Toml.dioptional (Toml.text "time-limit") .= slurmTimeLimit
        <*> Toml.dimap nonEmptyExtra (fromMaybe []) (Toml.dioptional (Toml.arrayOf Toml._Text "extra")) .= slurmExtra
        <*> Toml.dimap nonEmptyText (fromMaybe "scheduler") (Toml.dioptional (Toml.text "enforcement")) .= slurmEnforcement
  where
    nonEmptyText text
        | text == "" = Nothing
        | otherwise = Just text
    nonEmptyExtra extra = case extra of
        [] -> Nothing
        xs -> Just xs

agentCodec :: TomlCodec AgentConfig
agentCodec =
    mkAgentConfig
        <$> Toml.dioptional (Toml.string "sbox-command") .= (Just . agentSboxCommand)
        <*> Toml.dioptional (Toml.arrayOf Toml._Text "sbox-args") .= (Just . agentSboxArgs)
        <*> Toml.dioptional (Toml.string "runner-command") .= (Just . agentRunnerCommand)
        <*> Toml.dioptional (Toml.arrayOf Toml._Text "runner-args") .= (Just . agentRunnerArgs)
        <*> Toml.dioptional (Toml.int "timeout-seconds") .= (Just . agentTimeoutSeconds)
        <*> Toml.dioptional (Toml.int "output-limit-bytes") .= (Just . agentOutputLimitBytes)
        <*> Toml.dioptional (Toml.int "session-retention-days") .= (Just . agentSessionRetentionDays)
        <*> Toml.dioptional (Toml.text "title-prompt") .= (Just . agentTitlePrompt)
  where
    mkAgentConfig msbox msboxArgs mrunner mrunnerArgs mtimeout mlimit mretention mtitle =
        AgentConfig
            { agentSboxCommand = fromMaybe (agentSboxCommand defaultAgentConfig) msbox
            , agentSboxArgs = fromMaybe (agentSboxArgs defaultAgentConfig) msboxArgs
            , agentRunnerCommand = fromMaybe (agentRunnerCommand defaultAgentConfig) mrunner
            , agentRunnerArgs = fromMaybe (agentRunnerArgs defaultAgentConfig) mrunnerArgs
            , agentTimeoutSeconds = fromMaybe (agentTimeoutSeconds defaultAgentConfig) mtimeout
            , agentOutputLimitBytes = fromMaybe (agentOutputLimitBytes defaultAgentConfig) mlimit
            , agentSessionRetentionDays = fromMaybe (agentSessionRetentionDays defaultAgentConfig) mretention
            , agentTitlePrompt = fromMaybe (agentTitlePrompt defaultAgentConfig) mtitle
            }

optionalAt :: (Toml.Key -> TomlCodec a) -> Toml.Key -> TomlCodec (Maybe a)
optionalAt codecAt key =
    Codec
        { codecRead = \toml -> if hasKey toml then Just <$> codecRead (codecAt key) toml else pure Nothing
        , codecWrite = traverse (codecWrite (codecAt key))
        }
  where
    hasKey toml =
        HashMap.member key (tomlPairs toml)
            || isJust (lookupTable key (tomlTables toml))
            || isJust (implicitTables key (tomlTables toml))
            || HashMap.member key (tomlTableArrays toml)

tableAt :: TomlCodec a -> Toml.Key -> TomlCodec a
tableAt codec key =
    Codec
        { codecRead = \toml ->
            let tables = tomlTables toml
                found = lookupTable key tables <|> fmap (\children -> mempty{tomlTables = children}) (implicitTables key tables)
                withPath problem = case problem of
                    Toml.BiMapError name reason -> Toml.BiMapError (key <> name) reason
                    other -> other
             in first (map withPath) (codecRead (Toml.table codec key) (maybe toml (\table -> mempty{tomlTables = Prefix.single key table}) found))
        , codecWrite = codecWrite (Toml.table codec key)
        }

lookupTable :: Toml.Key -> PrefixMap TOML -> Maybe TOML
lookupTable key@(piece :|| _) tables = HashMap.lookup piece tables >>= descend
  where
    descend (Leaf full value) = case keysDiff key full of
        Equal -> Just value
        SndIsPref rest -> lookupTable rest (tomlTables value)
        _ -> Nothing
    descend (Branch prefix value children) = case keysDiff key prefix of
        Equal -> Just (fromMaybe mempty value <> mempty{tomlTables = children})
        SndIsPref rest -> lookupTable rest children <|> (value >>= lookupTable rest . tomlTables)
        _ -> Nothing

implicitTables :: Toml.Key -> PrefixMap TOML -> Maybe (PrefixMap TOML)
implicitTables key@(piece :|| _) tables = HashMap.lookup piece tables >>= descend
  where
    descend (Leaf full value) = case keysDiff key full of
        FstIsPref rest -> Just (Prefix.single rest value)
        _ -> Nothing
    descend (Branch prefix value children) = case keysDiff key prefix of
        Equal -> Just children
        FstIsPref rest@(next :|| _) -> Just (HashMap.singleton next (Branch rest value children))
        SndIsPref rest -> implicitTables rest children
        _ -> Nothing

defaultedAt :: a -> (Toml.Key -> TomlCodec a) -> Toml.Key -> TomlCodec a
defaultedAt fallback codecAt key = Toml.dimap Just (fromMaybe fallback) (optionalAt codecAt key)

providersCodec :: TomlCodec (Map Text ProviderConfig)
providersCodec =
    Toml.dimap Map.elems (Map.fromList . map (\provider -> (providerName provider, provider))) (defaultedAt [] (Toml.list providerEntryCodec) "providers")
  where
    providerEntryCodec =
        ProviderConfig
            <$> Toml.text "name" .= providerName
            <*> Toml.text "base-url" .= providerBaseUrl
            <*> Toml.text "api-key-env" .= providerApiKeyEnv
            <*> defaultedAt 10 Toml.int "timeout-seconds" .= providerTimeoutSeconds

enumTextCodec :: (Text -> Maybe a) -> (a -> Text) -> Toml.Key -> TomlCodec a
enumTextCodec parse render =
    Toml.textBy render (\value -> maybe (Left ("Unknown value: " <> value)) Right (parse value))

piModelCodec :: TomlCodec PiModelConfig
piModelCodec =
    PiModelConfig
        <$> optionalAt Toml.text "name" .= piName
        <*> optionalAt Toml.int "contextWindow" .= piContextWindow
        <*> optionalAt Toml.int "maxTokens" .= piMaxTokens
        <*> defaultedAt [] (Toml.arrayOf Toml._Text) "input" .= piInput
        <*> optionalAt Toml.bool "reasoning" .= piReasoning
        <*> defaultedAt Map.empty (Toml.tableMap Toml._KeyText Toml.text) "thinkingLevelMap" .= piThinkingLevelMap
        <*> defaultedAt Map.empty (Toml.tableMap Toml._KeyText Toml.text) "headers" .= piHeaders
        <*> defaultedAt [] (Toml.arrayOf Toml._Text) "disabledThinkingLevels" .= piDisabledThinkingLevels
        <*> optionalAt (tableAt piCostCodec) "cost" .= piCost
        <*> defaultedAt emptyPiCompat (tableAt piCompatCodec) "compat" .= piCompat

piCostCodec :: TomlCodec PiCostConfig
piCostCodec =
    PiCostConfig
        <$> numberAt "input" .= piCostInput
        <*> numberAt "output" .= piCostOutput
        <*> numberAt "cacheRead" .= piCostCacheRead
        <*> numberAt "cacheWrite" .= piCostCacheWrite

numberAt :: Toml.Key -> TomlCodec Double
numberAt key = Toml.double key <|> Toml.dimap round fromInteger (Toml.integer key)

piCompatCodec :: TomlCodec PiCompatConfig
piCompatCodec =
    PiCompatConfig
        <$> optionalAt Toml.bool "supportsStore" .= piSupportsStore
        <*> optionalAt Toml.bool "supportsDeveloperRole" .= piSupportsDeveloperRole
        <*> optionalAt Toml.bool "supportsReasoningEffort" .= piSupportsReasoningEffort
        <*> optionalAt Toml.bool "supportsUsageInStreaming" .= piSupportsUsageInStreaming
        <*> optionalAt Toml.bool "supportsFinishReason" .= piSupportsFinishReason
        <*> optionalAt Toml.text "maxTokensField" .= piMaxTokensField
        <*> optionalAt Toml.bool "requiresToolResultName" .= piRequiresToolResultName
        <*> optionalAt Toml.bool "requiresAssistantAfterToolResult" .= piRequiresAssistantAfterToolResult
        <*> optionalAt Toml.bool "requiresThinkingAsText" .= piRequiresThinkingAsText
        <*> optionalAt Toml.bool "requiresReasoningContentOnAssistantMessages" .= piRequiresReasoningContentOnAssistantMessages
        <*> optionalAt Toml.text "thinkingFormat" .= piThinkingFormat

chatModelCodec :: TomlCodec ChatModelConfig
chatModelCodec =
    ChatModelConfig
        <$> Toml.text "provider" .= chatProvider
        <*> enumTextCodec chatProtocolOf chatProtocolName "protocol" .= chatProtocol
        <*> Toml.text "model" .= chatModel
        <*> optionalAt Toml.text "thinking" .= chatThinking
        <*> defaultedAt [] (Toml.arrayOf Toml._Text) "hosted-tools" .= chatHostedTools
        <*> defaultedAt emptyPiModel (tableAt piModelCodec) "pi" .= chatPi
  where
    chatProtocolOf name = case name of
        "openai-completions" -> Just ChatOpenAiCompletions
        "openai-responses" -> Just ChatOpenAiResponses
        "anthropic-messages" -> Just ChatAnthropicMessages
        "google-generative-ai" -> Just ChatGoogleGenerativeAi
        _ -> Nothing

embeddingProtocolCodec :: TomlCodec EmbeddingProtocol
embeddingProtocolCodec =
    enumTextCodec (\name -> if name == "openai-embeddings" then Just EmbeddingsOpenAi else Nothing) (const "openai-embeddings") "protocol"

routerCodec :: TomlCodec RouterConfig
routerCodec =
    RouterConfig
        <$> Toml.text "provider" .= routerProvider
        <*> judgeProtocolCodec .= routerProtocol
        <*> Toml.text "model" .= routerModel

judgeProtocolCodec :: TomlCodec JudgeProtocol
judgeProtocolCodec =
    enumTextCodec (\name -> if name == "systemone" then Just JudgeSystemOne else Nothing) (const "systemone") "protocol"

embeddingCodec :: TomlCodec EmbeddingConfig
embeddingCodec =
    EmbeddingConfig
        <$> Toml.text "provider" .= embeddingProvider
        <*> embeddingProtocolCodec .= embeddingProtocol
        <*> Toml.text "model" .= embeddingModel
        <*> optionalAt Toml.int "dimensions" .= embeddingDimensions
        <*> defaultedAt "{query}" Toml.text "query-template" .= embeddingQueryTemplate
        <*> defaultedAt "{query}" Toml.text "chat-query-template" .= embeddingChatQueryTemplate
        <*> defaultedAt "{document}" Toml.text "document-template" .= embeddingDocumentTemplate
        <*> defaultedAt 128 Toml.int "batch-size" .= embeddingBatchSize
        <*> defaultedAt 0.4 numberAt "min-similarity" .= embeddingMinSimilarity

judgeCodec :: TomlCodec JudgeConfig
judgeCodec =
    JudgeConfig
        <$> Toml.text "provider" .= judgeProvider
        <*> judgeProtocolCodec .= judgeProtocol
        <*> Toml.text "model" .= judgeModel
        <*> defaultedAt "Is step {id} one of the steps the person searching for \"{query}\" wants to find?" Toml.text "instructions" .= judgeInstructions
        <*> defaultedAt "Is chat {id} one of the chats the person searching for \"{query}\" wants to find?" Toml.text "chat-instructions" .= judgeChatInstructions
        <*> defaultedAt 0.5 numberAt "min-relevance" .= judgeMinRelevance

searchCodec :: TomlCodec SearchConfig
searchCodec =
    SearchConfig
        <$> defaultedAt 10 Toml.int "limit" .= searchLimit
        <*> defaultedAt 24 Toml.int "judge-candidates" .= searchJudgeCandidates
        <*> defaultedAt emptyEmbeddingConfig (tableAt embeddingCodec) "embedding" .= searchEmbedding
        <*> optionalAt (tableAt judgeCodec) "judge" .= searchJudge

data Settings = Settings
    { settingsProviders :: Map Text ProviderConfig
    , settingsCoder :: Maybe ChatModelConfig
    , settingsAnswerer :: Maybe ChatModelConfig
    , settingsRouter :: Maybe RouterConfig
    , settingsSearch :: Maybe SearchConfig
    }

settingsCodec :: TomlCodec Settings
settingsCodec =
    Settings
        <$> providersCodec .= settingsProviders
        <*> optionalAt (tableAt chatModelCodec) "models.coder" .= settingsCoder
        <*> optionalAt (tableAt chatModelCodec) "models.answerer" .= settingsAnswerer
        <*> optionalAt (tableAt routerCodec) "models.router" .= settingsRouter
        <*> optionalAt (tableAt searchCodec) "search" .= settingsSearch

configSettings :: Config -> Settings
configSettings config = Settings (configProviders config) (configCoder config) (configAnswerer config) (configRouter config) (configSearch config)

withSettings :: Settings -> Config -> Config
withSettings settings config =
    config
        { configProviders = settingsProviders settings
        , configCoder = settingsCoder settings
        , configAnswerer = settingsAnswerer settings
        , configRouter = settingsRouter settings
        , configSearch = settingsSearch settings
        }

configCodec :: TomlCodec Config
configCodec =
    mkConfig
        <$> Toml.table userRepoCodec "user-repo" .= configUserRepo
        <*> Toml.dimap Just (fromMaybe defaultSlurmConfig) (Toml.dioptional (Toml.table slurmCodec "slurm")) .= configSlurm
        <*> Toml.dioptional (Toml.table agentCodec "agent") .= (Just . configAgent)
        <*> settingsCodec .= configSettings
  where
    mkConfig userRepo slurm mAgent settings =
        withSettings settings (Config userRepo slurm (fromMaybe defaultAgentConfig mAgent) Map.empty Nothing Nothing Nothing Nothing)

defaultAgentConfig :: AgentConfig
defaultAgentConfig =
    AgentConfig
        { agentSboxCommand = "sbox"
        , agentSboxArgs = ["--bind", "{home}", "{home}"]
        , agentRunnerCommand = "pi"
        , agentRunnerArgs = []
        , agentTimeoutSeconds = 1800
        , agentOutputLimitBytes = 1048576
        , agentSessionRetentionDays = 7
        , agentTitlePrompt = "Name the chat that opens with the request in this message. Reply with the title only: five words at most, no quotes, no punctuation, no explanation."
        }

defaultConfigPath :: FilePath
defaultConfigPath = "/home/backend/config.toml"

resolveConfigPath :: IO FilePath
resolveConfigPath = fromMaybe defaultConfigPath <$> lookupEnv "POINTY_CONFIG_PATH"

resolveSettingsPath :: FilePath -> IO FilePath
resolveSettingsPath configPath = fromMaybe (takeDirectory configPath </> "settings.toml") <$> lookupEnv "POINTY_SETTINGS_PATH"

readConfigFile :: FilePath -> IO Config
readConfigFile path = do
    result <- Toml.decodeFileEither configCodec path
    either (\errs -> error ("Failed to parse config: " ++ show errs)) pure result

loadConfig :: FilePath -> IO Config
loadConfig path = do
    base <- readConfigFile path
    settingsPath <- resolveSettingsPath path
    hasSettings <- doesFileExist settingsPath
    config <-
        if hasSettings
            then do
                result <- Toml.decodeFileEither settingsCodec settingsPath
                either (\errs -> error ("Failed to parse " ++ settingsPath ++ ": " ++ show errs)) (pure . (`withSettings` base)) result
            else pure base
    forM_ (take 1 (configProblems config)) $ \problem -> error ("Failed to parse config: " ++ problem)
    pure config

configProblems :: Config -> [String]
configProblems config =
    [ section ++ " names provider \"" ++ T.unpack name ++ "\", which is not in [providers]"
    | (name, section) <- providerReferences config
    , Map.notMember name (configProviders config)
    ]
        ++ ["[search] judge-candidates must be at most 64" | maybe False ((> 64) . searchJudgeCandidates) (configSearch config)]
        ++ ["[models.answerer] needs [models.coder]" | isJust (configAnswerer config) && isNothing (configCoder config)]
        ++ ["[models.answerer] and [models.router] must be set together" | isJust (configAnswerer config) /= isJust (configRouter config)]
        ++ [ section ++ " hosted-tools needs protocol = \"openai-completions\""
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
            ++ [(routerProvider router, "[models.router]") | Just router <- [configRouter config]]
            ++ [ (embeddingProvider (searchEmbedding search), "[search.embedding]")
               | search <- mapMaybe id [configSearch config]
               ]
            ++ [ (judgeProvider judge, "[search.judge]")
               | search <- mapMaybe id [configSearch config]
               , judge <- mapMaybe id [searchJudge search]
               ]
