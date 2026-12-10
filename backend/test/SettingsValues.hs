{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Config (ProviderConfig (..), Settings (..))
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Handlers.Settings (settingsFromValues, settingsValues)
import System.Exit (exitFailure)

main :: IO ()
main = do
    original <- either fail pure (eitherDecodeStrict' (TE.encodeUtf8 settingsJson))
    restored <- case settingsValues original of
        Object values -> either fail pure (settingsFromValues values)
        other -> fail ("settings values are not an object: " ++ show other)
    check "nested model tables survive" (isJust (settingsCoder restored) && isJust (settingsAnswerer restored) && isJust (settingsRouter restored) && isJust (settingsSearch restored))
    check "every value survives" (settingsValues restored == settingsValues original)
    check "integer prices read as numbers" (either (const False) (const True) (settingsFromValues valuesWithIntegerPrices))
    check "default env name for my-llm" (fmap providerApiKeyEnv (Map.lookup "my-llm" (settingsProviders original)) == Just "POINTY_PROVIDER_MY_LLM_API_KEY")
    check "default api-key-env omitted" (not (hasKey "api-key-env" (providerValue "my-llm" (settingsValues original))))
    check "custom api-key-env kept" (hasKey "api-key-env" (providerValue "neuralwatt" (settingsValues original)))
    check "custom api-key-env value kept" (lookupKey "api-key-env" (providerValue "neuralwatt" (settingsValues original)) == Just (String "NEURALWATT_API_KEY"))
    putStrLn "settings-values: ok"
  where
    check label condition = if condition then pure () else putStrLn ("failed: " ++ label) >> exitFailure

valuesWithIntegerPrices :: KeyMap.KeyMap Value
valuesWithIntegerPrices =
    KeyMap.fromList
        [ ("user-repo", Object (KeyMap.fromList [("url", String "git@example.invalid:repo")]))
        , ("models", Object (KeyMap.fromList [("coder", coderWithIntegerCost)]))
        ]

coderWithIntegerCost :: Value
coderWithIntegerCost =
    Object $
        KeyMap.fromList
            [ ("provider", String "my-llm")
            , ("protocol", String "openai-completions")
            , ("model", String "m")
            , ("pi", Object (KeyMap.fromList [("cost", Object (KeyMap.fromList [(name, Number 0) | name <- ["input", "output", "cacheRead", "cacheWrite"]]))]))
            ]

providerValue :: T.Text -> Value -> Value
providerValue name (Object fields) =
    case KeyMap.lookup "providers" fields of
        Just (Array providers) -> case [provider | provider@(Object providerFields) <- toList providers, KeyMap.lookup "name" providerFields == Just (String name)] of
            provider : _ -> provider
            [] -> Null
        _ -> Null
providerValue _ _ = Null

hasKey :: T.Text -> Value -> Bool
hasKey key value = lookupKey key value /= Nothing

lookupKey :: T.Text -> Value -> Maybe Value
lookupKey key (Object fields) = KeyMap.lookup (Key.fromText key) fields
lookupKey _ _ = Nothing

settingsJson :: T.Text
settingsJson =
    T.unlines
        [ "{"
        , "  \"user-repo\": {\"url\": \"git@example.invalid:repo\", \"branch\": \"main\"},"
        , "  \"providers\": ["
        , "    {\"name\": \"neuralwatt\", \"base-url\": \"https://api.example.com/v1\", \"api-key-env\": \"NEURALWATT_API_KEY\", \"timeout-seconds\": 60},"
        , "    {\"name\": \"my-llm\", \"base-url\": \"https://my.example.com/v1\"}"
        , "  ],"
        , "  \"models\": {"
        , "    \"coder\": {"
        , "      \"provider\": \"neuralwatt\", \"protocol\": \"openai-completions\", \"model\": \"coder\", \"thinking\": \"max\","
        , "      \"hosted-tools\": [\"nw_web_search\"],"
        , "      \"pi\": {"
        , "        \"contextWindow\": 1000000,"
        , "        \"input\": [\"text\", \"image\"],"
        , "        \"headers\": {\"X-NW-Conversation-ID\": \"$POINTY_AGENT_SESSION_ID\"},"
        , "        \"cost\": {\"input\": 0.14, \"output\": 0.28, \"cacheRead\": 0.028, \"cacheWrite\": 0.0},"
        , "        \"compat\": {\"supportsStore\": false}"
        , "      }"
        , "    },"
        , "    \"answerer\": {\"provider\": \"neuralwatt\", \"protocol\": \"openai-completions\", \"model\": \"answerer\"},"
        , "    \"router\": {\"provider\": \"neuralwatt\", \"protocol\": \"systemone\", \"model\": \"router\"}"
        , "  },"
        , "  \"search\": {"
        , "    \"embedding\": {\"provider\": \"neuralwatt\", \"protocol\": \"openai-embeddings\", \"model\": \"embedding\"},"
        , "    \"judge\": {\"provider\": \"neuralwatt\", \"protocol\": \"systemone\", \"model\": \"judge\"}"
        , "  }"
        , "}"
        ]
