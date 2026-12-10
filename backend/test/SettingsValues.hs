{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Config (Settings (..), settingsCodec)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (isJust)
import qualified Data.Text as T
import Handlers.Settings (settingsFromValues, settingsValues)
import System.Exit (exitFailure)
import qualified Toml

main :: IO ()
main = do
    original <- either (fail . T.unpack . Toml.prettyTomlDecodeErrors) pure (Toml.decode settingsCodec settingsToml)
    restored <- case settingsValues original of
        Object values -> either fail pure (settingsFromValues values)
        other -> fail ("settings values are not an object: " ++ show other)
    check "nested model tables survive" (isJust (settingsCoder restored) && isJust (settingsRouter restored) && isJust (settingsSearch restored))
    check "every value survives" (Toml.encode settingsCodec restored == Toml.encode settingsCodec original)
    check "integer prices read as numbers" (either (const False) (const True) (settingsFromValues (KeyMap.fromList [("models", Object (KeyMap.fromList [("coder", coderWithIntegerCost)]))])))
    putStrLn "settings-values: ok"
  where
    check label condition = if condition then pure () else putStrLn ("failed: " ++ label) >> exitFailure
    coderWithIntegerCost =
        Object $
            KeyMap.fromList
                [ ("provider", String "p")
                , ("protocol", String "openai-completions")
                , ("model", String "m")
                , ("pi", Object (KeyMap.fromList [("cost", Object (KeyMap.fromList [(name, Number 0) | name <- ["input", "output", "cacheRead", "cacheWrite"]]))]))
                ]

settingsToml :: T.Text
settingsToml =
    T.unlines
        [ "[[providers]]"
        , "name = \"neuralwatt\""
        , "base-url = \"https://api.example.com/v1\""
        , "api-key-env = \"NEURALWATT_API_KEY\""
        , "[models.coder]"
        , "provider = \"neuralwatt\""
        , "protocol = \"openai-completions\""
        , "model = \"coder\""
        , "thinking = \"max\""
        , "hosted-tools = [\"nw_web_search\"]"
        , "[models.coder.pi]"
        , "contextWindow = 1000000"
        , "input = [\"text\", \"image\"]"
        , "headers = { X-NW-Conversation-ID = \"$POINTY_AGENT_SESSION_ID\" }"
        , "[models.coder.pi.cost]"
        , "input = 0.14"
        , "output = 0.28"
        , "cacheRead = 0.028"
        , "cacheWrite = 0.0"
        , "[models.coder.pi.compat]"
        , "supportsStore = false"
        , "[models.answerer]"
        , "provider = \"neuralwatt\""
        , "protocol = \"openai-completions\""
        , "model = \"answerer\""
        , "[models.router]"
        , "provider = \"neuralwatt\""
        , "protocol = \"systemone\""
        , "model = \"router\""
        , "[search.embedding]"
        , "provider = \"neuralwatt\""
        , "protocol = \"openai-embeddings\""
        , "model = \"embedding\""
        , "[search.judge]"
        , "provider = \"neuralwatt\""
        , "protocol = \"systemone\""
        , "model = \"judge\""
        ]
