{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Foldable (toList)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Handlers.Settings (SettingsDocument (..), saveSettingsHandler, settingsHandler)
import Servant.Server (ServerError (..), runHandler)
import System.Directory (doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (setEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

main :: IO ()
main = withSystemTempDirectory "settings-command" $ \dir -> do
    let configPath = dir </> "config.json"
        commandPath = dir </> "settings-command"
        getFile = dir </> "get.json"
        repoUrl = "git@example.invalid:repo"
    writeFile configPath configJson
    setEnv "POINTY_CONFIG_PATH" configPath
    setEnv "POINTY_SETTINGS_PATH" (dir </> "settings.json")
    setEnv "POINTY_SETTINGS_COMMAND" commandPath
    setEnv "GET_FILE" getFile
    writeFile commandPath script
    permissions <- getPermissions commandPath
    setPermissions commandPath (setOwnerExecutable True permissions)
    writeFile getFile (BL8.unpack (encode getResponse))

    initial <- getSettings
    assertEqual "GET returns the command version" (Just (String "v1")) (lookupField "version" initial)
    assertEqual "GET returns the command values" (Just getValues) (lookupField "values" initial)
    assertEqual "user-repo is the first form field" (Just (String "user-repo")) (formFieldKey 0 initial)
    assertEqual "providers lose the omitted field" (Just ["name", "base-url"]) (fieldKeys <$> formField "providers" initial)
    assertEqual "embedding loses the omitted field" (Just ["provider", "protocol", "model", "dimensions", "query-template", "chat-query-template", "document-template", "min-similarity"]) (fieldKeys <$> formFieldAt ["search", "embedding"] initial)
    assertEqual "an omitted section disappears" Nothing (formField "models" initial)

    setEnv "PUT_EXIT" "2"
    setEnv "PUT_LOG" (dir </> "put-stale.log")
    setEnv "PUT_MARKER" (dir </> "put-stale.marker")
    stale <- putSettings (putRequest "v1" (valuesWith repoUrl 11))
    assertStatus "PUT exit 2" 409 stale
    assertEqual "PUT exit 2 message" (Just "stale settings") (messageOf stale)

    setEnv "PUT_EXIT" "1"
    setEnv "PUT_LOG" (dir </> "put-failure.log")
    setEnv "PUT_MARKER" (dir </> "put-failure.marker")
    failure <- putSettings (putRequest "v1" (valuesWith repoUrl 11))
    assertStatus "PUT exit 1" 400 failure

    setEnv "PUT_EXIT" "0"
    setEnv "PUT_LOG" (dir </> "put-invalid.log")
    setEnv "PUT_MARKER" (dir </> "put-invalid.marker")
    let invalid = object ["user-repo" .= object ["url" .= repoUrl], "providers" .= [object ["name" .= ("broken" :: T.Text)]]]
    rejected <- putSettings (putRequest "v1" invalid)
    assertStatus "invalid values" 400 rejected
    invalidRan <- doesFileExist (dir </> "put-invalid.marker")
    assertBool "invalid values never run the command" (not invalidRan)

    setEnv "PUT_LOG" (dir </> "put-ok.log")
    setEnv "PUT_MARKER" (dir </> "put-ok.marker")
    let received = valuesWith repoUrl 7
    accepted <- putSettings (putRequest "v1" received)
    assertRight "PUT success" accepted
    putLog <- BL8.readFile (dir </> "put-ok.log")
    let sent = either (const Null) id (eitherDecodeStrict' (BL8.toStrict putLog) :: Either String Value)
    assertEqual "PUT sends the version" (Just (String "v1")) (lookupField "version" sent)
    assertEqual "PUT sends the values exactly as received" (Just received) (lookupField "values" sent)

    setEnv "POINTY_SETTINGS_COMMAND" (dir </> "missing-command")
    unrunnable <- runHandler settingsHandler
    case unrunnable of
        Left problem -> assertEqual "a missing command answers 500" 500 (errHTTPCode problem)
        Right _ -> fail "a missing command unexpectedly succeeded"
    putStrLn "settings-command: ok"

getSettings :: IO Value
getSettings = do
    result <- runHandler settingsHandler
    case result of
        Left problem -> fail ("GET failed: " ++ show problem)
        Right (SettingsDocument value) -> pure value

putSettings :: Value -> IO (Either ServerError ())
putSettings request = do
    result <- runHandler (saveSettingsHandler (SettingsDocument request))
    pure (either Left (const (Right ())) result)

putRequest :: T.Text -> Value -> Value
putRequest version values = object ["version" .= version, "values" .= values]

messageOf :: Either ServerError () -> Maybe T.Text
messageOf result = case result of
    Left problem -> Just (T.strip (TE.decodeUtf8 (BL8.toStrict (errBody problem))))
    Right () -> Nothing

lookupField :: T.Text -> Value -> Maybe Value
lookupField name (Object fields) = KeyMap.lookup (Key.fromText name) fields
lookupField _ _ = Nothing

formField :: T.Text -> Value -> Maybe Value
formField name value = case lookupField "form" value of
    Just (Array form) -> case [field | field@(Object fields) <- toList form, KeyMap.lookup "key" fields == Just (String name)] of
        field : _ -> Just field
        [] -> Nothing
    _ -> Nothing

formFieldKey :: Int -> Value -> Maybe Value
formFieldKey index value = case lookupField "form" value of
    Just (Array form) -> case drop index (toList form) of
        field : _ -> lookupField "key" field
        [] -> Nothing
    _ -> Nothing

formFieldAt :: [T.Text] -> Value -> Maybe Value
formFieldAt path value = foldl step (Just value) path
  where
    step (Just current) name = findField name current
    step Nothing _ = Nothing
    findField name current = case children current of
        Just (Array fields) ->
            listToMaybe
                [ field
                | field@(Object fieldFields) <- toList fields
                , KeyMap.lookup "key" fieldFields == Just (String name)
                ]
        _ -> Nothing
    children current = case lookupField "form" current of
        Just form -> Just form
        Nothing -> lookupField "fields" current

fieldKeys :: Value -> [T.Text]
fieldKeys (Object fields) = case KeyMap.lookup "fields" fields of
    Just (Array form) -> [key | Object field <- toList form, Just (String key) <- [KeyMap.lookup "key" field]]
    _ -> []
fieldKeys _ = []

valuesWith :: T.Text -> Int -> Value
valuesWith repoUrl limit =
    object
        [ "user-repo" .= object ["url" .= repoUrl, "branch" .= ("main" :: T.Text)]
        , "providers"
            .= [ object
                    [ "name" .= ("neuralwatt" :: T.Text)
                    , "base-url" .= ("https://api.example.com/v1" :: T.Text)
                    ]
               ]
        , "models"
            .= object
                [ "coder"
                    .= object
                        [ "provider" .= ("neuralwatt" :: T.Text)
                        , "protocol" .= ("openai-completions" :: T.Text)
                        , "model" .= ("m" :: T.Text)
                        ]
                ]
        , "search" .= object ["limit" .= limit]
        ]

getValues :: Value
getValues =
    object
        [ "user-repo" .= object ["url" .= ("git@example.invalid:repo" :: T.Text), "branch" .= ("main" :: T.Text)]
        , "providers"
            .= [ object
                    [ "name" .= ("neuralwatt" :: T.Text)
                    , "base-url" .= ("https://api.example.com/v1" :: T.Text)
                    ]
               ]
        , "models"
            .= object
                [ "coder"
                    .= object
                        [ "provider" .= ("neuralwatt" :: T.Text)
                        , "protocol" .= ("openai-completions" :: T.Text)
                        , "model" .= ("m" :: T.Text)
                        ]
                ]
        , "search"
            .= object
                [ "limit" .= (10 :: Int)
                , "embedding"
                    .= object
                        [ "provider" .= ("neuralwatt" :: T.Text)
                        , "protocol" .= ("openai-embeddings" :: T.Text)
                        , "model" .= ("embedding" :: T.Text)
                        ]
                ]
        ]

getResponse :: Value
getResponse =
    object
        [ "version" .= ("v1" :: T.Text)
        , "values" .= getValues
        , "omitPaths" .= (["providers.timeout-seconds", "search.embedding.batch-size", "models"] :: [T.Text])
        ]


assertRight :: String -> Either ServerError () -> IO ()
assertRight label result = case result of
    Right () -> pure ()
    Left problem -> fail (label ++ " failed: " ++ show problem)

assertStatus :: String -> Int -> Either ServerError () -> IO ()
assertStatus label expected result = case result of
    Left problem -> assertEqual (label ++ " status") expected (errHTTPCode problem)
    Right () -> fail (label ++ " unexpectedly succeeded")

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
    unless (actual == expected) $
        putStrLn ("failed: " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual) >> exitFailure

assertBool :: String -> Bool -> IO ()
assertBool label condition = unless condition (putStrLn ("failed: " ++ label) >> exitFailure)

configJson :: String
configJson =
    "{\"user-repo\": {\"url\": \"git@example.invalid:repo\", \"keyfile\": \"/dev/null\", \"branch\": \"main\"},"
        ++ " \"providers\": [{\"name\": \"neuralwatt\", \"base-url\": \"https://api.example.com/v1\"}],"
        ++ " \"models\": {\"coder\": {\"provider\": \"neuralwatt\", \"protocol\": \"openai-completions\", \"model\": \"m\"}}}"

script :: String
script =
    unlines
        [ "#!/bin/sh"
        , "case \"$1\" in"
        , "  get) cat \"$GET_FILE\" ;;"
        , "  put)"
        , "    cat > \"$PUT_LOG\""
        , "    touch \"$PUT_MARKER\""
        , "    echo \"stale settings\""
        , "    exit \"${PUT_EXIT:-0}\""
        , "    ;;"
        , "esac"
        ]

