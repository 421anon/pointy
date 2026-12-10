{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (Value (..), eitherDecodeStrict', object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import Handlers.Settings (SettingsDocument (..), saveSettingsHandler, settingsHandler)
import Servant.Server (ServerError (..), runHandler)
import System.Environment (setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

main :: IO ()
main = withSystemTempDirectory "settings-standalone" $ \dir -> do
    let configPath = dir </> "config.json"
        settingsPath = dir </> "settings.json"
        repoUrl = "git@example.invalid:repo"
    setEnv "POINTY_CONFIG_PATH" configPath
    setEnv "POINTY_SETTINGS_PATH" settingsPath
    unsetEnv "POINTY_SETTINGS_COMMAND"
    setEnv "POINTY_TEST_KEY_SET" "secret"
    unsetEnv "POINTY_PROVIDER_OTHER_API_KEY"
    writeFile configPath configJson

    initial <- getSettings
    assertEqual "initial version is empty" (Just (String "")) (lookupField "version" initial)
    assertEqual "user-repo is the first form field" (Just (String "user-repo")) (formFieldKey 0 initial)
    statuses <- providerStatuses initial
    assertEqual "custom key set" (Just ("POINTY_TEST_KEY_SET", True)) (statusOf "neuralwatt" statuses)
    assertEqual "default key unset" (Just ("POINTY_PROVIDER_OTHER_API_KEY", False)) (statusOf "other" statuses)

    putResult <- putSettings (object ["version" .= ("" :: T.Text), "values" .= valuesWith repoUrl 11])
    assertRight "PUT with the current version" putResult
    firstBytes <- BS.readFile settingsPath
    assertBool "settings.json ends with a newline" (BS.isSuffixOf "\n" firstBytes)
    assertBool "settings.json is an object" (either (const False) isObject (eitherDecodeStrict' firstBytes))
    afterFirst <- getSettings
    assertEqual "GET returns the new SHA-256 version" (Just (String (sha256 firstBytes))) (lookupField "version" afterFirst)
    assertEqual "GET returns the new values" (Just (Number 11)) (lookupField "values" afterFirst >>= lookupField "search" >>= lookupField "limit")

    staleResult <- putSettings (object ["version" .= ("" :: T.Text), "values" .= valuesWith repoUrl 12])
    assertStatus "PUT with a stale version" 409 staleResult
    staleBytes <- BS.readFile settingsPath
    assertEqual "a stale PUT leaves settings.json unchanged" firstBytes staleBytes

    currentVersion <- getVersion
    putResult2 <- putSettings (object ["version" .= currentVersion, "values" .= valuesWith repoUrl 12])
    assertRight "PUT with the current version again" putResult2
    secondBytes <- BS.readFile settingsPath
    assertBool "the second PUT changes settings.json" (secondBytes /= firstBytes)
    afterSecond <- getSettings
    assertEqual "GET returns the second SHA-256 version" (Just (String (sha256 secondBytes))) (lookupField "version" afterSecond)
    assertEqual "GET returns the second values" (Just (Number 12)) (lookupField "values" afterSecond >>= lookupField "search" >>= lookupField "limit")
    finalStatuses <- providerStatuses afterSecond
    assertEqual "key status survives a save" (Just ("POINTY_TEST_KEY_SET", True)) (statusOf "neuralwatt" finalStatuses)
    assertEqual "default key status survives a save" (Just ("POINTY_PROVIDER_OTHER_API_KEY", False)) (statusOf "other" finalStatuses)
    putStrLn "settings-standalone: ok"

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

getVersion :: IO Value
getVersion = do
    value <- getSettings
    pure (fromMaybe Null (lookupField "version" value))

sha256 :: BS.ByteString -> T.Text
sha256 bytes = T.pack (show (hash bytes :: Digest SHA256))

isObject :: Value -> Bool
isObject (Object _) = True
isObject _ = False

lookupField :: T.Text -> Value -> Maybe Value
lookupField name (Object fields) = KeyMap.lookup (Key.fromText name) fields
lookupField _ _ = Nothing

formFieldKey :: Int -> Value -> Maybe Value
formFieldKey index value = case lookupField "form" value of
    Just (Array form) -> case drop index (toList form) of
        field : _ -> lookupField "key" field
        [] -> Nothing
    _ -> Nothing

providerStatuses :: Value -> IO [Value]
providerStatuses value = case lookupField "providerKeyStatus" value of
    Just (Array statuses) -> pure (toList statuses)
    _ -> fail "GET has no providerKeyStatus array"

statusOf :: T.Text -> [Value] -> Maybe (T.Text, Bool)
statusOf name statuses =
    listToMaybe $
        mapMaybe
            ( \status -> case (lookupField "name" status, lookupField "env" status, lookupField "set" status) of
                (Just (String statusName), Just (String env), Just (Bool set)) | statusName == name -> Just (env, set)
                _ -> Nothing
            )
            statuses

valuesWith :: T.Text -> Int -> Value
valuesWith repoUrl limit =
    object
        [ "user-repo" .= object ["url" .= repoUrl, "branch" .= ("main" :: T.Text)]
        , "providers"
            .= [ object
                    [ "name" .= ("neuralwatt" :: T.Text)
                    , "base-url" .= ("https://api.example.com/v1" :: T.Text)
                    , "api-key-env" .= ("POINTY_TEST_KEY_SET" :: T.Text)
                    ]
               , object
                    [ "name" .= ("other" :: T.Text)
                    , "base-url" .= ("https://other.example.com/v1" :: T.Text)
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
        ++ " \"providers\": ["
        ++ "{\"name\": \"neuralwatt\", \"base-url\": \"https://api.example.com/v1\", \"api-key-env\": \"POINTY_TEST_KEY_SET\"},"
        ++ "{\"name\": \"other\", \"base-url\": \"https://other.example.com/v1\"}],"
        ++ " \"models\": {\"coder\": {\"provider\": \"neuralwatt\", \"protocol\": \"openai-completions\", \"model\": \"m\"}}}"

