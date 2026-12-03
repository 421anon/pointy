{-# LANGUAGE OverloadedStrings #-}

module StepConfigCompat (
    normalizeStepConfigBytes,
    normalizeStepConfigValue,
    discoverTemplatesObject,
) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Vector as V

normalizeStepConfigBytes :: ByteString -> Either String LBS.ByteString
normalizeStepConfigBytes raw = do
    val <- eitherDecodeStrict' raw
    pure (encode (normalizeStepConfigValue val))

normalizeStepConfigValue :: Value -> Value
normalizeStepConfigValue val@(Object root)
    | KM.member "version" root = val
    | Just (Object templates) <- KM.lookup "templates" root =
        object
            [ "version" .= (4 :: Int)
            , "templates" .= Object (KM.map convertTemplate templates)
            ]
    | otherwise =
        object
            [ "version" .= (4 :: Int)
            , "templates" .= Object (KM.map convertTemplate root)
            ]
normalizeStepConfigValue val = val

discoverTemplatesObject :: Value -> Either String (KM.KeyMap Value)
discoverTemplatesObject val = case normalizeStepConfigValue val of
    Object root -> case KM.lookup "templates" root of
        Just (Object templates) -> Right templates
        _ -> Left "stepConfig has no `templates` object"
    _ -> Left "stepConfig is not a JSON object"

convertTemplate :: Value -> Value
convertTemplate val@(Object tpl)
    | KM.member "kind" tpl = val
    | Just (Object ty) <- KM.lookup "type" tpl =
        let baseFields =
                [ "sortKey" .= fromMaybe Null (KM.lookup "sortKey" tpl)
                , "displayName" .= fromMaybe Null (KM.lookup "displayName" tpl)
                , "description" .= fromMaybe Null (KM.lookup "description" tpl)
                , "icon" .= fromMaybe Null (KM.lookup "icon" tpl)
                ]
            kindFields = case (KM.lookup "derivation" ty, KM.lookup "fileUpload" ty, KM.lookup "download" ty) of
                (Just (Object drv), _, _) ->
                    let argsObj = case KM.lookup "args" drv of
                            Just (Object m) -> m
                            _ -> KM.empty
                        withSrc = case KM.lookup "withSrcFiles" drv of
                            Just (Bool b) -> b
                            _ -> False
                     in [ "kind" .= ("derivation" :: Text)
                        , "withSrcFiles" .= withSrc
                        , "fields" .= Array (V.fromList (map (uncurry convertField) (KM.toList argsObj)))
                        ]
                (_, Just (Object up), _) ->
                    [ "kind" .= ("upload" :: Text)
                    , "accepts" .= fromMaybe Null (KM.lookup "allowedExtensions" up)
                    , "fields" .= Array V.empty
                    ]
                (_, _, Just _) ->
                    [ "kind" .= ("download" :: Text)
                    , "fields" .= Array (V.fromList downloadFields)
                    ]
                _ ->
                    [ "kind" .= ("derivation" :: Text)
                    , "withSrcFiles" .= False
                    , "fields" .= Array V.empty
                    ]
         in object (baseFields ++ kindFields)
    | otherwise = val
convertTemplate val = val

downloadFields :: [Value]
downloadFields =
    [ object
        [ "name" .= ("url" :: Text)
        , "label" .= ("URL" :: Text)
        , "help" .= ("URL to download." :: Text)
        , "readOnly" .= False
        , "required" .= True
        , "default" .= Null
        , "widget" .= object ["kind" .= ("text" :: Text)]
        , "shape" .= object ["kind" .= ("text" :: Text)]
        ]
    , object
        [ "name" .= ("downloadedAt" :: Text)
        , "label" .= ("Downloaded at" :: Text)
        , "help" .= ("UTC timestamp when the URL was downloaded" :: Text)
        , "path" .= (["downloaded", "downloadedAt"] :: [Text])
        , "readOnly" .= True
        , "required" .= False
        , "default" .= Null
        , "widget" .= object ["kind" .= ("datetime" :: Text)]
        , "shape" .= object ["kind" .= ("text" :: Text)]
        ]
    ]

convertField :: KM.Key -> Value -> Value
convertField argKey (Object arg) =
    let (widgetVal, shapeVal) = convertType (fromMaybe Null (KM.lookup "type" arg))
     in object
            [ "name" .= AK.toText argKey
            , "label" .= fromMaybe Null (KM.lookup "displayName" arg)
            , "help" .= fromMaybe (String "") (KM.lookup "description" arg)
            , "readOnly" .= False
            , "required" .= False
            , "default" .= Null
            , "widget" .= widgetVal
            , "shape" .= shapeVal
            ]
convertField argKey _ =
    object
        [ "name" .= AK.toText argKey
        , "label" .= Null
        , "help" .= ("" :: Text)
        , "readOnly" .= False
        , "required" .= False
        , "default" .= Null
        , "widget" .= object ["kind" .= ("text" :: Text)]
        , "shape" .= object ["kind" .= ("text" :: Text)]
        ]

convertType :: Value -> (Value, Value)
convertType (Object ty)
    | Just (Object str) <- KM.lookup "string" ty =
        (stringWidget str, object ["kind" .= ("text" :: Text)])
    | Just _ <- KM.lookup "int" ty =
        (object ["kind" .= ("number" :: Text)], object ["kind" .= ("int" :: Text)])
    | Just _ <- KM.lookup "bool" ty =
        (object ["kind" .= ("checkbox" :: Text)], object ["kind" .= ("bool" :: Text)])
    | Just (Array vals) <- KM.lookup "enum" ty =
        let labels = case KM.lookup "enumDisplayNames" ty of
                Just (Object m) -> m
                _ -> KM.empty
            opts =
                V.fromList
                    [ object
                        [ "value" .= v
                        , "label" .= fromMaybe Null (KM.lookup (AK.fromText v) labels)
                        ]
                    | String v <- V.toList vals
                    ]
         in (object ["kind" .= ("select" :: Text)], object ["kind" .= ("choice" :: Text), "options" .= Array opts])
    | Just (Object st) <- KM.lookup "step" ty =
        (object ["kind" .= ("step" :: Text)], artifactShape st)
    | Just elemTy <- KM.lookup "list" ty =
        convertList elemTy
    | Just (Object recObj) <- KM.lookup "record" ty =
        let fieldsObj = case KM.lookup "fields" recObj of
                Just (Object m) -> m
                _ -> KM.empty
            fieldsArr = V.fromList (map (uncurry convertField) (KM.toList fieldsObj))
         in (object ["kind" .= ("record" :: Text)], object ["kind" .= ("record" :: Text), "fields" .= Array fieldsArr])
convertType _ =
    (object ["kind" .= ("text" :: Text)], object ["kind" .= ("text" :: Text)])

convertList :: Value -> (Value, Value)
convertList elemTy@(Object ty)
    | Just (Object st) <- KM.lookup "step" ty =
        ( object ["kind" .= ("steps" :: Text)]
        , object
            [ "kind" .= ("list" :: Text)
            , "element" .= object ["widget" .= object ["kind" .= ("step" :: Text)], "shape" .= artifactShape st]
            ]
        )
    | Just (Object str) <- KM.lookup "string" ty
    , isPlainTextDisplay (KM.lookup "display" str) =
        let elemWidget = object ["kind" .= ("text" :: Text), "hook" .= fromMaybe Null (KM.lookup "autocomplete" str)]
            elemShape = object ["kind" .= ("text" :: Text)]
         in ( object ["kind" .= ("tokens" :: Text)]
            , object ["kind" .= ("list" :: Text), "element" .= object ["widget" .= elemWidget, "shape" .= elemShape]]
            )
    | otherwise =
        let (elemWidget, elemShape) = convertType elemTy
         in ( object ["kind" .= ("list" :: Text)]
            , object ["kind" .= ("list" :: Text), "element" .= object ["widget" .= elemWidget, "shape" .= elemShape]]
            )
convertList elemTy =
    let (elemWidget, elemShape) = convertType elemTy
     in ( object ["kind" .= ("list" :: Text)]
        , object ["kind" .= ("list" :: Text), "element" .= object ["widget" .= elemWidget, "shape" .= elemShape]]
        )

isPlainTextDisplay :: Maybe Value -> Bool
isPlainTextDisplay (Just (Object d)) =
    not (KM.member "code" d || KM.member "textarea" d || KM.member "command" d)
isPlainTextDisplay _ = True

artifactShape :: KM.KeyMap Value -> Value
artifactShape st =
    object
        [ "kind" .= ("artifact" :: Text)
        , "accepts" .= fromMaybe Null (KM.lookup "allowedTypes" st)
        , "create" .= case KM.lookup "quickCreate" st of
            Just (Bool b) -> b
            _ -> False
        ]

stringWidget :: KM.KeyMap Value -> Value
stringWidget str = case KM.lookup "display" str of
    Just (Object d)
        | Just (Object codeObj) <- KM.lookup "code" d ->
            object ["kind" .= ("code" :: Text), "language" .= fromMaybe (String "text") (KM.lookup "language" codeObj)]
        | KM.member "textarea" d ->
            object ["kind" .= ("textarea" :: Text)]
        | Just prefix <- KM.lookup "command" d ->
            object ["kind" .= ("command" :: Text), "prefix" .= prefix]
    _ ->
        object ["kind" .= ("text" :: Text), "hook" .= fromMaybe Null (KM.lookup "autocomplete" str)]
