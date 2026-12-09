module ConfigForm exposing
    ( Field
    , Form
    , Kind(..)
    , Node(..)
    , Values
    , blank
    , child
    , decoder
    , encode
    , input
    , isOptional
    , providerNames
    , rows
    , section
    )

import Accessors exposing (Prism, Traversal, all, just, prism)
import Dict exposing (Dict)
import Dict.Accessors
import Json.Decode as Decode exposing (Decoder, Value)
import Json.Encode as Encode
import List.Accessors
import Maybe.Extra as Maybe


type alias Form =
    { fields : List Field
    , values : Values
    }


type alias Field =
    { key : String
    , doc : Maybe String
    , required : Bool
    , default : Maybe Value
    , kind : Kind
    }


type Kind
    = TextKind
    | ProviderKind
    | IntegerKind
    | NumberKind
    | BoolKind
    | EnumKind (List String)
    | ListKind
    | MapKind
    | SectionKind (List Field)
    | RowsKind (List Field)


type alias Values =
    Dict String Node


type Node
    = Input String
    | Section (Maybe Values)
    | Rows (List Values)


input : Prism pr Node String x y
input =
    prism ">Input" Input <|
        \node ->
            case node of
                Input text ->
                    Ok text

                _ ->
                    Err node


section : Prism pr Node (Maybe Values) x y
section =
    prism ">Section" Section <|
        \node ->
            case node of
                Section values ->
                    Ok values

                _ ->
                    Err node


rows : Prism pr Node (List Values) x y
rows =
    prism ">Rows" Rows <|
        \node ->
            case node of
                Rows values ->
                    Ok values

                _ ->
                    Err node


child : String -> Traversal Values Node x y
child key =
    Dict.Accessors.at key << just


providerNames : Values -> List String
providerNames values =
    (all (child "providers" << rows << List.Accessors.each << child "name" << input) values
        ++ List.concatMap providerNames (all (Dict.Accessors.each << section << just) values)
    )
        |> List.filter (not << String.isEmpty)


decoder : Decoder Form
decoder =
    Decode.map2 (\fields values -> Form fields (initValues fields values))
        (Decode.field "form" (Decode.list fieldDecoder))
        (Decode.field "values" Decode.value)


fieldDecoder : Decoder Field
fieldDecoder =
    Decode.map5 Field
        (Decode.field "key" Decode.string)
        (Decode.field "doc" (Decode.nullable Decode.string))
        (Decode.field "required" Decode.bool)
        (Decode.field "default" (Decode.nullable Decode.value))
        (Decode.field "kind" Decode.string |> Decode.andThen kindDecoder)


kindDecoder : String -> Decoder Kind
kindDecoder kind =
    let
        fields =
            Decode.field "fields" (Decode.list (Decode.lazy (\_ -> fieldDecoder)))
    in
    case kind of
        "text" ->
            Decode.succeed TextKind

        "provider" ->
            Decode.succeed ProviderKind

        "integer" ->
            Decode.succeed IntegerKind

        "number" ->
            Decode.succeed NumberKind

        "bool" ->
            Decode.succeed BoolKind

        "enum" ->
            Decode.map EnumKind (Decode.field "values" (Decode.list Decode.string))

        "list" ->
            Decode.succeed ListKind

        "map" ->
            Decode.succeed MapKind

        "section" ->
            Decode.map SectionKind fields

        "rows" ->
            Decode.map RowsKind fields

        _ ->
            Decode.fail ("Unknown field kind: " ++ kind)


blank : List Field -> Values
blank fields =
    initValues fields (Encode.object [])


initValues : List Field -> Value -> Values
initValues fields json =
    fields
        |> List.map (\field -> ( field.key, initNode field (decodeMaybe (Decode.field field.key Decode.value) json |> Maybe.orElse field.default) ))
        |> Dict.fromList


initNode : Field -> Maybe Value -> Node
initNode field value =
    case field.kind of
        SectionKind fields ->
            Section (Maybe.map (initValues fields) value)

        RowsKind fields ->
            value
                |> Maybe.andThen (decodeMaybe (Decode.list Decode.value))
                |> Maybe.unwrap [] (List.map (initValues fields))
                |> Rows

        kind ->
            value
                |> Maybe.andThen (decodeMaybe (inputDecoder kind))
                |> Maybe.withDefault ""
                |> Input


inputDecoder : Kind -> Decoder String
inputDecoder kind =
    case kind of
        ListKind ->
            Decode.map (String.join "\n") (Decode.list Decode.string)

        MapKind ->
            Decode.map (List.map (\( key, value ) -> key ++ " = " ++ value) >> String.join "\n") (Decode.keyValuePairs Decode.string)

        _ ->
            Decode.oneOf [ Decode.string, Decode.map (Encode.encode 0) Decode.value ]


decodeMaybe : Decoder a -> Value -> Maybe a
decodeMaybe valueDecoder =
    Decode.decodeValue valueDecoder >> Result.toMaybe


isOptional : Field -> Bool
isOptional field =
    not field.required && Maybe.isNothing field.default


encode : Form -> Value
encode form =
    encodeValues form.fields form.values


encodeValues : List Field -> Values -> Value
encodeValues fields values =
    fields
        |> List.filterMap (\field -> Dict.get field.key values |> Maybe.andThen (encodeNode field) |> Maybe.map (Tuple.pair field.key))
        |> Encode.object


encodeNode : Field -> Node -> Maybe Value
encodeNode field node =
    case ( field.kind, node ) of
        ( SectionKind fields, Section values ) ->
            Maybe.map (encodeValues fields) values

        ( RowsKind fields, Rows values ) ->
            Just (Encode.list (encodeValues fields) values)

        ( kind, Input text ) ->
            if isOptional field && String.isEmpty (String.trim text) then
                Nothing

            else
                Just (encodeInput kind text)

        _ ->
            Nothing


encodeInput : Kind -> String -> Value
encodeInput kind text =
    case kind of
        IntegerKind ->
            encodeNumber String.toInt Encode.int text

        NumberKind ->
            encodeNumber String.toFloat Encode.float text

        BoolKind ->
            Encode.bool (text == "true")

        ListKind ->
            Encode.list Encode.string (inputLines text)

        MapKind ->
            Encode.object (List.map mapEntry (inputLines text))

        _ ->
            Encode.string text


encodeNumber : (String -> Maybe number) -> (number -> Value) -> String -> Value
encodeNumber parse encodeWith =
    String.trim >> (\trimmed -> parse trimmed |> Maybe.unwrap (Encode.string trimmed) encodeWith)


inputLines : String -> List String
inputLines =
    String.lines >> List.map String.trim >> List.filter (not << String.isEmpty)


mapEntry : String -> ( String, Value )
mapEntry line =
    case String.split "=" line of
        key :: value ->
            ( String.trim key, Encode.string (String.trim (String.join "=" value)) )

        [] ->
            ( line, Encode.string "" )
