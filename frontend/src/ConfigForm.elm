module ConfigForm exposing
    ( Field
    , Form
    , Kind(..)
    , Node(..)
    , PathStep(..)
    , Values
    , addEntry
    , decoder
    , encode
    , isOptional
    , providerNames
    , removeEntry
    , toggleTable
    , update
    )

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder, Value)
import Json.Encode as Encode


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
    | TableKind (List Field)
    | TablesKind (List Field)


type alias Values =
    Dict String Node


type Node
    = Input String
    | Table (Maybe Values)
    | Tables (List Values)


type PathStep
    = Key String
    | Index Int


decoder : Decoder Form
decoder =
    Decode.map2 init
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

        "table" ->
            Decode.map TableKind (Decode.field "fields" (Decode.list (Decode.lazy (\_ -> fieldDecoder))))

        "tables" ->
            Decode.map TablesKind (Decode.field "fields" (Decode.list (Decode.lazy (\_ -> fieldDecoder))))

        _ ->
            Decode.fail ("Unknown field kind: " ++ kind)


init : List Field -> Value -> Form
init fields values =
    { fields = fields, values = initValues fields values }


initValues : List Field -> Value -> Values
initValues fields json =
    fields
        |> List.map (\field -> ( field.key, initNode field (fieldValue field json) ))
        |> Dict.fromList


fieldValue : Field -> Value -> Maybe Value
fieldValue field json =
    case Decode.decodeValue (Decode.field field.key Decode.value) json of
        Ok value ->
            Just value

        Err _ ->
            field.default


initNode : Field -> Maybe Value -> Node
initNode field value =
    case field.kind of
        TableKind fields ->
            Table (Maybe.map (initValues fields) value)

        TablesKind fields ->
            value
                |> Maybe.andThen (decodeMaybe (Decode.list Decode.value))
                |> Maybe.withDefault []
                |> List.map (initValues fields)
                |> Tables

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
    not field.required && field.default == Nothing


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
        ( TableKind fields, Table table ) ->
            Maybe.map (encodeValues fields) table

        ( TablesKind fields, Tables entries ) ->
            Just (Encode.list (encodeValues fields) entries)

        ( kind, Input input ) ->
            if isOptional field && String.isEmpty (String.trim input) then
                Nothing

            else
                Just (encodeInput kind input)

        _ ->
            Nothing


encodeInput : Kind -> String -> Value
encodeInput kind input =
    case kind of
        IntegerKind ->
            encodeNumber String.toInt Encode.int input

        NumberKind ->
            encodeNumber String.toFloat Encode.float input

        BoolKind ->
            Encode.bool (input == "true")

        ListKind ->
            Encode.list Encode.string (inputLines input)

        MapKind ->
            Encode.object (List.map mapEntry (inputLines input))

        _ ->
            Encode.string input


encodeNumber : (String -> Maybe number) -> (number -> Value) -> String -> Value
encodeNumber parse encodeWith input =
    let
        trimmed =
            String.trim input
    in
    parse trimmed |> Maybe.map encodeWith |> Maybe.withDefault (Encode.string trimmed)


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


update : List PathStep -> (Node -> Node) -> Values -> Values
update path change values =
    case path of
        (Key key) :: rest ->
            Dict.update key (Maybe.map (updateNode rest change)) values

        _ ->
            values


updateNode : List PathStep -> (Node -> Node) -> Node -> Node
updateNode path change node =
    case ( path, node ) of
        ( [], _ ) ->
            change node

        ( (Index index) :: rest, Tables entries ) ->
            Tables
                (List.indexedMap
                    (\entryIndex entry ->
                        if entryIndex == index then
                            update rest change entry

                        else
                            entry
                    )
                    entries
                )

        ( _, Table (Just values) ) ->
            Table (Just (update path change values))

        _ ->
            node


toggleTable : List Field -> Bool -> Node -> Node
toggleTable fields enabled _ =
    if enabled then
        Table (Just (initValues fields (Encode.object [])))

    else
        Table Nothing


addEntry : List Field -> Node -> Node
addEntry fields node =
    case node of
        Tables entries ->
            Tables (entries ++ [ initValues fields (Encode.object []) ])

        _ ->
            node


removeEntry : Int -> Node -> Node
removeEntry index node =
    case node of
        Tables entries ->
            Tables (List.take index entries ++ List.drop (index + 1) entries)

        _ ->
            node


providerNames : Values -> List String
providerNames =
    Dict.toList
        >> List.concatMap
            (\( key, node ) ->
                case node of
                    Tables entries ->
                        if key == "providers" then
                            List.filterMap
                                (\entry ->
                                    case Dict.get "name" entry of
                                        Just (Input name) ->
                                            if String.isEmpty name then
                                                Nothing

                                            else
                                                Just name

                                        _ ->
                                            Nothing
                                )
                                entries

                        else
                            []

                    Table (Just values) ->
                        providerNames values

                    _ ->
                        []
            )
