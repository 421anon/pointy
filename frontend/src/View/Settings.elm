module View.Settings exposing (viewSettingsDialog)

import Accessors exposing (get)
import Actions
import Api.ApiData as ApiData
import ConfigForm exposing (Field, Kind(..), Node(..), PathStep(..), Values)
import Dict
import Extra.Http as Http
import Flow exposing (Flow)
import Html exposing (Html)
import Html.Attributes exposing (attribute, checked, class, classList, disabled, id, placeholder, rows, selected, spellcheck, step, title, type_, value)
import Html.Events as Events
import Html.Extra as Html
import Json.Decode as Decode
import Json.Encode as Encode
import Model.Core exposing (LoadedSettings, Model, SettingsPanel)
import Model.Lenses exposing (settingsPanel)
import View.Icons exposing (icon)


type alias Entry =
    { names : List String
    , path : List PathStep
    , field : Field
    , node : Node
    }


viewSettingsDialog : Model -> Html (Flow Model ())
viewSettingsDialog model =
    let
        panel =
            get settingsPanel model
    in
    Html.node "dialog"
        [ id Actions.settingsDialogId
        , class "dialog settings-dialog"
        , Events.on "click" (Decode.at [ "target", "id" ] Decode.string |> Decode.andThen closeOnBackdrop)
        ]
        [ Html.div [ class "dialog-content settings-content" ]
            [ Html.div [ class "settings-header" ]
                [ Html.span [ class "dialog-title" ] [ Html.text "Settings" ]
                , Html.button
                    [ class "icon-btn"
                    , type_ "button"
                    , title "Close"
                    , Events.onClick (Actions.closeDialog Actions.settingsDialogId)
                    ]
                    [ icon True "close" ]
                ]
            , ApiData.foldVisible Html.nothing
                (always (Html.p [ class "settings-hint" ] [ Html.text "Loading settings..." ]))
                (viewForm panel)
                (Http.errorMessage >> Just >> viewError)
                panel.loaded
            ]
        ]


closeOnBackdrop : String -> Decode.Decoder (Flow Model ())
closeOnBackdrop targetId =
    if targetId == Actions.settingsDialogId then
        Decode.succeed (Actions.closeDialog Actions.settingsDialogId)

    else
        Decode.fail "Click inside the dialog"


viewForm : SettingsPanel -> LoadedSettings -> Html (Flow Model ())
viewForm panel settings =
    let
        changed =
            Encode.encode 0 (ConfigForm.encode settings.form) /= Encode.encode 0 (ConfigForm.encode settings.original)

        providers =
            ConfigForm.providerNames settings.form.values
    in
    Html.div [ class "settings-form" ]
        [ Html.div [ class "settings-cards" ] (viewCards providers settings.form.fields settings.form.values)
        , Html.div [ class "settings-actions" ]
            [ viewError panel.error
            , Html.div [ class "settings-actions-row" ]
                [ Html.span [ class "settings-hint" ]
                    [ Html.text
                        (if panel.saving then
                            "Saving and applying..."

                         else if changed then
                            "Unsaved changes"

                         else
                            "No changes"
                        )
                    ]
                , Html.button
                    [ class "btn settings-save"
                    , type_ "button"
                    , disabled (not changed || panel.saving)
                    , Events.onClick (Actions.saveSettings settings)
                    ]
                    [ Html.text "Save" ]
                ]
            ]
        ]


viewError : Maybe String -> Html msg
viewError =
    Html.viewMaybe (\message -> Html.pre [ class "settings-error" ] [ Html.text message ])


entries : List String -> List PathStep -> List Field -> Values -> List Entry
entries names path fields current =
    List.filterMap
        (\field -> Dict.get field.key current |> Maybe.map (Entry (names ++ [ field.key ]) (path ++ [ Key field.key ]) field))
        fields


isSection : Entry -> Bool
isSection entry =
    case entry.field.kind of
        TableKind _ ->
            True

        TablesKind _ ->
            True

        _ ->
            False


viewCards : List String -> List Field -> Values -> List (Html (Flow Model ()))
viewCards providers fields current =
    let
        ( sections, inputs ) =
            entries [] [] fields current
                |> List.concatMap
                    (\entry ->
                        case ( entry.field.kind, entry.node ) of
                            ( TableKind tableFields, Table (Just table) ) ->
                                if ConfigForm.isOptional entry.field || entry.field.doc /= Nothing then
                                    [ entry ]

                                else
                                    entries entry.names entry.path tableFields table

                            _ ->
                                [ entry ]
                    )
                |> List.partition isSection
    in
    Html.viewIf (not (List.isEmpty inputs)) (viewDetails 0 "General" Nothing [] [ viewGrid providers inputs ])
        :: List.map (viewSection providers 0) sections


viewChildren : List String -> Int -> List Entry -> List (Html (Flow Model ()))
viewChildren providers depth children =
    let
        ( sections, inputs ) =
            List.partition isSection children
    in
    viewGrid providers inputs :: List.map (viewSection providers depth) sections


viewDetails : Int -> String -> Maybe String -> List (Html msg) -> List (Html msg) -> Html msg
viewDetails depth heading doc extras body =
    Html.details
        (classList [ ( "settings-card", depth == 0 ), ( "settings-subsection", depth > 0 ) ]
            :: (if depth < 2 then
                    [ attribute "open" "" ]

                else
                    []
               )
        )
        [ Html.summary []
            (Html.span [ class "settings-heading" ] [ Html.text heading ]
                :: Html.viewMaybe (Html.span [ class "settings-hint" ] << List.singleton << Html.text) doc
                :: extras
            )
        , Html.div [ class "settings-body" ] body
        ]


viewSection : List String -> Int -> Entry -> Html (Flow Model ())
viewSection providers depth entry =
    case ( entry.field.kind, entry.node ) of
        ( TableKind fields, Table table ) ->
            viewDetails depth
                (humanize entry.field.key)
                entry.field.doc
                (if ConfigForm.isOptional entry.field then
                    [ Html.input
                        [ type_ "checkbox"
                        , class "settings-switch"
                        , checked (table /= Nothing)
                        , title "Enabled"
                        , Events.onCheck (Actions.editSettings entry.path << ConfigForm.toggleTable fields)
                        ]
                        []
                    ]

                 else
                    []
                )
                (Maybe.withDefault [] (Maybe.map (viewChildren providers (depth + 1) << entries entry.names entry.path fields) table))

        ( TablesKind fields, Tables rows ) ->
            viewDetails depth
                (humanize entry.field.key)
                entry.field.doc
                [ Html.span [ class "settings-badge" ] [ Html.text (String.fromInt (List.length rows)) ] ]
                (List.indexedMap
                    (\index row ->
                        Html.div [ class "settings-row" ]
                            [ viewGrid providers (entries entry.names (entry.path ++ [ Index index ]) fields row)
                            , Html.button
                                [ class "icon-btn"
                                , type_ "button"
                                , title "Remove"
                                , Events.onClick (Actions.editSettings entry.path (ConfigForm.removeEntry index))
                                ]
                                [ icon True "close" ]
                            ]
                    )
                    rows
                    ++ [ Html.button
                            [ class "btn settings-add"
                            , type_ "button"
                            , Events.onClick (Actions.editSettings entry.path (ConfigForm.addEntry fields))
                            ]
                            [ Html.text "Add" ]
                       ]
                )

        _ ->
            Html.nothing


viewGrid : List String -> List Entry -> Html (Flow Model ())
viewGrid providers =
    Html.div [ class "settings-grid" ] << List.map (viewField providers)


viewField : List String -> Entry -> Html (Flow Model ())
viewField providers entry =
    case entry.node of
        Input input ->
            Html.label
                [ class "settings-field"
                , classList [ ( "settings-field-wide", isMultiline entry.field.kind ) ]
                , title (String.join "." entry.names)
                ]
                [ Html.span [ class "settings-label" ] [ Html.text (humanize entry.field.key) ]
                , viewInput providers entry.field input (Actions.editSettings entry.path << always << Input)
                , Html.viewMaybe (Html.span [ class "settings-hint" ] << List.singleton << Html.text) (inputDoc entry.field)
                ]

        _ ->
            Html.nothing


viewInput : List String -> Field -> String -> (String -> Flow Model ()) -> Html (Flow Model ())
viewInput providers field input set =
    let
        unset label =
            if ConfigForm.isOptional field then
                [ ( "", label ) ]

            else if String.isEmpty input then
                [ ( "", "Choose..." ) ]

            else
                []

        textInput attributes =
            Html.input
                (attributes
                    ++ [ class "form-input"
                       , spellcheck False
                       , value input
                       , placeholder
                            (if ConfigForm.isOptional field then
                                "Not set"

                             else
                                ""
                            )
                       , Events.onInput set
                       ]
                )
                []

        select choices =
            Html.select [ class "form-input", Events.onInput set ]
                (List.map (\( choice, label ) -> Html.option [ value choice, selected (choice == input) ] [ Html.text label ]) choices)
    in
    case field.kind of
        BoolKind ->
            select (unset "Default" ++ [ ( "true", "Yes" ), ( "false", "No" ) ])

        EnumKind choices ->
            select (unset "Not set" ++ List.map (\choice -> ( choice, choice )) choices)

        ProviderKind ->
            select
                (unset "Not set"
                    ++ List.map (\name -> ( name, name )) providers
                    ++ (if String.isEmpty input || List.member input providers then
                            []

                        else
                            [ ( input, input ++ " (not in providers)" ) ]
                       )
                )

        IntegerKind ->
            textInput [ type_ "number", step "1" ]

        NumberKind ->
            textInput [ attribute "inputmode" "decimal" ]

        TextKind ->
            textInput []

        _ ->
            Html.textarea [ class "form-input settings-textarea", spellcheck False, rows (max 2 (List.length (String.lines input))), value input, Events.onInput set ] []


isMultiline : Kind -> Bool
isMultiline kind =
    case kind of
        ListKind ->
            True

        MapKind ->
            True

        _ ->
            False


inputDoc : Field -> Maybe String
inputDoc field =
    let
        withNote note =
            Just (String.join " " (List.filterMap identity [ field.doc, Just note ]))
    in
    case field.kind of
        ListKind ->
            withNote "One per line."

        MapKind ->
            withNote "One key = value per line."

        _ ->
            field.doc


humanize : String -> String
humanize key =
    case
        String.foldr
            (\character ( word, words ) ->
                if character == '-' then
                    ( "", word :: words )

                else if Char.isUpper character then
                    ( "", String.cons character word :: words )

                else
                    ( String.cons character word, words )
            )
            ( "", [] )
            key
            |> (\( word, words ) -> word :: words)
            |> List.filter (not << String.isEmpty)
            |> List.map
                (\word ->
                    if List.member (String.toLower word) [ "url", "api" ] then
                        String.toUpper word

                    else
                        String.toLower word
                )
            |> String.join " "
            |> String.uncons
    of
        Just ( first, rest ) ->
            String.cons (Char.toUpper first) rest

        Nothing ->
            key
