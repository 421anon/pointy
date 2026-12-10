module View.Settings exposing (viewSettingsDialog)

import Accessors exposing (get, has, just)
import Actions
import Api.ApiData as ApiData
import ConfigForm exposing (Field, Kind(..), Node(..), Values)
import Dict
import Extra.Accessors exposing (A_Traversal, into)
import Extra.Http as Http
import Flow exposing (Flow)
import Html exposing (Html)
import Html.Attributes exposing (attribute, checked, class, classList, disabled, id, placeholder, rows, selected, spellcheck, step, title, type_, value)
import Html.Events as Events
import Html.Extra as Html
import Json.Decode as Decode
import Json.Encode as Encode
import List.Accessors
import List.Extra as List
import Maybe.Extra as Maybe
import Model.Core exposing (LoadedSettings, Model, ProviderKeyStatus, SettingsPanel)
import Model.Lenses exposing (settingsPanel, settingsValues)
import String.Extra as String
import View.Icons exposing (icon)


type alias Entry =
    { names : List String
    , optic : A_Traversal Model Node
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
        [ Html.div [ class "settings-cards" ] (viewCards providers settings.providerKeyStatus settings.form.fields settings.form.values)
        , Html.div [ class "settings-actions" ]
            [ viewError panel.error
            , viewConflict panel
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


viewConflict : SettingsPanel -> Html (Flow Model ())
viewConflict panel =
    Html.viewIf panel.conflict
        (Html.div [ class "settings-conflict" ]
            [ Html.span [ class "settings-hint" ] [ Html.text "Reloading discards your edits." ]
            , Html.button
                [ class "btn"
                , type_ "button"
                , Events.onClick Actions.reloadSettings
                ]
                [ Html.text "Reload settings" ]
            ]
        )


entries : List String -> A_Traversal Model Values -> List Field -> Values -> List Entry
entries names base fields current =
    List.filterMap
        (\field -> Dict.get field.key current |> Maybe.map (Entry (names ++ [ field.key ]) (into base (ConfigForm.child field.key)) field))
        fields


isSection : Entry -> Bool
isSection =
    .node >> has ConfigForm.input >> not


viewCards : List String -> List ProviderKeyStatus -> List Field -> Values -> List (Html (Flow Model ()))
viewCards providers statuses fields current =
    let
        ( sections, inputs ) =
            entries [] settingsValues fields current
                |> List.concatMap
                    (\entry ->
                        case ( entry.field.kind, entry.node ) of
                            ( SectionKind sectionFields, Section (Just values) ) ->
                                if ConfigForm.isOptional entry.field || entry.field.doc /= Nothing then
                                    [ entry ]

                                else
                                    entries entry.names (into entry.optic (ConfigForm.section << just)) sectionFields values

                            _ ->
                                [ entry ]
                    )
                |> List.partition isSection
    in
    Html.viewIf (not (List.isEmpty inputs)) (viewDetails 0 "General" Nothing [] [ viewGrid providers inputs ])
        :: List.map (viewSection providers statuses 0) sections


viewChildren : List String -> List ProviderKeyStatus -> Int -> List Entry -> List (Html (Flow Model ()))
viewChildren providers statuses depth children =
    let
        ( sections, inputs ) =
            List.partition isSection children
    in
    viewGrid providers inputs :: List.map (viewSection providers statuses depth) sections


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
            (Html.span [ class "settings-title" ]
                [ Html.span [ class "settings-heading" ] [ Html.text heading ]
                , Html.viewMaybe (Html.span [ class "settings-hint" ] << List.singleton << Html.text) doc
                ]
                :: extras
            )
        , Html.div [ class "settings-body" ] body
        ]


viewSection : List String -> List ProviderKeyStatus -> Int -> Entry -> Html (Flow Model ())
viewSection providers statuses depth entry =
    case ( entry.field.kind, entry.node ) of
        ( SectionKind fields, Section values ) ->
            viewDetails depth
                (humanize entry.field.key)
                entry.field.doc
                (if ConfigForm.isOptional entry.field then
                    [ Html.input
                        [ type_ "checkbox"
                        , class "settings-switch"
                        , checked (values /= Nothing)
                        , title "Enabled"
                        , Events.onCheck
                            (\enabled ->
                                Flow.setAll (into entry.optic ConfigForm.section)
                                    (if enabled then
                                        Just (ConfigForm.blank fields)

                                     else
                                        Nothing
                                    )
                            )
                        ]
                        []
                    ]

                 else
                    []
                )
                (Maybe.unwrap [] (viewChildren providers statuses (depth + 1) << entries entry.names (into entry.optic (ConfigForm.section << just)) fields) values)

        ( RowsKind fields, Rows rowValues ) ->
            viewDetails depth
                (humanize entry.field.key)
                entry.field.doc
                [ Html.span [ class "settings-badge" ] [ Html.text (String.fromInt (List.length rowValues)) ] ]
                (List.indexedMap
                    (\index row ->
                        Html.div [ class "settings-row" ]
                            [ Html.div [ class "settings-row-body" ]
                                [ viewGrid providers (entries entry.names (into entry.optic (ConfigForm.rows << List.Accessors.at index)) fields row)
                                , Html.viewIf (entry.names == [ "providers" ]) (viewProviderKey statuses row)
                                ]
                            , Html.button
                                [ class "icon-btn settings-remove"
                                , type_ "button"
                                , title "Remove"
                                , attribute "aria-label" "Remove"
                                , Events.onClick (Flow.over (into entry.optic ConfigForm.rows) (List.removeAt index))
                                ]
                                [ icon False "delete" ]
                            ]
                    )
                    rowValues
                    ++ [ Html.button
                            [ class "btn settings-add"
                            , type_ "button"
                            , Events.onClick (Flow.over (into entry.optic ConfigForm.rows) (\current -> current ++ [ ConfigForm.blank fields ]))
                            ]
                            [ icon False "add", Html.text "Add" ]
                       ]
                )

        _ ->
            Html.nothing


viewProviderKey : List ProviderKeyStatus -> Values -> Html msg
viewProviderKey statuses row =
    Dict.get "name" row
        |> Maybe.andThen
            (\node ->
                case node of
                    Input name ->
                        Just (String.trim name)

                    _ ->
                        Nothing
            )
        |> Maybe.andThen (\name -> List.find (\status -> status.name == name) statuses)
        |> Html.viewMaybe
            (\status ->
                Html.div
                    [ classList [ ( "settings-provider-key", True ), ( "is-set", status.set ) ] ]
                    [ Html.span [ class "settings-label" ] [ Html.text "API key" ]
                    , Html.code [ class "settings-key-env" ] [ Html.text status.env ]
                    , Html.span [ class "settings-key-state" ]
                        [ Html.text
                            (if status.set then
                                "set"

                             else
                                "not set"
                            )
                        ]
                    ]
            )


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
                , viewInput providers entry.field input (Flow.setAll entry.optic << Input)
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
            Just (String.join " " (Maybe.toList field.doc ++ [ note ]))
    in
    case field.kind of
        ListKind ->
            withNote "One per line."

        MapKind ->
            withNote "One key = value per line."

        _ ->
            field.doc


humanize : String -> String
humanize =
    String.toList
        >> List.concatMap
            (\character ->
                if character == '-' then
                    [ ' ' ]

                else if Char.isUpper character then
                    [ ' ', Char.toLower character ]

                else
                    [ character ]
            )
        >> String.fromList
        >> String.words
        >> List.map
            (\word ->
                if List.member word [ "url", "api" ] then
                    String.toUpper word

                else
                    word
            )
        >> String.join " "
        >> String.toSentenceCase
