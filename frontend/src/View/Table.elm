module View.Table exposing (ListingRow, actionsPopoverId, hasBrowsableOutput, stepFormReadOnly, viewAddOrEditRecordForm, viewIconButtonWithTooltip, viewIngestProgress, viewListing, viewProjectExtraFormFields, viewRecordActionsPopover, viewRowActions, viewRunButton, viewStepExtraFormFields, viewStepNoteField, viewStepRecordActions, viewStepRecordStatus, viewStepRecordStatusPopover, viewStopButton, viewStoppingIndicator, viewUploadProgress)

import Accessors exposing (has, just, key, lens, set, try)
import Actions
import Ansi.Log as AnsiLog
import Api.ApiData as ApiData exposing (ApiData(..))
import Browser.Dom as Dom
import Components.Combobox as Combobox
import Components.Markdown as Markdown
import Components.Select as Select
import Dict exposing (Dict)
import Extra.Accessors exposing (A_Traversal, by, remkT, where_)
import Extra.Decode as Decode
import Extra.Http as Http
import Extra.Filesize as Filesize
import Flow exposing (Flow)
import FormInputs
import Html exposing (Html)
import Html.Attributes exposing (..)
import Html.Events as Events
import Html.Extra as Html
import Html.Keyed
import Html.Lazy
import Ingest
import Iso8601
import Json.Decode as Decode
import Json.Decode.Extra as Decode
import Keyboard
import Lib.StringColor exposing (stringToColor)
import List.Extra as List
import Maybe.Extra as Maybe
import Model.Core as Model exposing (AddMode(..), BaseRecord, Build(..), ChildLink, ListingSort(..), Model, ProjectRecord, Stage(..), Status(..), StepLog, StepRecord, Table, TemplateSource(..), UploadProgress)
import Model.Lenses as Lenses exposing (argSelectStates, args, edited, isReadOnlyRoute, presetSelect, route, selectExistingSteps, stepRecordById, templatesSelect)
import Model.Lib
import Model.Selection
import Model.Shadow exposing (StepArgValue(..), StepConfig, StepConfigEntry, StepType(..), Widget(..), tBoolValue, tEnumValue, tIntValue, tStepId, tStringValue)
import Model.TableSpec as TableSpec exposing (TableSpec)
import Organize
import Route exposing (Route)
import Scroll
import Set
import Specs
import Time exposing (Posix)
import Time.Distance
import View.Icons exposing (icon, iconCustom)
import View.Lib
import View.Organize


hasBrowsableOutput : ApiData Status -> Bool
hasBrowsableOutput =
    has (ApiData.success << where_ Model.hasBuiltOutput)


stepFormReadOnly : Model -> TableSpec (BaseRecord a) -> BaseRecord a -> Bool
stepFormReadOnly model spec record =
    isReadOnlyRoute model || TableSpec.getIsLocked spec record


type alias ListingRow =
    { link : Model.ChildLink
    , name : String
    , displayName : String
    , typeName : String
    , typeIcon : Maybe String
    , statusPill : Html (Flow Model ())
    , validationErrors : List String
    , alwaysVisibleActions : List (Html (Flow Model ()))
    , actionsPopover : Html (Flow Model ())
    , mTime : Maybe Posix
    , cTime : Maybe Posix
    , statusSortKey : Int
    , isUpdating : Bool
    , openRow : Maybe (Flow Model ())
    , editName : Maybe (Flow Model ())
    , inlineRename : Maybe InlineRename
    , expanders : List (Html (Flow Model ()))
    , form : Html (Flow Model ())
    , popovers : List (Html (Flow Model ()))
    }


type alias InlineRename =
    { id : String
    , initialValue : String
    , onSubmit : Flow Model ()
    , onCancel : Flow Model ()
    }


type alias ListingRowContext =
    { projects : Dict Int ProjectRecord
    , scope : Model.ListingScope
    , editable : Bool
    , selected : Set.Set ( String, Int )
    }


type alias ListingGroup =
    { key : String
    , title : String
    , icon : Maybe String
    , rows : List ListingRow
    }


listingSortOptions : List ( Model.ListingSort, String )
listingSortOptions =
    [ ( SortManual, "Manual" )
    , ( SortName, "Name" )
    , ( SortType, "Type" )
    , ( SortCreated, "Created" )
    , ( SortModified, "Modified" )
    , ( SortStatus, "Status" )
    ]


compareRows : Model.ListingSort -> ListingRow -> ListingRow -> Order
compareRows sort a b =
    case sort of
        SortManual ->
            Model.compareChildLinks a.link b.link

        SortName ->
            compare (String.toLower a.name) (String.toLower b.name)

        SortType ->
            compare ( String.toLower a.typeName, String.toLower a.name ) ( String.toLower b.typeName, String.toLower b.name )

        SortCreated ->
            compare (timeMillis a.cTime) (timeMillis b.cTime)

        SortModified ->
            compare (timeMillis a.mTime) (timeMillis b.mTime)

        SortStatus ->
            compare a.statusSortKey b.statusSortKey


timeMillis : Maybe Posix -> Int
timeMillis mTime =
    Maybe.map Time.posixToMillis mTime |> Maybe.withDefault 0


isFolderRow : ListingRow -> Bool
isFolderRow =
    .link >> .kind >> (==) Model.ProjectChild


sortRows : Model.ListingPreferences -> List ListingRow -> List ListingRow
sortRows prefs rows =
    let
        sorted =
            List.sortWith (compareRows prefs.sort) rows

        ordered =
            if prefs.descending then
                List.reverse sorted

            else
                sorted

        ( folders, steps_ ) =
            List.partition isFolderRow ordered
    in
    if prefs.foldersFirst then
        folders ++ steps_

    else
        ordered


groupRows : Model.ListingPreferences -> StepConfig -> List ListingRow -> List ListingGroup
groupRows prefs stepConfig rows =
    let
        sorted =
            sortRows prefs rows

        ( folders, steps_ ) =
            List.partition isFolderRow sorted

        typeOrder typeName =
            ( Dict.get typeName stepConfig |> Maybe.andThen .sortKey |> Maybe.withDefault 2147483647
            , typeName
            )

        typeNames =
            Dict.keys stepConfig ++ List.map .typeName steps_ |> List.unique |> List.sortBy typeOrder

        groupFor typeName =
            { key = Model.childKindName Model.StepChild ++ "-" ++ typeName
            , title = Dict.get typeName stepConfig |> Maybe.andThen .displayName |> Maybe.withDefault typeName
            , icon = Dict.get typeName stepConfig |> Maybe.andThen .icon
            , rows = List.filter (\row -> row.typeName == typeName) steps_
            }
    in
    { key = Model.childKindName Model.ProjectChild, title = "Folders", icon = Just "folder", rows = folders }
        :: List.map groupFor typeNames


isVisibleRow : Model.ListingPreferences -> ListingRow -> Bool
isVisibleRow prefs row =
    prefs.showHidden || not row.link.hidden


visibleRows : Model.ListingPreferences -> List ListingRow -> List ListingRow
visibleRows =
    List.filter << isVisibleRow


viewListing :
    { model : Model
    , projects : Dict Int ProjectRecord
    , scope : Model.ListingScope
    , stepConfig : StepConfig
    , rows : List ListingRow
    , header : List (Html (Flow Model ()))
    }
    -> Html (Flow Model ())
viewListing { model, projects, scope, stepConfig, rows, header } =
    let
        prefs =
            Model.getListingPreferences model

        editable =
            Model.Selection.listingEditable model

        selected =
            if editable then
                case Model.getListingSelection model of
                    Just selection ->
                        if selection.scope == scope then
                            Set.fromList (List.map (\ref -> ( Model.childKindName ref.kind, ref.id )) selection.refs)

                        else
                            Set.empty

                    Nothing ->
                        Set.empty

            else
                Set.empty

        rowContext =
            { projects = projects, scope = scope, editable = editable, selected = selected }

        hiddenCount =
            List.length (List.filter (.link >> .hidden) rows)

        groups =
            if prefs.groupByType then
                groupRows prefs stepConfig rows

            else
                [ { key = "", title = "", icon = Nothing, rows = sortRows prefs rows } ]
    in
    Html.div
        ([ class "listing", id "project-listing" ]
            ++ (if editable then
                    View.Organize.selectionRefsAttr model

                else
                    []
               )
        )
        [ Html.viewIf editable (View.Organize.viewActionBar model projects)
        , Html.div [ class "listing-header" ]
            [ Html.div [ class "listing-header-title" ]
                [ iconCustom True "folder_open" [ class "listing-header-icon" ]
                , Html.span [ class "listing-content-header" ] [ Html.text "Contents" ]
                , Html.span [ class "listing-header-count" ]
                    [ Html.text ("(" ++ String.fromInt (List.length (visibleRows prefs rows)) ++ ")") ]
                , Html.viewIf (hiddenCount > 0 && not prefs.showHidden)
                    (Html.button
                        [ class "listing-header-hidden"
                        , title "Show hidden items"
                        , Events.onClick Actions.toggleListingShowHidden
                        ]
                        [ Html.text (String.fromInt hiddenCount ++ " hidden") ]
                    )
                ]
            , Html.div [ class "listing-header-controls" ]
                (viewListingSort prefs
                    :: viewListingToggle "folder" "Folders first" prefs.foldersFirst Actions.toggleListingFoldersFirst
                    :: viewListingToggle "visibility" "Show hidden" prefs.showHidden Actions.toggleListingShowHidden
                    :: viewListingToggle "widgets" "Group by type" prefs.groupByType Actions.toggleListingGroupByType
                    :: header
                    ++ viewClipboardButtons model projects
                )
            ]
        , Html.Keyed.node "div"
            ([ class "listing-groups" ]
                ++ (if editable then
                        [ contextMenuAttrs [ "listing-row" ] Organize.openEmptyMenu ]

                    else
                        []
                   )
            )
            (List.map (\group -> ( group.key, viewListingGroup model rowContext prefs group )) groups)
        ]


viewClipboardButtons : Model -> Dict Int ProjectRecord -> List (Html (Flow Model ()))
viewClipboardButtons model projects_ =
    Model.Selection.selectionActions model projects_
        |> List.filter (\( action, _ ) -> List.member action [ Model.OrganizePasteAction, Model.OrganizeClearClipboardAction ])
        |> List.map (\( action, actionSpec ) -> viewIconButtonWithTooltip actionSpec.icon True actionSpec.label (Organize.runAction action))


viewListingSort : Model.ListingPreferences -> Html (Flow Model ())
viewListingSort prefs =
    let
        popoverId =
            "listing-sort-popover"

        currentLabel =
            listingSortOptions
                |> List.filterMap
                    (\( field, label ) ->
                        if prefs.sort == field then
                            Just label

                        else
                            Nothing
                    )
                |> List.head
                |> Maybe.withDefault "Manual"

        optionButton ( field, label ) =
            Html.button
                [ class "listing-sort-option"
                , classList [ ( "active", prefs.sort == field ) ]
                , Events.onClick (Actions.setListingSort field)
                ]
                [ Html.text label
                , Html.viewIf (prefs.sort == field)
                    (iconCustom False
                        (if prefs.descending then
                            "arrow_downward"

                         else
                            "arrow_upward"
                        )
                        [ class "listing-sort-direction" ]
                    )
                ]
    in
    View.Organize.viewMenuPopover
        { popoverId = popoverId
        , wrapperClass = "listing-sort"
        , triggerAttrs =
            [ class "listing-control-btn"
            , title "Sort"
            , attribute "aria-label" "Sort"
            ]
        , triggerContent = [ icon True "sort", Html.span [ class "listing-control-label" ] [ Html.text currentLabel ] ]
        , content = List.map optionButton listingSortOptions
        }


viewListingToggle : String -> String -> Bool -> Flow Model () -> Html (Flow Model ())
viewListingToggle iconName tooltip active action =
    Html.button
        [ class "listing-control-btn"
        , classList [ ( "active", active ) ]
        , title tooltip
        , attribute "aria-label" tooltip
        , attribute "aria-pressed" (View.Lib.boolText active)
        , Events.onClick action
        ]
        [ icon True iconName ]


viewListingGroup : Model -> ListingRowContext -> Model.ListingPreferences -> ListingGroup -> Html (Flow Model ())
viewListingGroup model rowContext prefs group =
    let
        visible =
            visibleRows prefs group.rows

        orderedRefs =
            List.map (Model.childRefOf << .link) visible

        gaps =
            Model.Selection.reorderGaps model rowContext.scope orderedRefs

        viewRowSlot index row =
            Tuple.mapSecond (Tuple.pair (Model.rowDomId row.link.kind row.link.id)) <|
                if isVisibleRow prefs row then
                    ( index + 1, viewRow model rowContext orderedRefs (View.Organize.dropEdgeAttrs gaps index) row )

                else
                    ( index, Html.nothing )
    in
    Html.viewIf (not (List.isEmpty visible)) <|
        Html.div [ class "listing-group" ]
            [ Html.viewIf (not (String.isEmpty group.title))
                (Html.div [ class "listing-group-header" ]
                    [ Html.viewMaybe (\groupIcon -> iconCustom False groupIcon [ class "listing-group-icon" ]) group.icon
                    , Html.text group.title
                    , Html.span [ class "listing-group-count" ]
                        [ Html.text ("(" ++ String.fromInt (List.length visible) ++ ")") ]
                    ]
                )
            , Html.Keyed.node "div"
                [ class "listing-rows" ]
                (Tuple.second (List.mapAccuml viewRowSlot 0 group.rows))
            ]


viewRow : Model -> ListingRowContext -> List Model.ChildRef -> List (Html.Attribute (Flow Model ())) -> ListingRow -> Html (Flow Model ())
viewRow model rowContext orderedRefs edgeAttrs row =
    let
        scope =
            rowContext.scope

        kindName =
            Model.childKindName row.link.kind

        ref =
            Model.childRefOf row.link

        isFolder =
            row.link.kind == Model.ProjectChild

        rowId =
            Model.rowDomId row.link.kind row.link.id

        popoverId =
            actionsPopoverId row.link

        isSelected =
            Set.member ( kindName, ref.id ) rowContext.selected

        isHighlighted =
            case (Model.getRoute model).page of
                Route.Project { mHighlight } ->
                    Maybe.map .id mHighlight == Just row.link.id && not isFolder

                _ ->
                    False

        nameView =
            case row.inlineRename of
                Just rename ->
                    Html.input
                        ([ type_ "text"
                         , id rename.id
                         , class "form-input"
                         , Events.stopPropagationOn "click" (Decode.succeed ( Flow.none, True ))
                         , Events.onBlur rename.onSubmit
                         , Events.on "keydown" <|
                            Keyboard.decodeCombinations
                                [ ( Keyboard.enter, Decode.succeed rename.onSubmit )
                                , ( Keyboard.escape, Decode.succeed rename.onCancel )
                                ]
                         ]
                            ++ FormInputs.uncontrolled rename.initialValue False
                        )
                        []

                Nothing ->
                    Html.span [ class "record-name-container" ]
                        [ Html.text (row.name ++ "\u{00A0}")
                        , Html.span
                            [ class "listing-row-id"
                            , title
                                ((if isFolder then
                                    "Folder ID: "

                                  else
                                    "Step ID: "
                                 )
                                    ++ String.fromInt row.link.id
                                )
                            ]
                            [ Html.text (String.fromInt row.link.id) ]
                        , Html.viewIf row.link.hidden
                            (iconCustom True "visibility_off" [ class "listing-row-hidden-marker", title "Hidden from default listing" ])
                        , Html.viewMaybe
                            (\editAction ->
                                iconCustom True
                                    "edit"
                                    [ class "edit-icon"
                                    , title "Rename"
                                    , Events.stopPropagationOn "click" (Decode.succeed ( editAction, True ))
                                    ]
                            )
                            row.editName
                        ]

        statusView =
            case row.validationErrors of
                [] ->
                    if isFolder then
                        Html.span [ class "listing-row-status" ] []

                    else
                        row.statusPill

                errors ->
                    Html.span
                        [ class "project-error-indicator"
                        , title (String.join "\n" errors)
                        ]
                        [ iconCustom True "error" [] ]

        clickAttrs =
            rowClickAttrs rowContext.editable scope orderedRefs ref row.openRow

        dragAttrs =
            if rowContext.editable then
                View.Organize.rowDragAttrs scope row.link
                    ++ edgeAttrs
                    ++ (if isFolder then
                            View.Organize.dropTargetAttrs model row.link.id

                        else
                            []
                       )

            else
                []

        dragHandleAttrs =
            if rowContext.editable && Maybe.isNothing row.inlineRename then
                View.Organize.rowDragHandleAttrs

            else
                []
    in
    Html.div
        ([ class "listing-row"
         , classList
            [ ( "listing-row-folder", isFolder )
            , ( "listing-row-selected", isSelected )
            , ( "listing-row-cut", Model.Selection.isCut model scope ref )
            , ( "drag-source", Model.Selection.isDragged model scope ref )
            , ( "listing-row-hidden", row.link.hidden )
            ]
         , id rowId
         ]
            ++ dragAttrs
        )
        (Html.div
            ([ class "listing-row-header"
             , classList
                [ ( "highlighted", isHighlighted )
                , ( "listing-row-header--read-only", not rowContext.editable )
                , ( "listing-row-header--openable", Maybe.isJust row.openRow )
                ]
             ]
                ++ dragHandleAttrs
                ++ clickAttrs
                ++ (if rowContext.editable then
                        rowContextMenuAttrs scope ref

                    else
                        []
                   )
            )
            [ Html.viewIf rowContext.editable (View.Organize.viewRowCheckbox rowContext.selected scope row.link)
            , statusView
            , Html.span [ class "listing-row-name" ]
                [ Html.viewMaybe
                    (\typeIcon -> iconCustom False typeIcon [ class "listing-row-type-icon", title row.displayName ])
                    row.typeIcon
                , nameView
                , Html.viewIf (not (List.isEmpty row.alwaysVisibleActions)) (Html.span [] row.alwaysVisibleActions)
                , Html.viewIf isFolder row.statusPill
                , Html.Lazy.lazy2 viewMtimeBadge row.mTime (Model.getNow model)
                , Html.viewIf row.isUpdating <|
                    Html.span [ class "pending-record-indicator", title "Saving..." ]
                        [ iconCustom True "progress_activity" [ class "pending-record-icon" ] ]
                ]
            , Html.div [ class "listing-row-actions" ]
                [ Html.button
                    [ class "icon-btn hamburger-icon-btn-mobile"
                    , title "Actions"
                    , attribute "popovertarget" popoverId
                    , style "anchor-name" ("--anchor-" ++ popoverId)
                    ]
                    [ icon True "more_vert" ]
                , row.actionsPopover
                , Html.Lazy.lazy2 viewMtimeBadge row.mTime (Model.getNow model)
                ]
            ]
            :: row.form
            :: row.expanders
            ++ row.popovers
        )


rowClickAttrs : Bool -> Model.ListingScope -> List Model.ChildRef -> Model.ChildRef -> Maybe (Flow Model ()) -> List (Html.Attribute (Flow Model ()))
rowClickAttrs editable scope orderedRefs ref mOpenRow =
    [ Events.on "click"
        (Decode.field "target" (Decode.whenNotInside (Decode.hasClass "listing-row-actions") ())
            |> Decode.andThen (\_ -> clickModsDecoder)
            |> Decode.andThen
                (\mods ->
                    if editable && (mods.ctrl || mods.shift) then
                        Decode.succeed (Organize.clickRow scope orderedRefs mods.shift ref)

                    else
                        Maybe.unwrap (Decode.fail "row has no open action") Decode.succeed mOpenRow
                )
        )
    ]


clickModsDecoder : Decode.Decoder { ctrl : Bool, shift : Bool }
clickModsDecoder =
    Decode.map2 (\ctrl shift -> { ctrl = ctrl, shift = shift })
        (Decode.map2 (||) (Decode.field "ctrlKey" Decode.bool) (Decode.field "metaKey" Decode.bool))
        (Decode.field "shiftKey" Decode.bool)


rowContextMenuAttrs : Model.ListingScope -> Model.ChildRef -> List (Html.Attribute (Flow Model ()))
rowContextMenuAttrs scope ref =
    [ contextMenuAttrs [] (\x y -> Organize.openRowMenu scope x y ref) ]


contextMenuAttrs : List String -> (Int -> Int -> Flow Model ()) -> Html.Attribute (Flow Model ())
contextMenuAttrs excludedClasses openMenu =
    Events.custom "contextmenu"
        (Decode.field "target" (outsideClasses ("row-popover" :: excludedClasses))
            |> Decode.andThen (\_ -> rejectEditableTarget)
            |> Decode.andThen
                (\_ ->
                    Decode.map2
                        (\x y -> { message = openMenu x y, stopPropagation = True, preventDefault = True })
                        (Decode.field "clientX" Decode.int)
                        (Decode.field "clientY" Decode.int)
                )
        )


outsideClasses : List String -> Decode.Decoder ()
outsideClasses classes =
    Decode.whenNotInside
        (Decode.map (\classList -> List.any (\cls -> List.member cls classList) classes) Decode.decodeClassList)
        ()


rejectEditableTarget : Decode.Decoder ()
rejectEditableTarget =
    Decode.map2 Tuple.pair
        Organize.editableTargetDecoder
        (Decode.field "target" (Decode.hasClass "listing-row-checkbox"))
        |> Decode.andThen
            (\( editable, isRowCheckbox ) ->
                if editable && not isRowCheckbox then
                    Decode.fail "The context menu target is editable."

                else
                    Decode.succeed ()
            )


viewMtimeBadge : Maybe Posix -> Posix -> Html msg
viewMtimeBadge mPosix now =
    Html.viewMaybe
        (\posix ->
            let
                iso =
                    Iso8601.fromTime posix
            in
            Html.node "time"
                [ class "listing-row-mtime"
                , attribute "datetime" iso
                , title ("Last modified: " ++ View.Lib.formatUtcMinute posix ++ " UTC")
                ]
                [ Html.text (Time.Distance.inWords posix now) ]
        )
        mPosix


viewStatusApiData : String -> Maybe Int -> ApiData Status -> Bool -> Html (Flow Model ())
viewStatusApiData tableName mRecordId status keepColdAnchor =
    let
        viewStatusPill s =
            let
                presentation =
                    View.Lib.statusPresentation s

                colorClass =
                    presentation.className

                statusText =
                    case s of
                        StatusFailure (Just err) ->
                            "Failure: " ++ err

                        StatusInputsCold (Just err) ->
                            err

                        _ ->
                            presentation.label
            in
            case ( hasStatusPopover s || keepColdAnchor, mRecordId ) of
                ( True, Just stepId ) ->
                    let
                        popoverId =
                            statusPopoverId tableName stepId

                        dot =
                            Html.span
                                [ class ("status-indicator " ++ colorClass) ]
                                []
                    in
                    if hasStatusPopover s then
                        Html.button
                            [ class "status-indicator-wrapper status-popover-trigger"
                            , title statusText
                            , attribute "popovertarget" popoverId
                            , style "anchor-name" ("--anchor-" ++ popoverId)
                            , Events.stopPropagationOn "click"
                                (Decode.succeed
                                    ( statusPillClickFlow s stepId keepColdAnchor
                                    , True
                                    )
                                )
                            ]
                            [ dot ]

                    else
                        Html.span
                            [ class "status-indicator-wrapper"
                            , title statusText
                            , style "anchor-name" ("--anchor-" ++ popoverId)
                            ]
                            [ dot ]

                _ ->
                    Html.span
                        [ class "status-indicator-wrapper"
                        , title statusText
                        ]
                        [ Html.span
                            [ class ("status-indicator " ++ colorClass) ]
                            []
                        ]
    in
    ApiData.foldVisible
        (Html.div [] [])
        (\mPrevStatus ->
            Html.span
                [ class "status-indicator-wrapper"
                , title "Checking status…"
                ]
                [ mPrevStatus
                    |> Maybe.map viewStatusPill
                    |> Maybe.withDefault (Html.div [] [])
                , iconCustom True "progress_activity" [ class "status-indicator-loading" ]
                ]
        )
        viewStatusPill
        (always <| viewStatusPill statusFetchFailure)
        status


statusFetchFailure : Status
statusFetchFailure =
    StatusFailure Nothing


hasStatusPopover : Status -> Bool
hasStatusPopover status =
    case status of
        StatusFailure _ ->
            True

        StatusInputsCold _ ->
            True

        StatusCertificationFailed _ ->
            True

        _ ->
            False


statusPopoverId : String -> Int -> String
statusPopoverId tableName stepId =
    "status-popover-" ++ tableName ++ "-" ++ String.fromInt stepId


statusPillClickFlow : Status -> Int -> Bool -> Flow Model ()
statusPillClickFlow status stepId keepColdAnchor =
    if keepColdAnchor then
        Flow.pure ()

    else
        Actions.loadStepDetails status stepId


viewStatusPopover : String -> List (Html.Attribute (Flow Model ())) -> String -> List (Html (Flow Model ())) -> List (Html (Flow Model ())) -> Html (Flow Model ())
viewStatusPopover popoverId attributes heading headerActions body =
    Html.div
        ([ class "status-popover row-popover"
         , id popoverId
         , attribute "popover" "auto"
         , style "position-anchor" ("--anchor-" ++ popoverId)
         ]
            ++ attributes
        )
        [ Html.div [ class "status-popover-header" ]
            [ Html.strong [] [ Html.text heading ]
            , Html.span []
                (headerActions
                    ++ [ Html.button
                            [ class "icon-btn"
                            , title "Close"
                            , Events.onClick (Actions.hidePopover popoverId)
                            ]
                            [ icon True "close" ]
                       ]
                )
            ]
        , Html.div [ class "status-popover-body" ] body
        ]


viewStepLogPopover : String -> Status -> ApiData StepLog -> Int -> Html (Flow Model ())
viewStepLogPopover tableName status logState stepId =
    let
        popoverId =
            statusPopoverId tableName stepId

        statusReason =
            case status of
                StatusFailure msg ->
                    msg

                StatusCertificationFailed msg ->
                    msg

                StatusInputsCold msg ->
                    msg

                _ ->
                    Nothing

        copyText =
            case logState of
                Success stepLog ->
                    Just (formatCopyDiagnostics statusReason stepLog)

                Error err ->
                    Just (Maybe.withDefault (Http.errorMessage err) statusReason)

                _ ->
                    statusReason

        canInvestigate =
            ApiData.toMaybe logState /= Nothing || hasStatusPopover status
    in
    viewStatusPopover popoverId
        []
        ("Build log for step " ++ String.fromInt stepId)
        [ Html.viewMaybe
            (\text ->
                Html.button
                    [ class "icon-btn"
                    , title "Copy error diagnostics"
                    , Events.onClick (Actions.copyDiagnosticText text)
                    ]
                    [ icon False "content_copy" ]
            )
            copyText
        , Html.viewIf canInvestigate
            (Html.button
                [ class "icon-btn"
                , title "Investigate with agent"
                , Events.onClick (Actions.hidePopover popoverId |> Flow.seq (Actions.investigateStepWithAgent stepId statusReason (ApiData.toMaybe logState)))
                ]
                [ icon False "smart_toy" ]
            )
        ]
        [ case logState of
            NotAsked ->
                viewPendingLog statusReason "Loading build log..."

            Loading _ ->
                viewPendingLog statusReason "Loading build log..."

            Success stepLog ->
                viewStepLog popoverId stepId stepLog

            Error err ->
                Html.div [ class "step-log-content" ]
                    [ Html.viewMaybe
                        (\message -> Html.p [ class "step-log-note" ] [ Html.text message ])
                        statusReason
                    , Html.p [ class "step-log-muted" ]
                        [ Html.text ("Build log unavailable: " ++ Http.errorMessage err) ]
                    ]
        ]


viewPendingLog : Maybe String -> String -> Html (Flow Model ())
viewPendingLog statusReason message =
    Html.div [ class "step-log-content" ]
        [ Html.viewMaybe
            (\reason -> Html.p [ class "step-log-note" ] [ Html.text reason ])
            statusReason
        , Html.p [ class "step-log-muted" ] [ Html.text message ]
        ]


formatCopyDiagnostics : Maybe String -> StepLog -> String
formatCopyDiagnostics statusReason stepLog =
    let
        reasonLine =
            stepLog.reason
                |> Maybe.orElse statusReason

        metaLine =
            List.filterMap identity
                [ Maybe.map (\d -> "cause=" ++ (if d == "infra" then "platform" else "step")) stepLog.domain
                , Maybe.map (\c -> "commit=" ++ c) stepLog.commit
                ]
                |> (\parts ->
                        if List.isEmpty parts then
                            Nothing

                        else
                            Just (String.join " " parts)
                   )

        body =
            if String.isEmpty (String.trim stepLog.log) then
                if String.isEmpty (String.trim stepLog.output) then
                    Nothing

                else
                    Just stepLog.output

            else
                Just stepLog.log
    in
    List.filterMap identity [ metaLine, reasonLine, body ]
        |> String.join "\n\n"


viewColdInputsPopover : String -> TableSpec.StepSpec -> Model.ColdInputEntry -> Int -> Html (Flow Model ())
viewColdInputsPopover tableName spec entry stepId =
    let
        popoverId =
            statusPopoverId tableName stepId

        viewInputs =
            viewColdInputs popoverId spec stepId entry
    in
    viewStatusPopover popoverId
        [ Events.on "toggle" (Decode.field "newState" Decode.string |> Decode.map (\state -> Actions.setColdInputsOpen stepId (state == "open"))) ]
        ("Frozen files blocking step " ++ String.fromInt stepId)
        []
        [ ApiData.foldVisible
            Html.nothing
            (Maybe.unwrap (Html.p [ class "step-log-note" ] [ Html.text "Checking for frozen files…" ]) viewInputs)
            viewInputs
            (\err -> Html.p [ class "step-log-note" ] [ Html.text ("Could not check cold storage status: " ++ Http.errorMessage err) ])
            entry.state
        ]


viewColdInputs : String -> TableSpec.StepSpec -> Int -> Model.ColdInputEntry -> Model.ColdInputs -> Html (Flow Model ())
viewColdInputs popoverId spec stepId entry inputs =
    if List.isEmpty (Model.coldInputFiles inputs) then
        Html.div [ class "cold-card cold-card-done" ]
            [ Html.div [ class "cold-title" ]
                [ icon True "check_circle"
                , Html.text "All files rewarmed"
                ]
            , Html.p [ class "cold-text" ]
                [ Html.text ("Step " ++ String.fromInt stepId ++ " can run now.") ]
            , Html.div [ class "cold-actions" ]
                [ coldButton
                    (icon True "play_arrow")
                    ("Run step " ++ String.fromInt stepId)
                    (Actions.hidePopover popoverId |> Flow.seq (Actions.runStep spec stepId))
                ]
            ]

    else
        viewColdInputsPending stepId entry inputs


viewColdInputsPending : Int -> Model.ColdInputEntry -> Model.ColdInputs -> Html (Flow Model ())
viewColdInputsPending stepId entry inputs =
    let
        files =
            Model.coldInputFiles inputs

        copying =
            List.any (.state >> Model.isOnloading) files

        startable =
            List.filter (\file -> not (Model.isOnloading file.state || Model.isOffloading file.state)) files

        startableBytes =
            List.sum (List.map .size startable)

        failures =
            List.concatMap (\source -> List.filterMap (viewOnloadFailure source.stepId) source.files) inputs.sources

        rewarmLabel =
            (if List.length startable == List.length files then
                "Rewarm "

             else
                "Rewarm remaining "
            )
                ++ coldInputCount startable
                ++ " ("
                ++ Filesize.formatBase2 startableBytes
                ++ ")"
    in
    Html.div [ class "cold-card" ]
        [ Html.div [ class "cold-title" ]
            [ icon False "ac_unit"
            , Html.text
                (if copying then
                    "Rewarming from cold storage"

                 else
                    "Not run: files are frozen"
                )
            ]
        , Html.p [ class "cold-text" ]
            [ Html.text (coldInputsDescription stepId inputs (Model.coldInputsTotal entry inputs)) ]
        , viewColdSources inputs
        , Html.viewIf (copying || not (List.isEmpty (Model.coldInputsReturned entry inputs))) (viewColdProgress entry inputs)
        , Html.viewIf (not (List.isEmpty failures)) (Html.ul [ class "cold-failures" ] failures)
        , Html.div [ class "cold-actions" ]
            [ Html.viewIf (not (List.isEmpty startable) && not entry.starting)
                (coldButton
                    (icon True "mode_heat")
                    rewarmLabel
                    (Actions.onloadColdInputs stepId)
                )
            ]
        , Html.viewIf entry.starting (Html.p [ class "cold-hint" ] [ Html.text "Starting rewarm…" ])
        ]


coldInputCount : List a -> String
coldInputCount items =
    let
        count =
            List.length items
    in
    String.fromInt count ++ " " ++ (if count == 1 then "file" else "files")


viewColdSources : Model.ColdInputs -> Html msg
viewColdSources inputs =
    let
        sources =
            List.filter (\source -> not (List.isEmpty source.files)) inputs.sources
    in
    Html.viewIf (not (List.isEmpty sources)) <|
        Html.div [ class "cold-sources" ]
            (List.map
                (\source ->
                    Html.div [ class "cold-source" ]
                        [ Html.span [ class "cold-source-step" ] [ Html.text ("Step #" ++ String.fromInt source.stepId) ]
                        , Html.ul [ class "cold-source-files" ]
                            (List.map
                                (\file ->
                                    Html.li []
                                        [ Html.text (file.path ++ " (" ++ Filesize.formatBase2 file.size ++ ")") ]
                                )
                                source.files
                            )
                        ]
                )
                sources
            )


coldButton : Html (Flow Model ()) -> String -> Flow Model () -> Html (Flow Model ())
coldButton buttonIcon label action =
    Html.button
        [ class "btn"
        , type_ "button"
        , Events.onClick action
        ]
        [ buttonIcon, Html.text label ]


viewOnloadFailure : Int -> Model.ColdInputFile -> Maybe (Html msg)
viewOnloadFailure stepId file =
    case file.state of
        Model.OnloadFailed error ->
            Just (Html.li [] [ Html.text ("Step " ++ String.fromInt stepId ++ ", " ++ file.path ++ ": " ++ error) ])

        _ ->
            Nothing


viewColdProgress : Model.ColdInputEntry -> Model.ColdInputs -> Html msg
viewColdProgress entry inputs =
    let
        total =
            Model.coldInputsTotal entry inputs

        returned =
            Model.coldInputsReturned entry inputs

        bytesBack =
            clamp 0 total.bytes (List.sum returned + List.sum (List.map onloadedBytes (Model.coldInputFiles inputs)))

        percent =
            if total.bytes > 0 then
                round (100 * toFloat bytesBack / toFloat total.bytes)

            else
                0
    in
    Html.div [ class "cold-progress-block" ]
        [ Html.div [ class "cold-progress" ]
            [ Html.div [ class "cold-progress-bar", style "width" (String.fromInt percent ++ "%") ] [] ]
        , Html.p [ class "cold-text" ]
            [ Html.text
                (String.fromInt (List.length returned)
                    ++ " of "
                    ++ String.fromInt total.files
                    ++ " "
                    ++ (if total.files == 1 then "file" else "files")
                    ++ " rewarmed ("
                    ++ Filesize.formatBase2 bytesBack
                    ++ " of "
                    ++ Filesize.formatBase2 total.bytes
                    ++ ")"
                )
            ]
        ]


onloadedBytes : Model.ColdInputFile -> Int
onloadedBytes file =
    case file.state of
        Model.Onloading done _ ->
            done

        _ ->
            0


coldInputsDescription : Int -> Model.ColdInputs -> Model.ColdInputTotals -> String
coldInputsDescription stepId inputs totals =
    let
        countFiles =
            String.fromInt totals.files ++ " " ++ (if totals.files == 1 then "file" else "files")

        countSources =
            String.fromInt totals.sources ++ " " ++ (if totals.sources == 1 then "step" else "steps")

        subject =
            case inputs.blocked of
                [ reader ] ->
                    if reader == stepId then
                        "This step reads"

                    else
                        "Step " ++ stepSpans inputs.blocked ++ " reads"

                [] ->
                    "This run reads"

                _ ->
                    "Steps " ++ stepSpans inputs.blocked ++ " read"

        size =
            Filesize.formatBase2 totals.bytes
    in
    case inputs.sources of
        [ source ] ->
            if source.stepId == stepId then
                "Certifying this step reads its own output, which has " ++ countFiles ++ " (" ++ size ++ ") frozen in cold storage."

            else
                subject ++ " " ++ countFiles ++ " (" ++ size ++ ") frozen in cold storage in " ++ countSources ++ "."

        _ ->
            subject ++ " " ++ countFiles ++ " (" ++ size ++ ") frozen in cold storage in " ++ countSources ++ "."


stepSpans : List Int -> String
stepSpans ids =
    let
        addSpan id spans =
            case spans of
                ( start, end ) :: rest ->
                    if id == end + 1 then
                        ( start, id ) :: rest

                    else
                        ( id, id ) :: spans

                [] ->
                    [ ( id, id ) ]

        render ( start, end ) =
            if start == end then
                "#" ++ String.fromInt start

            else
                "#" ++ String.fromInt start ++ "–#" ++ String.fromInt end
    in
    List.sort ids
        |> List.foldl addSpan []
        |> List.reverse
        |> List.map render
        |> String.join ", "


viewStepLog : String -> Int -> StepLog -> Html (Flow Model ())
viewStepLog popoverId stepId stepLog =
    let
        staleBanner =
            if stepLog.stale then
                let
                    commitLabel =
                        stepLog.commit
                            |> Maybe.map (String.left 8)
                            |> Maybe.withDefault "an earlier revision"
                in
                Html.p [ class "step-log-stale" ]
                    [ Html.text ("Showing last recorded failure from commit " ++ commitLabel ++ ".") ]

            else
                Html.nothing

        metaRow =
            let
                domainChip =
                    Maybe.map
                        (\d ->
                            Html.span
                                [ class
                                    (if d == "infra" then
                                        "step-log-badge step-log-badge-infra"

                                     else
                                        "step-log-badge step-log-badge-user"
                                    )
                                ]
                                [ Html.text
                                    (if d == "infra" then
                                        "Platform problem"

                                     else
                                        "Step problem"
                                    )
                                ]
                        )
                        stepLog.domain

                commitChip =
                    Maybe.map (\c -> Html.span [ class "step-log-via-chip" ] [ Html.text (String.left 8 c) ]) stepLog.commit

                chips =
                    List.filterMap identity [ domainChip, commitChip ]
            in
            if List.isEmpty chips then
                Html.nothing

            else
                Html.div [ class "step-log-meta" ] chips

        output =
            if String.isEmpty (String.trim stepLog.output) then
                if stepLog.reason /= Nothing then
                    Html.nothing

                else
                    Html.p [ class "step-log-muted" ] [ Html.text "Build log is empty." ]

            else
                Html.div [ class "step-log-pre" ]
                    [ AnsiLog.view (AnsiLog.update stepLog.output (AnsiLog.init AnsiLog.Cooked)) ]

        rawSection =
            let
                trimmedRaw =
                    String.trim stepLog.log

                trimmedOutput =
                    String.trim stepLog.output
            in
            if String.isEmpty trimmedRaw || trimmedRaw == trimmedOutput then
                Html.nothing

            else
                Html.details [ class "step-log-raw" ]
                    [ Html.summary [] [ Html.text "Full raw log" ]
                    , Html.div [ class "step-log-pre" ]
                        [ AnsiLog.view (AnsiLog.update stepLog.log (AnsiLog.init AnsiLog.Cooked)) ]
                    ]

        details =
            case stepLog.failed of
                StepBuild failedId _ TypeCheckStage ->
                    if failedId == stepId then
                        [ Html.p [ class "step-log-note" ]
                            [ Html.text ("Step #" ++ String.fromInt stepId ++ " ran, but its output failed the check.") ]
                        ]

                    else
                        [ viewBuildFailure popoverId stepLog.failed stepLog.via
                        , viewLogOwner stepLog.failed
                        ]

                StepBuild failedId _ BuildStage ->
                    if failedId == stepId then
                        []

                    else
                        [ viewBuildFailure popoverId stepLog.failed stepLog.via
                        , viewLogOwner stepLog.failed
                        ]

                PackageBuild _ ->
                    [ viewBuildFailure popoverId stepLog.failed stepLog.via
                    , viewLogOwner stepLog.failed
                    ]

        reason =
            Html.viewMaybe
                (\message -> Html.p [ class "step-log-note" ] [ Html.text message ])
                stepLog.reason
    in
    Html.div [ class "step-log-content" ] ([ staleBanner, metaRow ] ++ details ++ [ reason, output, rawSection ])


viewBuildFailure : String -> Build -> List Build -> Html (Flow Model ())
viewBuildFailure popoverId failed via =
    Html.div [ class "step-log-failure" ]
        [ Html.div [ class "step-log-failure-card" ]
            [ Html.span [ class "step-log-failure-message" ]
                [ Html.text
                    (case failed of
                        StepBuild failedId name stage ->
                            "Upstream step #" ++ String.fromInt failedId ++ " · " ++ name ++ " " ++ stageFailureLabel stage

                        PackageBuild name ->
                            "Required package " ++ name ++ " failed to build"
                    )
                ]
            , case failed of
                StepBuild failedId _ _ ->
                    Html.button
                        [ class "step-log-open-step"
                        , type_ "button"
                        , Events.onClick (openStepFromPopover popoverId failedId)
                        ]
                        [ Html.text ("Open step #" ++ String.fromInt failedId) ]

                PackageBuild _ ->
                    Html.nothing
            ]
        , if List.isEmpty via then
            Html.nothing

          else
            Html.div [ class "step-log-via" ]
                (Html.span [ class "step-log-via-label" ] [ Html.text "needed by:" ]
                    :: List.concat (List.indexedMap (viewViaChip popoverId) via)
                )
        ]


stageFailureLabel : Stage -> String
stageFailureLabel stage =
    case stage of
        BuildStage ->
            "failed"

        TypeCheckStage ->
            "failed its output check"


openStepFromPopover : String -> Int -> Flow Model ()
openStepFromPopover popoverId stepId =
    Actions.hidePopover popoverId |> Flow.seq (Actions.openStep stepId)


viewViaChip : String -> Int -> Build -> List (Html (Flow Model ()))
viewViaChip popoverId index build =
    let
        chip =
            case build of
                StepBuild stepId name _ ->
                    Html.button
                        [ class "step-log-via-chip"
                        , type_ "button"
                        , title ("Open step #" ++ String.fromInt stepId)
                        , Events.onClick (openStepFromPopover popoverId stepId)
                        ]
                        [ Html.text ("#" ++ String.fromInt stepId ++ " " ++ name) ]

                PackageBuild name ->
                    Html.span [ class "step-log-via-chip" ] [ Html.text ("package " ++ name) ]
    in
    if index == 0 then
        [ chip ]

    else
        [ Html.span [ class "step-log-via-arrow" ] [ Html.text "→" ], chip ]


viewLogOwner : Build -> Html msg
viewLogOwner failed =
    Html.div [ class "step-log-owner" ]
        [ Html.text
            (case failed of
                StepBuild stepId name _ ->
                    "Log of step #" ++ String.fromInt stepId ++ " · " ++ name

                PackageBuild name ->
                    "Log of package " ++ name
            )
        ]


stepRecordStatus : String -> StepConfigEntry -> Bool -> StepRecord -> ApiData Status
stepRecordStatus name entry ingesting record =
    if ingesting then
        Success StatusRunning

    else
        TableSpec.getStatus (Specs.steps name entry) record


viewStepRecordStatus : String -> StepConfigEntry -> Bool -> Bool -> StepRecord -> Html (Flow Model ())
viewStepRecordStatus name entry ingesting coldPopoverOpen record =
    viewStatusApiData name record.id (stepRecordStatus name entry ingesting record) coldPopoverOpen


viewStepRecordStatusPopover : String -> StepConfigEntry -> Model.ColdInputEntry -> ApiData StepLog -> Bool -> Bool -> StepRecord -> Html (Flow Model ())
viewStepRecordStatusPopover name entry coldInputs_ logState ingesting coldPopoverOpen record =
    let
        status =
            stepRecordStatus name entry ingesting record
                |> ApiData.foldVisible Nothing identity Just (always (Just statusFetchFailure))
    in
    case record.id of
        Just stepId ->
            if showsColdInputsPopover coldPopoverOpen status then
                viewColdInputsPopover name (Specs.steps name entry) coldInputs_ stepId

            else
                case status of
                    Just status_ ->
                        Html.viewIf (hasStatusPopover status_) (viewStepLogPopover name status_ logState stepId)

                    Nothing ->
                        Html.nothing

        Nothing ->
            Html.nothing


showsColdInputsPopover : Bool -> Maybe Status -> Bool
showsColdInputsPopover coldPopoverOpen status =
    case status of
        Just (StatusInputsCold _) ->
            True

        Just StatusRunning ->
            False

        Just StatusSuccess ->
            False

        _ ->
            coldPopoverOpen


actionsPopoverId : ChildLink -> String
actionsPopoverId link =
    "listing-actions-" ++ Model.childKindName link.kind ++ "-" ++ String.fromInt link.id


viewRecordActionsPopover : String -> List (Html (Flow Model ())) -> Html (Flow Model ())
viewRecordActionsPopover popoverId actions =
    Html.div
        [ class "listing-row-actions-popover"
        , id popoverId
        , attribute "popover" "auto"
        , style "position-anchor" ("--anchor-" ++ popoverId)
        , Events.on "click" (Decode.succeed (Actions.hidePopover popoverId))
        ]
        actions


viewRowActions : Model -> Dict Int ProjectRecord -> Int -> ChildLink -> TableSpec (BaseRecord a) -> BaseRecord a -> List (Html (Flow Model ()))
viewRowActions model projects_ parentId link spec record =
    let
        isReadOnly =
            isReadOnlyRoute model

        editable r =
            not isReadOnly && not (TableSpec.getIsLocked spec r)

        isDirectoryOpen =
            TableSpec.getDirectoryView spec record |> Maybe.map .expanded |> Maybe.withDefault False

        sourceFilesNeedLoading =
            case Maybe.map .children (TableSpec.getSrcFilesView spec record) of
                Just NotAsked ->
                    True

                Just (Error _) ->
                    True

                _ ->
                    False

        toggleRecordForm =
            let
                loadSourceFiles =
                    if sourceFilesNeedLoading then
                        Maybe.unwrap (Flow.pure ())
                            (\recordId -> Actions.toggleSrcEntry recordId (Just True) [] |> Flow.return ())
                            record.id

                    else
                        Flow.pure ()
            in
            Actions.toggleAddOrEditRecordForm spec record.id
                |> Flow.seq loadSourceFiles

        recordActions =
            [ { shouldShow = hasBrowsableOutput << TableSpec.getStatus spec
              , render = \r -> Html.viewMaybe (dirButton isDirectoryOpen []) r.id
              }
            , { shouldShow = \r -> not isReadOnly && TableSpec.getIsLocked spec r
              , render = always (viewInactiveIconButtonWithTooltip "edit" "Remove review to edit")
              }
            , { shouldShow = \r -> Maybe.isJust r.id && (editable r || TableSpec.getChildKind spec == Model.StepChild)
              , render =
                    \r ->
                        if editable r then
                            viewIconButtonWithTooltip "edit" True "Edit" toggleRecordForm

                        else
                            viewIconButtonWithTooltip "data_info_alert" True "Inspect Parameters" toggleRecordForm
              }
            , { shouldShow = \r -> TableSpec.getShareable spec r && Maybe.isJust r.id
              , render =
                    \r ->
                        viewIconButtonWithTooltip
                            "share"
                            True
                            "Share"
                            (Maybe.unwrap Flow.none (\recordId -> Actions.shareEntity recordId Route.Output [] Nothing) r.id)
              }
            ]

        ref =
            Model.childRefOf link

        organizeActions =
            Model.Selection.rowActions model projects_ parentId ref
                |> List.map
                    (\( action, actionSpec ) ->
                        viewIconButtonWithTooltip actionSpec.icon False actionSpec.label (Organize.runActionOn parentId [ ref ] action)
                    )
    in
    List.filterMap
        (\recordActionBtn ->
            if recordActionBtn.shouldShow record then
                Just (recordActionBtn.render record)

            else
                Nothing
        )
        recordActions
        ++ organizeActions


viewRunStop : TableSpec StepRecord -> Bool -> StepRecord -> List (Html (Flow Model ()))
viewRunStop spec stopping record =
    case record.id of
        Just id ->
            let
                status =
                    TableSpec.getStatus spec record

                isRunning =
                    status
                        |> ApiData.toMaybe
                        |> (==) (Just StatusRunning)

                canRun =
                    case status of
                        Loading _ ->
                            False

                        Success currentStatus ->
                            Model.isRunnable currentStatus

                        _ ->
                            True
            in
            [ Html.viewIf canRun (viewRunButton "Run" (Actions.runStep spec id))
            , Html.viewIf (isRunning && not stopping) (viewStopButton "Stop" (Actions.stopStep id))
            , Html.viewIf (isRunning && stopping) viewStoppingIndicator
            ]

        Nothing ->
            []


viewStepRecordActions : Model -> Dict Int ProjectRecord -> Int -> ChildLink -> String -> StepConfigEntry -> StepConfig -> List String -> StepRecord -> { uploading : Bool, scratchAvailable : Bool, stopping : Bool } -> Html (Flow Model ())
viewStepRecordActions model projects_ parentId link name entry stepConfig presentTypes record flags =
    let
        spec =
            Specs.steps name entry

        isReadOnly =
            isReadOnlyRoute model

        currentFolderPath =
            try Lenses.currentProjectPath model |> Maybe.withDefault []

        stepRefValue stepId =
            TStepValue { path = currentFolderPath, step = stepId }

        prefill widget_ =
            let
                wire proven toValue =
                    if List.member record.type_ (Maybe.withDefault [] proven) then
                        Maybe.map toValue record.id

                    else
                        Nothing
            in
            case widget_ of
                WStep artifact ->
                    if artifact.create then
                        wire artifact.proven stepRefValue

                    else
                        Nothing

                WSteps artifact ->
                    if artifact.create then
                        wire artifact.proven (TListValue << List.singleton << stepRefValue)

                    else
                        Nothing

                _ ->
                    Nothing

        runActions =
            case entry.stepType of
                Derivation _ _ ->
                    viewRunStop spec flags.stopping record

                Download _ ->
                    viewRunStop spec flags.stopping record

                FileUpload _ ->
                    []

        historyActions =
            case record.id of
                Just stepId ->
                    let
                        triggerId =
                            Actions.stepHistoryTriggerId (actionsPopoverId link) stepId
                    in
                    [ Html.button
                        [ class "icon-btn"
                        , id triggerId
                        , type_ "button"
                        , title "History"
                        , attribute "aria-label" "History"
                        , attribute "aria-controls" Actions.stepHistoryPopoverId
                        , attribute "aria-expanded" (View.Lib.boolText (Maybe.map .source (Model.getStepHistory model) == Just triggerId))
                        , Events.onClick (Actions.openStepHistory triggerId stepId record.name)
                        ]
                        [ iconCustom True "history" [ attribute "aria-hidden" "true" ]
                        , Html.span [ class "icon-btn-text" ] [ Html.text "History" ]
                        ]
                    ]

                Nothing ->
                    []

        uploadActions =
            if isReadOnly || flags.uploading || Maybe.isJust record.review then
                []

            else
                case entry.stepType of
                    FileUpload types ->
                        [ Html.viewMaybe (viewUploadButton << Ingest.uploadFiles (Maybe.withDefault [] types)) record.id ]
                            ++ (if flags.scratchAvailable then
                                    [ Html.viewMaybe (viewScratchButton << Ingest.openScratchPicker) record.id ]

                                else
                                    []
                               )

                    Derivation _ _ ->
                        []

                    Download _ ->
                        []

        quickCreateActions =
            if isReadOnly then
                []

            else
                stepConfig
                    |> Dict.toList
                    |> List.filter (\( targetType, _ ) -> List.member targetType presentTypes)
                    |> List.concatMap
                        (\( targetType, targetEntry ) ->
                            let
                                targetSpec =
                                    Specs.steps targetType targetEntry

                                label =
                                    "Create " ++ TableSpec.getDisplayName targetSpec
                            in
                            case targetEntry.stepType of
                                Derivation fields _ ->
                                    let
                                        eligible =
                                            fields
                                                |> List.filterMap
                                                    (\f ->
                                                        prefill f.widget
                                                            |> Maybe.map (\value -> ( f, value ))
                                                    )

                                        buttonLabel f =
                                            if List.length eligible > 1 then
                                                label ++ " (" ++ Maybe.withDefault f.name f.label ++ ")"

                                            else
                                                label
                                    in
                                    eligible
                                        |> List.map
                                            (\( f, value ) ->
                                                viewQuickCreateButton targetEntry.icon (buttonLabel f) (Actions.addStepWithArg targetSpec f.name value)
                                            )

                                FileUpload _ ->
                                    []

                                Download _ ->
                                    []
                        )
    in
    viewRecordActionsPopover
        (actionsPopoverId link)
        (uploadActions ++ runActions ++ historyActions ++ quickCreateActions ++ viewRowActions model projects_ parentId link spec record)


viewAddOrEditRecordForm : Model -> Int -> TableSpec (BaseRecord a) -> Table (BaseRecord a) -> { extraFields : List (Html (Flow Model ())), noteInput : Html (Flow Model ()) } -> Html (Flow Model ()) -> BaseRecord a -> Html (Flow Model ())
viewAddOrEditRecordForm model parentId spec table fields extraSection record =
    let
        readOnly =
            stepFormReadOnly model spec record

        editing =
            record.id /= Nothing && (table.addMode /= LinkExisting)

        savingInFlight =
            table.isUpdating

        extraFields =
            fields.extraFields

        noteInput =
            fields.noteInput

        nameInput =
            let
                editingSavedRecord =
                    record.id
                        |> Maybe.andThen (\recordId -> TableSpec.getFindRecord spec recordId model)
                        |> Maybe.isJust
            in
            textField
                { label = "Name"
                , mHint = Nothing
                , placeholder = TableSpec.getDisplayName spec ++ " name"
                , initialValue = record.name
                , tracked = not readOnly && editingSavedRecord
                , readOnly = readOnly
                , id = FormInputs.nameInputId (TableSpec.getName spec) record.id
                }

        formClasses =
            classList
                [ ( "form", True )
                , ( "form-adding", not editing )
                , ( "form-editing", editing )
                , ( "form-read-only", readOnly )
                ]

        radioButton mode label =
            Html.label []
                [ Html.input
                    [ type_ "radio"
                    , name ("addMode" ++ TableSpec.getName spec)
                    , checked (table.addMode == mode)
                    , Events.onClick (Actions.setAddMode (TableSpec.getLens spec) (TableSpec.getDefaultRecord spec model) mode)
                    ]
                    []
                , Html.text label
                ]

        modeSelector =
            Html.div [ class "form-mode-selector" ]
                [ radioButton AddNew "Create new"
                , radioButton LinkExisting "Link existing"
                ]

        viewSelectExisting state =
            let
                availableItems =
                    if state.active || not (String.isEmpty state.input) then
                        Model.Lib.linkCandidates model parentId
                            |> List.map
                                (\( ref, label ) ->
                                    { id = Just ref.id, name = label, mProjectId = Nothing, ref = Just ref }
                                )
                            |> List.filter (\item -> not (List.any (\chosen -> chosen.ref == item.ref) state.selected))

                    else
                        []

                toItemTooltip item =
                    item.ref
                        |> Maybe.unwrap []
                            (\ref ->
                                Model.Lib.entityOtherParents (Model.getProjectIndex model) ref.kind ref.id Nothing
                                    |> List.map (\linkedParentId -> "Currently in " ++ Model.Lib.canonicalNamePath model linkedParentId)
                            )
            in
            Select.view
                { optic = TableSpec.getLens spec << selectExistingSteps
                , selectState = state
                , selected_ = state.selected
                , matches = Select.rankLabels .name state.input availableItems
                , readOnly = False
                , hasChanged = False
                , label = "Link existing"
                , mHint = Just "Pick steps and folders to link into this folder"
                , placeholder = ""
                , inputIcon = Nothing
                , toInputItemName = .name
                , toInputItemTooltip = toItemTooltip
                , onInputItemClick = \_ -> Nothing
                , related = []
                , statusNotice = Nothing
                , emptyNotice = Nothing
                , toMenuItemName = .name
                , toMenuItemId = \_ -> Nothing
                , toMenuItemTooltip = toItemTooltip
                , onChange = Flow.pure ()
                , onInputChange = \_ -> Flow.pure ()
                , onRemove = \_ -> Flow.pure ()
                , activeAfterSelect = True
                , clearInputAfterSelect = True
                , onSelect = \_ _ -> Flow.pure ()
                , alignRight = False
                , inputItemStyle = \_ -> []
                }

        headerTitle =
            if readOnly then
                "Inspect Parameters"

            else
                let
                    displayName =
                        TableSpec.getDisplayName spec
                in
                case ( editing, table.addMode ) of
                    ( False, AddNew ) ->
                        "Create new " ++ displayName

                    ( False, LinkExisting ) ->
                        "Link existing"

                    ( True, _ ) ->
                        "Edit " ++ displayName

        closeAction =
            Actions.toggleAddOrEditRecordForm spec record.id
    in
    Html.div [ class "table-form-wrapper", id (TableSpec.formId spec) ]
        [ Html.div
            (formClasses
                :: (if readOnly then
                        []

                    else
                        [ upsertOnEnter spec ]
                   )
            )
            [ Html.div [ class "loading-wrapper" ]
                [ Html.header [ class "form-header" ] [ Html.text headerTitle ]
                , Html.viewMaybe
                    (\d -> Html.p [ class "form-intro" ] [ Html.text d ])
                    (if editing || table.addMode == AddNew then
                        TableSpec.getDescription spec

                     else
                        Nothing
                    )
                , Html.div [ class "form-body" ]
                    [ Html.viewIf (not editing) modeSelector
                    , Html.viewIfLazy (not editing && table.addMode == LinkExisting) <|
                        \() -> viewSelectExisting table.selectExistingSteps
                    , Html.viewIf (not editing && table.addMode == AddNew || editing) nameInput
                    , Html.viewIf (not editing && table.addMode == AddNew || editing) noteInput
                    , Html.viewIf ((not editing && table.addMode == AddNew || editing) && not (List.isEmpty extraFields)) <|
                        Html.div [ class "form-group" ] extraFields
                    , extraSection
                    , Html.div [ class "form-actions" ]
                        [ Html.viewIf (not readOnly) <|
                            Html.button [ id "save-button", Events.onClick (TableSpec.getUpsertRecord spec), class "btn", disabled table.isUpdating ]
                                [ Html.text "Save" ]
                        , Html.button [ Events.onClick closeAction, class "btn" ]
                            [ Html.text
                                (if readOnly then
                                    "Close"

                                 else
                                    "Cancel"
                                )
                            ]
                        ]
                    ]
                , Html.viewIf savingInFlight <|
                    Html.div [ class "loading-overlay" ] [ iconCustom True "progress_activity" [ class "loading-icon" ] ]
                ]
            ]
        ]


upsertOnEnter : TableSpec (BaseRecord a) -> Html.Attribute (Flow Model ())
upsertOnEnter spec =
    let
        targetDecoder =
            Decode.map2
                (\tag id -> { tag = tag, id = id })
                (Decode.at [ "target", "tagName" ] Decode.string)
                (Decode.at [ "target", "id" ] Decode.string |> Decode.maybe |> Decode.map (Maybe.withDefault ""))

        allowEnter target =
            target.tag /= "TEXTAREA" && target.id /= "save-button" && target.id /= "select-input" && not (FormInputs.isSrcFileDraftNameInputId target.id) && not (String.endsWith "-list-input" target.id)
    in
    Events.on "keydown" <|
        Keyboard.decodeCombinations
            [ ( Keyboard.enter
              , Decode.field "target" (Decode.whenNotInside (Decode.hasClass "code-input") (TableSpec.getUpsertRecord spec)) |> Decode.when targetDecoder allowEnter
              )
            ]


viewProjectExtraFormFields : Model -> A_Traversal Model (Table ProjectRecord) -> List (Html (Flow Model ()))
viewProjectExtraFormFields model tableLens =
    let
        mEdited =
            try (remkT tableLens << edited << just) model

        mPresets =
            ApiData.toMaybe (Model.getPresets model)

        mStepConfig =
            ApiData.toMaybe (Model.getStepConfig model)
    in
    case ( mEdited, mPresets, mStepConfig ) of
        ( Just edited_, Just presets_, Just stepConfig_ ) ->
            let
                source =
                    edited_.templateSource

                effective =
                    Model.effectiveTemplates presets_ source

                sortedTemplates =
                    Dict.keys stepConfig_ |> List.sort

                templateIdMap =
                    sortedTemplates
                        |> List.indexedMap (\i n -> ( n, i ))
                        |> Dict.fromList

                templateItem name_ =
                    { id = Dict.get name_ templateIdMap
                    , name = name_
                    , mProjectId = Nothing
                    , ref = Nothing
                    }

                templateLabel name_ =
                    Dict.get name_ stepConfig_
                        |> Maybe.andThen .displayName
                        |> Maybe.withDefault name_

                presetLabel name_ =
                    Dict.get name_ presets_ |> Maybe.unwrap name_ .displayName

                customSentinel =
                    "__custom__"

                sortedPresetNames =
                    Dict.toList presets_
                        |> List.sortBy (Tuple.second >> .sortKey >> Maybe.withDefault 999999)
                        |> List.map Tuple.first

                presetIdMap =
                    customSentinel
                        :: sortedPresetNames
                        |> List.indexedMap (\i n -> ( n, i ))
                        |> Dict.fromList

                presetItem name_ =
                    { id = Dict.get name_ presetIdMap
                    , name = name_
                    , mProjectId = Nothing
                    , ref = Nothing
                    }

                presetMenuLabel name_ =
                    if name_ == customSentinel then
                        "Custom (no preset)"

                    else
                        presetLabel name_

                availablePresets =
                    customSentinel
                        :: sortedPresetNames
                        |> List.map presetItem

                onPickPreset item =
                    if item.name == customSentinel then
                        Actions.chooseProjectCustom tableLens

                    else
                        Actions.chooseProjectPreset tableLens item.name

                presetStateLens =
                    remkT tableLens << edited << just << presetSelect

                rawPresetState =
                    try presetStateLens model |> Maybe.withDefault Select.initSelectState

                presetDisplayState =
                    if rawPresetState.active then
                        rawPresetState

                    else
                        let
                            currentPresetLabel =
                                case source of
                                    FromPreset n ->
                                        presetLabel n

                                    CustomTemplates _ ->
                                        "Custom (no preset)"
                        in
                        { rawPresetState | input = currentPresetLabel }

                presetPicker =
                    Select.view
                        { optic = presetStateLens
                        , selectState = presetDisplayState
                        , selected_ = []
                        , matches = Select.rankLabels (.name >> presetMenuLabel) presetDisplayState.input availablePresets
                        , readOnly = False
                        , hasChanged = False
                        , label = "Preset"
                        , mHint = Nothing
                        , placeholder = "Pick a preset..."
                        , inputIcon = Nothing
                        , toInputItemName = .name >> presetMenuLabel
                        , toInputItemTooltip = always []
                        , onInputItemClick = \_ -> Nothing
                        , related = []
                        , statusNotice = Nothing
                        , emptyNotice = Nothing
                        , toMenuItemName = .name >> presetMenuLabel
                        , toMenuItemId = \_ -> Nothing
                        , toMenuItemTooltip = always []
                        , onChange = Flow.pure ()
                        , onInputChange = \_ -> Flow.pure ()
                        , onRemove = \_ -> Flow.pure ()
                        , activeAfterSelect = False
                        , clearInputAfterSelect = False
                        , onSelect = always onPickPreset
                        , alignRight = False
                        , inputItemStyle = \_ -> []
                        }

                selectedItems =
                    List.map templateItem effective

                availableItems =
                    sortedTemplates
                        |> List.filter (\t -> not (List.member t effective))
                        |> List.map templateItem

                stateLens =
                    remkT tableLens << edited << just << templatesSelect

                templatesState =
                    try stateLens model |> Maybe.withDefault Select.initSelectState

                templatesSelectView =
                    Select.view
                        { optic = stateLens
                        , selectState = templatesState
                        , selected_ = selectedItems
                        , matches = Select.rankLabels (.name >> templateLabel) templatesState.input availableItems
                        , readOnly = False
                        , hasChanged = False
                        , label = "Templates"
                        , mHint = Nothing
                        , placeholder =
                            if List.isEmpty selectedItems then
                                "Pick a template..."

                            else
                                ""
                        , inputIcon = Nothing
                        , toInputItemName = .name >> templateLabel
                        , toInputItemTooltip = always []
                        , onInputItemClick = \_ -> Nothing
                        , related = []
                        , statusNotice = Nothing
                        , emptyNotice = Nothing
                        , toMenuItemName = .name >> templateLabel
                        , toMenuItemId = \_ -> Nothing
                        , toMenuItemTooltip = always []
                        , onChange = Flow.pure ()
                        , onInputChange = \_ -> Flow.pure ()
                        , onRemove = .name >> Actions.removeProjectTemplate tableLens
                        , activeAfterSelect = True
                        , clearInputAfterSelect = True
                        , onSelect = always (.name >> Actions.addProjectTemplate tableLens)
                        , alignRight = False
                        , inputItemStyle = .name >> stringToColor >> style "background-color" >> List.singleton
                        }
            in
            [ presetPicker, templatesSelectView ]

        _ ->
            [ Html.span [ class "shimmer-text shimmer-text--medium-contrast" ] [ Html.text "Loading presets..." ] ]


viewStepExtraFormFields : Model -> Bool -> String -> StepType -> Html (Flow Model ())
viewStepExtraFormFields model readOnly tableId stepDef =
    let
        argsLens =
            Lenses.stepFormsAt tableId << edited << just << args

        mEditedId =
            try (Lenses.stepFormsAt tableId << edited << just) model
                |> Maybe.andThen .id

        otherSteps =
            Dict.values (Model.getSteps model)
                |> List.filter (\step -> Maybe.unwrap True (\editedId -> step.id /= Just editedId) mEditedId)

        allSteps mTypes =
            otherSteps
                |> List.filter (\step -> Maybe.unwrap True (List.member step.type_) mTypes)

        allStepsById =
            Model.getSteps model

        getStep id =
            id |> Maybe.andThen (\i -> Dict.get i allStepsById)

        originalRecord =
            try (Lenses.stepFormsAt tableId << edited << just) model
                |> Maybe.andThen .id
                |> Maybe.andThen (\id_ -> try (stepRecordById id_) model)

        stepConfig_ =
            Model.getStepConfig model |> ApiData.toMaybe |> Maybe.withDefault Dict.empty

        typeDisplayName typeName =
            Dict.get typeName stepConfig_
                |> Maybe.andThen .displayName
                |> Maybe.withDefault typeName

        currentRouteCommit =
            Route.viewedCommit (Model.getRoute model).page

        noticesForField paramName =
            mEditedId
                |> Maybe.map (\stepId -> Model.stepLogKey stepId currentRouteCommit)
                |> Maybe.andThen (\key -> Dict.get key (Model.getNotices model))
                |> Maybe.andThen ApiData.toMaybe
                |> Maybe.withDefault []
                |> List.filter (\notice -> notice.field == Just paramName && notice.severity == Model.Info)

        currentFolderPath =
            try Lenses.currentProjectPath model |> Maybe.withDefault []

        stepRefValue stepId =
            TStepValue { path = currentFolderPath, step = stepId }

        buildStepSelect cfg { selectedStepIds, onSelectStep, onRemoveStep, activeAfterSelect, mAllowedStepTypes } =
            let
                stateLens =
                    Lenses.stepFormsAt tableId
                        << argSelectStates
                        << lens "keyWithDefault" (Dict.get cfg.stateKey >> Maybe.withDefault Select.initSelectState) (\d v -> Dict.insert cfg.stateKey v d)

                selectState =
                    try stateLens model |> Maybe.withDefault Select.initSelectState

                selectedItems =
                    selectedStepIds
                        |> List.map
                            (\stepId ->
                                { id = Just stepId
                                , name =
                                    case getStep (Just stepId) of
                                        Nothing ->
                                            "#" ++ String.fromInt stepId ++ " (missing)"

                                        Just step ->
                                            step.name
                                , mProjectId = Nothing
                                , ref = Nothing
                                }
                            )

                selectedIds =
                    List.map .id selectedItems

                availableItems =
                    if selectState.active || not (String.isEmpty selectState.input) then
                        let
                            projectStepIds =
                                Model.Lib.currentProjectStepIds model
                        in
                        allSteps mAllowedStepTypes
                            |> List.filterMap (\step -> step.id |> Maybe.filter (\id -> Set.member id projectStepIds) |> Maybe.map (\id -> { id = Just id, name = step.name, mProjectId = Nothing, ref = Nothing }))
                            |> List.filter (\item -> not (List.member item.id selectedIds))

                    else
                        []

                stepIdTooltip prefix =
                    .id
                        >> Maybe.unwrap []
                            (\id ->
                                [ prefix
                                    ++ String.fromInt id
                                    ++ (getStep (Just id)
                                            |> Maybe.unwrap "" (\step -> " — " ++ typeDisplayName step.type_)
                                       )
                                ]
                            )

                toInputTooltip =
                    stepIdTooltip "Open step #"

                toMenuTooltip =
                    stepIdTooltip "Step ID: "

                menuLabel item =
                    Maybe.map2 (\id s -> "[" ++ String.fromInt id ++ "] [" ++ typeDisplayName s.type_ ++ "] " ++ item.name) item.id (getStep item.id) |> Maybe.withDefault item.name
            in
            Select.view
                { optic = stateLens
                , selectState = selectState
                , selected_ = selectedItems
                , matches = Select.rankLabels menuLabel selectState.input availableItems
                , readOnly = cfg.readOnly
                , hasChanged = cfg.changed
                , label = cfg.label
                , mHint = cfg.hint
                , placeholder = ""
                , inputIcon = Nothing
                , toInputItemName = .name
                , toInputItemTooltip = toInputTooltip
                , onInputItemClick = .id >> Maybe.map Actions.openStep
                , related = []
                , statusNotice = Nothing
                , emptyNotice = Nothing
                , toMenuItemName = menuLabel
                , toMenuItemId = \_ -> Nothing
                , toMenuItemTooltip = toMenuTooltip
                , onChange = Flow.pure ()
                , onInputChange = \_ -> Flow.pure ()
                , onRemove = .id >> Maybe.unwrap (Flow.pure ()) onRemoveStep
                , activeAfterSelect = activeAfterSelect
                , clearInputAfterSelect = True
                , onSelect = always (.id >> Maybe.unwrap (Flow.pure ()) onSelectStep)
                , alignRight = False
                , inputItemStyle = \item -> getStep item.id |> Maybe.map (.type_ >> stringToColor >> style "background-color") |> Maybe.toList
                }

        viewValue cfg rawGet rawSet =
            let
                get =
                    rawGet model

                items =
                    case get of
                        Just (TListValue xs) ->
                            xs

                        _ ->
                            []

                currentDict =
                    case get of
                        Just (TRecordValue d) ->
                            d

                        _ ->
                            Dict.empty

                setItems =
                    rawSet << Just << TListValue

                updateTypedItems change =
                    Actions.readArgValue cfg.id cfg.widget (TListValue items)
                        |> Flow.andThen
                            (\typed ->
                                case typed of
                                    TListValue typedItems ->
                                        setItems (change typedItems)

                                    _ ->
                                        setItems (change items)
                            )

                addItem value =
                    updateTypedItems (\current -> current ++ [ value ]) |> Flow.seq (focus cfg.id)

                removeItem idx =
                    updateTypedItems (List.removeAt idx) |> Flow.seq (focus cfg.id)

                addString rawValue =
                    let
                        trimmed =
                            String.trim rawValue
                    in
                    addItem (TStringValue trimmed)
                        |> Flow.when (not <| String.isEmpty trimmed)

                stringValues =
                    List.filterMap
                        (\v ->
                            case v of
                                TStringValue s ->
                                    Just s

                                _ ->
                                    Nothing
                        )
                        items

                asTags values =
                    List.map (\s -> { body = Html.text s, route = Nothing, backgroundColor = Nothing }) values

                stringValue =
                    Maybe.withDefault "" (Maybe.andThen (try tStringValue) get)

                textEditor editor =
                    editor
                        { label = cfg.label
                        , mHint = cfg.hint
                        , placeholder = cfg.label
                        , initialValue = stringValue
                        , tracked = cfg.tracked
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        }

                viewAutocompleteList hook =
                    let
                        stateKey =
                            cfg.stateKey

                        autocompleteState =
                            Dict.get stateKey (Model.getAutocomplete model)
                                |> Maybe.withDefault Model.initAutocompleteState

                        withAutocompleteRequest query send =
                            cfg.context
                                |> Flow.andThen
                                    (\context ->
                                        send
                                            { template = tableId
                                            , autocomplete = hook
                                            , context = context
                                            , query = query
                                            , limit = 25
                                            }
                                    )
                    in
                    autocompleteListField
                        { label = cfg.label
                        , mHint = cfg.hint
                        , selectedStrings = stringValues
                        , validity = Actions.autocompleteValueValidity stateKey model
                        , suggestions = autocompleteState.suggestions
                        , activeIndex = autocompleteState.activeIndex
                        , onQueryChange =
                            \query -> withAutocompleteRequest query (Actions.fetchAutocomplete stateKey currentRouteCommit)
                        , onSuggestionSelect =
                            \suggestion ->
                                Actions.clearAutocomplete stateKey
                                    |> Flow.seq (addString suggestion)
                        , onAddItem =
                            \val ->
                                withAutocompleteRequest (String.trim val) (Flow.async << Actions.checkAutocompleteValue stateKey currentRouteCommit)
                                    |> Flow.seq (Actions.clearAutocomplete stateKey)
                                    |> Flow.seq (addString val)
                        , onRemoveIndex = removeItem
                        , onActiveIndexChange =
                            \newIndex ->
                                Flow.over Lenses.autocomplete
                                    (Dict.insert stateKey
                                        { autocompleteState | activeIndex = newIndex }
                                    )
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        , hasChanged = cfg.changed
                        , query = autocompleteState.query
                        }

                viewTokenList =
                    listField
                        { label = cfg.label
                        , mHint = cfg.hint
                        , tags = asTags stringValues
                        , onAdd = addString
                        , onRemoveLast = removeItem (List.length items - 1)
                        , onRemoveIndex = removeItem
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        , hasChanged = cfg.changed
                        }

                viewRows element =
                    let
                        rowCount =
                            String.fromInt (List.length items)
                    in
                    Html.div [ class "form-field" ]
                        [ Html.label [ class "form-label" ] [ Html.text cfg.label ]
                        , Html.Keyed.node "div"
                            [ class "record-list" ]
                            (List.indexedMap
                                (\idx ( rowId, item ) ->
                                    ( rowCount ++ "/" ++ rowId
                                    , Html.div [ class "record-item" ]
                                        [ Html.div [ class "record-item-fields" ]
                                            [ viewValue
                                                { label = cfg.label
                                                , hint = Nothing
                                                , stateKey = cfg.stateKey ++ "#" ++ String.fromInt idx
                                                , id = rowId
                                                , changed = False
                                                , tracked = False
                                                , readOnly = cfg.readOnly
                                                , context = Actions.readArgValue rowId element item |> Flow.map contextOfRecord
                                                , widget = element
                                                }
                                                (\_ -> Just item)
                                                (\mValue ->
                                                    setItems
                                                        (List.updateAt idx (\old -> Maybe.withDefault old mValue) items)
                                                )
                                            ]
                                        , Html.viewIf (not cfg.readOnly) <|
                                            Html.button
                                                [ Events.onClick (removeItem idx)
                                                , class "remove-record-btn"
                                                , attribute "type" "button"
                                                ]
                                                [ icon True "remove" ]
                                        ]
                                    )
                                )
                                (FormInputs.listRows cfg.id items)
                                ++ (if cfg.readOnly then
                                        []

                                    else
                                        [ ( "add"
                                          , Html.button
                                                [ Events.onClick (addItem (FormInputs.defaultArgValue element))
                                                , class "add-record-btn"
                                                , attribute "type" "button"
                                                ]
                                                [ Html.text ("Add " ++ cfg.label) ]
                                          )
                                        ]
                                   )
                            )
                        ]

                contextOfRecord value =
                    case value of
                        TRecordValue recordDict ->
                            Dict.foldl
                                (\k v acc ->
                                    case v of
                                        TEnumValue s ->
                                            Dict.insert k s acc

                                        TStringValue s ->
                                            Dict.insert k s acc

                                        _ ->
                                            acc
                                )
                                Dict.empty
                                recordDict

                        _ ->
                            Dict.empty
            in
            case cfg.widget of
                WText _ ->
                    textEditor textField

                WDatetime ->
                    textEditor textField

                WTextarea ->
                    textArea
                        { label = cfg.label
                        , mHint = cfg.hint
                        , placeholder = ""
                        , initialValue = stringValue
                        , tracked = cfg.tracked
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        }

                WCode language ->
                    codeField
                        { label = cfg.label
                        , mHint = cfg.hint
                        , initialValue = stringValue
                        , tracked = cfg.tracked
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        , language = language
                        }

                WCommand prefix ->
                    commandField
                        { label = cfg.label
                        , mHint = cfg.hint
                        , placeholder = cfg.label
                        , initialValue = stringValue
                        , tracked = cfg.tracked
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        , commandPrefix = prefix
                        }

                WNumber ->
                    numberField
                        { label = cfg.label
                        , mHint = cfg.hint
                        , placeholder = cfg.label
                        , value = Maybe.withDefault "" (Maybe.map String.fromInt (Maybe.andThen (try tIntValue) get))
                        , onInput = String.toInt >> Maybe.map (TIntValue >> Just >> rawSet) >> Maybe.withDefault Flow.none
                        , hasChanged = cfg.changed
                        , readOnly = cfg.readOnly
                        , id = cfg.id
                        }

                WCheckbox ->
                    formField
                        { label = cfg.label, mHint = cfg.hint, id = cfg.id }
                        (Html.input
                            [ Html.Attributes.type_ "checkbox"
                            , id cfg.id
                            , checked (Maybe.withDefault False (Maybe.andThen (try tBoolValue) get))
                            , Events.onCheck (TBoolValue >> Just >> rawSet)
                            , class "form-checkbox"
                            , classList [ ( "field-changed", cfg.changed ) ]
                            ]
                            []
                        )

                WSelect options ->
                    formField
                        { label = cfg.label, mHint = cfg.hint, id = cfg.id }
                        (Html.select
                            [ id cfg.id
                            , class "form-input"
                            , classList [ ( "field-changed", cfg.changed ) ]
                            , disabled cfg.readOnly
                            , Events.onInput (TEnumValue >> Just >> rawSet)
                            ]
                            (List.map
                                (\( value_, label_ ) ->
                                    Html.option
                                        [ value value_
                                        , selected (Maybe.andThen (try tEnumValue) get == Just value_)
                                        ]
                                        [ Html.text label_ ]
                                )
                                options
                            )
                        )

                WTokens mHook ->
                    mHook |> Maybe.map viewAutocompleteList |> Maybe.withDefault viewTokenList

                WList element ->
                    viewRows element

                WStep artifact_ ->
                    buildStepSelect cfg
                        { selectedStepIds = Maybe.toList (Maybe.andThen (try tStepId) get)
                        , onRemoveStep = always (rawSet Nothing)
                        , onSelectStep = rawSet << Just << stepRefValue
                        , activeAfterSelect = False
                        , mAllowedStepTypes = artifact_.accepts
                        }

                WSteps artifact_ ->
                    buildStepSelect cfg
                        { selectedStepIds = List.filterMap (try tStepId) items
                        , onRemoveStep = \stepId -> setItems (List.filter (\stepValue -> try tStepId stepValue /= Just stepId) items)
                        , onSelectStep = \stepId -> setItems (items ++ [ stepRefValue stepId ])
                        , activeAfterSelect = True
                        , mAllowedStepTypes = artifact_.accepts
                        }

                WRecord recordFields ->
                    Html.div [ class "record-item-fields" ]
                        (List.map
                            (\input ->
                                viewValue
                                    { label = Maybe.withDefault input.field.name input.field.label
                                    , hint = Nothing
                                    , stateKey = cfg.stateKey ++ "." ++ input.field.name
                                    , id = input.id
                                    , changed = False
                                    , tracked = False
                                    , readOnly = cfg.readOnly
                                    , context = cfg.context
                                    , widget = input.field.widget
                                    }
                                    (\_ -> input.value)
                                    (\mValue ->
                                        rawSet <|
                                            Just <|
                                                TRecordValue <|
                                                    case mValue of
                                                        Just fieldValue ->
                                                            Dict.insert input.field.name fieldValue currentDict

                                                        Nothing ->
                                                            Dict.remove input.field.name currentDict
                                    )
                            )
                            (FormInputs.fieldInputs cfg.id recordFields currentDict)
                        )

        viewField : FormInputs.FieldInput -> Html (Flow Model ())
        viewField input =
            let
                field =
                    input.field

                fieldLabel =
                    Maybe.withDefault field.name field.label

                fieldNotices =
                    noticesForField field.name

                fieldHint =
                    if String.isEmpty field.help then
                        Nothing

                    else
                        Just field.help

                fieldId =
                    case field.widget of
                        WTokens _ ->
                            input.id ++ "-list-input"

                        _ ->
                            input.id

                tracked =
                    not readOnly && not field.readOnly && Maybe.isJust originalRecord

                fieldHasChanged =
                    tracked && fieldChanged (try (args << key field.name)) (try (argsLens << key field.name) model) originalRecord

                viewFieldNotice notice =
                    Html.div [ class "field-notice", class "field-notice-info" ]
                        [ iconCustom True "info" [ class "field-notice-icon" ]
                        , Html.div [ class "field-notice-markdown" ] <| Markdown.plain notice.message
                        ]
            in
            Html.div [ class "field-with-notices" ]
                [ viewValue
                    { label = fieldLabel
                    , hint = fieldHint
                    , stateKey = tableId ++ ":" ++ field.name
                    , id = fieldId
                    , changed = fieldHasChanged
                    , tracked = tracked
                    , readOnly = readOnly || field.readOnly
                    , context = Flow.pure Dict.empty
                    , widget = field.widget
                    }
                    (\_ -> input.value)
                    (\mValue -> Flow.modify (set (argsLens << key field.name) mValue))
                , Html.viewIf (not (List.isEmpty fieldNotices)) <|
                    Html.div [ class "field-notices" ] (List.map viewFieldNotice fieldNotices)
                ]

        visibleFields fields =
            List.filter
                (\f -> not f.readOnly || Maybe.isJust (try (argsLens << key f.name) model))
                fields
    in
    Html.div [ class "form-group" ] <|
        List.map viewField
            (FormInputs.fieldInputs (FormInputs.argsInputId tableId mEditedId)
                (visibleFields (FormInputs.stepTypeFields stepDef))
                (try argsLens model |> Maybe.withDefault Dict.empty)
            )


viewStepNoteField : Model -> Bool -> String -> Html (Flow Model ())
viewStepNoteField model readOnly tableId =
    let
        mEdited =
            try (Lenses.stepFormsAt tableId << edited << just) model

        editingSavedRecord =
            mEdited
                |> Maybe.andThen .id
                |> Maybe.andThen (\id_ -> try (stepRecordById id_) model)
                |> Maybe.isJust

        noteInputId =
            FormInputs.noteInputId tableId (Maybe.andThen .id mEdited)
    in
    formField { label = "Note", mHint = Nothing, id = noteInputId }
        (Html.textarea
            ([ placeholder "Notes about this step..."
             , class "form-input"
             , class "form-input-note"
             , readonly readOnly
             , id noteInputId
             ]
                ++ FormInputs.uncontrolled (Maybe.unwrap "" .note mEdited) (not readOnly && editingSavedRecord)
            )
            []
        )


viewLabelWithHint : { label : String, mHint : Maybe String, htmlFor : String } -> Html msg
viewLabelWithHint { label, mHint, htmlFor } =
    case mHint of
        Nothing ->
            Html.label [ class "form-label", for htmlFor ] [ Html.text label ]

        Just hint ->
            Html.div [ class "form-label-group" ]
                [ Html.label [ class "form-label", for htmlFor ] [ Html.text label ]
                , Html.small [ class "form-hint" ] [ Html.text hint ]
                ]


formField : { r | label : String, mHint : Maybe String, id : String } -> Html (Flow Model ()) -> Html (Flow Model ())
formField config inputEl =
    Html.Keyed.node "div"
        [ class "form-field" ]
        [ ( "label", viewLabelWithHint { label = config.label, mHint = config.mHint, htmlFor = config.id } )
        , ( config.id, inputEl )
        ]


textField :
    { label : String
    , mHint : Maybe String
    , placeholder : String
    , initialValue : String
    , tracked : Bool
    , readOnly : Bool
    , id : String
    }
    -> Html (Flow Model ())
textField config =
    formField config
        (Html.input
            ([ type_ "text"
             , placeholder config.placeholder
             , class "form-input"
             , readonly config.readOnly
             , id config.id
             ]
                ++ FormInputs.uncontrolled config.initialValue config.tracked
            )
            []
        )


numberField :
    { label : String
    , mHint : Maybe String
    , placeholder : String
    , value : String
    , onInput : String -> Flow Model ()
    , hasChanged : Bool
    , readOnly : Bool
    , id : String
    }
    -> Html (Flow Model ())
numberField config =
    formField config
        (Html.input
            [ type_ "text"
            , value config.value
            , Events.onInput config.onInput
            , placeholder config.placeholder
            , class "form-input"
            , classList [ ( "field-changed", config.hasChanged ) ]
            , readonly config.readOnly
            , id config.id
            ]
            []
        )


commandField :
    { label : String
    , mHint : Maybe String
    , placeholder : String
    , initialValue : String
    , tracked : Bool
    , readOnly : Bool
    , id : String
    , commandPrefix : String
    }
    -> Html (Flow Model ())
commandField config =
    formField config
        (Html.div
            [ class "command-input"
            , classList [ ( "disabled", config.readOnly ) ]
            ]
            [ Html.span [ class "command-input-prefix" ] [ Html.text config.commandPrefix ]
            , Html.textarea
                ([ placeholder config.placeholder
                 , class "command-input-textarea"
                 , rows 1
                 , attribute "data-auto-resize" "true"
                 , spellcheck False
                 , readonly config.readOnly
                 , id config.id
                 ]
                    ++ FormInputs.uncontrolled config.initialValue config.tracked
                )
                []
            ]
        )


textArea :
    { label : String
    , mHint : Maybe String
    , placeholder : String
    , initialValue : String
    , tracked : Bool
    , readOnly : Bool
    , id : String
    }
    -> Html (Flow Model ())
textArea config =
    formField config
        (Html.textarea
            ([ placeholder config.placeholder
             , class "form-input"
             , class "form-input-textarea"
             , readonly config.readOnly
             , id config.id
             , rows 1
             , attribute "data-auto-resize" "true"
             ]
                ++ FormInputs.uncontrolled config.initialValue config.tracked
            )
            []
        )


codeField :
    { label : String
    , mHint : Maybe String
    , initialValue : String
    , tracked : Bool
    , readOnly : Bool
    , id : String
    , language : String
    }
    -> Html (Flow Model ())
codeField config =
    formField config
        (Html.node "code-editor"
            ([ class "code-input"
             , classList [ ( "disabled", config.readOnly ) ]
             , readonly config.readOnly
             , id config.id
             , attribute "language" config.language
             , attribute "aria-label" config.label
             ]
                ++ FormInputs.uncontrolled config.initialValue config.tracked
            )
            []
        )


listField :
    { label : String
    , mHint : Maybe String
    , tags :
        List
            { body : Html (Flow Model ())
            , route : Maybe Route
            , backgroundColor : Maybe String
            }
    , onAdd : String -> Flow Model ()
    , onRemoveLast : Flow Model ()
    , onRemoveIndex : Int -> Flow Model ()
    , readOnly : Bool
    , id : String
    , hasChanged : Bool
    }
    -> Html (Flow Model ())
listField config =
    formField config (listFieldTagWrapper config)


autocompleteListField :
    { label : String
    , mHint : Maybe String
    , selectedStrings : List String
    , validity : String -> ApiData Bool
    , suggestions : ApiData (List String)
    , activeIndex : Int
    , onQueryChange : String -> Flow Model ()
    , onSuggestionSelect : String -> Flow Model ()
    , onAddItem : String -> Flow Model ()
    , onRemoveIndex : Int -> Flow Model ()
    , onActiveIndexChange : Int -> Flow Model ()
    , readOnly : Bool
    , id : String
    , hasChanged : Bool
    , query : String
    }
    -> Html (Flow Model ())
autocompleteListField config =
    let
        availableItems =
            case config.suggestions of
                Success items ->
                    items

                _ ->
                    []

        loading =
            case config.suggestions of
                Loading _ ->
                    True

                _ ->
                    False

        error =
            case config.suggestions of
                Error _ ->
                    Just "Could not load suggestions."

                _ ->
                    Nothing
    in
    Combobox.view
        { selected = config.selectedStrings
        , availableItems = availableItems
        , loading = loading
        , error = error
        , toKey = identity
        , toLabel = identity
        , isInvalid = ApiData.unwrap False not << config.validity
        , isPending = ApiData.foldVisible False (always True) (always False) (always False) << config.validity
        , onSelect = config.onSuggestionSelect
        , onRemove = config.onRemoveIndex
        , onCreate = config.onAddItem
        , onInput = config.onQueryChange
        , onActiveIndexChange =
            \newIndex ->
                config.onActiveIndexChange newIndex
                    |> Flow.seq (scrollAutocompleteSuggestion config.id newIndex)
        , inputValue = config.query
        , activeIndex = config.activeIndex
        , allowFreeText = True
        , readOnly = config.readOnly
        , placeholder = ""
        , id = config.id
        , hasChanged = config.hasChanged
        , label = config.label
        , mHint = config.mHint
        }


listFieldTagWrapper :
    { config
        | tags :
            List
                { body : Html (Flow Model ())
                , route : Maybe Route
                , backgroundColor : Maybe String
                }
        , onAdd : String -> Flow Model ()
        , onRemoveLast : Flow Model ()
        , onRemoveIndex : Int -> Flow Model ()
        , readOnly : Bool
        , id : String
        , hasChanged : Bool
    }
    -> Html (Flow Model ())
listFieldTagWrapper config =
    Html.Keyed.node "div"
        [ class "tag-wrapper"
        , class "form-input"
        , classList [ ( "field-changed", config.hasChanged ), ( "disabled", config.readOnly ) ]
        ]
        (List.indexedMap
            (\i t ->
                let
                    colorStyle =
                        Maybe.map (style "background-color") t.backgroundColor
                            |> Maybe.toList

                    chipBody =
                        case t.route of
                            Just route_ ->
                                Html.a
                                    ([ Route.href route_
                                     , class "tag"
                                     , style "text-decoration" "none"
                                     , style "color" "inherit"
                                     ]
                                        ++ colorStyle
                                    )
                                    [ t.body
                                    , Html.viewIf (not config.readOnly) <|
                                        iconCustom True
                                            "close_small"
                                            [ class "remove-selected-icon"
                                            , Events.preventDefaultOn "click" (Decode.succeed ( config.onRemoveIndex i, True ))
                                            ]
                                    ]

                            Nothing ->
                                Html.div (class "tag" :: colorStyle)
                                    [ t.body
                                    , Html.viewIf (not config.readOnly) <|
                                        iconCustom True
                                            "close_small"
                                            [ class "remove-selected-icon"
                                            , Events.onClick (config.onRemoveIndex i)
                                            ]
                                    ]
                in
                ( "tag-" ++ String.fromInt i
                , chipBody
                )
            )
            config.tags
            ++ (if config.readOnly then
                    []

                else
                    [ ( config.id ++ "-" ++ String.fromInt (List.length config.tags)
                      , let
                            handleKey =
                                let
                                    inputVal =
                                        Decode.at [ "target", "value" ] Decode.string

                                    inputEmpty =
                                        inputVal |> Decode.map (String.trim >> String.isEmpty)

                                    baseBindings =
                                        [ ( Keyboard.space
                                          , Decode.ifM (inputEmpty |> Decode.map not) (inputVal |> Decode.map (\v -> ( config.onAdd (String.trim v), True )))
                                          )
                                        , ( Keyboard.enter
                                          , Decode.ifM (inputEmpty |> Decode.map not) (inputVal |> Decode.map (\v -> ( config.onAdd (String.trim v), True )))
                                          )
                                        , ( Keyboard.backspace
                                          , Decode.ifM inputEmpty (Decode.succeed ( config.onRemoveLast, False ))
                                          )
                                        ]
                                in
                                Keyboard.decodeCombinations baseBindings
                        in
                        Html.input
                            [ id config.id
                            , type_ "text"
                            , Events.preventDefaultOn "keydown" handleKey
                            , Events.on "blur"
                                (Decode.at [ "target", "value" ] Decode.string
                                    |> Decode.map
                                        (\v ->
                                            if String.isEmpty (String.trim v) then
                                                Flow.none

                                            else
                                                config.onAdd (String.trim v)
                                        )
                                )
                            , class "list-field-input"
                            , attribute "autocomplete" "off"
                            ]
                            []
                      )
                    ]
               )
        )


fieldChanged : (b -> c) -> c -> Maybe b -> Bool
fieldChanged get currentValue maybeOriginal =
    maybeOriginal
        |> Maybe.map (\orig -> currentValue /= get orig)
        |> Maybe.withDefault False


viewIconButtonWithTooltip : String -> Bool -> String -> Flow Model () -> Html (Flow Model ())
viewIconButtonWithTooltip iconName filled tooltip action =
    Html.button
        [ Events.onClick action
        , class "icon-btn"
        , title tooltip
        ]
        [ icon filled iconName
        , Html.span [ class "icon-btn-text" ] [ Html.text tooltip ]
        ]


viewInactiveIconButtonWithTooltip : String -> String -> Html (Flow Model ())
viewInactiveIconButtonWithTooltip iconName tooltip =
    Html.button
        [ class "icon-btn icon-btn-inactive"
        , attribute "aria-disabled" "true"
        , attribute "aria-label" tooltip
        , title tooltip
        ]
        [ icon False iconName
        , Html.span [ class "icon-btn-text" ] [ Html.text tooltip ]
        ]


viewQuickCreateButton : Maybe String -> String -> Flow Model () -> Html (Flow Model ())
viewQuickCreateButton mIcon tooltip action =
    Html.button
        [ Events.onClick action
        , class "icon-btn quick-create-btn"
        , title tooltip
        ]
        [ Maybe.unwrap
            (icon False "add")
            (\iconName ->
                Html.span [ class "quick-create-glyph" ]
                    [ icon True iconName
                    , iconCustom False "add" [ class "quick-create-add-icon" ]
                    ]
            )
            mIcon
        , Html.span [ class "icon-btn-text" ] [ Html.text tooltip ]
        ]


viewRunButton : String -> Flow Model () -> Html (Flow Model ())
viewRunButton =
    viewIconButtonWithTooltip "play_arrow" True


viewStopButton : String -> Flow Model () -> Html (Flow Model ())
viewStopButton =
    viewIconButtonWithTooltip "stop" True


viewStoppingIndicator : Html (Flow Model ())
viewStoppingIndicator =
    Html.button
        [ class "icon-btn icon-btn-inactive"
        , attribute "aria-disabled" "true"
        , attribute "aria-label" "Stopping"
        , title "Stopping"
        ]
        [ iconCustom True "progress_activity" [ class "icon-btn-spinner" ]
        , Html.span [ class "icon-btn-text" ] [ Html.text "Stopping" ]
        ]


viewUploadButton : Flow Model () -> Html (Flow Model ())
viewUploadButton =
    viewIconButtonWithTooltip "upload_file" True "Upload files"


viewScratchButton : Flow Model () -> Html (Flow Model ())
viewScratchButton action =
    Html.button
        [ Events.onClick action
        , class "icon-btn"
        , title "Add files from a scratch directory"
        ]
        [ icon True "folder_copy"
        , Html.span [ class "icon-btn-text" ] [ Html.text "From scratch" ]
        ]


viewUploadProgress : Int -> UploadProgress -> Html (Flow Model ())
viewUploadProgress stepId { sent, size } =
    viewProgressBar "Uploading" { done = Just sent, total = Just size } (Just (Ingest.cancelUpload stepId))


viewIngestProgress : { done : Maybe Int, total : Maybe Int } -> Html (Flow Model ())
viewIngestProgress progress =
    viewProgressBar "Indexing files" progress Nothing


viewProgressBar : String -> { done : Maybe Int, total : Maybe Int } -> Maybe (Flow Model ()) -> Html (Flow Model ())
viewProgressBar activity { done, total } mCancel =
    let
        pct =
            Maybe.map2
                (\d t ->
                    if t == 0 then
                        0

                    else
                        toFloat d / toFloat t * 100
                )
                done
                total

        fillAttrs =
            case pct of
                Just value ->
                    [ style "width" (String.fromInt (round value) ++ "%") ]

                Nothing ->
                    [ class "upload-progress-fill--indeterminate" ]

        progressTitle =
            case pct of
                Just value ->
                    activity ++ " (" ++ String.fromInt (round value) ++ "%)"

                Nothing ->
                    activity ++ "…"
    in
    Html.div
        [ class "upload-progress"
        , title progressTitle
        ]
        [ Html.div [ class "upload-progress-bar" ]
            [ Html.div (class "upload-progress-fill" :: fillAttrs) [] ]
        , Html.viewMaybe (viewIconButtonWithTooltip "close" False "Cancel upload") mCancel
        ]


dirButton : Bool -> List String -> Int -> Html (Flow Model ())
dirButton isOpen dirPath recordId =
    viewIconButtonWithTooltip
        (if isOpen then
            "folder_open"

         else
            "folder"
        )
        True
        "Browse output files"
        (Actions.toggleOutputEntry recordId Nothing dirPath |> Flow.map (always ()))


recordAutocompleteStateKey : String -> String -> String -> List StepArgValue -> Int -> StepArgValue -> String
recordAutocompleteStateKey tableId paramName fieldName recordValues idx recordValue =
    let
        duplicateOrdinal =
            recordValues
                |> List.take idx
                |> List.filter ((==) recordValue)
                |> List.length
    in
    tableId
        ++ ":"
        ++ paramName
        ++ ":"
        ++ stepArgValueKey recordValue
        ++ ":"
        ++ String.fromInt duplicateOrdinal
        ++ ":"
        ++ fieldName


stepArgValueKey : StepArgValue -> String
stepArgValueKey value =
    let
        keyPart tag body =
            tag ++ String.fromInt (String.length body) ++ ":" ++ body
    in
    case value of
        TStringValue str ->
            keyPart "string" str

        TIntValue n ->
            keyPart "int" (String.fromInt n)

        TBoolValue b ->
            keyPart "bool"
                (if b then
                    "true"

                 else
                    "false"
                )

        TStepValue ref ->
            keyPart "step" (String.join "/" (List.map String.fromInt (ref.path ++ [ ref.step ])))

        TUploadHashValue hash ->
            keyPart "upload" hash

        TListValue values ->
            values
                |> List.map stepArgValueKey
                |> String.concat
                |> keyPart "list"

        TRecordValue fields ->
            fields
                |> Dict.toList
                |> List.map (\( name, fieldValue ) -> keyPart "field" name ++ stepArgValueKey fieldValue)
                |> String.concat
                |> keyPart "record"

        TEnumValue enumValue ->
            keyPart "enum" enumValue


scrollAutocompleteSuggestion : String -> Int -> Flow Model ()
scrollAutocompleteSuggestion comboboxId index =
    Flow.attemptTask
        (Scroll.scrollElementY
            (comboboxId ++ "-suggestions")
            (comboboxId ++ "-suggestion-" ++ String.fromInt index)
            0.5
            0
        )


focus : String -> Flow Model ()
focus =
    Flow.attemptTask << Dom.focus
