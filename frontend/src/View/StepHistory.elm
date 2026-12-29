module View.StepHistory exposing (viewStepHistoryPopover)

import Actions
import Api.ApiData exposing (ApiData(..))
import Extra.Http as Http
import Flow exposing (Flow)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Extra as Html
import Html.Lazy
import Iso8601
import Json.Decode as Decode
import Maybe.Extra as Maybe
import Model.Core as Model exposing (Model, StepHistory, StepHistoryRevision, StepHistoryState)
import Time.Distance
import View.GitDiff as GitDiff
import View.Icons exposing (iconCustom)
import View.Lib exposing (boolText, formatUtcMinute)


viewStepHistoryPopover : Model -> Html (Flow Model ())
viewStepHistoryPopover model =
    Html.div
        [ Attr.id Actions.stepHistoryPopoverId
        , Attr.class "step-history"
        , Attr.attribute "popover" "auto"
        , Attr.attribute "role" "dialog"
        , Attr.attribute "aria-labelledby" "step-history-title"
        , Events.on "toggle" (Decode.field "newState" Decode.string |> Decode.map Actions.stepHistoryToggled)
        ]
        (case Model.getStepHistory model of
            Just state ->
                [ viewContent model state ]

            Nothing ->
                []
        )


isRefreshing : StepHistoryState -> Bool
isRefreshing state =
    case state.data of
        Loading _ ->
            True

        _ ->
            False


viewContent : Model -> StepHistoryState -> Html (Flow Model ())
viewContent model state =
    Html.div [ Attr.class "step-history__content" ]
        (viewHeader state
            :: (case state.data of
                    NotAsked ->
                        [ viewLoading ]

                    Loading Nothing ->
                        [ viewLoading ]

                    Loading (Just history_) ->
                        viewHistory model state history_

                    Success history_ ->
                        viewHistory model state history_

                    Error error ->
                        [ Html.div [ Attr.class "storage-panel__empty storage-panel__empty--error", Attr.attribute "role" "alert" ]
                            [ Html.text ("Could not load history: " ++ Http.errorMessage error) ]
                        ]
               )
        )


viewHeader : StepHistoryState -> Html (Flow Model ())
viewHeader state =
    let
        refreshing =
            isRefreshing state
    in
    Html.div [ Attr.class "storage-panel__header" ]
        [ iconCustom False "history" [ Attr.attribute "aria-hidden" "true" ]
        , Html.strong [ Attr.id "step-history-title" ] [ Html.text "History" ]
        , Html.span [ Attr.class "storage-panel__revision-step" ] [ Html.text state.stepName ]
        , Html.span [ Attr.class "storage-panel__step-id" ] [ Html.text ("#" ++ String.fromInt state.stepId) ]
        , Html.div [ Attr.class "storage-panel__header-actions" ]
            [ Html.button
                [ Attr.class "icon-btn storage-panel__header-btn"
                , Attr.classList [ ( "storage-panel__refresh--spinning", refreshing ) ]
                , Attr.type_ "button"
                , Attr.disabled (refreshing || Actions.stepHistoryActionPending state)
                , Events.onClick Actions.refreshStepHistory
                , Attr.title "Refresh history"
                , Attr.attribute "aria-label" "Refresh history"
                ]
                [ iconCustom False "refresh" [ Attr.attribute "aria-hidden" "true" ] ]
            , Html.button
                [ Attr.class "icon-btn storage-panel__header-btn"
                , Attr.type_ "button"
                , Events.onClick Actions.closeStepHistory
                , Attr.title "Close history"
                , Attr.attribute "aria-label" "Close history"
                ]
                [ iconCustom False "close" [ Attr.attribute "aria-hidden" "true" ] ]
            ]
        ]


viewLoading : Html msg
viewLoading =
    Html.div [ Attr.class "storage-panel__empty", Attr.attribute "role" "status" ] [ Html.text "Loading history…" ]


viewHistory : Model -> StepHistoryState -> StepHistory -> List (Html (Flow Model ()))
viewHistory model state history_ =
    [ Html.viewIf history_.scanning <|
        Html.div [ Attr.class "storage-panel__notice", Attr.attribute "role" "status" ]
            [ Html.text "Still scanning older commits; output details may be incomplete." ]
    , if List.isEmpty history_.revisions then
        Html.div [ Attr.class "storage-panel__empty" ] [ Html.text "No changes found for this step." ]

      else
        Html.ol [ Attr.class "storage-panel__list step-history__list", Attr.attribute "aria-label" "Versions" ]
            (List.map (viewRevision model state) history_.revisions)
    ]


viewRevision : Model -> StepHistoryState -> StepHistoryRevision -> Html (Flow Model ())
viewRevision model state revision =
    let
        sha =
            revision.commit

        short =
            String.left 7 sha

        deleted =
            Model.stepHistoryDeleted revision

        action =
            Maybe.filter (.commit >> (==) sha) state.action

        pending kind =
            Maybe.unwrap False (\a -> a.pending && a.kind == kind) action

        busy =
            Actions.stepHistoryActionPending state || isRefreshing state

        comparing =
            Maybe.filter (.commit >> (==) sha) state.compare

        canRestore =
            Actions.stepHistoryCanRestore model state revision

        change =
            describeChange revision.changes

        historicalName =
            revision.name
                |> Maybe.map String.trim
                |> Maybe.filter (\name -> not (String.isEmpty name) && name /= state.stepName)

        time =
            case Iso8601.toTime revision.committedAt of
                Ok posix ->
                    { label = Time.Distance.inWords posix (Model.getNow model)
                    , exact = formatUtcMinute posix ++ " UTC"
                    }

                Err _ ->
                    { label = revision.committedAt, exact = revision.committedAt }

        diffLabel =
            if Maybe.isJust comparing then
                "Hide diff"

            else
                "View diff from " ++ short ++ " to current"

        restoreActions =
            if not canRestore then
                []

            else if state.restoreConfirm == Just sha then
                [ Html.button
                    [ Attr.class "icon-btn storage-panel__rev-action storage-panel__rev-action--armed"
                    , Attr.type_ "button"
                    , Attr.disabled busy
                    , Events.onClick (Actions.performHistoryAction Model.StepHistoryRestore sha)
                    , Attr.title ("Replace this step's settings and source files with " ++ short ++ " in a new commit. Other steps and outputs stay as they are.")
                    , Attr.attribute "aria-label" ("Confirm restoring version " ++ short)
                    ]
                    [ Html.text
                        (if pending Model.StepHistoryRestore then
                            "Restoring…"

                         else
                            "Restore"
                        )
                    ]
                , Html.button
                    [ Attr.class "icon-btn storage-panel__rev-action storage-panel__rev-action--cancel"
                    , Attr.type_ "button"
                    , Attr.disabled busy
                    , Events.onClick (Actions.requestStepHistoryRestore Nothing)
                    , Attr.title "Cancel restore"
                    , Attr.attribute "aria-label" ("Cancel restoring version " ++ short)
                    ]
                    [ iconCustom False "close" [ Attr.attribute "aria-hidden" "true" ] ]
                ]

            else
                [ actionButton
                    { icon = "restore"
                    , label = "Restore this version"
                    , modifier = ""
                    , pending = False
                    , disabled = busy
                    , onClick = Actions.requestStepHistoryRestore (Just sha)
                    }
                ]
    in
    Html.li []
        [ Html.div [ Attr.class "storage-panel__row step-history__row" ]
            [ if deleted then
                Html.span [ Attr.class "status-indicator-wrapper" ] []

              else
                viewAvailability revision.availability
            , Html.div [ Attr.class "storage-panel__revision-main" ]
                [ Html.div [ Attr.class "storage-panel__name-row" ]
                    [ viewCommit deleted busy (pending Model.StepHistoryView) sha short
                    , Html.viewIf (not (String.isEmpty (String.trim revision.subject))) <|
                        Html.span [ Attr.class "step-history__subject", Attr.title revision.subject ] [ Html.text revision.subject ]
                    , Html.viewIf revision.viewing <|
                        Html.span [ Attr.class "storage-panel__badge storage-panel__badge--info", Attr.title "The version you are viewing" ]
                            [ Html.text "Viewing" ]
                    , Html.viewIf revision.current <|
                        Html.span [ Attr.class "storage-panel__badge storage-panel__badge--info", Attr.title "Latest version of this step" ]
                            [ Html.text "Current" ]
                    ]
                , Html.div [ Attr.class "storage-panel__meta" ]
                    ([ Html.span [ Attr.title change.description ] [ Html.text change.label ] ]
                        ++ Maybe.unwrap []
                            (\oldName ->
                                [ separator
                                , Html.span [ Attr.title ("Step name at this version: " ++ oldName) ] [ Html.text ("was \"" ++ oldName ++ "\"") ]
                                ]
                            )
                            historicalName
                        ++ [ separator
                           , Html.node "time"
                                [ Attr.attribute "datetime" revision.committedAt
                                , Attr.title ("By " ++ revision.author ++ ", " ++ time.exact)
                                ]
                                [ Html.text time.label ]
                           ]
                    )
                , Html.viewMaybe
                    (\message -> Html.div [ Attr.class "storage-panel__error", Attr.attribute "role" "alert" ] [ Html.text message ])
                    (Maybe.andThen .error action)
                ]
            , Html.div [ Attr.class "storage-panel__rev-actions" ]
                ([ Html.button
                    [ Attr.class "icon-btn storage-panel__rev-action"
                    , Attr.classList [ ( "step-history__action--active", Maybe.isJust comparing ) ]
                    , Attr.type_ "button"
                    , Attr.disabled (isRefreshing state)
                    , Attr.attribute "aria-expanded" (boolText (Maybe.isJust comparing))
                    , Events.onClick (Actions.toggleStepHistoryCompare sha)
                    , Attr.title diffLabel
                    , Attr.attribute "aria-label" diffLabel
                    ]
                    [ iconCustom False "difference" [ Attr.attribute "aria-hidden" "true" ] ]
                 , Html.viewIf (not deleted && revision.kind /= Just Model.StorageUpload) <|
                    actionButton
                        { icon = "play_arrow"
                        , label = "Run this version"
                        , modifier = ""
                        , pending = pending Model.StepHistoryRun
                        , disabled = busy
                        , onClick = Actions.performHistoryAction Model.StepHistoryRun sha
                        }
                 , Html.viewIf (not deleted && Model.stepHistoryRewarmable revision) <|
                    actionButton
                        { icon = "mode_heat"
                        , label = "Rewarm this version's output"
                        , modifier = " storage-panel__rev-action--rewarm"
                        , pending = pending Model.StepHistoryRewarm
                        , disabled = busy
                        , onClick = Actions.performHistoryAction Model.StepHistoryRewarm sha
                        }
                 ]
                    ++ restoreActions
                )
            ]
        , Html.viewMaybe (viewDiff revision short) comparing
        ]


separator : Html msg
separator =
    Html.span [ Attr.class "storage-panel__meta-sep", Attr.attribute "aria-hidden" "true" ] [ Html.text "·" ]


viewCommit : Bool -> Bool -> Bool -> String -> String -> Html (Flow Model ())
viewCommit deleted busy pending sha short =
    let
        hash =
            [ Html.span [ Attr.class "step-review-revision-hash" ] [ Html.text short ] ]
    in
    if deleted then
        Html.span [ Attr.class "step-review-revision storage-panel__revision", Attr.title sha ] hash

    else
        Html.button
            [ Attr.class "step-review-revision storage-panel__revision"
            , Attr.type_ "button"
            , Attr.disabled busy
            , Attr.attribute "aria-busy" (boolText pending)
            , Events.onClick (Actions.performHistoryAction Model.StepHistoryView sha)
            , Attr.title ("Open this version read-only (" ++ sha ++ ")")
            , Attr.attribute "aria-label" ("Open version " ++ short)
            ]
            (if pending then
                hash ++ [ iconCustom False "progress_activity" [ Attr.class "icon-btn-spinner", Attr.attribute "aria-hidden" "true" ] ]

             else
                hash
            )


actionButton :
    { icon : String
    , label : String
    , modifier : String
    , pending : Bool
    , disabled : Bool
    , onClick : Flow Model ()
    }
    -> Html (Flow Model ())
actionButton config =
    Html.button
        [ Attr.class ("icon-btn storage-panel__rev-action" ++ config.modifier)
        , Attr.classList [ ( "storage-panel__rev-action--starting", config.pending ) ]
        , Attr.type_ "button"
        , Attr.disabled config.disabled
        , Events.onClick config.onClick
        , Attr.title config.label
        , Attr.attribute "aria-label" config.label
        ]
        [ if config.pending then
            iconCustom False "progress_activity" [ Attr.class "icon-btn-spinner", Attr.attribute "aria-hidden" "true" ]

          else
            iconCustom False config.icon [ Attr.attribute "aria-hidden" "true" ]
        ]


viewAvailability : Model.OutputAvailability -> Html msg
viewAvailability availability =
    let
        ( statusClass, label ) =
            case availability of
                Model.OutputAvailable ->
                    ( "status-success", "Output available" )

                Model.OutputUnavailable ->
                    ( "status-not-started", "No stored output for this version" )

                Model.OutputCold ->
                    ( "status-inputs-cold", "Output is frozen in cold storage" )

                Model.OutputFreezing ->
                    ( "status-inputs-cold", "Output is being frozen" )

                Model.OutputRewarming ->
                    ( "status-running", "Output is being rewarmed" )

                Model.OutputFailed ->
                    ( "status-failure", "Freezing or rewarming the output failed" )

                Model.OutputUnknown ->
                    ( "status-not-started", "Output status is unknown" )
    in
    Html.span
        [ Attr.class "status-indicator-wrapper"
        , Attr.title label
        , Attr.attribute "role" "img"
        , Attr.attribute "aria-label" label
        ]
        [ Html.span [ Attr.class ("status-indicator " ++ statusClass) ] [] ]


describeChange : List Model.StepHistoryChange -> { label : String, description : String }
describeChange changes =
    let
        has change =
            List.member change changes
    in
    if has Model.HistoryCreated then
        { label = "Added"
        , description =
            if has Model.HistorySource then
                "Step added with source files"

            else
                "Step added"
        }

    else if has Model.HistoryDeleted then
        { label = "Deleted", description = "Step deleted" }

    else if has Model.HistoryDefinition || has Model.HistorySource then
        { label = "Edited"
        , description =
            case ( has Model.HistoryDefinition, has Model.HistorySource ) of
                ( True, True ) ->
                    "Settings and source files changed"

                ( True, False ) ->
                    "Settings changed"

                _ ->
                    "Source files changed"
        }

    else if has Model.HistoryUpstream then
        { label = "Input changed"
        , description =
            if has Model.HistoryOutput then
                "An input step changed, giving this step a new output"

            else
                "An input step changed"
        }

    else if has Model.HistoryOutput then
        { label = "Output changed", description = "The output changed without an edit to this step, for example after a template update" }

    else
        { label = "Changed", description = "Changed" }


viewDiff : StepHistoryRevision -> String -> Model.StepHistoryCompareState -> Html msg
viewDiff revision short comparison =
    Html.div [ Attr.class "step-history__diff" ]
        [ Html.div [ Attr.class "storage-panel__meta" ] [ Html.text ("Settings and source files, " ++ short ++ " to current") ]
        , case comparison.diff of
            Success diff ->
                if String.isEmpty (String.trim diff) then
                    Html.div [ Attr.class "storage-panel__meta" ]
                        [ Html.text
                            (if revision.sameOutput == Just False then
                                "No differences, but the output differs."

                             else
                                "No differences."
                            )
                        ]

                else
                    Html.Lazy.lazy GitDiff.view diff

            Error error ->
                Html.div [ Attr.class "storage-panel__error", Attr.attribute "role" "alert" ]
                    [ Html.text ("Could not load the diff: " ++ Http.errorMessage error) ]

            _ ->
                Html.div [ Attr.class "storage-panel__meta", Attr.attribute "role" "status" ] [ Html.text "Loading diff…" ]
        ]
