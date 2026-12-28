module View.Main exposing (view)

import Accessors exposing (get, has, just, try)
import Actions
import Api.Api as Api
import Api.ApiData as ApiData exposing (ApiData(..), success)
import Browser
import Components.AgentPanel as AgentPanel
import Components.StatusBar as StatusBar
import Dict
import Extra.Accessors exposing (orElseT, where_)
import Extra.Http as Http
import Flow exposing (Flow)
import Html exposing (Html)
import Html.Attributes
import Html.Events
import Html.Extra as Html
import Html.Keyed
import Json.Decode as Decode
import Maybe.Extra as Maybe
import Model.Core as Model exposing (Model)
import Model.Lenses exposing (areaCapture, artifactBuildError, artifactComparison, artifactStatusAvailability, artifactStatusFor, artifactTableContent, artifactTableFor, commitHash, currentProject, name, shownArtifactTitle, stepRecordById, toasts)
import Model.Lib as Lib
import Model.Shadow exposing (StepConfigEntry)
import Model.TableSpec as TableSpec
import Organize
import Route
import Set
import Specs
import Toast
import View.AreaCapture as AreaCapture
import View.Compare as Compare
import View.Dialog as Dialog
import View.Icons exposing (icon, iconCustom)
import View.Lib exposing (boolText)
import View.Organize
import View.Project exposing (viewCurrentProject)
import View.Scratch exposing (viewScratchPicker)
import View.Settings exposing (viewSettingsDialog)
import View.Shadow
import View.Sidebar
import View.StepHistory exposing (viewStepHistoryPopover)
import View.Table
import View.TextContent as TextContent


view : Model -> Browser.Document (Flow Model ())
view model =
    { title = try (orElseT shownArtifactTitle (currentProject << success << name)) model |> Maybe.map (\n -> n ++ " • " ++ "Pointy Notebook") |> Maybe.withDefault "Pointy Notebook"
    , body =
        case (Model.getRoute model).page of
            Route.Artifact artifact ->
                [ viewArtifact model artifact ]

            _ ->
                let
                    viewCurrentPage =
                        case (Model.getRoute model).page of
                            Route.Project _ ->
                                viewCurrentProject model

                            Route.Artifact artifact ->
                                viewArtifact model artifact

                            Route.NotFound _ ->
                                view404
                in
                [ Html.viewIf (Lib.isWorkspaceReloading model) (Html.div [ Html.Attributes.class "loading-bar" ] [])
                , Compare.viewCompareBanner model
                , Html.div
                    [ Html.Attributes.class "workspace"
                    , Html.Events.onClick (Flow.seq Organize.closeMenu Actions.closeStoragePanel)
                    ]
                    [ View.Sidebar.view model
                    , Html.div [ Html.Attributes.class "app" ] [ viewCurrentPage ]
                    , AgentPanel.view model
                    ]
                , viewToasts model
                , Dialog.viewConfirm (Model.getModalConfirm model)
                , View.Organize.viewOrganizeDialog model
                , View.Organize.viewContextMenu model
                , Compare.viewCompareDialog model
                , viewStepHistoryPopover model
                , viewSettingsDialog model
                , AgentPanel.viewLightbox model
                , viewScratchPicker model
                , StatusBar.viewStorageDeleteDialog model
                , StatusBar.view model
                ]
    }


viewToasts : Model -> Html (Flow Model ())
viewToasts model =
    let
        viewToast mDismissAll toast =
            ( String.fromInt toast.id, Toast.view (Actions.dismissToast toast.id) mDismissAll toast )
    in
    Html.Keyed.node "div" [ Html.Attributes.class "toast-container" ] <|
        case get toasts model of
            top :: ((_ :: _) as rest) ->
                viewToast (Just Actions.dismissAllToasts) top :: List.map (viewToast Nothing) rest

            single ->
                List.map (viewToast Nothing) single


viewArtifact : Model -> Route.ArtifactParams -> Html (Flow Model ())
viewArtifact model artifact =
    let
        pointyRoute =
            Route.fromPage
                (Route.Project
                    { projectPath = artifact.projectPath
                    , mHighlight = Just { id = artifact.stepId, target = Route.Output, path = artifact.path, range = Nothing }
                    , mCommit = Just artifact.commit
                    , mCompare = Nothing
                    }
                )

        isAgentOpen =
            (Model.getAgent model).isPanelOpen

        isTable =
            Model.isDelimitedPath artifact.path

        availability =
            try (artifactStatusFor artifact << artifactStatusAvailability) model
                |> Maybe.withDefault NotAsked

        isArtifactReady =
            availability == Success Model.ArtifactReady

        isBuilding =
            (Dict.get artifact.stepId (Model.getPendingBuilds model) |> Maybe.map .revision) == Just artifact.commit

        mBuildError =
            try (artifactStatusFor artifact << artifactBuildError) model
                |> Maybe.join

        mNewerBuilt =
            newerArtifactRevision model artifact
                |> Maybe.filter .built

        artifactBody =
            case availability of
                Success Model.ArtifactReady ->
                    if isTable then
                        Html.div [ Html.Attributes.class "artifact-viewer-table" ]
                            [ try (artifactTableFor artifact << artifactTableContent) model
                                |> Maybe.withDefault NotAsked
                                |> TextContent.view "artifact-viewer-text"
                                    Actions.updateArtifactTable
                                    [ Html.a
                                        [ Html.Attributes.href (Api.stepFileDownloadUrl artifact.stepId (Just artifact.commit) artifact.path)
                                        , Html.Attributes.download ""
                                        , Html.Attributes.class "dir-item-icon-btn"
                                        , Html.Attributes.title "Download"
                                        ]
                                        [ icon True "download" ]
                                    ]
                            ]

                    else
                        Html.node "iframe"
                            [ Html.Attributes.id Actions.artifactFrameId
                            , Html.Attributes.src (Api.stepFileBundleUrl artifact.stepId artifact.commit artifact.path)
                            , Html.Attributes.attribute "sandbox" "allow-same-origin allow-scripts allow-top-navigation-by-user-activation allow-popups allow-popups-to-escape-sandbox"
                            , Html.Attributes.class "artifact-viewer-frame"
                            , Html.Events.on "load" (Decode.map Actions.setArtifactTitle (Decode.maybe (Decode.at [ "target", "contentDocument", "title" ] Decode.string)))
                            ]
                            []

                Success Model.ArtifactNotBuilt ->
                    let
                        hasBuildError =
                            not isBuilding && Maybe.isJust mBuildError

                        buildLabel =
                            if Maybe.isJust mBuildError then
                                "Retry build"

                            else
                                "Build"
                    in
                    viewArtifactState
                        { title =
                            if hasBuildError then
                                "Build failed"

                            else
                                "Artifact not built"
                        , message =
                            if isBuilding then
                                "Building the artifact at revision " ++ String.left 12 artifact.commit ++ "…"

                            else
                                Maybe.withDefault ("The artifact at revision " ++ String.left 12 artifact.commit ++ " is not built.") mBuildError
                        , isError = hasBuildError
                        , actions =
                            [ if isBuilding then
                                Html.button
                                    [ Html.Attributes.class "btn"
                                    , Html.Attributes.type_ "button"
                                    , Html.Attributes.disabled True
                                    ]
                                    [ iconCustom True "progress_activity" [ Html.Attributes.class "step-review-build-spinner", Html.Attributes.attribute "aria-hidden" "true" ]
                                    , Html.text "Building…"
                                    ]

                              else
                                Html.button
                                    [ Html.Attributes.class "btn"
                                    , Html.Attributes.type_ "button"
                                    , Html.Events.onClick (Actions.buildArtifactRevision artifact)
                                    ]
                                    [ iconCustom True "play_arrow" [ Html.Attributes.attribute "aria-hidden" "true" ]
                                    , Html.text buildLabel
                                    ]
                            , Html.viewMaybe
                                (\newer ->
                                    Html.button
                                        [ Html.Attributes.class "btn"
                                        , Html.Attributes.type_ "button"
                                        , Html.Events.onClick (Actions.showArtifactRevision newer.revision)
                                        ]
                                        [ Html.text "View newer revision" ]
                                )
                                mNewerBuilt
                            ]
                        }

                Success (Model.ArtifactCold message) ->
                    viewArtifactState
                        { title = "Artifact frozen in cold storage"
                        , message = message
                        , isError = False
                        , actions =
                            [ Html.button
                                [ Html.Attributes.class "btn"
                                , Html.Attributes.type_ "button"
                                , Html.Events.onClick (Actions.rewarmArtifactFile artifact)
                                ]
                                [ iconCustom True "ac_unit" [ Html.Attributes.attribute "aria-hidden" "true" ]
                                , Html.text "Rewarm"
                                ]
                            ]
                        }

                Success (Model.ArtifactMissingFile message) ->
                    viewArtifactState
                        { title = "Artifact not found"
                        , message = message
                        , isError = True
                        , actions = []
                        }

                Success (Model.ArtifactUnresolvable message) ->
                    viewArtifactState
                        { title = "Cannot load artifact"
                        , message = message
                        , isError = True
                        , actions = []
                        }

                Error err ->
                    viewArtifactState
                        { title = "Failed to check artifact"
                        , message = Http.errorMessage err
                        , isError = True
                        , actions = []
                        }

                _ ->
                    Html.div [ Html.Attributes.class "artifact-viewer-state" ]
                        [ Html.span [ Html.Attributes.class "shimmer-text shimmer-text--high-contrast" ] [ Html.text "Loading artifact…" ] ]
    in
    Html.div [ Html.Attributes.class "artifact-viewer" ]
        [ Html.div [ Html.Attributes.class "artifact-viewer-main" ]
            [ artifactBody
            , Html.viewIf (not isTable && isArtifactReady) (Html.viewMaybe (AreaCapture.view (Model.getAgent model)) (Model.getAreaCapture model))
            , Html.div [ Html.Attributes.class "artifact-viewer-actions" ]
                [ Html.viewMaybe (viewNewerRevisionNotice model artifact.stepId) (newerArtifactRevision model artifact)
                , Html.div [ Html.Attributes.class "artifact-viewer-action-group" ]
                    [ Html.viewIf (not isTable && isArtifactReady)
                        (Html.button
                            [ Html.Attributes.class "artifact-viewer-action artifact-viewer-action--agent"
                            , Html.Attributes.type_ "button"
                            , Html.Events.onClick Actions.startAreaCapture
                            , Html.Attributes.attribute "aria-pressed" (boolText (has (areaCapture << just) model))
                            ]
                            [ iconCustom False "ink_selection" [ Html.Attributes.attribute "aria-hidden" "true" ], Html.text "Ask agent" ]
                        )
                    , Html.button
                        [ Html.Attributes.class "artifact-viewer-action artifact-viewer-action--agent"
                        , Html.Attributes.type_ "button"
                        , Html.Events.onClick Actions.toggleAgentPanel
                        , Html.Attributes.attribute "aria-controls" "agent-panel"
                        , Html.Attributes.attribute "aria-expanded" (boolText isAgentOpen)
                        ]
                        [ Html.text "Open agent" ]
                    , Html.a
                        [ Route.href pointyRoute
                        , Html.Attributes.class "artifact-viewer-action"
                        ]
                        [ Html.text "View in Pointy" ]
                    ]
                ]
            ]
        , AgentPanel.view model
        , AgentPanel.viewLightbox model
        , viewToasts model
        ]


viewArtifactState : { title : String, message : String, isError : Bool, actions : List (Html (Flow Model ())) } -> Html (Flow Model ())
viewArtifactState state =
    Html.div [ Html.Attributes.class "artifact-viewer-state" ]
        [ Html.div
            [ Html.Attributes.classList
                [ ( "artifact-viewer-state-card", True )
                , ( "artifact-viewer-state-card--error", state.isError )
                ]
            ]
            [ Html.h2 [ Html.Attributes.class "artifact-viewer-state-title" ] [ Html.text state.title ]
            , Html.p [ Html.Attributes.class "artifact-viewer-state-message" ] [ Html.text state.message ]
            , Html.viewIf (not (List.isEmpty state.actions))
                (Html.div [ Html.Attributes.class "artifact-viewer-state-actions" ] state.actions)
            ]
        ]


newerArtifactRevision : Model -> Route.ArtifactParams -> Maybe { revision : String, built : Bool }
newerArtifactRevision model artifact =
    try (artifactComparison << just << where_ (\shown -> shown.stepId == artifact.stepId && shown.revision == artifact.commit && Just shown.head == ApiData.toMaybe (get commitHash model))) model
        |> Maybe.andThen
            (\shown ->
                case shown.comparison of
                    Model.ViewedOutputUnbuilt ->
                        Just { revision = shown.head, built = False }

                    Model.DifferentContent ->
                        Just { revision = shown.head, built = True }

                    _ ->
                        Nothing
            )


viewNewerRevisionNotice : Model -> Int -> { revision : String, built : Bool } -> Html (Flow Model ())
viewNewerRevisionNotice model stepId { revision, built } =
    let
        shortRevision =
            String.left 12 revision

        mStep =
            stepAtRevision model stepId revision

        mStatus =
            Maybe.andThen (stepStatus >> ApiData.toMaybe) mStep

        isBuilding =
            mStatus == Just Model.StatusRunning

        hasFrozenFiles =
            case mStatus of
                Just (Model.StatusInputsCold _) ->
                    True

                _ ->
                    False
    in
    Html.div [ Html.Attributes.class "artifact-viewer-revision-notice", Html.Attributes.attribute "role" "status" ]
        (Maybe.unwrap [] (viewRevisionStatusDot model stepId) mStep
            ++ (if built then
                    [ Html.text ("Newer revision " ++ shortRevision ++ " is built.")
                    , Html.button
                        [ Html.Attributes.class "artifact-viewer-revision-action"
                        , Html.Attributes.type_ "button"
                        , Html.Events.onClick (Actions.showArtifactRevision revision)
                        ]
                        [ Html.text "View newer revision" ]
                    ]

                else if isBuilding then
                    [ Html.text ("Newer revision " ++ shortRevision ++ " is building.") ]

                else if hasFrozenFiles then
                    [ Html.text ("Newer revision " ++ shortRevision ++ " has frozen files. Click the blue status dot to rewarm them.")
                    , Html.viewMaybe (viewRunRevisionButton stepId) mStep
                    ]

                else
                    [ Html.text ("Newer revision " ++ shortRevision ++ " is not built yet.")
                    , Html.viewMaybe (viewRunRevisionButton stepId) mStep
                    ]
               )
        )


stepAtRevision : Model -> Int -> String -> Maybe ( Model.StepRecord, StepConfigEntry )
stepAtRevision model stepId revision =
    try (stepRecordById stepId) model
        |> Maybe.filter (\step -> Maybe.map .commit (ApiData.toMaybe step.runState) == Just revision)
        |> Maybe.andThen
            (\step ->
                ApiData.toMaybe (Model.getStepConfig model)
                    |> Maybe.andThen (Dict.get step.type_)
                    |> Maybe.map (Tuple.pair step)
            )


stepStatus : ( Model.StepRecord, StepConfigEntry ) -> ApiData Model.Status
stepStatus ( step, entry ) =
    TableSpec.getStatus (Specs.steps step.type_ entry) step


viewRevisionStatusDot : Model -> Int -> ( Model.StepRecord, StepConfigEntry ) -> List (Html (Flow Model ()))
viewRevisionStatusDot model stepId ( step, entry ) =
    let
        stepRevision =
            Model.stepRevision model step

        log =
            Dict.get (Model.stepLogKey stepId stepRevision) (Model.getStepLogs model)
                |> Maybe.withDefault NotAsked

        coldPopoverOpen =
            Set.member stepId (Model.getOpenColdInputs model)
    in
    [ View.Table.viewStepRecordStatus step.type_ entry False coldPopoverOpen step
    , View.Table.viewStepRecordStatusPopover step.type_ entry (Model.coldInputsAt stepId stepRevision model) log False coldPopoverOpen step
    ]


viewRunRevisionButton : Int -> ( Model.StepRecord, StepConfigEntry ) -> Html (Flow Model ())
viewRunRevisionButton stepId ( step, entry ) =
    let
        canRun =
            case stepStatus ( step, entry ) of
                Loading _ ->
                    False

                Success currentStatus ->
                    Model.isRunnable currentStatus

                _ ->
                    True
    in
    Html.viewIf canRun
        (Html.button
            [ Html.Attributes.class "artifact-viewer-revision-action"
            , Html.Attributes.type_ "button"
            , Html.Events.onClick (Actions.runStep (Specs.steps step.type_ entry) stepId)
            ]
            [ iconCustom True "play_arrow" [ Html.Attributes.attribute "aria-hidden" "true" ], Html.text "Run" ]
        )


view404 : Html (Flow Model ())
view404 =
    Html.div []
        [ Html.h1 [] [ Html.text "404 - Page Not Found" ]
        , Html.p [] [ Html.text "The page you requested does not exist." ]
        , Html.a [ Route.href (Route.fromPage (Route.projectPage [] Nothing)) ] [ Html.text "Go Home" ]
        ]
