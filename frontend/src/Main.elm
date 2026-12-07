module Main exposing (main)

import Accessors exposing (get, has, just, over, set, try, values)
import Actions
import Api.ApiData exposing (ApiData(..), success)
import Browser.Events
import Browser.Navigation as Nav
import Dict
import Flow exposing (Flow)
import Http
import Ingest
import Json.Decode as Decode
import Json.Decode.Extra as Decode
import Maybe.Extra as Maybe
import Model.Core exposing (AddMode(..), Flags, Model, initialModel)
import Model.Lenses exposing (areaCapture, areaCaptureDragging, commitHash, gutterDrag, mCommit, mHighlight, now, openColdInputs, presets, projectForms, projectPath, projectRollups, projects, route, runState, searchInfo, stepConfig, stepForms, steps)
import Model.Selection as Selection
import Organize
import Ports
import Route exposing (Route)
import Set
import Specs
import Time
import Url exposing (Url)
import View.Main exposing (view)


main : Flow.Program Flags Model ()
main =
    Flow.application
        { init = init
        , view = view
        , subscriptions = subscriptions
        , onUrlRequest = Actions.onUrlRequest
        , onUrlChange = applyRouteFromUrl False
        }


init : Flags -> Url -> Nav.Key -> ( Model, Flow Model () )
init flags url key =
    let
        initialRoute =
            Route.fromUrl url
    in
    ( initialModel key initialRoute flags
    , Flow.async (Actions.applyAgentChatFromUrl True)
        |> Flow.seq initializeAgent
        |> Flow.seq listenToBackendEvents
        |> Flow.seq
            (case initialRoute.page of
                Route.Artifact artifact ->
                    Flow.async (Actions.loadArtifactStatus artifact)
                        |> Flow.seq Actions.loadStepConfig
                        |> Flow.seq Actions.loadProjects

                _ ->
                    initializeWorkspace
                        |> Flow.seq
                            (Flow.forAll route
                                (\currentRoute ->
                                    Flow.when (currentRoute == initialRoute) (applyRouteFromUrl True url)
                                )
                            )
            )
    )


initializeAgent : Flow Model ()
initializeAgent =
    Flow.async Actions.reattachSubmittedTurns
        |> Flow.seq (Flow.async Actions.listenAndProcessAgentTurns)
        |> Flow.seq (Flow.async Actions.loadUserRepoInfo)


listenToBackendEvents : Flow Model ()
listenToBackendEvents =
    Flow.async Actions.listenAndProcessBackendConnection
        |> Flow.seq (Flow.async Actions.listenAndProcessStepStatus)
        |> Flow.seq (Flow.async Actions.listenAndProcessClusterStatus)
        |> Flow.seq (Flow.async Ingest.listenAndProcessIngestJobs)
        |> Flow.seq (Flow.async Actions.listenAndProcessStorage)


initializeWorkspace : Flow Model ()
initializeWorkspace =
    Flow.async Actions.loadTokenSession
        |> Flow.seq Actions.loadSearchInfo
        |> Flow.seq Actions.loadStepConfig
        |> Flow.seq Actions.loadPresets
        |> Flow.seq Actions.loadProjects
        |> Flow.seq Actions.anchorAgentChatUnlessHighlighting
        |> Flow.seq Ingest.loadScratch


applyRouteFromUrl : Bool -> Url -> Flow Model ()
applyRouteFromUrl forceRevealHighlight url =
    applyRoute forceRevealHighlight (get Route.routeUrlIso url)
        |> Flow.seq (Actions.applyAgentChatFromUrl True)


applyRoute : Bool -> Route -> Flow Model ()
applyRoute forceRevealHighlight newRoute =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    currentRoute =
                        get route model

                    shouldRevealHighlight =
                        forceRevealHighlight
                            || Route.navigationTarget currentRoute
                            /= Route.navigationTarget newRoute

                    pageTarget route_ =
                        set (Route.page << Route.project << mHighlight) Nothing (Route.navigationTarget route_)

                    expandPath =
                        case newRoute.page of
                            Route.Project params ->
                                params.projectPath

                            _ ->
                                []

                    workspaceNotStarted =
                        case get searchInfo model of
                            NotAsked ->
                                True

                            _ ->
                                False

                    projectRoute =
                        has (Route.page << Route.project) newRoute

                    shouldInitializeWorkspace =
                        workspaceNotStarted && projectRoute

                    isDragging =
                        has (gutterDrag << just) model

                    listingFolder route_ =
                        try (Route.page << Route.project << projectPath) route_
                            |> Maybe.map Route.pathProjectId

                    listingContext route_ =
                        ( listingFolder route_, try (Route.page << Route.viewedCommitT) route_ )

                    viewedCommitOf route_ =
                        try (Route.page << Route.viewedCommitT) route_

                    resetTable table =
                        { table | edited = Nothing, nameEditOnly = False, addMode = AddNew }

                    shouldResetForms =
                        listingFolder currentRoute /= listingFolder newRoute || viewedCommitOf currentRoute /= viewedCommitOf newRoute
                in
                Flow.modify
                    (\currentModel ->
                        let
                            cleanedModel =
                                if shouldResetForms then
                                    Actions.discardAllEditedSrcFiles currentModel

                                else
                                    currentModel

                            resetModel =
                                if shouldResetForms then
                                    cleanedModel
                                        |> over (stepForms << values) resetTable
                                        |> over projectForms resetTable

                                else
                                    cleanedModel
                        in
                        set route newRoute resetModel
                    )
                    |> Flow.seq (Flow.when (listingContext currentRoute /= listingContext newRoute) (Flow.modify Selection.clear))
                    |> Flow.seq (Flow.when (listingContext currentRoute /= listingContext newRoute || pageTarget currentRoute /= pageTarget newRoute) (Flow.setAll openColdInputs Set.empty))
                    |> Flow.seq (Flow.when (viewedCommitOf currentRoute /= viewedCommitOf newRoute) (Flow.setAll projectRollups Dict.empty))
                    |> Flow.seq (Flow.when (pageTarget currentRoute /= pageTarget newRoute) Actions.resetPageScroll)
                    |> Flow.seq (Flow.when projectRoute (Actions.expandSidebarPath expandPath))
                    |> Flow.seq
                        (if shouldInitializeWorkspace then
                            initializeWorkspace

                         else
                            Flow.setAll
                                (steps << values << runState)
                                (Api.ApiData.loading Nothing)
                                |> Flow.seq (Flow.over projects Api.ApiData.toLoading)
                                |> Flow.seq (Flow.over commitHash Api.ApiData.toLoading)
                                |> Flow.seq Actions.loadStepConfig
                                |> Flow.seq Actions.loadPresets
                                |> Flow.seq Actions.loadProjects
                                |> Flow.when (viewedCommitOf currentRoute /= viewedCommitOf newRoute)
                                |> Flow.seq
                                    (Flow.when (listingFolder newRoute /= listingFolder currentRoute)
                                        (Flow.async Actions.loadProjectReviews)
                                    )
                                |> Flow.seq
                                    (Flow.when (listingFolder newRoute /= listingFolder currentRoute && viewedCommitOf newRoute == viewedCommitOf currentRoute)
                                        (Flow.async Actions.refreshProjectRollup)
                                    )
                        )
                    |> Flow.seq
                        (Flow.forAll route
                            (\currentRoute_ ->
                                Flow.when (currentRoute_ == newRoute) <|
                                    case newRoute.page of
                                        Route.Project { projectPath, mHighlight, mCommit } ->
                                            Actions.relocateStrayHighlight newRoute
                                                |> Flow.andThen
                                                    (\relocated ->
                                                        Flow.unless relocated
                                                            (Actions.requestProjectStatus (Route.pathProjectId projectPath) mCommit
                                                                |> Flow.seq
                                                                    (case mHighlight of
                                                                        Just highlight ->
                                                                            if isDragging || not shouldRevealHighlight then
                                                                                Flow.pure ()

                                                                            else
                                                                                Actions.openHighlightedEntry highlight

                                                                        Nothing ->
                                                                            Flow.pure ()
                                                                    )
                                                                |> Flow.seq (Actions.syncCompareFromRoute newRoute)
                                                            )
                                                    )

                                        Route.Artifact artifact ->
                                            Actions.syncCompareFromRoute newRoute
                                                |> Flow.seq
                                                    (Flow.unless (try (Route.page << Route.artifact) currentRoute == Just artifact)
                                                        (Flow.async (Actions.loadArtifactStatus artifact)
                                                            |> Flow.seq (Flow.async (Actions.loadArtifactComparison artifact))
                                                        )
                                                    )

                                        Route.NotFound _ ->
                                            Actions.syncCompareFromRoute newRoute
                            )
                        )
            )


subscriptions : Model -> Sub (Flow Model ())
subscriptions model =
    Sub.batch
        [ uploadProgressSubscription model
        , rewarmSubscription model
        , coldInputsSubscription model
        , gutterDragSubscription model
        , areaCaptureSubscription model
        , Time.every (60 * 1000) (\time -> Flow.setAll now time |> Flow.seq Actions.refreshVisibleAgentSession)
        , statusBarClockSubscription model
        , Browser.Events.onKeyDown Organize.shortcutDecoder
        , Ports.organizeDragIn Organize.onOrganizeDragEvent
        , Ports.agentAutoApplyIn Actions.syncAgentAutoApply
        , Ports.agentNotificationClickIn Actions.openAgentChatFromNotification
        , Browser.Events.onVisibilityChange
            (\visibility ->
                if visibility == Browser.Events.Visible then
                    Actions.refreshSelectedAgentSession

                else
                    Flow.pure ()
            )
        ]


rewarmSubscription : Model -> Sub (Flow Model ())
rewarmSubscription model =
    if List.isEmpty (Model.Core.stepsRewarming model) && not (Actions.storageDeleteHasRewarming model) then
        Sub.none

    else
        Time.every 1000 (\_ -> Actions.pollRewarming)


coldInputsSubscription : Model -> Sub (Flow Model ())
coldInputsSubscription model =
    if List.isEmpty (Actions.coldInputsToPoll model) then
        Sub.none

    else
        Time.every 3000 (\_ -> Actions.pollColdInputs)


statusBarClockSubscription : Model -> Sub (Flow Model ())
statusBarClockSubscription model =
    if Model.Core.getStatusBarOpen model && not (List.isEmpty (Model.Core.getActiveSteps model)) then
        Time.every 1000 (\time -> Flow.setAll now time)

    else
        Sub.none


gutterDragSubscription : Model -> Sub (Flow Model ())
gutterDragSubscription model =
    if has (gutterDrag << just) model then
        Sub.batch
            [ Browser.Events.onMouseUp (Decode.succeed Actions.endGutterDrag)
            , Ports.gutterDragEnd (\_ -> Actions.endGutterDrag)
            ]

    else
        Sub.none


areaCaptureSubscription : Model -> Sub (Flow Model ())
areaCaptureSubscription model =
    Sub.batch
        [ if has (areaCapture << just) model then
            Browser.Events.onKeyDown (Decode.when (Decode.field "key" Decode.string) ((==) "Escape") (Decode.succeed Actions.cancelAreaCapture))

          else
            Sub.none
        , if has (areaCapture << just << areaCaptureDragging) model then
            Sub.batch
                [ Browser.Events.onMouseMove (Decode.map Actions.moveAreaDrag Actions.clientPointDecoder)
                , Browser.Events.onMouseUp (Decode.map Actions.finishAreaDrag Actions.clientPointDecoder)
                ]

          else
            Sub.none
        ]


uploadProgressSubscription : Model -> Sub (Flow Model ())
uploadProgressSubscription model =
    Model.Core.getUploadProgress model
        |> Dict.keys
        |> List.map
            (\stepId ->
                Http.track ("upload-" ++ String.fromInt stepId)
                    (Ingest.onUploadProgress stepId)
            )
        |> Sub.batch
