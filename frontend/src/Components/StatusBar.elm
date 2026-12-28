module Components.StatusBar exposing (view, viewStorageDeleteDialog)

import Accessors exposing (get, try)
import Actions
import Api.ApiData as ApiData exposing (ApiData)
import Dict exposing (Dict)
import Flow exposing (Flow)
import Html exposing (Attribute, Html)
import Html.Attributes exposing (action, attribute, autofocus, class, classList, disabled, href, id, method, placeholder, rel, selected, style, target, title, type_, value)
import Html.Events as Events
import Html.Extra as Html
import Html.Keyed
import Html.Lazy
import Iso8601
import Json.Decode as Decode
import List.Extra as List
import Model.Core as Model exposing (BackendConnection(..), ClusterStatus(..), Model, StorageBlocker(..), StorageCapacity, StorageFilter(..), StorageGroup, StorageKind(..), StorageRevision, StorageRow(..), StorageSort(..), StorageState(..), StorageView, TrayState(..), TrayStep)
import Model.Lenses exposing (loadedProjects, route, toastHistory)
import Model.Lib exposing (canonicalNamePath, canonicalPathNames, rootProjectName)
import Route exposing (Route)
import Set exposing (Set)
import Time
import Time.Distance
import Toast
import View.FileBrowser as FileBrowser
import View.Icons exposing (iconCustom)
import View.Lib exposing (boolText, formatUtcMinute)
import View.Organize as Organize
import View.Table as Table


type GroupKind
    = RunningGroup
    | SavingGroup
    | QueuedGroup
    | StartingGroup
    | TransferGroup


type alias Group =
    { kind : GroupKind
    , steps : List TrayStep
    }


groupOrder : List GroupKind
groupOrder =
    [ RunningGroup, SavingGroup, QueuedGroup, StartingGroup, TransferGroup ]


view : Model -> Html (Flow Model ())
view model =
    let
        steps =
            Model.getTraySteps model

        groups =
            groupSteps steps

        isConnected =
            Model.getBackendConnection model == BackendUp

        summary =
            if isConnected then
                summarize (Model.getClusterStatus model) groups

            else
                SummaryDisconnected

        expandable =
            isConnected && not (List.isEmpty steps)

        isOpen =
            Model.getStatusBarOpen model && expandable

        isStorageOpen =
            Model.getStorageOpen model

        isStorageFullscreen =
            isStorageOpen && Model.getStorageFullscreen model
    in
    Html.div [ class "status-bar-dock" ]
        [ Html.viewIf isStorageFullscreen <|
            Html.div
                [ class "storage-panel__backdrop"
                , Events.onClick Actions.closeStoragePanel
                , attribute "aria-hidden" "true"
                ]
                []
        , Html.div
            [ classList
                [ ( "status-bar", True )
                , ( "status-bar--open", isOpen || isStorageOpen )
                ]
            ]
            (Html.div [ class "status-bar__surface" ]
                [ viewHealth model
                , viewSummary summary expandable isOpen
                , viewRepoContext model
                , viewIndependentControls model
                ]
                :: (if isStorageOpen then
                        [ viewStoragePanel model ]

                    else if isOpen then
                        [ viewPanel model groups ]

                    else
                        []
                   )
            )
        ]


groupKind : TrayState -> GroupKind
groupKind state =
    case state of
        TrayRunning _ ->
            RunningGroup

        TraySaving _ ->
            SavingGroup

        TrayQueued _ _ ->
            QueuedGroup

        TrayStarting _ ->
            StartingGroup

        TrayTransferring _ ->
            TransferGroup


groupKey : GroupKind -> String
groupKey kind =
    case kind of
        RunningGroup ->
            "running"

        SavingGroup ->
            "saving"

        QueuedGroup ->
            "queued"

        StartingGroup ->
            "starting"

        TransferGroup ->
            "transferring"


groupTitle : GroupKind -> String
groupTitle kind =
    case kind of
        RunningGroup ->
            "Running"

        SavingGroup ->
            "Saving results"

        QueuedGroup ->
            "Queued"

        StartingGroup ->
            "Starting"

        TransferGroup ->
            "Uploading"


groupSteps : List TrayStep -> List Group
groupSteps steps =
    groupOrder
        |> List.filterMap
            (\kind ->
                case List.filter (.state >> groupKind >> (==) kind) steps of
                    [] ->
                        Nothing

                    members ->
                        Just
                            { kind = kind
                            , steps = List.sortBy stepOrder members
                            }
            )


stepOrder : TrayStep -> ( Int, Int )
stepOrder step =
    case step.state of
        TrayRunning since ->
            ( Time.posixToMillis since, step.stepId )

        TraySaving since ->
            ( Time.posixToMillis since, step.stepId )

        TrayQueued since _ ->
            ( Time.posixToMillis since, step.stepId )

        _ ->
            ( 0, step.stepId )


viewHealth : Model -> Html msg
viewHealth model =
    viewHealthState
        (case Model.getBackendConnection model of
            BackendUp ->
                clusterState (Model.getClusterStatus model) (Model.getClusterDetail model)

            BackendDown ->
                { className = "unreachable"
                , label = "Server unreachable"
                , sentence = "Lost connection to the server. Reconnecting…"
                , detail = Just "Reconnecting…"
                }
        )


viewHealthState : HealthState -> Html msg
viewHealthState state =
    Html.span
        [ classList
            [ ( "status-bar__state", True )
            , ( "status-bar__state--" ++ state.className, True )
            ]
        , attribute "role" "status"
        , title state.sentence
        , attribute "aria-label" state.sentence
        ]
        [ Html.span
            [ class "status-bar__state-indicator"
            , attribute "aria-hidden" "true"
            ]
            []
        , Html.span [ class "status-bar__state-label" ] [ Html.text state.label ]
        , case state.detail of
            Just detail ->
                Html.span [ class "status-bar__state-detail" ] [ Html.text detail ]

            Nothing ->
                Html.nothing
        ]


viewSummary : Summary -> Bool -> Bool -> Html (Flow Model ())
viewSummary summary expandable isOpen =
    let
        spoken =
            spokenSummary summary
    in
    Html.button
        ([ class "status-bar__main"
         , type_ "button"
         , Events.onClick Actions.toggleStatusBar
         , disabled (not expandable)
         , title
            (if not expandable then
                spoken

             else if isOpen then
                spoken ++ " — click to hide details"

             else
                spoken ++ " — click to show details"
            )
         , attribute "aria-expanded" (boolText isOpen)
         , attribute "aria-label"
            (if expandable then
                spoken ++ ". Toggle activity"

             else
                spoken
            )
         ]
            ++ (if isOpen then
                    [ attribute "aria-controls" "status-bar-panel" ]

                else
                    []
               )
        )
        [ Html.span
            [ class "status-bar__counts"
            , attribute "aria-live" "polite"
            ]
            (case summary of
                SummaryLoading ->
                    []

                SummaryDisconnected ->
                    []

                SummaryIdle ->
                    [ Html.span [ class "status-bar__count status-bar__count--idle" ] [ Html.text "Idle" ] ]

                SummaryActive counts ->
                    List.map viewCount counts
            )
        , if expandable then
            iconCustom False
                (if isOpen then
                    "keyboard_arrow_down"

                 else
                    "keyboard_arrow_up"
                )
                [ class "status-bar__expand-icon"
                , attribute "aria-hidden" "true"
                ]

          else
            Html.nothing
        ]


type alias SummaryCount =
    { kind : String
    , count : Int
    , label : String
    }


summaryCount : Group -> SummaryCount
summaryCount group =
    let
        count =
            List.length group.steps
    in
    case group.kind of
        RunningGroup ->
            { kind = "running", count = count, label = "running" }

        SavingGroup ->
            { kind = "saving", count = count, label = "saving results" }

        QueuedGroup ->
            { kind = "queued", count = count, label = "queued" }

        StartingGroup ->
            { kind = "starting", count = count, label = "starting" }

        TransferGroup ->
            { kind = "transferring", count = count, label = "uploading" }


type Summary
    = SummaryLoading
    | SummaryDisconnected
    | SummaryIdle
    | SummaryActive (List SummaryCount)


summarize : ApiData ClusterStatus -> List Group -> Summary
summarize clusterStatus groups =
    case List.map summaryCount groups of
        [] ->
            if ApiData.settled clusterStatus then
                SummaryIdle

            else
                SummaryLoading

        counts ->
            SummaryActive counts


spokenSummary : Summary -> String
spokenSummary summary =
    case summary of
        SummaryLoading ->
            "Loading activity"

        SummaryDisconnected ->
            "Activity unavailable while reconnecting"

        SummaryIdle ->
            "Idle"

        SummaryActive counts ->
            String.join ", " (List.map (\count -> String.fromInt count.count ++ " " ++ count.label) counts)


viewCount : SummaryCount -> Html msg
viewCount count =
    Html.span [ class ("status-bar__count status-bar__count--" ++ count.kind) ]
        [ Html.span [ class "status-bar__marker", attribute "aria-hidden" "true" ] []
        , Html.span [ class "status-bar__count-number" ] [ Html.text (String.fromInt count.count) ]
        , Html.span [ class "status-bar__count-label" ] [ Html.text count.label ]
        ]


viewRepoContext : Model -> Html msg
viewRepoContext model =
    Maybe.map2
        (\repo commit ->
            case try (route << Route.page << Route.viewedCommitT) model of
                Just historicalCommit ->
                    let
                        switchLabel =
                            "Read-only view of past revision "
                                ++ String.left 7 historicalCommit
                                ++ ". View current version"
                    in
                    Html.a
                        [ class "status-bar__control status-bar__repo status-bar__repo--past"
                        , Route.href (Route.fromPage (Route.backToHead (Model.getRoute model).page))
                        , title switchLabel
                        , attribute "aria-label" switchLabel
                        ]
                        [ Html.span [] [ Html.text (repo.branch ++ " @ " ++ String.left 7 commit) ]
                        , Html.span []
                            [ Html.span [ class "status-bar__repo-state" ] [ Html.text "Past" ]
                            , Html.text " · View current"
                            ]
                        ]

                Nothing ->
                    let
                        repoTitle =
                            "Branch " ++ repo.branch ++ " at revision " ++ String.left 7 commit
                    in
                    Html.span
                        [ class "status-bar__repo"
                        , title repoTitle
                        , attribute "aria-label" repoTitle
                        ]
                        [ iconCustom False "commit" [ class "status-bar__repo-icon", attribute "aria-hidden" "true" ]
                        , Html.span [] [ Html.text repo.branch ]
                        ]
        )
        (ApiData.toMaybe (Model.getUserRepoInfo model))
        (ApiData.toMaybe (Model.getCommitHash model))
        |> Maybe.withDefault Html.nothing


viewIndependentControls : Model -> Html (Flow Model ())
viewIndependentControls model =
    let
        agent =
            Model.getAgent model
    in
    Html.div [ class "status-bar__actions" ]
        [ viewStorageControl model
        , viewToastHistory model
        , Html.button
            [ classList
                [ ( "status-bar__control", True )
                , ( "status-bar__agent", True )
                , ( "status-bar__agent--open", agent.isPanelOpen )
                ]
            , type_ "button"
            , Events.onClick Actions.toggleAgentPanel
            , title
                (if agent.isPanelOpen then
                    "Close AI agent"

                 else
                    "Open AI agent"
                )
            , attribute "aria-label"
                (if agent.isPanelOpen then
                    "Close AI agent"

                 else
                    "Open AI agent"
                )
            , attribute "aria-controls" "agent-panel"
            , attribute "aria-expanded" (boolText agent.isPanelOpen)
            ]
            [ iconCustom False "smart_toy" [ attribute "aria-hidden" "true" ]
            , Html.span [] [ Html.text "Agent" ]
            ]
        , Html.a
            [ class "status-bar__control status-bar__help"
            , href "/docs/"
            , target "_blank"
            , rel "noopener noreferrer"
            , title "Open documentation"
            , attribute "aria-label" "Open documentation"
            ]
            [ iconCustom False "help_outline" [ attribute "aria-hidden" "true" ]
            , Html.span [] [ Html.text "Docs" ]
            ]
        , Html.button
            [ class "status-bar__control status-bar__theme"
            , type_ "button"
            , Events.onClick Actions.toggleTheme
            , title "Toggle light/dark theme"
            , attribute "aria-label" "Toggle light/dark theme"
            ]
            [ iconCustom False
                "light_mode"
                [ class "status-bar__icon-dark"
                , attribute "aria-hidden" "true"
                ]
            , iconCustom False
                "dark_mode"
                [ class "status-bar__icon-light"
                , attribute "aria-hidden" "true"
                ]
            ]
        , viewUserMenu model
        , viewStandaloneSettings model
        ]


viewStandaloneSettings : Model -> Html (Flow Model ())
viewStandaloneSettings model =
    case Model.getTokenSession model of
        Just _ ->
            Html.nothing

        Nothing ->
            Html.button
                [ class "status-bar__control status-bar__settings"
                , type_ "button"
                , Events.onClick Actions.openSettings
                , title "Settings"
                , attribute "aria-label" "Settings"
                ]
                [ iconCustom False "settings" [ attribute "aria-hidden" "true" ] ]


viewToastHistory : Model -> Html (Flow Model ())
viewToastHistory model =
    let
        popoverId =
            "toast-history-popover"
    in
    Html.span [ class "toast-history" ]
        [ Html.button
            [ class "status-bar__control"
            , type_ "button"
            , attribute "popovertarget" popoverId
            , style "anchor-name" ("--anchor-" ++ popoverId)
            , title "Notifications"
            , attribute "aria-label" "Notifications"
            ]
            [ iconCustom False "notifications" [ attribute "aria-hidden" "true" ] ]
        , Html.Keyed.node "div"
            [ class "listing-popover toast-history__popover"
            , id popoverId
            , attribute "popover" "auto"
            , style "position-anchor" ("--anchor-" ++ popoverId)
            ]
            (( "header", Html.strong [ class "toast-history__header" ] [ Html.text "Notifications" ] )
                :: (case get toastHistory model of
                        [] ->
                            [ ( "empty", Html.span [ class "toast-history__empty" ] [ Html.text "Nothing yet" ] ) ]

                        history ->
                            List.map (Toast.viewPast (Model.getNow model)) history
                   )
            )
        ]


viewUserMenu : Model -> Html (Flow Model ())
viewUserMenu model =
    Html.viewMaybe
        (\session ->
            let
                user =
                    Maybe.withDefault session.account session.user

                label =
                    "Signed in as " ++ user ++ " · " ++ session.account
            in
            Organize.viewMenuPopover
                { popoverId = "status-bar-user-menu"
                , wrapperClass = "status-bar__user"
                , triggerAttrs =
                    [ class "status-bar__control"
                    , type_ "button"
                    , title label
                    , attribute "aria-label" label
                    ]
                , triggerContent =
                    [ iconCustom False "account_circle" [ attribute "aria-hidden" "true" ]
                    , Html.span [ class "status-bar__user-name" ] [ Html.text user ]
                    ]
                , content =
                    [ Html.div [ class "status-bar__user-identity" ]
                        [ Html.strong [] [ Html.text user ]
                        , Html.span [] [ Html.text session.account ]
                        ]
                    , Html.button
                        [ class "listing-menu-item"
                        , type_ "button"
                        , Events.onClick (Actions.hidePopover "status-bar-user-menu" |> Flow.seq Actions.openSettings)
                        ]
                        [ iconCustom False "settings" [ attribute "aria-hidden" "true" ]
                        , Html.text "Settings"
                        ]
                    , Html.form [ method "post", action "/token-logout" ]
                        [ Html.button [ class "listing-menu-item", type_ "submit" ]
                            [ iconCustom False "logout" [ attribute "aria-hidden" "true" ]
                            , Html.text "Log out"
                            ]
                        ]
                    ]
                }
        )
        (Model.getTokenSession model)


stepRowHeight : Int
stepRowHeight =
    36


groupHeaderHeight : Int
groupHeaderHeight =
    26


groupBorderWidth : Int
groupBorderWidth =
    1


panelMaxHeight : Int
panelMaxHeight =
    10 * stepRowHeight


rowOverscan : Int
rowOverscan =
    panelMaxHeight


type alias RowWindow =
    { first : Int
    , last : Int
    }


rowWindow : Int -> Int -> Int -> RowWindow
rowWindow top bottom count =
    let
        first =
            clamp 0 count (top // stepRowHeight)
    in
    { first = first
    , last = clamp first count ((bottom + stepRowHeight - 1) // stepRowHeight)
    }


viewPanel : Model -> List Group -> Html (Flow Model ())
viewPanel model groups =
    let
        collapsed =
            Model.getStatusBarCollapsed model

        listHeight group =
            if Set.member (groupKey group.kind) collapsed then
                0

            else
                List.length group.steps * stepRowHeight

        contentHeight =
            List.sum (List.map (\group -> groupHeaderHeight + listHeight group) groups)
                + groupBorderWidth
                * (List.length groups - 1)

        scrollTop =
            clamp 0 (max 0 (contentHeight - panelMaxHeight)) (round (Model.getStatusBarScrollTop model))

        viewPlacedGroup groupTop group =
            let
                listTop =
                    groupTop + groupHeaderHeight

                window =
                    rowWindow
                        (scrollTop - rowOverscan - listTop)
                        (scrollTop + panelMaxHeight + rowOverscan - listTop)
                        (List.length group.steps)
            in
            ( listTop + listHeight group + groupBorderWidth
            , ( groupKey group.kind, viewGroup model collapsed window group )
            )
    in
    Html.section
        [ class "status-bar__panel"
        , id "status-bar-panel"
        ]
        [ Html.Keyed.node "div"
            [ class "status-bar__groups"
            , Events.on "scroll" (Decode.map Actions.setStatusBarScrollTop (Decode.at [ "target", "scrollTop" ] Decode.float))
            ]
            (Tuple.second (List.mapAccuml viewPlacedGroup 0 groups))
        ]


viewGroup : Model -> Set String -> RowWindow -> Group -> Html (Flow Model ())
viewGroup model collapsed window group =
    let
        key =
            groupKey group.kind

        isCollapsed =
            Set.member key collapsed

        listId =
            "status-bar-group-" ++ key
    in
    Html.div [ class ("status-bar__group status-bar__group--" ++ key) ]
        [ Html.button
            [ class "status-bar__group-header"
            , type_ "button"
            , Events.onClick (Actions.toggleStatusBarGroup key)
            , attribute "aria-expanded" (boolText (not isCollapsed))
            , attribute "aria-controls" listId
            ]
            [ iconCustom False
                (if isCollapsed then
                    "chevron_right"

                 else
                    "expand_more"
                )
                [ class "listing-group-icon", attribute "aria-hidden" "true" ]
            , Html.text (groupTitle group.kind)
            , Html.span [ class "listing-group-count" ] [ Html.text ("(" ++ String.fromInt (List.length group.steps) ++ ")") ]
            ]
        , if isCollapsed then
            Html.nothing

          else
            Html.Keyed.ul
                [ class "status-bar__list"
                , id listId
                , style "height" (String.fromInt (List.length group.steps * stepRowHeight) ++ "px")
                , style "padding-top" (String.fromInt (window.first * stepRowHeight) ++ "px")
                ]
                (group.steps
                    |> List.drop window.first
                    |> List.take (window.last - window.first)
                    |> List.map (\step -> ( String.fromInt step.stepId, viewStep model group.kind step ))
                )
        ]


viewStep : Model -> GroupKind -> TrayStep -> Html (Flow Model ())
viewStep model kind step =
    let
        meta =
            stateMeta (Model.getNow model) step.state

        ( folderTrail, folderPath ) =
            case ( try loadedProjects model, step.projectId ) of
                ( Just projects_, Just projectId ) ->
                    ( case canonicalPathNames model projectId of
                        [] ->
                            rootProjectName projects_

                        names ->
                            String.join " / " names
                    , canonicalNamePath model projectId
                    )

                _ ->
                    ( "", "" )

        offHeadCommit =
            case ( Model.getCommitHash model |> ApiData.toMaybe, step.commits ) of
                ( Just head, commit :: _ ) ->
                    if List.member head step.commits then
                        Nothing

                    else
                        Just commit

                _ ->
                    Nothing
    in
    Html.li [ class "status-bar__item" ]
        [ Html.Lazy.lazy8 viewStepButton kind step.stepId step.stepName folderTrail folderPath offHeadCommit meta.short meta.description
        , Html.Lazy.lazy4 viewStopControl (kind /= TransferGroup) (Set.member step.stepId (Model.getPendingStops model)) step.stepId step.commits
        ]


viewStepButton : GroupKind -> Int -> String -> String -> String -> Maybe String -> String -> String -> Html (Flow Model ())
viewStepButton kind stepId stepName folderTrail folderPath offHeadCommit metaShort metaDescription =
    Html.button
        [ class "status-bar__step"
        , type_ "button"
        , Events.onClick (Actions.openStepAt stepId offHeadCommit)
        , title (stepName ++ " — " ++ metaDescription)
        , attribute "aria-label"
            ("Open step ["
                ++ String.fromInt stepId
                ++ "] "
                ++ stepName
                ++ (if String.isEmpty folderPath then
                        ""

                    else
                        " in " ++ folderPath
                   )
                ++ ". "
                ++ metaDescription
            )
        ]
        [ Html.span
            [ class ("status-bar__step-marker " ++ markerClass kind)
            , attribute "aria-hidden" "true"
            ]
            []
        , Html.span [ class "status-bar__step-details" ]
            [ Html.span [ class "status-bar__step-line" ]
                [ Html.span [ class "status-bar__step-id" ] [ Html.text (String.fromInt stepId) ]
                , Html.span [ class "status-bar__step-name" ] [ Html.text stepName ]
                , Html.viewMaybe
                    (\commit ->
                        Html.span
                            [ class "step-review-revision"
                            , title ("Building earlier revision " ++ String.left 7 commit ++ ", not the current version")
                            ]
                            [ Html.span [ class "step-review-revision-hash" ] [ Html.text (String.left 7 commit) ] ]
                    )
                    offHeadCommit
                ]
            , Html.viewIf (not (String.isEmpty folderTrail)) <|
                Html.span [ class "status-bar__step-path", title folderPath ] [ Html.text folderTrail ]
            ]
        , Html.span [ class ("status-bar__step-meta status-bar__step-meta--" ++ groupKey kind) ]
            [ Html.text metaShort ]
        , iconCustom False
            "chevron_right"
            [ class "status-bar__chevron"
            , attribute "aria-hidden" "true"
            ]
        ]


viewStopControl : Bool -> Bool -> Int -> List String -> Html (Flow Model ())
viewStopControl stoppable stopping stepId commits =
    if not stoppable then
        Html.nothing

    else if stopping then
        Table.viewStoppingIndicator

    else
        Table.viewStopButton "Stop" (Actions.stopStepAt stepId (List.head commits))


markerClass : GroupKind -> String
markerClass kind =
    case kind of
        RunningGroup ->
            "status-indicator status-running"

        SavingGroup ->
            "status-bar__marker status-bar__marker--saving"

        QueuedGroup ->
            "status-bar__marker status-bar__marker--queued"

        StartingGroup ->
            "status-bar__marker status-bar__marker--starting"

        TransferGroup ->
            "status-bar__marker status-bar__marker--transferring"


type alias Meta =
    { short : String
    , description : String
    }


stateMeta : Time.Posix -> TrayState -> Meta
stateMeta now state =
    let
        since time =
            Time.posixToMillis now - Time.posixToMillis time
    in
    case state of
        TrayRunning started ->
            { short = durationText (since started)
            , description = "Running for " ++ durationWords (since started)
            }

        TraySaving started ->
            { short = durationText (since started)
            , description = "Saving results for " ++ durationWords (since started)
            }

        TrayQueued queued reason ->
            let
                waited =
                    durationText (since queued)
            in
            { short =
                case Maybe.map queueReasonLabel reason of
                    Just label ->
                        label ++ " · " ++ waited

                    Nothing ->
                        waited
            , description =
                "Queued for "
                    ++ durationWords (since queued)
                    ++ (case reason of
                            Just slurmReason ->
                                ", " ++ queueReasonSentence slurmReason

                            Nothing ->
                                ""
                       )
            }

        TrayStarting (Just started) ->
            { short = durationText (since started)
            , description = "Preparing the build for " ++ durationWords (since started)
            }

        TrayStarting Nothing ->
            { short = "Starting"
            , description = "Starting"
            }

        TrayTransferring (Just progress) ->
            { short = String.fromInt (round (progress * 100)) ++ "%"
            , description = "Uploading, " ++ String.fromInt (round (progress * 100)) ++ "% done"
            }

        TrayTransferring Nothing ->
            { short = "Uploading"
            , description = "Uploading"
            }


queueReasonLabel : String -> String
queueReasonLabel reason =
    case reason of
        "Dependency" ->
            "Dependency"

        "Resources" ->
            "Resources"

        "Priority" ->
            "Priority"

        "BeginTime" ->
            "Scheduled"

        "JobHeldUser" ->
            "Held"

        "JobHeldAdmin" ->
            "Held"

        _ ->
            if String.startsWith "ReqNodeNotAvail" reason then
                "Nodes unavailable"

            else
                String.replace "_" " " reason


queueReasonSentence : String -> String
queueReasonSentence reason =
    case reason of
        "Dependency" ->
            "waiting for upstream steps to finish"

        "Resources" ->
            "waiting for free CPUs or memory"

        "Priority" ->
            "waiting behind higher-priority jobs"

        "BeginTime" ->
            "scheduled to start later"

        "JobHeldUser" ->
            "held by its owner"

        "JobHeldAdmin" ->
            "held by an administrator"

        _ ->
            if String.startsWith "ReqNodeNotAvail" reason then
                "waiting for unavailable nodes"

            else
                "waiting to start"


durationText : Int -> String
durationText millis =
    let
        seconds =
            max 0 millis // 1000
    in
    if seconds < 60 then
        String.fromInt seconds ++ "s"

    else if seconds < 3600 then
        String.fromInt (seconds // 60) ++ "m"

    else if seconds < 86400 then
        String.fromInt (seconds // 3600) ++ "h " ++ String.fromInt (modBy 60 (seconds // 60)) ++ "m"

    else
        String.fromInt (seconds // 86400) ++ "d " ++ String.fromInt (modBy 24 (seconds // 3600)) ++ "h"


durationWords : Int -> String
durationWords millis =
    let
        seconds =
            max 0 millis // 1000

        plural count unit =
            String.fromInt count
                ++ " "
                ++ unit
                ++ (if count == 1 then
                        ""

                    else
                        "s"
                   )
    in
    if seconds < 60 then
        plural seconds "second"

    else if seconds < 3600 then
        plural (seconds // 60) "minute"

    else if seconds < 86400 then
        plural (seconds // 3600) "hour" ++ " " ++ plural (modBy 60 (seconds // 60)) "minute"

    else
        plural (seconds // 86400) "day" ++ " " ++ plural (modBy 24 (seconds // 3600)) "hour"


type alias HealthState =
    { className : String
    , label : String
    , sentence : String
    , detail : Maybe String
    }


clusterState : ApiData ClusterStatus -> Maybe String -> HealthState
clusterState apiStatus detail =
    let
        ( className, label, baseSentence ) =
            case apiStatus of
                ApiData.NotAsked ->
                    ( "loading", "Connecting", "Loading cluster status" )

                ApiData.Loading _ ->
                    ( "loading", "Connecting", "Loading cluster status" )

                ApiData.Error _ ->
                    ( "unknown", "Cluster unknown", "Cluster status unknown" )

                ApiData.Success status ->
                    case status of
                        ClusterAvailable ->
                            ( "available", "Cluster OK", "Cluster available" )

                        ClusterDegraded ->
                            ( "degraded", "Degraded", "Cluster degraded" )

                        ClusterUnavailable ->
                            ( "unavailable", "Unavailable", "Cluster unavailable" )

                        ClusterUnknown ->
                            ( "unknown", "Cluster unknown", "Cluster status unknown" )

        reported =
            Maybe.andThen nonEmptyDetail detail
    in
    { className = className
    , label = label
    , sentence =
        case reported of
            Just text ->
                baseSentence ++ ": " ++ text

            Nothing ->
                baseSentence
    , detail = reported
    }


nonEmptyDetail : String -> Maybe String
nonEmptyDetail detail =
    if String.isEmpty (String.trim detail) then
        Nothing

    else
        Just detail


warmUsedBytes : StorageView -> Int
warmUsedBytes snapshot =
    snapshot.capacity
        |> Maybe.andThen
            (\capacity ->
                if capacity.kind == Model.CapacityQuota then
                    capacity.usedBytes

                else
                    Nothing
            )
        |> Maybe.withDefault (max 0 snapshot.local)


viewStorageControl : Model -> Html (Flow Model ())
viewStorageControl model =
    let
        current =
            ApiData.toMaybe (Model.getStorageView model)

        meter =
            Maybe.andThen storageMeter current

        label =
            Maybe.withDefault "Storage" <|
                Maybe.map
                    (\snapshot ->
                        "Storage · "
                            ++ Model.formatStorageSize (warmUsedBytes snapshot)
                            ++ (case snapshot.capacity of
                                    Just capacity ->
                                        if capacity.kind == Model.CapacityQuota then
                                            " " ++ capacity.label ++ " used"

                                        else
                                            " kept by this notebook"

                                    Nothing ->
                                        " kept by this notebook"
                               )
                            ++ (Maybe.map (\capacity -> " · " ++ capacityRemainderString capacity) snapshot.capacity
                                    |> Maybe.withDefault ""
                               )
                    )
                    current
    in
    Html.button
        [ id Actions.storageTriggerId
        , class "status-bar__control status-bar__storage-control"
        , classList [ ( "status-bar__control--active", Model.getStorageOpen model ) ]
        , type_ "button"
        , Events.onClick Actions.toggleStoragePanelAndList
        , title "Storage"
        , attribute "aria-label" label
        , attribute "aria-controls" Actions.storagePanelId
        , attribute "aria-expanded" (boolText (Model.getStorageOpen model))
        ]
        [ iconCustom False "hard_drive" [ attribute "aria-hidden" "true" ]
        , Html.viewMaybe
            (\size -> Html.span [ class "status-bar__storage-size" ] [ Html.text size ])
            (Maybe.map (Model.formatStorageSize << warmUsedBytes) current)
        , Html.viewMaybe
            (\gauge ->
                Html.span
                    [ class "status-bar__storage-meter"
                    , classList [ ( "status-bar__storage-meter--low", gauge.low ) ]
                    , attribute "aria-hidden" "true"
                    ]
                    [ Html.span [ style "width" (String.fromInt gauge.usedPercent ++ "%") ] [] ]
            )
            meter
        ]


type alias StorageMeter =
    { usedPercent : Int
    , low : Bool
    }


storageMeter : StorageView -> Maybe StorageMeter
storageMeter snapshot =
    Model.storageCapacityFraction (warmUsedBytes snapshot) snapshot.capacity
        |> Maybe.map (\usedPercent -> { usedPercent = usedPercent, low = usedPercent >= 90 })


viewStoragePanel : Model -> Html (Flow Model ())
viewStoragePanel model =
    let
        snapshotMaybe =
            ApiData.toMaybe (Model.getStorageView model)

        refreshing =
            case Model.getStorageView model of
                ApiData.Loading _ ->
                    True

                _ ->
                    False

        helpOpen =
            Model.getStorageHelpOpen model

        fullscreen =
            Model.getStorageFullscreen model
    in
    Html.section
        [ class "status-bar__panel storage-panel"
        , classList [ ( "storage-panel--fullscreen", fullscreen ) ]
        , id Actions.storagePanelId
        , attribute "tabindex" "-1"
        , attribute "role" "region"
        , attribute "aria-labelledby" "storage-panel-title"
        , Events.stopPropagationOn "keydown" storagePanelEscapeDecoder
        ]
        [ Html.div [ class "storage-panel__header" ]
            [ iconCustom False "hard_drive" [ attribute "aria-hidden" "true" ]
            , Html.strong [ id "storage-panel-title" ] [ Html.text "Storage" ]
            , Html.span [ class "storage-panel__updated" ]
                [ Html.viewMaybe
                    (\snapshot ->
                        Html.node "time"
                            [ attribute "datetime" (Iso8601.fromTime snapshot.updatedAt)
                            , title ("Last checked: " ++ formatUtcMinute snapshot.updatedAt ++ " UTC")
                            ]
                            [ Html.text ("Checked " ++ Time.Distance.inWords snapshot.updatedAt (Model.getNow model)) ]
                    )
                    snapshotMaybe
                ]
            , Html.div [ class "storage-panel__header-actions" ]
                [ Html.button
                    [ class "icon-btn storage-panel__header-btn"
                    , classList [ ( "storage-panel__refresh--spinning", refreshing ) ]
                    , type_ "button"
                    , disabled refreshing
                    , Events.onClick Actions.refreshStorage
                    , title "Refresh storage usage"
                    , attribute "aria-label" "Refresh storage usage"
                    ]
                    [ iconCustom False "refresh" [ attribute "aria-hidden" "true" ] ]
                , Html.button
                    [ class "icon-btn storage-panel__header-btn"
                    , classList [ ( "storage-panel__header-btn--active", helpOpen ) ]
                    , type_ "button"
                    , Events.onClick (Actions.toggleStorageHelp |> Flow.seq Actions.syncStorageList)
                    , title "How storage space is measured"
                    , attribute "aria-label" "How storage space is measured"
                    , attribute "aria-expanded" (boolText helpOpen)
                    , attribute "aria-controls" "storage-panel-help"
                    ]
                    [ iconCustom False "info" [ attribute "aria-hidden" "true" ] ]
                , Html.button
                    [ class "icon-btn storage-panel__header-btn"
                    , classList [ ( "storage-panel__header-btn--active", fullscreen ) ]
                    , type_ "button"
                    , Events.onClick (Actions.toggleStorageFullscreen |> Flow.seq Actions.syncStorageList)
                    , title
                        (if fullscreen then
                            "Exit fullscreen (Esc)"

                         else
                            "Expand storage panel"
                        )
                    , attribute "aria-label"
                        (if fullscreen then
                            "Exit fullscreen"

                         else
                            "Expand storage panel to fullscreen"
                        )
                    , attribute "aria-expanded" (boolText fullscreen)
                    ]
                    [ iconCustom False
                        (if fullscreen then
                            "close_fullscreen"

                         else
                            "open_in_full"
                        )
                        [ attribute "aria-hidden" "true" ]
                    ]
                , Html.button
                    [ class "icon-btn storage-panel__header-btn"
                    , type_ "button"
                    , Events.onClick Actions.closeStoragePanel
                    , title "Close storage"
                    , attribute "aria-label" "Close storage"
                    ]
                    [ iconCustom False "close" [ attribute "aria-hidden" "true" ] ]
                ]
            ]
        , Html.viewMaybe viewStorageUsage snapshotMaybe
        , case Model.getStorageView model of
            ApiData.Success snapshot ->
                viewStorageContent model snapshot

            ApiData.Loading (Just snapshot) ->
                viewStorageContent model snapshot

            ApiData.Loading Nothing ->
                Html.div [ class "storage-panel__empty" ] [ Html.text "Reading storage usage…" ]

            ApiData.NotAsked ->
                Html.div [ class "storage-panel__empty" ] [ Html.text "Reading storage usage…" ]

            ApiData.Error _ ->
                Html.div [ class "storage-panel__empty storage-panel__empty--error" ] [ Html.text "Storage usage is unavailable. Try again in a moment." ]
        ]


storagePanelEscapeDecoder : Decode.Decoder ( Flow Model (), Bool )
storagePanelEscapeDecoder =
    Decode.field "key" Decode.string
        |> Decode.andThen
            (\key ->
                if key == "Escape" then
                    Decode.succeed ( Actions.escapeStoragePanel, True )

                else
                    Decode.fail "Not Escape"
            )


viewStorageContent : Model -> StorageView -> Html (Flow Model ())
viewStorageContent model snapshot =
    let
        allGroups =
            Model.getStorageGroups model

        groups =
            Model.storageVisibleGroups model

        hasFilters =
            not (String.isEmpty (String.trim (Model.getStorageQuery model)))
                || Model.getStorageFilter model /= FilterStorageAll

        bodyEntry =
            if List.isEmpty snapshot.revisions then
                ( "empty"
                , Html.div [ class "storage-panel__empty" ]
                    [ Html.text
                        (if snapshot.scanning then
                            "Looking for step outputs…"

                         else
                            "No step outputs are on this server."
                        )
                    ]
                )

            else if List.isEmpty groups then
                ( "empty-filtered"
                , Html.div [ class "storage-panel__empty storage-panel__empty--filtered" ]
                    [ Html.span [] [ Html.text "No matching steps or revisions." ]
                    , Html.button
                        [ class "btn storage-panel__clear-btn"
                        , type_ "button"
                        , Events.onClick (Actions.clearStorageFilters |> Flow.seq Actions.syncStorageList)
                        ]
                        [ Html.text "Clear filters" ]
                    ]
                )

            else
                ( "list"
                , viewStorageList model snapshot.coldConfigured groups
                )

        sections =
            [ if Model.getStorageHelpOpen model then
                Just ( "help", viewStorageHelp snapshot.coldConfigured )

              else
                Nothing
            , if snapshot.scanning then
                Just ( "scan", viewStorageScan snapshot )

              else
                Nothing
            , Maybe.map
                (\message ->
                    ( "notice"
                    , Html.div [ class "storage-panel__notice storage-panel__notice--error" ] [ Html.text message ]
                    )
                )
                snapshot.error
            , Just
                ( "live"
                , Html.div
                    [ class "storage-panel__live"
                    , attribute "role" "status"
                    , attribute "aria-live" "polite"
                    , attribute "aria-atomic" "true"
                    ]
                    [ Html.text (storageLiveStatus snapshot (Model.getStorageMoving model)) ]
                )
            , if not (List.isEmpty snapshot.revisions) then
                Just
                    ( "toolbar"
                    , viewStorageToolbar
                        model
                        snapshot
                        (List.sum (List.map .inUseCount allGroups))
                        (List.sum (List.map .issueCount allGroups))
                        groups
                    )

              else
                Nothing
            , Just bodyEntry
            , Just ( "foot", viewStorageFooter snapshot hasFilters (List.length groups) (List.length allGroups) )
            ]
    in
    Html.Keyed.node "div"
        [ class "storage-panel__content" ]
        (List.filterMap identity sections)


viewStorageList : Model -> Bool -> List StorageGroup -> Html (Flow Model ())
viewStorageList model coldConfigured groups =
    let
        stepRoutes =
            storageStepRoutes model

        rows =
            Model.storageRowsForGroups (Model.getStorageExpandedSteps model) groups

        listState =
            Model.getStorageList model

        window =
            Model.storageRowWindow listState rows

        renderedGroups =
            renderedStorageGroups window.rendered
    in
    Html.div
        [ id Actions.storageListElementId
        , classList
            [ ( "storage-panel__list", True )
            , ( "storage-panel__list--cold", coldConfigured )
            ]
        , Events.on "scroll"
            (Decode.map3 Actions.setStorageScroll
                (Decode.at [ "target", "scrollTop" ] Decode.float)
                (Decode.at [ "target", "clientHeight" ] Decode.float)
                (Decode.at [ "target", "clientWidth" ] Decode.float)
            )
        ]
        [ Html.div [ id Actions.storageColumnsHeaderId, class "storage-panel__columns" ]
            ([ Html.span [] [ Html.text "Step / revision" ]
             , Html.span [ class "storage-panel__size" ] [ Html.text "Local" ]
             ]
                ++ (if coldConfigured then
                        [ Html.span [ class "storage-panel__size" ] [ Html.text "Cold" ] ]

                    else
                        []
                   )
                ++ [ Html.span [ class "storage-panel__actions-col" ] [ Html.text "Actions" ] ]
            )
        , Html.Keyed.node "div"
            [ class "storage-panel__rows"
            , attribute "role" "list"
            , style "height" (storagePx window.totalHeight)
            ]
            (List.indexedMap
                (\groupIndex group ->
                    let
                        key =
                            String.fromInt group.stepId
                    in
                    case Dict.get groupIndex renderedGroups of
                        Just renderedGroup ->
                            ( key
                            , viewStorageWindowGroup model coldConfigured stepRoutes (List.length groups) renderedGroup
                            )

                        Nothing ->
                            ( key, Html.div [] [] )
                )
                groups
            )
        ]


viewStorageHelp : Bool -> Html msg
viewStorageHelp coldConfigured =
    Html.div
        [ id "storage-panel-help"
        , class "storage-panel__help"
        ]
        (Html.p []
            [ Html.strong [] [ Html.text "Quota / Warm: " ]
            , Html.text "Quota counts the bytes the capacity provider reports, or local notebook usage on a filesystem. Row sizes count outputs beyond inputs; paths shared across steps show on each row, and \"frees\" notes what deleting that revision alone reclaims."
            ]
            :: (if coldConfigured then
                    [ Html.p []
                        [ Html.strong [] [ Html.text "Cold storage: " ]
                        , Html.text "Freeze moves local outputs to cold storage to free space on this server. Frozen outputs stay listed and must be rewarmed before they can be opened or run."
                        ]
                    ]

                else
                    []
               )
        )


viewStorageToolbar : Model -> StorageView -> Int -> Int -> List StorageGroup -> Html (Flow Model ())
viewStorageToolbar model snapshot inUseCount issueCount visibleGroups =
    let
        coldConfigured =
            snapshot.coldConfigured

        query =
            Model.getStorageQuery model

        activeFilter =
            Model.getStorageFilter model

        activeSort =
            Model.getStorageSort model

        expandedSteps =
            Model.getStorageExpandedSteps model

        visibleStepIds =
            List.map .stepId visibleGroups

        allExpanded =
            not (List.isEmpty visibleStepIds)
                && List.all (\stepId -> Set.member stepId expandedSteps) visibleStepIds

        positiveCount count =
            if count > 0 then
                Just count

            else
                Nothing

        filterButton target label mTooltip countBadge =
            let
                countClass =
                    case target of
                        FilterStorageFreezing ->
                            "storage-panel__filter-count storage-panel__filter-count--cold"

                        FilterStorageRewarming ->
                            "storage-panel__filter-count storage-panel__filter-count--rewarm"

                        FilterStorageIssues ->
                            "storage-panel__filter-count storage-panel__filter-count--danger"

                        FilterStorageInUse ->
                            "storage-panel__filter-count storage-panel__filter-count--info"

                        _ ->
                            "storage-panel__filter-count"
            in
            Html.button
                ([ class "storage-panel__filter-btn"
                 , classList [ ( "storage-panel__filter-btn--active", activeFilter == target ) ]
                 , type_ "button"
                 , attribute "aria-pressed" (boolText (activeFilter == target))
                 , Events.onClick (Actions.setStorageFilter target |> Flow.seq Actions.syncStorageList)
                 ]
                    ++ (Maybe.map (title >> List.singleton) mTooltip |> Maybe.withDefault [])
                )
                (Html.text label
                    :: (case countBadge of
                            Just count ->
                                [ Html.span [ class countClass ] [ Html.text (String.fromInt count) ] ]

                            Nothing ->
                                []
                       )
                )

        decodeSort selectedValue =
            case selectedValue of
                "local" ->
                    SortStorageLocal

                "cold" ->
                    SortStorageCold

                "frees" ->
                    SortStorageFrees

                "newest" ->
                    SortStorageNewest

                "revisions" ->
                    SortStorageRevisions

                _ ->
                    SortStorageSize
    in
    Html.div [ class "storage-panel__toolbar" ]
        [ Html.div [ class "storage-panel__search" ]
            [ iconCustom False "search" [ class "storage-panel__search-icon", attribute "aria-hidden" "true" ]
            , Html.input
                [ class "storage-panel__search-input"
                , type_ "search"
                , value query
                , placeholder "Filter steps, #id, or commit…"
                , attribute "aria-label" "Filter steps, IDs, or commit hashes"
                , Events.onInput (\nextQuery -> Actions.setStorageQuery nextQuery |> Flow.seq Actions.syncStorageList)
                ]
                []
            , Html.viewIf (not (String.isEmpty query)) <|
                Html.button
                    [ class "icon-btn storage-panel__search-clear"
                    , type_ "button"
                    , Events.onClick (Actions.setStorageQuery "" |> Flow.seq Actions.syncStorageList)
                    , title "Clear filter"
                    , attribute "aria-label" "Clear filter"
                    ]
                    [ iconCustom False "close" [ attribute "aria-hidden" "true" ] ]
            ]
        , Html.div
            [ class "storage-panel__filters"
            , attribute "role" "group"
            , attribute "aria-label" "Filter by storage activity or issues"
            ]
            (List.filterMap identity
                [ Just (filterButton FilterStorageAll "All" Nothing Nothing)
                , if coldConfigured then
                    Just
                        (filterButton FilterStorageFreezing
                            "Freezing"
                            (Just "Show revisions freezing to cold storage")
                            (positiveCount (countStorageState StorageOffloading snapshot))
                        )

                  else
                    Nothing
                , if coldConfigured then
                    Just
                        (filterButton FilterStorageRewarming
                            "Rewarming"
                            (Just "Show revisions rewarming from cold storage")
                            (positiveCount (countStorageState StorageOnloading snapshot))
                        )

                  else
                    Nothing
                , if inUseCount > 0 || activeFilter == FilterStorageInUse then
                    Just
                        (filterButton FilterStorageInUse
                            "In use"
                            (Just "Show steps held by running or queued builds")
                            (positiveCount inUseCount)
                        )

                  else
                    Nothing
                , Just
                    (filterButton FilterStorageIssues
                        "Issues"
                        (Just "Show steps with failed storage actions or errors")
                        (positiveCount issueCount)
                    )
                ]
            )
        , Html.div [ class "storage-panel__toolbar-end" ]
            [ Html.select
                [ class "storage-panel__sort"
                , attribute "aria-label" "Sort steps"
                , Events.onInput (\value -> decodeSort value |> Actions.setStorageSort |> Flow.seq Actions.syncStorageList)
                ]
                ([ Html.option [ value "size", selected (activeSort == SortStorageSize) ] [ Html.text "Largest" ]
                 , Html.option [ value "local", selected (activeSort == SortStorageLocal) ] [ Html.text "Local size" ]
                 ]
                    ++ (if coldConfigured then
                            [ Html.option [ value "cold", selected (activeSort == SortStorageCold) ] [ Html.text "Cold size" ] ]

                        else
                            []
                       )
                    ++ [ Html.option [ value "frees", selected (activeSort == SortStorageFrees) ] [ Html.text "Reclaimable" ]
                       , Html.option [ value "newest", selected (activeSort == SortStorageNewest) ] [ Html.text "Newest" ]
                       , Html.option [ value "revisions", selected (activeSort == SortStorageRevisions) ] [ Html.text "Most revisions" ]
                       ]
                )
            , Html.button
                [ class "icon-btn storage-panel__expand-all"
                , type_ "button"
                , disabled (List.isEmpty visibleStepIds)
                , Events.onClick (Actions.toggleAllStorageSteps visibleStepIds |> Flow.seq Actions.syncStorageList)
                , title
                    (if allExpanded then
                        "Collapse all steps"

                     else
                        "Expand all steps"
                    )
                , attribute "aria-label"
                    (if allExpanded then
                        "Collapse all visible steps"

                     else
                        "Expand all visible steps"
                    )
                ]
                [ iconCustom False
                    (if allExpanded then
                        "unfold_less"

                     else
                        "unfold_more"
                    )
                    [ attribute "aria-hidden" "true" ]
                ]
            ]
        ]


viewStorageUsage : StorageView -> Html msg
viewStorageUsage snapshot =
    Html.Keyed.node "div"
        [ class "storage-panel__tiers" ]
        (List.filterMap identity
            [ Just ( "warm", viewStorageWarmTier snapshot )
            , if snapshot.coldConfigured then
                Just ( "cold", viewStorageColdTier snapshot )

              else
                Nothing
            , if snapshot.coldConfigured then
                Maybe.map
                    (\transfers -> ( "transfers", transfers ))
                    (viewStorageTransfers snapshot)

              else
                Nothing
            ]
        )


type alias TransferProgress =
    { revisions : Int
    , done : Int
    , total : Int
    }


storageRevisionsInState : StorageState -> StorageView -> List StorageRevision
storageRevisionsInState state snapshot =
    List.filter (\revision -> revision.state == state) snapshot.revisions


countStorageState : StorageState -> StorageView -> Int
countStorageState state snapshot =
    List.length (storageRevisionsInState state snapshot)


storageTransferProgress : StorageState -> StorageView -> Maybe TransferProgress
storageTransferProgress state snapshot =
    case storageRevisionsInState state snapshot of
        [] ->
            Nothing

        active ->
            Just
                { revisions = List.length active
                , done = List.sum (List.map .done active)
                , total = List.sum (List.map .total active)
                }


viewStorageTransfers : StorageView -> Maybe (Html msg)
viewStorageTransfers snapshot =
    let
        summaries =
            List.filterMap identity
                [ Maybe.map
                    (viewStorageTransferSummary "Freezing" "ac_unit" "freezing")
                    (storageTransferProgress StorageOffloading snapshot)
                , Maybe.map
                    (viewStorageTransferSummary "Rewarming" "mode_heat" "rewarming")
                    (storageTransferProgress StorageOnloading snapshot)
                ]
    in
    if List.isEmpty summaries then
        Nothing

    else
        Just (Html.div [ class "storage-panel__transfers" ] summaries)


transferSize : Int -> Int -> String
transferSize done total =
    Model.formatStorageSize done ++ " / " ++ Model.formatStorageSize total


viewStorageTransferSummary : String -> String -> String -> TransferProgress -> Html msg
viewStorageTransferSummary label iconName modifierClass progress =
    let
        sentence =
            label
                ++ (if progress.total <= 0 then
                        ": starting"

                    else
                        ": " ++ transferSize progress.done progress.total
                   )
                ++ " across "
                ++ storageCount progress.revisions "revision" "revisions"
    in
    Html.div
        [ class ("storage-panel__tier storage-panel__transfer--" ++ modifierClass)
        , title sentence
        , attribute "role" "group"
        , attribute "aria-label" sentence
        ]
        [ iconCustom False iconName [ attribute "aria-hidden" "true" ]
        , Html.span [ class "storage-panel__tier-label" ] [ Html.text label ]
        , Html.strong [] [ Html.text (Model.formatStorageSize progress.done) ]
        , Html.span [ class "storage-panel__bar", attribute "aria-hidden" "true" ]
            [ Html.span
                [ class "storage-panel__bar-used"
                , style "width" (ratioWidth progress.done progress.total)
                ]
                []
            ]
        , Html.span [ class "storage-panel__remainder" ]
            [ Html.text
                (if progress.total > 0 then
                    Model.formatStorageSize progress.total ++ " total"

                 else
                    "Starting…"
                )
            ]
        ]


viewStorageWarmTier : StorageView -> Html msg
viewStorageWarmTier snapshot =
    let
        shown =
            warmUsedBytes snapshot

        isQuota =
            Maybe.map (.kind >> (==) Model.CapacityQuota) snapshot.capacity
                |> Maybe.withDefault False

        tierLabel =
            if isQuota then
                "Quota"

            else
                "Warm"

        summary =
            case snapshot.capacity of
                Just capacity ->
                    if capacity.kind == Model.CapacityQuota then
                        Model.formatStorageSize shown
                            ++ " of "
                            ++ Model.formatStorageSize capacity.totalBytes
                            ++ " "
                            ++ capacity.label
                            ++ " · "
                            ++ Model.formatStorageSize capacity.availableBytes
                            ++ " left"

                    else
                        Model.formatStorageSize shown
                            ++ " kept by this notebook · "
                            ++ capacityRemainderString capacity

                Nothing ->
                    Model.formatStorageSize shown ++ " kept by this notebook"
    in
    Html.div [ class "storage-panel__tier", title summary ]
        ([ Html.span [ class "storage-panel__tier-label" ] [ Html.text tierLabel ]
         , Html.strong [] [ Html.text (Model.formatStorageSize shown) ]
         ]
            ++ (case snapshot.capacity of
                    Just capacity ->
                        [ viewStorageCapacityBar False capacity shown
                        , Html.span [ class "storage-panel__remainder" ] [ Html.text (capacityRemainderShort capacity) ]
                        ]

                    Nothing ->
                        []
               )
        )


viewStorageColdTier : StorageView -> Html msg
viewStorageColdTier snapshot =
    let
        summary =
            Model.formatStorageSize snapshot.cold
                ++ " in cold storage"
                ++ (case snapshot.coldCapacity of
                        Just capacity ->
                            " · " ++ Model.formatStorageSize capacity.availableBytes ++ " free"

                        Nothing ->
                            ""
                   )
    in
    Html.div [ class "storage-panel__tier storage-panel__tier--cold", title summary ]
        ([ iconCustom False "ac_unit" [ attribute "aria-hidden" "true" ]
         , Html.span [ class "storage-panel__tier-label" ] [ Html.text "Cold" ]
         , Html.strong [] [ Html.text (Model.formatStorageSize snapshot.cold) ]
         ]
            ++ (case snapshot.coldCapacity of
                    Just capacity ->
                        [ viewStorageCapacityBar True capacity snapshot.cold
                        , Html.span [ class "storage-panel__remainder" ] [ Html.text (Model.formatStorageSize capacity.availableBytes ++ " free") ]
                        ]

                    Nothing ->
                        []
               )
        )


viewStorageCapacityBar : Bool -> StorageCapacity -> Int -> Html msg
viewStorageCapacityBar cold capacity used =
    Html.viewMaybe
        (\percent ->
            Html.div
                [ class "storage-panel__bar"
                , classList
                    [ ( "storage-panel__bar--low", not cold && percent >= 90 )
                    , ( "storage-panel__bar--cold", cold )
                    ]
                , attribute "role" "img"
                , attribute "aria-label"
                    (Model.formatStorageSize used
                        ++ (if cold then
                                " cold"

                            else if capacity.kind == Model.CapacityQuota then
                                " " ++ capacity.label

                            else
                                " kept by this notebook"
                           )
                        ++ "; "
                        ++ (if capacity.kind == Model.CapacityQuota then capacityRemainderString capacity else Model.formatStorageSize capacity.availableBytes ++ " free")
                    )
                ]
                [ Html.span [ class "storage-panel__bar-used", style "width" (String.fromInt percent ++ "%") ] [] ]
        )
        (Model.storageCapacityFraction used (Just capacity))


capacityRemainderShort : StorageCapacity -> String
capacityRemainderShort capacity =
    Model.formatStorageSize capacity.availableBytes
        ++ (case capacity.kind of
                Model.CapacityQuota ->
                    " left"

                Model.CapacityFilesystem ->
                    " free"
           )


capacityRemainderString : StorageCapacity -> String
capacityRemainderString capacity =
    Model.formatStorageSize capacity.availableBytes
        ++ (if capacity.kind == Model.CapacityQuota then
                " left of "
                    ++ Model.formatStorageSize capacity.totalBytes
                    ++ " "
                    ++ capacity.label

            else
                " free"
           )


viewStorageScan : StorageView -> Html msg
viewStorageScan snapshot =
    Html.div [ class "storage-panel__scan" ]
        [ Html.div [ class "storage-panel__scan-line" ]
            [ Html.text
                ("Scanning history: "
                    ++ String.fromInt snapshot.scanned
                    ++ " of "
                    ++ String.fromInt snapshot.history
                    ++ " commits"
                )
            , Html.span [ class "storage-panel__scan-value" ]
                [ Html.text
                    (if snapshot.history > 0 then
                        String.fromInt (ratioPercent snapshot.scanned snapshot.history) ++ "%"

                     else
                        "…"
                    )
                ]
            ]
        , Html.div [ class "storage-panel__scan-bar", attribute "aria-hidden" "true" ]
            [ Html.span [ style "width" (String.fromInt (ratioPercent snapshot.scanned snapshot.history) ++ "%") ] [] ]
        ]


storageLiveStatus : StorageView -> Set String -> String
storageLiveStatus snapshot moving =
    let
        scan =
            if snapshot.scanning then
                "Scanning history: "
                    ++ String.fromInt snapshot.scanned
                    ++ " of "
                    ++ String.fromInt snapshot.history
                    ++ " commits."

            else
                ""

        progressSuffix revisions =
            let
                done =
                    List.sum (List.map .done revisions)

                total =
                    List.sum (List.map .total revisions)
            in
            if total > 0 then
                ": " ++ transferSize done total ++ "."

            else
                "."

        freezing =
            storageRevisionsInState StorageOffloading snapshot

        rewarming =
            storageRevisionsInState StorageOnloading snapshot

        freezeStatus =
            if List.isEmpty freezing then
                if Actions.storageMoveInFlight moving then
                    " Freezing revisions to cold storage."

                else
                    ""

            else
                " Freezing "
                    ++ storageCount (List.length freezing) "revision" "revisions"
                    ++ " to cold storage"
                    ++ progressSuffix freezing

        rewarmStatus =
            if List.isEmpty rewarming then
                if Actions.storageRewarmInFlight moving then
                    " Rewarming revisions from cold storage."

                else
                    ""

            else
                " Rewarming "
                    ++ storageCount (List.length rewarming) "revision" "revisions"
                    ++ " from cold storage"
                    ++ progressSuffix rewarming

        deleting =
            Actions.storageDeleteInFlight moving

        deleteStatus =
            if deleting > 0 then
                " Deleting " ++ storageCount deleting "revision" "revisions" ++ "."

            else
                ""
    in
    String.trim (scan ++ freezeStatus ++ rewarmStatus ++ deleteStatus)


viewStorageFooter : StorageView -> Bool -> Int -> Int -> Html msg
viewStorageFooter snapshot hasFilters shownStepCount totalStepCount =
    let
        summary =
            if hasFilters && shownStepCount /= totalStepCount then
                "Showing "
                    ++ storageCount shownStepCount "step" "steps"
                    ++ " of "
                    ++ storageCount totalStepCount "step" "steps"
                    ++ " · "
                    ++ storageCount snapshot.revisionCount "revision" "revisions"

            else
                storageCount totalStepCount "step" "steps"
                    ++ " · "
                    ++ storageCount snapshot.revisionCount "revision" "revisions"
    in
    Html.div [ class "storage-panel__foot" ]
        [ Html.text summary ]


storageCount : Int -> String -> String -> String
storageCount count singular plural =
    String.fromInt count ++ " " ++ (if count == 1 then singular else plural)


storageRevisionRewarmable : StorageRevision -> Bool
storageRevisionRewarmable revision =
    revision.cold > 0 && (revision.state == StorageCold || revision.state == StorageFailed)


type alias RenderedStorageRevision =
    { rowView : Model.StorageRowView
    , revision : StorageRevision
    , revisionIndex : Int
    }


type alias RenderedStorageGroup =
    { groupIndex : Int
    , group : StorageGroup
    , stepRow : Maybe Model.StorageRowView
    , revisions : List RenderedStorageRevision
    }


renderedStorageGroups : List Model.StorageRowView -> Dict Int RenderedStorageGroup
renderedStorageGroups views =
    views
        |> List.foldl
            (\rowView accumulated ->
                case rowView.row of
                    StorageGroupRow groupIndex group ->
                        Dict.update groupIndex
                            (\current ->
                                Just
                                    { groupIndex = groupIndex
                                    , group = group
                                    , stepRow = Just rowView
                                    , revisions =
                                        Maybe.map .revisions current
                                            |> Maybe.withDefault []
                                    }
                            )
                            accumulated

                    StorageRevisionRow groupIndex revisionIndex group revision ->
                        Dict.update groupIndex
                            (\current ->
                                let
                                    entry =
                                        Maybe.withDefault
                                            { groupIndex = groupIndex
                                            , group = group
                                            , stepRow = Nothing
                                            , revisions = []
                                            }
                                            current
                                in
                                Just
                                    { entry
                                        | revisions =
                                            { rowView = rowView
                                            , revision = revision
                                            , revisionIndex = revisionIndex
                                            }
                                                :: entry.revisions
                                    }
                            )
                            accumulated
            )
            Dict.empty
        |> Dict.map
            (\_ entry ->
                { entry | revisions = List.reverse entry.revisions }
            )


viewStorageWindowGroup :
    Model
    -> Bool
    -> Dict Int Route
    -> Int
    -> RenderedStorageGroup
    -> Html (Flow Model ())
viewStorageWindowGroup model coldConfigured stepRoutes totalGroups renderedGroup =
    let
        baseGroup =
            renderedGroup.group

        group =
            { baseGroup
                | removed =
                    not (Dict.member baseGroup.stepId stepRoutes)
                        && List.all (.currentName >> (==) Nothing) baseGroup.revisions
            }

        childrenId =
            "storage-step-children-" ++ String.fromInt group.stepId

        firstRevisionTop =
            renderedGroup.revisions
                |> List.head
                |> Maybe.map (\entry -> entry.rowView.top)
                |> Maybe.withDefault 0

        childrenHeight =
            case List.reverse renderedGroup.revisions |> List.head of
                Just entry ->
                    let
                        listState =
                            Model.getStorageList model
                    in
                    max 0 (entry.rowView.top + Model.storageRowHeight listState entry.rowView.row - firstRevisionTop)

                Nothing ->
                    0

        stepEntry =
            case renderedGroup.stepRow of
                Just stepRowView ->
                    let
                        expanded =
                            Set.member group.stepId (Model.getStorageExpandedSteps model)
                    in
                    viewStorageStepRow
                        model
                        coldConfigured
                        stepRoutes
                        childrenId
                        expanded
                        group
                        (renderedGroup.groupIndex > 0)
                        (storageRowAttributes stepRowView.top stepRowView)

                Nothing ->
                    Html.div [] []

        renderedRevisions =
            renderedGroup.revisions
                |> List.map (\entry -> ( entry.revisionIndex, entry ))
                |> Dict.fromList

        revisionCount =
            List.length group.revisions

        bucketCount =
            (revisionCount + Model.storageRevisionBucketSize - 1) // Model.storageRevisionBucketSize

        bucketEntry bucketIndex =
            let
                startIndex =
                    bucketIndex * Model.storageRevisionBucketSize

                bucketRows =
                    group.revisions
                        |> List.drop startIndex
                        |> List.take Model.storageRevisionBucketSize
                        |> List.indexedMap
                            (\offset revision ->
                                let
                                    revisionIndex =
                                        startIndex + offset
                                in
                                Dict.get revisionIndex renderedRevisions
                                    |> Maybe.map (\entry -> ( revisionIndex, revision, entry.rowView ))
                            )
                        |> List.filterMap identity
            in
            ( String.fromInt bucketIndex
            , Html.Keyed.node "div"
                [ attribute "role" "presentation" ]
                (List.map
                    (\( revisionIndex, revision, rowView ) ->
                        ( Model.storageRevisionKey revision
                        , viewStorageRow
                            model
                            coldConfigured
                            stepRoutes
                            group.name
                            revision
                            (storageRowAttributes (rowView.top - firstRevisionTop) rowView
                                ++ [ attribute "aria-posinset" (String.fromInt (revisionIndex + 1))
                                   , attribute "aria-setsize" (String.fromInt revisionCount)
                                   ]
                            )
                        )
                    )
                    bucketRows
                )
            )
    in
    Html.Keyed.node "div"
        [ class "storage-panel__group"
        , attribute "role" "listitem"
        , attribute "aria-posinset" (String.fromInt (renderedGroup.groupIndex + 1))
        , attribute "aria-setsize" (String.fromInt totalGroups)
        ]
        [ ( "step", stepEntry )
        , ( "children"
          , Html.Keyed.node "div"
                [ id childrenId
                , classList
                    [ ( "storage-panel__children", True )
                    , ( "storage-panel__children--filled", not (List.isEmpty renderedGroup.revisions) )
                    ]
                , attribute "role" "list"
                , style "top" (storagePx firstRevisionTop)
                , style "height" (storagePx childrenHeight)
                ]
                (List.range 0 (bucketCount - 1)
                    |> List.map bucketEntry
                )
          )
        ]


storageRowAttributes : Float -> Model.StorageRowView -> List (Attribute (Flow Model ()))
storageRowAttributes top rowView =
    let
        key =
            Model.storageRowKey rowView.row
    in
    [ id (Actions.storageRowElementId key)
    , style "top" (storagePx top)
    , Events.on "focusin" (Decode.succeed (Actions.setStorageRowFocused key))
    , Events.on "focusout" (Decode.succeed (Actions.clearStorageRowFocused key))
    ]


storagePx : Float -> String
storagePx value =
    String.fromFloat value ++ "px"


viewStorageStepRow : Model -> Bool -> Dict Int Route -> String -> Bool -> StorageGroup -> Bool -> List (Attribute (Flow Model ())) -> Html (Flow Model ())
viewStorageStepRow model coldConfigured stepRoutes childrenId expanded group bordered rowAttributes =
    let
        pending =
            Model.getStorageMoving model

        starting =
            Set.member (Model.storageStepKey group.stepId) pending

        blockedId =
            "storage-step-blocked-" ++ String.fromInt group.stepId

        rewarmRevisions =
            List.filter storageRevisionRewarmable group.revisions

        rewarmColdBytes =
            List.sum (List.map .cold rewarmRevisions)

        rewarming =
            Set.member (Actions.storageRewarmStepKey group.stepId) pending
                || List.any (\revision -> Set.member (Actions.storageRewarmKey revision) pending) rewarmRevisions

        busy =
            List.any (Actions.storageRevisionActionPending model) group.revisions

        rewarmCount =
            List.length rewarmRevisions

        freezingRevisions =
            List.filter (\revision -> revision.state == StorageOffloading) group.revisions

        rewarmingRevisions =
            List.filter (\revision -> revision.state == StorageOnloading) group.revisions

        progressFor direction revisions =
            storageProgress direction (List.sum (List.map .done revisions)) (List.sum (List.map .total revisions))

        oldLocalRevisions =
            List.filter
                (\revision ->
                    not revision.current
                        && Model.storageRevisionMovable revision
                        && revision.blocked == Nothing
                        && not (Actions.storageRevisionActionPending model revision)
                )
                group.revisions

        hasCurrentLocal =
            List.any (\revision -> revision.current && Model.storageRevisionMovable revision) group.revisions

        oldDeletableRevisions =
            List.filter
                (\revision ->
                    not revision.current
                        && revision.kind /= StorageUpload
                        && revision.blocked == Nothing
                        && (revision.state == StorageLocal || revision.state == StorageCold || revision.state == StorageFailed)
                        && not (Actions.storageRevisionActionPending model revision)
                )
                group.revisions

        actionEntries =
            (if List.isEmpty freezingRevisions then
                []

             else
                [ ( "progress-freeze", progressFor Freezing freezingRevisions ) ]
            )
                ++ (if List.isEmpty rewarmingRevisions then
                        []

                    else
                        [ ( "progress-rewarm", progressFor Rewarming rewarmingRevisions ) ]
                   )
                ++ (if coldConfigured && rewarmCount > 0 then
                        [ ( "rewarm"
                          , Html.button
                                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--rewarm"
                                , classList [ ( "storage-panel__rev-action--starting", rewarming ) ]
                                , type_ "button"
                                , disabled (rewarming || busy || group.blocked /= Nothing)
                                , Events.onClick (Actions.storageRewarmStepRevisions group.stepId |> Flow.seq Actions.syncStorageList)
                                , title
                                    ((if rewarming then
                                        "Rewarming "

                                      else
                                        "Rewarm "
                                     )
                                        ++ storageCount rewarmCount "cold revision" "cold revisions"
                                        ++ " ("
                                        ++ Model.formatStorageSize rewarmColdBytes
                                        ++ ")."
                                    )
                                , attribute "aria-label"
                                    (if rewarming then
                                        "Rewarming " ++ storageCount rewarmCount "cold revision" "cold revisions"

                                     else
                                        "Rewarm " ++ storageCount rewarmCount "cold revision" "cold revisions"
                                    )
                                , attribute "aria-describedby" blockedId
                                ]
                                [ iconCustom False "mode_heat" [ attribute "aria-hidden" "true" ] ]
                          )
                        ]

                    else
                        []
                   )
                ++ (if coldConfigured && hasCurrentLocal && not (List.isEmpty oldLocalRevisions) then
                        [ ( "freeze-old"
                          , Html.button
                                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--freeze"
                                , type_ "button"
                                , disabled (starting || busy || group.blocked /= Nothing)
                                , Events.onClick (Actions.confirmStorageStepFreezeOld group.stepId group.name oldLocalRevisions |> Flow.seq Actions.syncStorageList)
                                , title
                                    ("Freeze "
                                        ++ storageCount (List.length oldLocalRevisions) "old revision" "old revisions"
                                        ++ " ("
                                        ++ Model.formatStorageSize (List.sum (List.map .local oldLocalRevisions))
                                        ++ "), keeping the current revision local."
                                    )
                                , attribute "aria-label"
                                    ("Freeze "
                                        ++ storageCount (List.length oldLocalRevisions) "old revision" "old revisions"
                                        ++ " for step "
                                        ++ String.fromInt group.stepId
                                    )
                                , attribute "aria-describedby" blockedId
                                ]
                                [ iconCustom False "archive" [ attribute "aria-hidden" "true" ] ]
                          )
                        ]

                    else
                        []
                   )
                ++ (if coldConfigured && group.localRevisionCount > 0 then
                        [ ( "freeze"
                          , Html.button
                                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--freeze"
                                , classList [ ( "storage-panel__rev-action--starting", starting ) ]
                                , type_ "button"
                                , disabled (starting || busy || group.blocked /= Nothing)
                                , Events.onClick (Actions.confirmStorageStepOffload group.stepId group.name group.movableLocal group.localRevisionCount |> Flow.seq Actions.syncStorageList)
                                , title
                                    ((if starting then
                                        "Starting to freeze "

                                      else
                                        "Freeze "
                                     )
                                        ++ storageCount group.localRevisionCount "local revision" "local revisions"
                                        ++ " ("
                                        ++ Model.formatStorageSize group.movableLocal
                                        ++ ")."
                                    )
                                , attribute "aria-label"
                                    (if starting then
                                        "Starting to freeze " ++ storageCount group.localRevisionCount "local revision" "local revisions" ++ " to cold storage"

                                     else
                                        "Freeze " ++ storageCount group.localRevisionCount "local revision" "local revisions" ++ " to cold storage"
                                    )
                                , attribute "aria-describedby" blockedId
                                ]
                                [ iconCustom False "ac_unit" [ attribute "aria-hidden" "true" ] ]
                          )
                        ]

                    else
                        []
                   )
                ++ (if not (List.isEmpty oldDeletableRevisions) then
                        [ ( "delete-old"
                          , Html.button
                                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--delete"
                                , type_ "button"
                                , disabled (busy || group.blocked /= Nothing)
                                , Events.onClick (Actions.confirmStorageStepDeleteOld group.stepId group.name oldDeletableRevisions |> Flow.seq Actions.syncStorageList)
                                , title
                                    ("Delete "
                                        ++ storageCount (List.length oldDeletableRevisions) "old revision" "old revisions"
                                        ++ ", keeping current and uploaded revisions."
                                    )
                                , attribute "aria-label"
                                    ("Delete "
                                        ++ storageCount (List.length oldDeletableRevisions) "old revision" "old revisions"
                                        ++ " for step "
                                        ++ String.fromInt group.stepId
                                    )
                                , attribute "aria-describedby" blockedId
                                ]
                                [ iconCustom False "delete_sweep" [ attribute "aria-hidden" "true" ] ]
                          )
                        ]

                    else
                        []
                   )

        historyTriggerId =
            Actions.stepHistoryTriggerId "storage" group.stepId

        revisionSummary =
            if group.revisionCount /= group.totalRevisionCount then
                String.fromInt group.revisionCount
                    ++ " of "
                    ++ storageCount group.totalRevisionCount "revision" "revisions"

            else
                storageCount group.revisionCount "revision" "revisions"

        tierBreakdown =
            if coldConfigured && group.coldRevisionCount > 0 then
                [ Html.span [ class "storage-panel__meta-sep" ] [ Html.text "·" ]
                , Html.span []
                    [ Html.text
                        (String.fromInt group.localRevisionCount
                            ++ " local, "
                            ++ String.fromInt group.coldRevisionCount
                            ++ " cold"
                        )
                    ]
                ]

            else
                []

        inUseBadge =
            if group.inUseCount > 0 then
                [ Html.span [ class "storage-panel__meta-sep" ] [ Html.text "·" ]
                , Html.span [ class "storage-panel__meta-in-use" ]
                    [ Html.text (String.fromInt group.inUseCount ++ " in use") ]
                ]

            else
                []

        issueBadge =
            if group.issueCount > 0 then
                [ Html.span [ class "storage-panel__meta-sep" ] [ Html.text "·" ]
                , Html.span [ class "storage-panel__meta-issue" ]
                    [ Html.text (storageCount group.issueCount "issue" "issues") ]
                ]

            else
                []
    in
    Html.div
        (classList
            [ ( "storage-panel__step-row", True )
            , ( "storage-panel__window-row", True )
            , ( "storage-panel__step-row--bordered", bordered )
            ]
            :: rowAttributes
        )
        ([ Html.div
            [ class "storage-panel__step-main"
            , Events.onClick (Actions.toggleStorageStepExpanded group.stepId |> Flow.seq Actions.syncStorageList)
            ]
            [ Html.div [ class "storage-panel__step-heading" ]
                [ Html.button
                    [ class "storage-panel__step-toggle"
                    , type_ "button"
                    , Events.stopPropagationOn "click" (Decode.succeed ( Actions.toggleStorageStepExpanded group.stepId |> Flow.seq Actions.syncStorageList, True ))
                    , attribute "aria-expanded" (boolText expanded)
                    , attribute "aria-controls" childrenId
                    ]
                    [ iconCustom False
                        (if expanded then
                            "expand_more"

                         else
                            "chevron_right"
                        )
                        [ class "storage-panel__chevron", attribute "aria-hidden" "true" ]
                    , Html.span [ class "storage-panel__step-name", title group.name ] [ Html.text group.name ]
                    ]
                , viewStorageStepId stepRoutes group.stepId
                , Html.viewIf group.removed <|
                    Html.span
                        [ class "storage-panel__badge storage-panel__badge--muted"
                        , title "This step is no longer in the current notebook."
                        ]
                        [ Html.text "Removed" ]
                ]
            , Html.div [ class "storage-panel__meta" ]
                (Html.span [] [ Html.text revisionSummary ]
                    :: tierBreakdown
                    ++ inUseBadge
                    ++ issueBadge
                    ++ [ Html.span [ class "storage-panel__meta-sep" ] [ Html.text "·" ]
                       , Html.button
                            [ class "storage-panel__meta-link"
                            , id historyTriggerId
                            , type_ "button"
                            , title ("Show every change to step #" ++ String.fromInt group.stepId)
                            , attribute "aria-controls" Actions.stepHistoryPopoverId
                            , attribute "aria-expanded" (boolText (Maybe.map .source (Model.getStepHistory model) == Just historyTriggerId))
                            , Events.stopPropagationOn "click" (Decode.succeed ( Actions.openStepHistory historyTriggerId group.stepId group.name, True ))
                            ]
                            [ Html.text "History" ]
                       ]
                )
            , storageBlockedReason group.stepId stepRoutes blockedId group.blocked
            ]
         , Html.span [ class "storage-panel__size" ] [ Html.text (Model.formatStorageSize group.local) ]
         ]
            ++ (if coldConfigured then
                    [ Html.span [ class "storage-panel__size" ] [ Html.text (Model.formatStorageSize group.cold) ] ]

                else
                    []
               )
            ++ [ Html.div [ class "storage-panel__action" ]
                    [ Html.Keyed.node "div"
                        [ class "storage-panel__rev-actions" ]
                        actionEntries
                    ]
               ]
        )


viewStorageStepId : Dict Int Route -> Int -> Html (Flow Model ())
viewStorageStepId stepRoutes stepId =
    case Dict.get stepId stepRoutes of
        Just route_ ->
            Html.a
                [ href (Route.toString route_)
                , class "storage-panel__step-id"
                , title ("Open step #" ++ String.fromInt stepId)
                , Events.stopPropagationOn "click" (Decode.succeed ( Actions.closeStoragePanel, True ))
                ]
                [ Html.text ("#" ++ String.fromInt stepId) ]

        Nothing ->
            Html.span [ class "storage-panel__step-id" ] [ Html.text ("#" ++ String.fromInt stepId) ]


storageStepRoutes : Model -> Dict Int Route
storageStepRoutes model =
    let
        currentPath =
            try (Route.page << Model.Lenses.projectRoute << Model.Lenses.projectPath) (Model.getRoute model)

        openProjectId =
            Maybe.map Route.pathProjectId currentPath

        canonicalPath =
            Model.canonicalProjectPath (Maybe.withDefault [] currentPath) (Model.getProjectIndex model)

        locations =
            Actions.stepLocations (always True) (Model.getProjectIndex model) (Model.getSteps model)
    in
    locations
        |> Dict.toList
        |> List.filterMap
            (\( stepId, candidates ) ->
                Actions.stepOutputLocation openProjectId (Dict.singleton stepId candidates) stepId
                    |> Maybe.map (\location -> ( stepId, Actions.stepOutputRoute (canonicalPath location.projectId) stepId ))
            )
        |> Dict.fromList


storageKindLabel : StorageKind -> String
storageKindLabel kind =
    case kind of
        StorageDerived ->
            "Derived"

        StorageDownload ->
            "Download"

        StorageUpload ->
            "Upload"


storageKindTooltip : StorageKind -> String
storageKindTooltip kind =
    case kind of
        StorageDerived ->
            "Output computed by running this step"

        StorageDownload ->
            "Files downloaded from an external source"

        StorageUpload ->
            "Files uploaded from your computer or a scratch directory"


viewStorageRow : Model -> Bool -> Dict Int Route -> String -> StorageRevision -> List (Attribute (Flow Model ())) -> Html (Flow Model ())
viewStorageRow model coldConfigured stepRoutes parentName revision rowAttributes =
    let
        blockedId =
            "storage-blocked-" ++ String.fromInt revision.step ++ "-" ++ revision.revision

        shownTotal =
            revision.local + revision.cold

        revisionRoute =
            case Maybe.map .page (Dict.get revision.step stepRoutes) of
                Just (Route.Project params) ->
                    Route.fromPage (Route.Project { params | mCommit = Just revision.revision })

                _ ->
                    Route.fromPage (Route.projectPage [] (Just revision.revision))

        shortRevision =
            String.left 7 revision.revision

        stateBadge =
            case revision.state of
                StorageCold ->
                    Just ( "storage-panel__badge--cold", "Frozen", "Files are in cold storage and must be rewarmed before opening or running." )

                StorageFailed ->
                    Just ( "storage-panel__badge--danger", "Failed", Maybe.withDefault "A freeze or rewarm operation failed." revision.error )

                StorageUnknown ->
                    Just ( "storage-panel__badge--muted", "Unknown", "Storage status is currently unavailable." )

                StorageLocal ->
                    Nothing

                StorageOffloading ->
                    Nothing

                StorageOnloading ->
                    Nothing
    in
    Html.div
        ([ classList
            [ ( "storage-panel__row", True )
            , ( "storage-panel__row--cold", revision.state == StorageCold )
            , ( "storage-panel__window-row", True )
            ]
         , attribute "role" "listitem"
         ]
            ++ rowAttributes
        )
        ([ Html.div [ class "storage-panel__revision-main" ]
            [ Html.div [ class "storage-panel__name-row" ]
                ([ Html.a
                    [ href (Route.toString revisionRoute)
                    , class "step-review-revision storage-panel__revision"
                    , title ("Open revision " ++ shortRevision ++ ", saved " ++ formatUtcMinute revision.committedAt ++ " UTC")
                    , attribute "aria-label" ("Open revision " ++ shortRevision)
                    , Events.onClick Actions.closeStoragePanel
                    ]
                    [ Html.span [ class "step-review-revision-hash" ] [ Html.text shortRevision ] ]
                 , Html.span
                    [ class "storage-panel__revision-step storage-panel__kind"
                    , title (storageKindTooltip revision.kind)
                    ]
                    [ Html.text (storageKindLabel revision.kind) ]
                 , Html.viewIf revision.current <|
                    Html.span
                        [ class "storage-panel__badge storage-panel__badge--info"
                        , title "Current output of this step in the latest version"
                        ]
                        [ Html.text "Current" ]
                 , Html.viewIf (Model.storageRevisionInUse revision) <|
                    Html.span
                        [ class "storage-panel__badge storage-panel__badge--info"
                        , title "Held by a running or queued build"
                        ]
                        [ Html.text "In use" ]
                 ]
                    ++ (case stateBadge of
                            Just ( badgeClass, label, badgeTooltip ) ->
                                [ Html.span [ class ("storage-panel__badge " ++ badgeClass), title badgeTooltip ] [ Html.text label ] ]

                            Nothing ->
                                []
                       )
                    ++ [ Html.viewIf (revision.name /= parentName) <|
                            Html.span
                                [ class "storage-panel__revision-step"
                                , title ("Step name at this revision: " ++ revision.name)
                                ]
                                [ Html.text ("was \"" ++ revision.name ++ "\"") ]
                       , Html.span [ class "storage-panel__age" ]
                            [ Html.text (Time.Distance.inWords revision.committedAt (Model.getNow model)) ]
                       ]
                )
            , storageBlockedReason revision.step stepRoutes blockedId revision.blocked
            , Html.viewMaybe
                (\message -> Html.div [ class "storage-panel__error" ] [ Html.text message ])
                revision.error
            ]
         , Html.div [ class "storage-panel__size-cell" ]
            [ Html.span [ class "storage-panel__size" ] [ Html.text (Model.formatStorageSize revision.local) ]
            , Html.viewIf (shownTotal > 0 && revision.frees < shownTotal) <|
                Html.span
                    [ class "storage-panel__frees"
                    , title "Space freed if only this revision is deleted (the rest is shared with other outputs)."
                    ]
                    [ Html.text ("frees " ++ Model.formatStorageSize revision.frees) ]
            ]
         ]
            ++ (if coldConfigured then
                    [ Html.span [ class "storage-panel__size" ] [ Html.text (Model.formatStorageSize revision.cold) ] ]

                else
                    []
               )
            ++ [ Html.div [ class "storage-panel__action" ]
                    [ viewStorageRevisionAction model coldConfigured revision blockedId ]
               ]
        )


storageBlockedReason : Int -> Dict Int Route -> String -> Maybe StorageBlocker -> Html (Flow Model ())
storageBlockedReason ownStepId stepRoutes blockedId blocked =
    let
        modifierClass =
            case blocked of
                Just (StorageBlockerStep _ _ _) ->
                    " storage-panel__blocked--in-use"

                Just (StorageBlockerError _) ->
                    " storage-panel__blocked--error"

                Nothing ->
                    ""
    in
    Html.div [ class ("storage-panel__blocked" ++ modifierClass), id blockedId ]
        (case blocked of
            Just (StorageBlockerStep blockerStep blockerName blockerState) ->
                if blockerStep == ownStepId then
                    [ Html.text ("This step is " ++ blockerState ++ ".") ]

                else
                    [ Html.text "Step "
                    , viewStorageStepId stepRoutes blockerStep
                    , Html.text (" (" ++ blockerName ++ ") is " ++ blockerState ++ " and reads this output.")
                    ]

            Just (StorageBlockerError message) ->
                [ Html.text message ]

            Nothing ->
                []
        )


viewStorageRevisionAction : Model -> Bool -> StorageRevision -> String -> Html (Flow Model ())
viewStorageRevisionAction model coldConfigured revision blockedId =
    let
        entries =
            case revision.state of
                StorageOffloading ->
                    [ ( "progress-freeze", storageProgress Freezing revision.done revision.total ) ]

                StorageOnloading ->
                    [ ( "progress-rewarm", storageProgress Rewarming revision.done revision.total ) ]

                StorageUnknown ->
                    [ ( "unavailable", Html.span [ class "storage-panel__unavailable", title "Storage actions are disabled until storage status is available." ] [ Html.text "Status unavailable" ] ) ]

                StorageCold ->
                    storageRevisionActionEntries model coldConfigured revision blockedId

                StorageFailed ->
                    storageRevisionActionEntries model coldConfigured revision blockedId

                StorageLocal ->
                    storageRevisionActionEntries model coldConfigured revision blockedId
    in
    Html.Keyed.node "div"
        [ class "storage-panel__rev-actions" ]
        entries


storageRevisionActionEntries : Model -> Bool -> StorageRevision -> String -> List ( String, Html (Flow Model ()) )
storageRevisionActionEntries model coldConfigured revision blockedId =
    (if storageRevisionRewarmable revision then
        [ ( "rewarm", storageRevisionRewarmButton model revision blockedId ) ]

     else
        []
    )
        ++ (if coldConfigured && Model.storageRevisionMovable revision then
                [ ( "freeze", storageRevisionMoveButton model revision blockedId ) ]

            else
                []
           )
        ++ storageRevisionDeleteEntries model revision blockedId


storageRevisionRewarmButton : Model -> StorageRevision -> String -> Html (Flow Model ())
storageRevisionRewarmButton model revision blockedId =
    let
        rewarming =
            Set.member (Actions.storageRewarmKey revision) (Model.getStorageMoving model)

        busy =
            Actions.storageRevisionActionPending model revision
    in
    Html.button
        [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--rewarm"
        , classList [ ( "storage-panel__rev-action--starting", rewarming ) ]
        , type_ "button"
        , disabled (busy || revision.blocked /= Nothing)
        , Events.onClick (Actions.storageRewarmRevision revision |> Flow.seq Actions.syncStorageList)
        , title
            ((if rewarming then
                "Rewarming this revision ("

              else
                "Rewarm this revision ("
             )
                ++ Model.formatStorageSize revision.cold
                ++ ")."
            )
        , attribute "aria-label"
            (if rewarming then
                "Rewarming revision " ++ String.left 7 revision.revision

             else
                "Rewarm revision " ++ String.left 7 revision.revision
            )
        , attribute "aria-describedby" blockedId
        ]
        [ iconCustom False "mode_heat" [ attribute "aria-hidden" "true" ] ]


storageRevisionDeleteEntries : Model -> StorageRevision -> String -> List ( String, Html (Flow Model ()) )
storageRevisionDeleteEntries model revision blockedId =
    let
        pending =
            Model.getStorageMoving model
    in
    if Set.member (Actions.storageDeleteRequestKey revision) pending then
        [ ( "deleting"
          , Html.span [ class "storage-panel__rev-action--deleting" ]
                [ Html.text "Deleting…" ]
          )
        ]

    else if Set.member (Model.storageRevisionKey revision) (Model.getStorageDeleteArmed model) then
        [ ( "delete-confirm"
          , Html.button
                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--armed"
                , type_ "button"
                , disabled (Actions.storageRevisionActionPending model revision || revision.blocked /= Nothing)
                , Events.onClick (Actions.storageDeleteRevision revision |> Flow.seq Actions.syncStorageList)
                , title ("Confirm deleting this revision. Frees up to " ++ Model.formatStorageSize revision.frees ++ ".")
                , attribute "aria-label" ("Confirm delete revision " ++ String.left 7 revision.revision ++ ". Frees up to " ++ Model.formatStorageSize revision.frees ++ ".")
                , attribute "aria-describedby" blockedId
                ]
                [ Html.text "Delete" ]
          )
        , ( "delete-cancel"
          , Html.button
                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--cancel"
                , type_ "button"
                , Events.onClick (Actions.disarmStorageDelete revision |> Flow.seq Actions.syncStorageList)
                , title "Cancel delete"
                , attribute "aria-label" ("Cancel deleting revision " ++ String.left 7 revision.revision)
                ]
                [ iconCustom False "close" [ attribute "aria-hidden" "true" ] ]
          )
        ]

    else
        [ ( "delete"
          , Html.button
                [ class "icon-btn storage-panel__rev-action storage-panel__rev-action--delete"
                , type_ "button"
                , disabled (Actions.storageRevisionActionPending model revision || revision.blocked /= Nothing)
                , Events.onClick (Actions.storageDeleteRevision revision |> Flow.seq Actions.syncStorageList)
                , title (storageDeleteTooltip revision)
                , attribute "aria-label" ("Delete revision " ++ String.left 7 revision.revision ++ ". " ++ storageDeleteTooltip revision)
                , attribute "aria-describedby" blockedId
                ]
                [ iconCustom False "delete" [ attribute "aria-hidden" "true" ] ]
          )
        ]


storageDeleteTooltip : StorageRevision -> String
storageDeleteTooltip revision =
    let
        frees =
            "Frees up to " ++ Model.formatStorageSize revision.frees ++ "."
    in
    case revision.kind of
        StorageDerived ->
            "Delete this output. " ++ frees ++ " This data can be rebuilt as long as its inputs still exist."

        StorageDownload ->
            "Delete this downloaded output. " ++ frees ++ " Downloaded files can be fetched again, as long as the source is still available."

        StorageUpload ->
            "Delete this uploaded output. " ++ frees ++ " Uploaded files can't be recreated. To get them back you would have to upload them again. This cannot be undone."


storageRevisionMoveButton : Model -> StorageRevision -> String -> Html (Flow Model ())
storageRevisionMoveButton model revision blockedId =
    let
        starting =
            Set.member (Model.storageRevisionKey revision) (Model.getStorageMoving model)

        busy =
            Actions.storageRevisionActionPending model revision

        label =
            if starting then
                "Starting to freeze revision " ++ String.left 7 revision.revision ++ " to cold storage"

            else
                "Freeze revision " ++ String.left 7 revision.revision ++ " to cold storage"
    in
    Html.button
        [ class "icon-btn storage-panel__rev-action"
        , classList
            [ ( "storage-panel__rev-action--starting", starting )
            , ( "storage-panel__rev-action--freeze", True )
            ]
        , type_ "button"
        , disabled (busy || revision.blocked /= Nothing)
        , Events.onClick (Actions.confirmOffload revision |> Flow.seq Actions.syncStorageList)
        , title
            ((if starting then
                "Starting to freeze this revision ("

              else
                "Freeze this revision ("
             )
                ++ Model.formatStorageSize revision.local
                ++ ")."
            )
        , attribute "aria-label" label
        , attribute "aria-describedby" blockedId
        ]
        [ iconCustom False "ac_unit" [ attribute "aria-hidden" "true" ] ]


type TransferDirection
    = Freezing
    | Rewarming


storageProgress : TransferDirection -> Int -> Int -> Html msg
storageProgress direction done total =
    let
        label =
            case direction of
                Freezing ->
                    "Freezing"

                Rewarming ->
                    "Rewarming"
    in
    Html.span
        [ class "storage-panel__progress"
        , classList [ ( "storage-panel__progress--rewarming", direction == Rewarming ) ]
        ]
        [ Html.span [ class "storage-panel__progress-label" ]
            [ Html.text
                (if total <= 0 then
                    label ++ "…"

                 else
                    label ++ " " ++ String.fromInt (ratioPercent done total) ++ "%"
                )
            ]
        , Html.span [ class "storage-panel__progress-bar", attribute "aria-hidden" "true" ]
            [ Html.span [ style "width" (ratioWidth done total) ] [] ]
        ]


ratioWidth : Int -> Int -> String
ratioWidth part total =
    if total <= 0 then
        "0%"

    else
        String.fromFloat
            (toFloat
                (round (clamp 0 100 (100 * toFloat part / toFloat total) * 100))
                / 100
            )
            ++ "%"


ratioPercent : Int -> Int -> Int
ratioPercent part total =
    if total <= 0 then
        0

    else
        clamp 0 100 (round (100 * toFloat part / toFloat total))


viewStorageDeleteDialog : Model -> Html (Flow Model ())
viewStorageDeleteDialog model =
    Html.node "dialog"
        [ id Actions.storageUploadDeleteDialogId
        , class "dialog storage-delete-dialog"
        , Events.on "close" (Decode.succeed Actions.clearStorageDeleteUpload)
        ]
        [ Html.viewMaybe (viewStorageDeleteDialogContent model) (Model.getStorageDeleteUpload model) ]


viewStorageDeleteDialogContent : Model -> Model.StorageDeleteUpload -> Html (Flow Model ())
viewStorageDeleteDialogContent model upload =
    let
        matchingRevision =
            ApiData.toMaybe (Model.getStorageView model)
                |> Maybe.andThen
                    (\snapshot ->
                        List.find
                            (\candidate -> candidate.step == upload.stepId && candidate.revision == upload.revision)
                            snapshot.revisions
                    )

        coldNotice =
            case matchingRevision of
                Just revision ->
                    if revision.state == StorageOnloading then
                        [ Html.div [ class "storage-delete-dialog-cold" ]
                            [ Html.span [] [ Html.text "Rewarming frozen files from cold storage…" ]
                            , storageProgress Rewarming revision.done revision.total
                            ]
                        ]

                    else if storageRevisionRewarmable revision then
                        let
                            rewarming =
                                Set.member (Actions.storageRewarmKey revision) (Model.getStorageMoving model)
                        in
                        [ Html.div [ class "storage-delete-dialog-cold" ]
                            [ Html.span []
                                [ Html.text
                                    ("Some files ("
                                        ++ Model.formatStorageSize revision.cold
                                        ++ ") are frozen in cold storage. Rewarm them first if you want to download a copy before deleting."
                                    )
                                ]
                            , Html.button
                                [ class "btn"
                                , type_ "button"
                                , disabled (rewarming || Actions.storageRevisionActionPending model revision)
                                , Events.onClick (Actions.storageRewarmRevision revision)
                                ]
                                [ Html.text
                                    (if rewarming then
                                        "Rewarming…"

                                     else
                                        "Rewarm files"
                                    )
                                ]
                            ]
                        ]

                    else
                        []

                Nothing ->
                    []
    in
    Html.div [ class "dialog-content storage-delete-dialog-content" ]
        ([ Html.span [ class "dialog-title" ] [ Html.text "Delete uploaded data" ]
         , Html.span [ class "dialog-subtitle" ]
            [ Html.text
                (upload.name
                    ++ " · #"
                    ++ String.fromInt upload.stepId
                    ++ " · "
                    ++ String.left 7 upload.revision
                )
            ]
         , Html.node "p" [ class "storage-delete-dialog-warning" ]
            [ Html.text
                ("Frees up to "
                    ++ Model.formatStorageSize upload.frees
                    ++ ". This data was uploaded directly. Uploaded files can't be recreated. To get them back you would have to upload them again. Make sure you have an alternate copy or that you really want to delete it. There is no undeleting it. You can download it here if you wish to."
                )
            ]
         ]
            ++ coldNotice
            ++ [ Html.div [ class "storage-delete-dialog-explorer" ]
                    [ FileBrowser.viewOutputDirectory model upload.stepId upload.revision upload.directory ]
               , Html.div [ class "dialog-actions" ]
                    [ Html.button
                        [ class "btn btn-danger"
                        , type_ "button"
                        , Events.onClick Actions.confirmStorageDeleteUpload
                        ]
                        [ Html.text "Delete" ]
                    , Html.button
                        [ class "btn"
                        , type_ "button"
                        , autofocus True
                        , Events.onClick Actions.closeStorageDeleteUpload
                        ]
                        [ Html.text "Cancel" ]
                    ]
               ]
        )
