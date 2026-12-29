module Actions exposing (..)

import Accessors exposing (An_Optic, all, each, get, has, just, keyI, lens, over, set, try, values)
import Api.Agent as AgentApi
import Api.Api as Api
import Api.ApiData as ApiData exposing (ApiData(..), success)
import Api.Decode as ApiDecode
import Api.Encode as ApiEncode
import Array
import Basics.Extra exposing (flip)
import Browser
import Browser.Dom as Dom
import Browser.Navigation as Nav
import Channels
import Components.Select as Select exposing (itemRef, selected)
import Debounce
import Dict exposing (Dict)
import Dict.Accessors
import Extra.Accessors exposing (A_Traversal, by, orElseT, remkT, where_)
import Extra.FlowError as FlowError exposing (FlowError)
import Extra.Http as Http
import Extra.List as List
import File exposing (File)
import File.Select
import Flow exposing (Flow)
import FormInputs
import Fuzzy
import Grid
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import List.Extra as List
import Maybe.Extra as Maybe
import Model.Core as Model exposing (AddMode(..), BaseRecord, ChildKind(..), ChildRef, CompareActiveData, CompareMode(..), CompareSelection, CompareSource(..), CompareState(..), ListingSort(..), Model, ProjectRecord, SeekWindow, Status(..), StepRecord, Table, TemplateSource(..), TextContent, TreeOp(..))
import Model.Lenses exposing (..)
import Model.Lib exposing (canonicalPathTo)
import Model.Selection as Selection
import Model.Shadow exposing (Field, StepArgValue(..), Widget(..))
import Model.TableSpec as TableSpec exposing (StepSpec, TableSpec)
import Ports
import Route exposing (Route)
import Scroll
import Set exposing (Set)
import Task
import Time
import Toast exposing (Toast)


setListingSort : ListingSort -> Flow Model ()
setListingSort sortField =
    Flow.get
        |> Flow.andThen
            (\model ->
                if get (listingPreferences << listingSort) model == sortField then
                    Flow.over (listingPreferences << listingDescending) not

                else
                    Flow.setAll (listingPreferences << listingSort) sortField
                        |> Flow.seq (Flow.setAll (listingPreferences << listingDescending) False)
            )


toggleListingFoldersFirst : Flow Model ()
toggleListingFoldersFirst =
    Flow.over (listingPreferences << listingFoldersFirst) not


toggleListingShowHidden : Flow Model ()
toggleListingShowHidden =
    Flow.modify (over (listingPreferences << listingShowHidden) not >> Selection.pruneSelection)


toggleListingGroupByType : Flow Model ()
toggleListingGroupByType =
    Flow.over (listingPreferences << listingGroupByType) not


toggleSidebar : Flow Model ()
toggleSidebar =
    Flow.over sidebarOpen not
        |> Flow.seq (Flow.setAll sidebarScroll { top = False, left = False, right = False })


setSidebarScroll : Model.SidebarScroll -> Flow Model ()
setSidebarScroll =
    Flow.setAll sidebarScroll


toggleSidebarNode : Int -> Flow Model ()
toggleSidebarNode projectId =
    Flow.over sidebarExpanded
        (\expanded ->
            if Set.member projectId expanded then
                Set.remove projectId expanded

            else
                Set.insert projectId expanded
        )


expandSidebarPath : List Int -> Flow Model ()
expandSidebarPath projectPath =
    Flow.over sidebarExpanded (Set.union (Set.fromList (Route.rootProjectId :: projectPath)))


discardEditedSrcFiles : TableSpec (BaseRecord a) -> Model -> Model
discardEditedSrcFiles spec model =
    case ( TableSpec.getChildKind spec, try (TableSpec.getLens spec << edited << just << recordId << just) model ) of
        ( StepChild, Just recordId_ ) ->
            over (stepRecordById recordId_ << srcFiles) Model.discardDirectoryFileChanges model

        _ ->
            model


discardAllEditedSrcFiles : Model -> Model
discardAllEditedSrcFiles model =
    all (stepForms << values << edited << just << recordId << just) model
        |> List.foldl
            (\recordId_ -> over (stepRecordById recordId_ << srcFiles) Model.discardDirectoryFileChanges)
            model


toggleAddOrEditRecordForm : TableSpec (BaseRecord a) -> Maybe Int -> Flow Model ()
toggleAddOrEditRecordForm spec mRecordId =
    let
        formLens =
            TableSpec.getLens spec

        updateTable readOnly model t =
            let
                mRecordToEdit =
                    mRecordId |> Maybe.andThen (\recordId -> TableSpec.getFindRecord spec recordId model)

                inspecting =
                    readOnly || Maybe.unwrap False (TableSpec.getIsLocked spec) mRecordToEdit

                formIsOpen =
                    t.edited /= Nothing && not t.nameEditOnly

                notEditingExistingRecord =
                    (t.edited |> Maybe.andThen .id) == Nothing

                togglingCurrentRecord =
                    (t.edited |> Maybe.map .id) == Just mRecordId

                clickedNewRecord =
                    mRecordToEdit == Nothing

                newEdited =
                    if formIsOpen && (togglingCurrentRecord || (clickedNewRecord && notEditingExistingRecord)) then
                        Nothing

                    else if inspecting then
                        mRecordToEdit

                    else
                        mRecordToEdit
                            |> Maybe.withDefault (TableSpec.getDefaultRecord spec model)
                            |> Just

                opensNewRecord =
                    (newEdited |> Maybe.map .id) == Just Nothing
            in
            { t
                | nameEditOnly = False
                , edited = newEdited
                , addMode =
                    if opensNewRecord then
                        t.addMode

                    else
                        AddNew
            }

        scrollAction =
            Flow.attemptTask (Scroll.scrollY (Maybe.unwrap (TableSpec.formId spec) (Model.rowDomId (TableSpec.getChildKind spec)) mRecordId) 0 0)

        focusNameInput editedRecord =
            focusInput (FormInputs.nameInputId (TableSpec.getName spec) editedRecord.id)
    in
    Flow.modify
        (\model ->
            model
                |> discardEditedSrcFiles spec
                |> over formLens (updateTable (isReadOnlyRoute model) model)
        )
        |> Flow.seq Flow.get
        |> Flow.map (try (formLens << edited << just))
        |> Flow.andThen
            (\mEdited ->
                Maybe.unwrap (Flow.pure ()) (\editedRecord -> scrollAction |> Flow.seq (focusNameInput editedRecord)) mEdited
                    |> Flow.seq
                        (case ( TableSpec.getChildKind spec, mEdited |> Maybe.andThen .id ) of
                            ( StepChild, Just stepId ) ->
                                loadNotices stepId

                            _ ->
                                Flow.pure ()
                        )
            )


startInlineRecordNameEdit : TableSpec (BaseRecord a) -> BaseRecord a -> Flow Model ()
startInlineRecordNameEdit spec record =
    Flow.modify
        (\model ->
            model
                |> discardEditedSrcFiles spec
                |> over (TableSpec.getLens spec) (\t -> { t | edited = Just record, nameEditOnly = True, addMode = AddNew })
        )


stopInlineRecordNameEdit : TableSpec a -> Flow Model ()
stopInlineRecordNameEdit spec =
    Flow.over (TableSpec.getLens spec) (\t -> { t | edited = Nothing, nameEditOnly = False, addMode = AddNew })


finishCreate : TableSpec (BaseRecord a) -> BaseRecord a -> Flow Model (BaseRecord a)
finishCreate spec record =
    Flow.pure record.id
        |> Flow.assertJust
        |> Flow.seq (endRecordEdit (TableSpec.getLens spec) |> Flow.seq loadProjects)
        |> Flow.return record


createProject : TableSpec ProjectRecord -> ProjectRecord -> FlowError Http.Error Model ProjectRecord
createProject spec record =
    Flow.forAll (stepConfig << success)
        (\stepConfig_ ->
            Flow.forAll currentProjectId
                (\parentId ->
                    callApi void (Api.createProject stepConfig_ parentId record)
                        |> FlowError.andThen (finishCreate spec)
                )
        )


createStep : Maybe Int -> StepSpec -> StepRecord -> FlowError Http.Error Model StepRecord
createStep mSourceId spec record =
    Flow.forAll currentProjectId
        (\projectId ->
            Flow.forAll (stepConfig << success << Dict.Accessors.at (TableSpec.getName spec) << just)
                (\entry ->
                    callApi void (Api.createStep (Just projectId) mSourceId entry.stepType record)
                        |> FlowError.andThen (showCreatedStep spec projectId)
                )
        )


showCreatedStep : StepSpec -> Int -> StepRecord -> Flow Model StepRecord
showCreatedStep spec projectId created =
    Maybe.unwrap (Flow.pure ())
        (\stepId ->
            Flow.modify
                (over steps (Dict.insert stepId created)
                    >> over store (Model.applyTreeOps [ LinkOp projectId (ChildRef StepChild stepId) ])
                )
        )
        created.id
        |> Flow.seq (endRecordEdit (TableSpec.getLens spec))
        |> Flow.seq (Flow.async (refetchCommitHash |> Flow.seq replayStepStatusBuffer))
        |> Flow.seq (Flow.async loadProjects)
        |> Flow.return created


organizeDebounceConfig : Debounce.Config (Flow Model ())
organizeDebounceConfig =
    { strategy = Debounce.later 5000
    , transform = organizeDebounceMsg
    }


organize : String -> List TreeOp -> Flow Model (Maybe Int)
organize label ops =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    inverse =
                        try store model |> Maybe.unwrap [] (\store_ -> Model.invertTreeOps store_ ops)

                    undoId =
                        (Model.getOrganizeQueue model).nextUndoId

                    mUndoId =
                        if List.isEmpty inverse then
                            Nothing

                        else
                            Just undoId
                in
                Flow.over organizeQueue
                    (\queue ->
                        { queue
                            | nextUndoId = queue.nextUndoId + 1
                            , undo =
                                case mUndoId of
                                    Just _ ->
                                        { id = undoId, label = label, ops = inverse } :: queue.undo

                                    Nothing ->
                                        queue.undo
                        }
                    )
                    |> Flow.seq (organizeApply ops)
                    |> Flow.return mUndoId
            )


organizeApply : List TreeOp -> Flow Model ()
organizeApply ops =
    Flow.modify
        (over store (Model.applyTreeOps ops)
            >> Selection.pruneSelection
        )
        |> Flow.seq (Flow.forAll currentProjectId (\projectId -> Flow.over (projectRollups << Dict.Accessors.id projectId << just) ApiData.toLoading))
        |> Flow.seq (Flow.over organizeQueue (\queue -> { queue | pending = queue.pending ++ ops }))
        |> Flow.seq publishUnsentTreeOps
        |> Flow.seq scheduleOrganizeFlush


undoOrganize : Flow Model ()
undoOrganize =
    Flow.get
        |> Flow.andThen
            (\model ->
                case (Model.getOrganizeQueue model).undo of
                    [] ->
                        Flow.pure ()

                    entry :: rest ->
                        Flow.over organizeQueue (\queue -> { queue | undo = rest })
                            |> Flow.seq (organizeApply entry.ops)
                            |> Flow.seq (addToast True ("Undid " ++ entry.label))
            )


undoOrganizeEntry : Int -> Flow Model ()
undoOrganizeEntry undoId =
    Flow.get
        |> Flow.andThen
            (\model ->
                Flow.when (Selection.listingEditable model) <|
                    case List.filter (\entry -> entry.id == undoId) (Model.getOrganizeQueue model).undo of
                        entry :: _ ->
                            Flow.over organizeQueue (\queue -> { queue | undo = List.filter (\e -> e.id /= undoId) queue.undo })
                                |> Flow.seq (organizeApply entry.ops)

                        [] ->
                            Flow.pure ()
            )


linkExistingRecords : Int -> List ChildRef -> Flow Model ()
linkExistingRecords parentId children_ =
    organize "Link existing" (List.map (LinkOp parentId) children_)
        |> Flow.map (always ())


publishUnsentTreeOps : Flow Model ()
publishUnsentTreeOps =
    Flow.forAll organizeQueue
        (\queue ->
            let
                ops =
                    queue.pending
            in
            callJs "setUnsentTreeOps"
                (\_ ->
                    if List.isEmpty ops then
                        Encode.null

                    else
                        Encode.object
                            [ ( "url", Encode.string Api.batchProjectsUrl )
                            , ( "body", ApiEncode.treeOps ops )
                            ]
                )
                (Decode.succeed ())
                ()
        )


scheduleOrganizeFlush : Flow Model ()
scheduleOrganizeFlush =
    Flow.forAll organizeQueue
        (\queue ->
            let
                ( newDebounce, debounceCmd ) =
                    Debounce.push organizeDebounceConfig () queue.debounce
            in
            Flow.setAll organizeQueue { queue | debounce = newDebounce }
                |> Flow.seq (Flow.async (Flow.lift debounceCmd |> Flow.andThen identity))
        )


organizeDebounceMsg : Debounce.Msg -> Flow Model ()
organizeDebounceMsg msg =
    Flow.forAll organizeQueue
        (\queue ->
            let
                flush () =
                    Task.perform (\_ -> flushOrganize) (Task.succeed ())

                ( newDebounce, debounceCmd ) =
                    Debounce.update organizeDebounceConfig (Debounce.takeLast flush) msg queue.debounce
            in
            Flow.setAll organizeQueue { queue | debounce = newDebounce }
                |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)
        )


flushOrganize : Flow Model ()
flushOrganize =
    Flow.forAll organizeQueue
        (\queue ->
            Flow.when (List.isEmpty queue.inFlight && not (List.isEmpty queue.pending))
                (Flow.setAll organizeQueue { queue | pending = [], inFlight = queue.pending }
                    |> Flow.seq publishUnsentTreeOps
                    |> Flow.seq (Api.postTreeOps queue.pending |> Flow.andThen sendOrganizeResult)
                )
        )


sendOrganizeResult : Result Http.Error () -> Flow Model ()
sendOrganizeResult result =
    Flow.over organizeQueue (\queue -> { queue | inFlight = [] })
        |> Flow.seq
            (case result of
                Ok () ->
                    Flow.async refreshProjectRollup
                        |> Flow.seq refetchCommitHash
                        |> Flow.seq (Flow.async loadProjects)

                Err err ->
                    Flow.over organizeQueue (\queue -> { queue | undo = [] })
                        |> Flow.seq (addToast False (Http.errorMessage err))
                        |> Flow.seq loadProjects
            )
        |> Flow.seq publishUnsentTreeOps
        |> Flow.seq
            (Flow.forAll organizeQueue
                (\queue ->
                    Flow.when (not (List.isEmpty queue.pending)) scheduleOrganizeFlush
                )
            )


loadProjects : Flow Model ()
loadProjects =
    Flow.get
        |> Flow.andThen
            (\model ->
                case ApiData.toMaybe (get stepConfig model) of
                    Just stepConfig_ ->
                        let
                            target =
                                try (route << Route.page << Route.viewedCommitT) model

                            requestedRevision =
                                case target of
                                    Just commit ->
                                        Just commit

                                    Nothing ->
                                        ApiData.toMaybe (Model.getCommitHash model)

                            request =
                                Model.getProjectsRequest model + 1
                        in
                        Flow.setAll projectsRequest request
                            |> Flow.seq (Flow.when (not (has loadedProjects model)) (Flow.setAll projects (Loading Nothing)))
                            |> Flow.seq
                                (Api.fetchProjects target stepConfig_
                                    |> Flow.andThen
                                        (\result ->
                                            Flow.get
                                                |> Flow.andThen
                                                    (\current ->
                                                        if Model.getProjectsRequest current /= request then
                                                            Flow.pure ()

                                                        else
                                                            applyLoadedProjects target requestedRevision result
                                                    )
                                        )
                                )

                    Nothing ->
                        Flow.pure ()
            )


applyLoadedProjects : Maybe String -> Maybe String -> Result Http.Error (Dict Int ApiDecode.ProjectDecode) -> Flow Model ()
applyLoadedProjects target requestedRevision result =
    case result of
        Ok projectDecodes_ ->
            Flow.get
                |> Flow.andThen
                    (\model ->
                        let
                            fetchedSteps =
                                Dict.foldl (\_ decode acc -> Dict.union acc decode.stepDefs) Dict.empty projectDecodes_

                            fetchedProjects =
                                Dict.map (\_ decode -> decode.record) projectDecodes_

                            mergedSteps =
                                Model.mergeSteps fetchedSteps (get steps model)

                            mergedProjects =
                                try loadedProjects model |> Maybe.unwrap fetchedProjects (Model.mergeProjects fetchedProjects)
                        in
                        Flow.modify
                            (set projects (ApiData.Success mergedProjects)
                                >> set steps mergedSteps
                                >> set workspaceRevision requestedRevision
                            )
                            |> Flow.seq syncStorageList
                            |> Flow.seq
                                (Flow.when
                                    (target == Nothing && try (route << Route.page << Route.viewedCommitT) model == Nothing)
                                    reapplyOrganizeQueue
                                )
                            |> Flow.seq (Flow.modify Selection.pruneSelection)
                            |> Flow.seq (Flow.async (Flow.yield () |> Flow.seq (Flow.modify Model.Lib.warmStepSearch)))
                            |> Flow.seq (Flow.async replayStepStatusBuffer)
                            |> Flow.seq (Flow.async refreshProjectRollup)
                            |> Flow.seq (Flow.async loadProjectReviews)
                            |> Flow.seq
                                (Flow.whenHas (route << Route.page << Route.artifact)
                                    (\artifact ->
                                        Flow.async ensureArtifactComparison
                                            |> Flow.seq (ensureArtifactProjectStatus artifact)
                                    )
                                )
                    )

        Err err ->
            loadProjectsFailed err


loadProjectsFailed : Http.Error -> Flow Model ()
loadProjectsFailed err =
    Flow.setAll projects (ApiData.Error err)
        |> Flow.seq syncStorageList
        |> Flow.seq (addToast False (Http.errorMessage err))


reapplyOrganizeQueue : Flow Model ()
reapplyOrganizeQueue =
    Flow.forAll organizeQueue
        (\queue ->
            let
                ops =
                    queue.inFlight ++ queue.pending
            in
            Flow.modify (over store (Model.applyTreeOps ops))
        )


replayStepStatusBuffer : Flow Model ()
replayStepStatusBuffer =
    Flow.getAll (stepStatusBuffer << values)
        ((|>) (Flow.setAll stepStatusBuffer Dict.empty) << Flow.seq << Flow.batchM << List.map applyStepStatuses)


applyStepStatus : String -> Maybe String -> ApiData Status -> ApiData Model.StepRunState -> ApiData Model.StepRunState
applyStepStatus snapshotCommit mCertificate status_ rs =
    let
        showsSameOutputs current =
            current.commit == snapshotCommit || (Maybe.isJust mCertificate && current.certificate == mCertificate)

        updated =
            case ApiData.toMaybe rs |> Maybe.filter showsSameOutputs of
                Just current ->
                    { current | commit = snapshotCommit, certificate = Maybe.orElse current.certificate mCertificate, status = status_ }

                Nothing ->
                    { commit = snapshotCommit
                    , certificate = mCertificate
                    , status = status_
                    , outputsCommit = snapshotCommit
                    , directoryView = { children = NotAsked, expanded = False, extras = NotAsked, size = Nothing, mimeType = Nothing, hasRewarming = False }
                    }
    in
    if rs == Success updated then
        rs

    else
        Success updated


applyStatusSnapshot : Model.StatusReport -> ApiData Model.StepRunState -> ApiData Model.StepRunState
applyStatusSnapshot report rs =
    let
        pendingRun =
            has
                (success
                    << where_ (.commit >> (==) report.commit)
                    << status
                    << where_ ((==) (Loading (Just StatusRunning)))
                )
                rs
    in
    if pendingRun && List.member report.status [ StatusNotStarted, StatusBuiltNotCertified ] then
        rs

    else
        applyStepStatus report.commit report.certificate (Success report.status) rs


setLocalStepStatus : Int -> ApiData Status -> Flow Model ()
setLocalStepStatus stepId status_ =
    Flow.get
        |> Flow.andThen
            (\model ->
                stepRevisionById stepId model
                    |> Maybe.unwrap (Flow.pure ())
                        (\revision ->
                            Flow.over (stepRecordById stepId << runState) (applyStepStatus revision Nothing status_)
                        )
            )


loadUserRepoInfo : Flow Model ()
loadUserRepoInfo =
    callApi userRepoInfo Api.fetchUserRepoInfo |> Flow.return ()


loadTokenSession : Flow Model ()
loadTokenSession =
    Api.fetchTokenSession |> Flow.andThen (Flow.setAll tokenSession)


loadStepConfig : Flow Model ()
loadStepConfig =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    mCommit_ =
                        try (route << Route.page << Route.viewedCommitT) model
                in
                callApi stepConfig (Api.fetchStepConfig mCommit_)
                    |> Flow.seq
                        (case mCommit_ of
                            Nothing ->
                                refetchCommitHash

                            Just c ->
                                Flow.setAll commitHash (ApiData.Success c)
                        )
            )
        |> Flow.return ()


loadPresets : Flow Model ()
loadPresets =
    Flow.try (route << Route.page << Route.viewedCommitT)
        (callApi presets << Api.fetchPresets)
        |> Flow.return ()


reloadWorkspaceData : Flow Model ()
reloadWorkspaceData =
    Flow.get
        |> Flow.andThen
            (\model ->
                if isReadOnlyRoute model then
                    Flow.setAll workspaceRefreshPending False

                else
                    Flow.setAll workspaceRefreshPending True
                        |> Flow.seq requestCommitHash
            )


-- A turn finishing and a status snapshot can announce the same change.
-- Only a head the workspace is neither loaded at nor already reloading needs
-- to reload the tree. A superseded commit-hash request leaves
-- workspaceRefreshPending set so the winning request drives the refresh.
refreshChangedHead : Model -> String -> Flow Model ()
refreshChangedHead model head =
    let
        needsRefresh =
            Model.getWorkspaceReloadRevision model /= Just head
                && (Model.getWorkspaceRevision model /= Just head
                        || ApiData.toMaybe (Model.getStepConfig model) == Nothing
                        || ApiData.toMaybe (Model.getProjects model) == Nothing
                   )
    in
    Flow.when needsRefresh (reloadWorkspaceAtHead head)


reloadWorkspaceAtHead : String -> Flow Model ()
reloadWorkspaceAtHead head =
    let
        atHead model =
            not (isReadOnlyRoute model) && Model.viewedRevision model == Just head

        configLoaded model =
            ApiData.settled (Model.getPresets model) && ApiData.settled (Model.getStepConfig model)

        clearReload =
            Flow.over workspaceReloadRevision
                (\loading ->
                    if loading == Just head then
                        Nothing

                    else
                        loading
                )
    in
    Flow.setAll workspaceReloadRevision (Just head)
        |> Flow.seq (Flow.over projectsRequest ((+) 1))
        |> Flow.seq (Flow.async ensureArtifactComparison)
        |> Flow.seq (Flow.whenHas (route << Route.page << Route.artifact) (Flow.async << ensureArtifactProjectStatus))
        |> Flow.seq
            (Flow.gather_
                (Flow.batchM
                    [ callApi (where_ atHead << presets) (Api.fetchPresets Nothing)
                        |> Flow.map (always ())
                    , callApi (where_ atHead << stepConfig) (Api.fetchStepConfig Nothing)
                        |> Flow.map (always ())
                    ]
                )
            )
        |> Flow.seq
            (Flow.get
                |> Flow.andThen
                    (\model ->
                        if atHead model && configLoaded model then
                            loadProjects
                                |> Flow.seq
                                    (Flow.get
                                        |> Flow.andThen
                                            (\after ->
                                                if atHead after then
                                                    clearReload
                                                        |> Flow.seq (Flow.whenHas currentProjectId (\projectId -> requestProjectStatus projectId Nothing))

                                                else
                                                    resumeWorkspaceRefresh after
                                            )
                                    )

                        else
                            resumeWorkspaceRefresh model
                    )
            )


resumeWorkspaceRefresh : Model -> Flow Model ()
resumeWorkspaceRefresh model =
    if isReadOnlyRoute model then
        Flow.setAll workspaceReloadRevision Nothing
            |> Flow.seq (Flow.setAll workspaceRefreshPending False)

    else
        case Model.viewedRevision model of
            Just head ->
                reloadWorkspaceAtHead head

            Nothing ->
                Flow.setAll workspaceReloadRevision Nothing
                    |> Flow.seq (Flow.over (remkT presets) ApiData.stopLoading)
                    |> Flow.seq (Flow.over (remkT stepConfig) ApiData.stopLoading)


ensureArtifactProjectStatus : Route.ArtifactParams -> Flow Model ()
ensureArtifactProjectStatus artifact =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    knownRevision =
                        try (stepRecordById artifact.stepId << runState << success << commit) model
                in
                Flow.when (knownRevision == Nothing || knownRevision /= Model.viewedRevision model)
                    (requestProjectStatus (Route.pathProjectId artifact.projectPath) Nothing)
            )


chooseProjectPreset : A_Traversal Model (Table ProjectRecord) -> String -> Flow Model ()
chooseProjectPreset tableLens =
    Flow.setAll (remkT tableLens << edited << just << templateSource) << FromPreset


chooseProjectCustom : A_Traversal Model (Table ProjectRecord) -> Flow Model ()
chooseProjectCustom tableLens =
    Flow.forAll (presets << success)
        (\presets_ ->
            Flow.over (remkT tableLens << edited << just << templateSource)
                (CustomTemplates << Model.effectiveTemplates presets_)
        )


addProjectTemplate : A_Traversal Model (Table ProjectRecord) -> String -> Flow Model ()
addProjectTemplate tableLens template =
    Flow.forAll (presets << success)
        (\presets_ ->
            Flow.over (remkT tableLens << edited << just << templateSource)
                (\source ->
                    let
                        current =
                            Model.effectiveTemplates presets_ source
                    in
                    if List.member template current then
                        source

                    else
                        CustomTemplates (current ++ [ template ])
                )
        )


removeProjectTemplate : A_Traversal Model (Table ProjectRecord) -> String -> Flow Model ()
removeProjectTemplate tableLens template =
    Flow.forAll (presets << success)
        (\presets_ ->
            Flow.over (remkT tableLens << edited << just << templateSource)
                (CustomTemplates
                    << List.filter ((/=) template)
                    << Model.effectiveTemplates presets_
                )
        )


refetchCommitHash : Flow Model ()
refetchCommitHash =
    requestCommitHash


requestCommitHash : Flow Model ()
requestCommitHash =
    Flow.over commitHashRequest ((+) 1)
        |> Flow.seq (Flow.over commitHash ApiData.toLoading)
        |> Flow.seq
            (Flow.forAll commitHashRequest
                (\request ->
                    Api.fetchCommitHash
                        |> Flow.andThen (receiveCommitHash request)
                )
            )


receiveCommitHash : Int -> Result Http.Error String -> Flow Model ()
receiveCommitHash request result =
    Flow.get
        |> Flow.andThen
            (\model ->
                if Model.getCommitHashRequest model /= request then
                    -- Leave workspaceRefreshPending set for the request that wins.
                    Flow.pure ()

                else if isReadOnlyRoute model then
                    Flow.setAll workspaceRefreshPending False

                else
                    let
                        refreshPending =
                            Model.getWorkspaceRefreshPending model
                    in
                    case result of
                        Ok head ->
                            Flow.setAll commitHash (ApiData.Success head)
                                |> Flow.seq (Flow.setAll workspaceRefreshPending False)
                                |> Flow.seq
                                    (Flow.when refreshPending
                                        (Flow.get
                                            |> Flow.andThen (\current -> refreshChangedHead current head)
                                        )
                                    )

                        Err error ->
                            Flow.setAll commitHash (ApiData.Error error)
                                |> Flow.seq (Flow.setAll workspaceRefreshPending False)
                                |> Flow.seq (addToast False (Http.errorMessage error))
            )


loadProjectRollup : Flow Model ()
loadProjectRollup =
    Flow.forAll currentProjectPath
        (\projectPath ->
            let
                projectId =
                    Route.pathProjectId projectPath
            in
            Flow.try (route << Route.page << Route.viewedCommitT)
                (\mCommit_ ->
                    Flow.get
                        |> Flow.andThen
                            (\model ->
                                let
                                    request =
                                        Dict.get projectId (Model.getRollupRequests model)
                                            |> Maybe.withDefault 0
                                            |> (+) 1
                                in
                                Flow.over rollupRequests (Dict.insert projectId request)
                                    |> Flow.seq (Flow.over rollupInFlight (Dict.insert projectId False))
                                    |> Flow.seq
                                        (Flow.over projectRollups
                                            (Dict.update projectId (Maybe.withDefault ApiData.NotAsked >> ApiData.toLoading >> Just))
                                        )
                                    |> Flow.seq (Api.fetchProjectRollup projectId mCommit_ |> Flow.andThen (settleProjectRollup projectId mCommit_ request))
                            )
                )
        )


refreshProjectRollup : Flow Model ()
refreshProjectRollup =
    Flow.forAll currentProjectPath
        (\projectPath ->
            let
                projectId =
                    Route.pathProjectId projectPath
            in
            Flow.get
                |> Flow.andThen
                    (\model ->
                        if Dict.member projectId (Model.getRollupInFlight model) then
                            Flow.over rollupInFlight (Dict.insert projectId True)

                        else
                            loadProjectRollup
                    )
        )


settleProjectRollup : Int -> Maybe String -> Int -> Result Http.Error Model.ProjectRollup -> Flow Model ()
settleProjectRollup projectId mCommit request result =
    Flow.get
        |> Flow.andThen
            (\model ->
                if Dict.get projectId (Model.getRollupRequests model) /= Just request then
                    Flow.pure ()

                else
                    let
                        stale =
                            Dict.get projectId (Model.getRollupInFlight model) == Just True

                        current =
                            rollupTarget model == Just ( projectId, mCommit )
                    in
                    Flow.over rollupInFlight (Dict.remove projectId)
                        |> Flow.seq
                            (Flow.when current
                                (Flow.over projectRollups (Dict.insert projectId (settledRollup (Model.getOrganizeQueue model) result))
                                    |> Flow.seq
                                        (Flow.pure result
                                            |> FlowError.foldResult (\_ -> Flow.pure ()) (\err -> addToast False (Http.errorMessage err))
                                        )
                                )
                            )
                        |> Flow.seq (Flow.when stale (Flow.async loadProjectRollup))
            )


rollupTarget : Model -> Maybe ( Int, Maybe String )
rollupTarget model =
    Maybe.map
        (\path -> ( Route.pathProjectId path, try (route << Route.page << Route.viewedCommitT) model ))
        (try currentProjectPath model)


settledRollup : Model.OrganizeQueue -> Result Http.Error Model.ProjectRollup -> ApiData Model.ProjectRollup
settledRollup queue result =
    case result of
        Ok rollup ->
            if List.isEmpty queue.pending && List.isEmpty queue.inFlight then
                Success rollup

            else
                Loading (Just rollup)

        Err err ->
            Error err


loadProjectReviews : Flow Model ()
loadProjectReviews =
    let
        reviewTarget : Model -> Maybe ( Int, String )
        reviewTarget model =
            Maybe.map2 Tuple.pair
                (try currentProjectId model)
                (Model.viewedRevision model)
    in
    Flow.get
        |> Flow.map reviewTarget
        |> Flow.assertJust
        |> Flow.andThen
            (\(( projectId_, commit_ ) as target) ->
                Flow.modify (over (projectSteps projectId_) (over (review << just << comparison) ApiData.toLoading))
                    |> Flow.seq (Api.fetchProjectReviews projectId_ commit_)
                    |> Flow.andThen
                        (\result ->
                            Flow.get
                                |> Flow.andThen
                                    (\model ->
                                        if reviewTarget model == Just target then
                                            Flow.modify (over (projectSteps projectId_) (mergeReviewReport result))
                                                |> Flow.seq runBuiltStepStatusHooks
                                                |> Flow.seq (refreshViewedStepStatuses (projectSteps projectId_ << where_ (lostReviewSince model)))

                                        else
                                            Flow.modify (over (projectSteps projectId_) (over (review << just << comparison) ApiData.stopLoading))
                                                |> Flow.seq (Flow.async loadProjectReviews)
                                    )
                        )
            )


mergeReviewReport : Result Http.Error (Dict Int Model.ReviewReport) -> StepRecord -> StepRecord
mergeReviewReport result record =
    case result of
        Ok reports ->
            record.id
                |> Maybe.andThen (\stepId -> Dict.get stepId reports)
                |> Maybe.unwrap (over (review << just << comparison) ApiData.stopLoading record)
                    (applyReviewReport record)

        Err err ->
            set (review << just << comparison) (Error err) record


lostReviewSince : Model -> StepRecord -> Bool
lostReviewSince before record =
    not (has (review << just) record) && Maybe.unwrap False (\stepId -> has (stepRecordById stepId << review << just) before) record.id


applyReviewReport : StepRecord -> Model.ReviewReport -> StepRecord
applyReviewReport record report =
    { record
        | review = report.review
        , runState = Maybe.unwrap record.runState (\reviewed -> reviewedRunState reviewed.revision report.reviewedCertificate report.reviewedStatus record.runState) report.review
    }


reviewedRunState : String -> Maybe String -> Maybe Model.Status -> ApiData Model.StepRunState -> ApiData Model.StepRunState
reviewedRunState revision mCertificate mStatus runState_ =
    case ( ApiData.toMaybe runState_ |> Maybe.filter (.commit >> (==) revision), mStatus ) of
        ( Just current, Just status_ ) ->
            if current.status == Loading (Just Model.StatusRunning) && status_ /= Model.StatusRunning then
                Success current

            else
                applyStepStatus revision mCertificate (Success status_) runState_

        ( Just current, Nothing ) ->
            Success current

        ( Nothing, _ ) ->
            applyStepStatus revision mCertificate (Success (Maybe.withDefault Model.StatusNotStarted mStatus)) runState_


refreshReviews : Flow Model ()
refreshReviews =
    refetchCommitHash |> Flow.seq (Flow.async loadProjectReviews)


whenStepIdle : Int -> Flow Model () -> Flow Model ()
whenStepIdle stepId io =
    Flow.get
        |> Flow.andThen
            (\model ->
                Flow.when (try (stepRecordById stepId << isUpdating) model == Just False)
                    (Flow.setting (stepRecordById stepId << isUpdating) io)
            )


settleReview : Int -> Maybe Model.Review -> String -> Result Http.Error Bool -> Flow Model ()
settleReview stepId mReview message result =
    case result of
        Ok True ->
            Flow.async (addToast False "The viewed output differs from the reviewed output. Remove the review first to record the newer revision.")
                |> Flow.seq refreshReviews

        Ok False ->
            Flow.setAll (stepRecordById stepId << review) mReview
                |> Flow.seq refreshReviews
                |> Flow.seq (Flow.when (Maybe.isNothing mReview) (refreshViewedStepStatuses (stepRecordById stepId)))
                |> Flow.seq (Flow.setAll reviewDraft Nothing)
                |> Flow.seq (Flow.async (addToast True message))

        Err err ->
            Flow.async (addToast False (Http.errorMessage err))


refreshViewedStepStatuses : A_Traversal Model StepRecord -> Flow Model ()
refreshViewedStepStatuses records =
    Flow.whenHas records
        (always
            (Flow.over (remkT records << runState << success << status) ApiData.toLoading
                |> Flow.seq (Flow.forAll currentProjectId (Flow.try viewedRevision << requestProjectStatus))
            )
        )


reviewStep : Model.ReviewDraft -> Flow Model ()
reviewStep draft =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    mCommit_ =
                        try (route << Route.page << Route.viewedCommitT) model
                in
                whenStepIdle draft.stepId
                    (Api.reviewStep draft mCommit_
                        |> Flow.andThen (settleReview draft.stepId (Maybe.map (\revision -> { revision = revision, reviewedBy = draft.reviewedBy, comments = draft.comments, comparison = NotAsked }) (Model.viewedRevision model)) "Step reviewed.")
                    )
            )


setReviewDraft : Model.ReviewDraft -> Flow Model ()
setReviewDraft draft =
    Flow.setAll reviewDraft (Just draft)


toggleDiffPanel : Int -> Flow Model ()
toggleDiffPanel stepId =
    Flow.over openDiff
        (\shown ->
            if Maybe.map Tuple.first shown == Just stepId then
                Nothing

            else
                Just ( stepId, 1 )
        )


removeReview : Int -> Flow Model ()
removeReview stepId =
    whenStepIdle stepId
        (Api.removeReview stepId
            |> Flow.map (Result.map (always False))
            |> Flow.andThen (settleReview stepId Nothing "Review removed.")
        )


upsertRecord :
    TableSpec (BaseRecord a)
    -> (BaseRecord a -> Flow Model (BaseRecord a))
    -> (BaseRecord a -> Flow Model ())
    -> (Model -> Int -> BaseRecord a -> Flow Model ())
    -> Flow Model ()
upsertRecord spec readExtraInputs createNew saveExisting =
    let
        lens =
            TableSpec.getLens spec

        readFormInputs edited_ =
            readInput (FormInputs.nameInputId (TableSpec.getName spec) edited_.id)
                |> Flow.map (Maybe.unwrap edited_ (\typedName -> { edited_ | name = typedName }))
                |> Flow.andThen readExtraInputs
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                Flow.when (try (lens << isUpdating) model /= Just True) <|
                    (Flow.pure (Maybe.map2 Tuple.pair (try (lens << edited << just) model) (try (lens << addMode) model))
                        |> Flow.assertJust
                        |> Flow.andThen (\( edited_, addMode_ ) -> readFormInputs edited_ |> Flow.map (\typed -> ( typed, addMode_ )))
                        |> Flow.assertCondition (\( typed, addMode_ ) -> String.trim typed.name /= "" || addMode_ == LinkExisting)
                        |> Flow.andThen
                            (\( typed, addMode_ ) ->
                                case ( typed.id, addMode_ ) of
                                    ( Nothing, AddNew ) ->
                                        Flow.setting (lens << isUpdating) (createNew typed)

                                    ( Nothing, LinkExisting ) ->
                                        Flow.forAll currentProjectId
                                            (\parentId ->
                                                linkExistingRecords parentId (all (lens << selectExistingSteps << selected << each << itemRef << just) model)
                                                    |> Flow.seq (Flow.setAll (lens << selectExistingSteps << selected) [])
                                                    |> Flow.seq (endRecordEdit lens)
                                            )

                                    ( Just recordId, _ ) ->
                                        Flow.setting (lens << isUpdating) (saveExisting model recordId typed)
                            )
                    )
            )


upsertProject : TableSpec ProjectRecord -> Flow Model ()
upsertProject spec =
    upsertRecord spec
        Flow.pure
        (\edited_ -> createProject spec edited_ |> Flow.return ())
        (\_ recordId edited_ ->
            saveExistingRecord (projectRecordById recordId)
                edited_
                (\current -> { current | name = edited_.name, templateSource = edited_.templateSource })
                spec
                |> Flow.seq loadProjects
        )


readStepFormInputs : StepSpec -> StepRecord -> Flow Model StepRecord
readStepFormInputs spec record =
    let
        tableName =
            TableSpec.getName spec
    in
    Flow.get
        |> Flow.map (try (stepConfig << success << Dict.Accessors.at tableName << just) >> Maybe.unwrap [] (.stepType >> FormInputs.stepTypeFields))
        |> Flow.andThen (\fields -> readFieldValues (FormInputs.argsInputId tableName record.id) fields record.args)
        |> Flow.andThen
            (\typedArgs ->
                readInput (FormInputs.noteInputId tableName record.id)
                    |> Flow.map (\mTypedNote -> { record | args = typedArgs, note = Maybe.withDefault record.note mTypedNote })
            )


readFieldValues : String -> List Field -> Dict String StepArgValue -> Flow Model (Dict String StepArgValue)
readFieldValues parentId fields values =
    FormInputs.fieldInputs parentId fields values
        |> Flow.traverse
            (\input ->
                let
                    initial =
                        FormInputs.defaultArgValue input.field.widget
                in
                readArgValue input.id input.field.widget (Maybe.withDefault initial input.value)
                    |> Flow.map
                        (\typed ->
                            if input.value == Nothing && typed == initial then
                                Nothing

                            else
                                Just ( input.field.name, typed )
                        )
            )
        |> Flow.map (\typed -> Dict.union (Dict.fromList (List.filterMap identity typed)) values)


readArgValue : String -> Widget -> StepArgValue -> Flow Model StepArgValue
readArgValue inputId widget value =
    case ( widget, value ) of
        ( WList element, TListValue items ) ->
            FormInputs.listRows inputId items
                |> Flow.traverse (\( rowId, item ) -> readArgValue rowId element item)
                |> Flow.map TListValue

        ( WRecord fields, TRecordValue values ) ->
            readFieldValues inputId fields values
                |> Flow.map TRecordValue

        _ ->
            if FormInputs.isTextWidget widget then
                readInput inputId
                    |> Flow.map (Maybe.unwrap value TStringValue)

            else
                Flow.pure value


upsertStep : StepSpec -> Flow Model ()
upsertStep spec =
    Flow.forAll currentProjectId
        (\_ ->
            upsertRecord spec
                (readStepFormInputs spec)
                (\edited_ -> createStep Nothing spec edited_ |> Flow.return ())
                (\model stepId edited_ ->
                    readSrcFileEdits (TableSpec.getName spec) stepId
                        |> Flow.andThen
                            (\srcFileEdits ->
                                let
                                    srcFilePaths =
                                        (try (stepRecordById stepId << srcFiles) model
                                            |> Maybe.unwrap [] (Model.srcFileChangePaths [])
                                        )
                                            ++ Dict.keys srcFileEdits
                                            |> List.unique

                                    definitionChanged =
                                        try (stepRecordById stepId << args) model
                                            /= Just edited_.args
                                            || not (List.isEmpty srcFilePaths)

                                    downstream =
                                        if definitionChanged then
                                            Model.downstreamStepIds stepId (get steps model)
                                                |> Set.filter (\id -> try (stepRecordById id << review) model == Just Nothing)

                                        else
                                            Set.empty

                                    mergeFn r =
                                        { edited_
                                            | runState =
                                                if definitionChanged then
                                                    ApiData.loading Nothing

                                                else
                                                    r.runState
                                            , srcFiles = Model.closeDirectoryFileViews r.srcFiles
                                            , srcFileDraftOpen = r.srcFileDraftOpen
                                            , srcFileWriting = r.srcFileWriting
                                        }

                                    saveSrcFiles =
                                        saveSrcFileChanges stepId srcFileEdits srcFilePaths
                                in
                                invalidateStepStatuses downstream
                                    |> Flow.seq (saveExistingRecordWith saveSrcFiles (stepRecordById stepId) edited_ mergeFn spec)
                                    |> Flow.andThen (\saved -> Flow.when definitionChanged (recheckStepStatuses saved stepId downstream))
                            )
                )
        )


invalidateStepStatuses : Set Int -> Flow Model ()
invalidateStepStatuses stepIds =
    Flow.modify
        (\model ->
            Set.foldl (\stepId -> set (stepRecordById stepId << runState) (ApiData.loading Nothing)) model stepIds
        )


recheckStepStatuses : Bool -> Int -> Set Int -> Flow Model ()
recheckStepStatuses saved stepId downstream =
    Flow.get
        |> Flow.andThen
            (\model ->
                try loadedProjects model
                    |> Maybe.unwrap (Flow.pure ())
                        (\_ ->
                            let
                                parentsOf id =
                                    List.map Tuple.first (Model.parentLinks StepChild id (Model.getProjectIndex model))

                                ( rechecked, broadcastByServer ) =
                                    if saved then
                                        ( downstream, Set.fromList (parentsOf stepId) )

                                    else
                                        ( Set.insert stepId downstream, Set.empty )

                                projectIds =
                                    Set.diff (Set.fromList (List.concatMap parentsOf (Set.toList rechecked))) broadcastByServer
                            in
                            Set.foldl
                                (\projectId acc -> acc |> Flow.seq (Flow.async (requestProjectStatus projectId Nothing)))
                                (Flow.pure ())
                                projectIds
                        )
            )


endRecordEdit : A_Traversal Model (Table (BaseRecord a)) -> Flow Model ()
endRecordEdit lens =
    Flow.over (remkT lens) (\t -> { t | edited = Nothing, addMode = AddNew })


saveExistingRecord : A_Traversal Model (BaseRecord a) -> BaseRecord a -> (BaseRecord a -> BaseRecord a) -> TableSpec (BaseRecord a) -> Flow Model Bool
saveExistingRecord =
    saveExistingRecordWith (Flow.pure True)


saveExistingRecordWith : Flow Model Bool -> A_Traversal Model (BaseRecord a) -> BaseRecord a -> (BaseRecord a -> BaseRecord a) -> TableSpec (BaseRecord a) -> Flow Model Bool
saveExistingRecordWith beforeRequest storeRecord record mergeFn spec =
    let
        clearUpdating =
            Flow.forAll now
                (\posix ->
                    Flow.over storeRecord
                        (\r -> { r | isUpdating = False, lastModifiedAt = Just posix })
                        |> Flow.seq refreshReviews
                )

        saveRecord =
            Flow.over storeRecord
                (\r ->
                    let
                        merged =
                            mergeFn r
                    in
                    { merged | isUpdating = True }
                )
                |> Flow.seq (endRecordEdit (TableSpec.getLens spec))
                |> Flow.seq
                    (callApi void (Api.saveRecord spec record)
                        |> FlowError.foldResult (\_ -> clearUpdating |> Flow.return True) (\_ -> clearUpdating |> Flow.return False)
                    )
    in
    Flow.over storeRecord (\r -> { r | isUpdating = True })
        |> Flow.seq beforeRequest
        |> Flow.andThen
            (\beforeRequestSucceeded ->
                if beforeRequestSucceeded then
                    saveRecord

                else
                    clearUpdating |> Flow.return False
            )


onUrlRequest : Browser.UrlRequest -> Flow Model ()
onUrlRequest urlRequest =
    case urlRequest of
        Browser.Internal url ->
            Flow.forAll route
                (\currentRoute ->
                    let
                        targetRoute =
                            Route.fromUrl url
                    in
                    Flow.forAll key
                        (\k -> Flow.lift (Nav.pushUrl k (Route.toString (inheritChat currentRoute targetRoute))))
                )

        Browser.External href ->
            Flow.lift (Nav.load href)


goToRoute : Route -> Flow Model ()
goToRoute targetRoute =
    Flow.forAll route
        (\currentRoute ->
            Flow.forAll key
                (\k -> Flow.lift (Nav.pushUrl k (Route.toString (inheritChat currentRoute targetRoute))))
        )


replaceRoute : Route -> Flow Model ()
replaceRoute targetRoute =
    Flow.forAll route
        (\currentRoute ->
            Flow.forAll key
                (\k -> Flow.lift (Nav.replaceUrl k (Route.toString (inheritChat currentRoute targetRoute))))
        )


relocateStrayHighlight : Route -> Flow Model Bool
relocateStrayHighlight currentRoute =
    case currentRoute.page of
        Route.Project params ->
            case params.mHighlight of
                Just highlight ->
                    Flow.get
                        |> Flow.andThen
                            (\model ->
                                let
                                    index =
                                        Model.getProjectIndex model

                                    parents =
                                        List.map Tuple.first (Model.parentLinks StepChild highlight.id index)
                                in
                                case parents of
                                    firstParent :: _ ->
                                        if List.member (Route.pathProjectId params.projectPath) parents then
                                            Flow.pure False

                                        else
                                            replaceRoute { currentRoute | page = Route.Project { params | projectPath = Model.canonicalProjectPath [] index firstParent } }
                                                |> Flow.map (always True)

                                    [] ->
                                        Flow.pure False
                            )

                Nothing ->
                    Flow.pure False

        _ ->
            Flow.pure False


inheritChat : Route -> Route -> Route
inheritChat currentRoute targetRoute =
    case targetRoute.chat of
        Just _ ->
            targetRoute

        Nothing ->
            { targetRoute | chat = currentRoute.chat }


resetPageScroll : Flow Model ()
resetPageScroll =
    Flow.attemptTask (Dom.setViewport 0 0)


clearStepDetails : Int -> Maybe String -> Flow Model ()
clearStepDetails id commit =
    let
        key =
            Model.stepLogKey id commit
    in
    Flow.over stepLogs (Dict.remove key)
        |> Flow.seq (Flow.over coldInputs (Dict.remove key))


updateColdInputs : String -> (Model.ColdInputEntry -> Model.ColdInputEntry) -> Flow Model ()
updateColdInputs key change =
    Flow.over coldInputs (Dict.update key (Maybe.withDefault Model.noColdInputs >> change >> Just))


stepDetailsKey : Int -> Model -> ( Maybe String, String )
stepDetailsKey id model =
    let
        revision =
            stepRevisionById id model
    in
    ( revision, Model.stepLogKey id revision )


loadColdInputs : Int -> Flow Model ()
loadColdInputs id =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    ( revision, key ) =
                        stepDetailsKey id model
                in
                updateColdInputs key (\entry -> { entry | state = ApiData.toLoading entry.state })
                    |> Flow.seq (Api.fetchStepInputsCold id revision)
                    |> Flow.andThen
                        (\result ->
                            case result of
                                Ok inputs ->
                                    updateColdInputs key (Model.recordColdInputSnapshot inputs)

                                Err error ->
                                    updateColdInputs key (\entry -> { entry | state = ApiData.Error error })
                        )
            )


onloadColdInputs : Int -> Flow Model ()
onloadColdInputs id =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    ( revision, key ) =
                        stepDetailsKey id model
                in
                if (Model.coldInputsAt id revision model).starting then
                    Flow.pure ()

                else
                    updateColdInputs key (\current -> { current | starting = True })
                        |> Flow.seq (Api.onloadStepInputs id revision)
                        |> Flow.andThen
                            (\result ->
                                case result of
                                    Ok inputs ->
                                        updateColdInputs key
                                            (\current ->
                                                Model.recordColdInputSnapshot inputs { current | starting = False }
                                            )

                                    Err error ->
                                        addToast False (Http.errorMessage error)
                                            |> Flow.seq (updateColdInputs key (\current -> { current | starting = False }))
                                            |> Flow.seq (loadColdInputs id)
                            )
            )


setColdInputsOpen : Int -> Bool -> Flow Model ()
setColdInputsOpen id open =
    Flow.over openColdInputs
        (if open then
            Set.insert id

         else
            Set.remove id
        )
        |> Flow.seq
            (Flow.when (not open)
                (Flow.get
                    |> Flow.andThen
                        (\model ->
                            let
                                ( _, key ) =
                                    stepDetailsKey id model
                            in
                            Flow.over coldInputs (Dict.update key (Maybe.map (\entry -> { entry | seen = Dict.empty })))
                        )
                )
            )


coldInputsToRefresh : Model -> List Int
coldInputsToRefresh model =
    Model.getOpenColdInputs model
        |> Set.toList
        |> List.filter
            (\id ->
                let
                    entry =
                        Model.coldInputsAt id (stepRevisionById id model) model
                in
                not entry.starting && ApiData.settled entry.state
            )


refreshColdInputs : Flow Model ()
refreshColdInputs =
    Flow.get
        |> Flow.andThen (\model -> Flow.batchM (List.map loadColdInputs (coldInputsToRefresh model)))


autocompleteDebounceDelay : Float
autocompleteDebounceDelay =
    350


autocompleteDebounceConfig : Debounce.Config (Flow Model ())
autocompleteDebounceConfig =
    { strategy = Debounce.later autocompleteDebounceDelay
    , transform = autocompleteDebounceMsg
    }


searchDebounceDelay : Float
searchDebounceDelay =
    350


searchDebounceConfig : Debounce.Config (Flow Model ())
searchDebounceConfig =
    { strategy = Debounce.later searchDebounceDelay
    , transform = relatedSearchDebounceMsg
    }


loadSearchInfo : Flow Model ()
loadSearchInfo =
    callApi searchInfo Api.fetchSearchInfo
        |> Flow.andThen
            (\result ->
                case result of
                    Ok info ->
                        if info.semantic then
                            Flow.pure ()

                        else
                            clearRelatedSearch

                    Err _ ->
                        clearRelatedSearch
            )
        |> Flow.return ()


onSearchInputChange : String -> Flow Model ()
onSearchInputChange query =
    Flow.modify Model.Lib.searchSteps
        |> Flow.seq
            (if String.length (String.trim query) < 3 then
                clearRelatedSearch

             else
                Flow.get
                    |> Flow.andThen
                        (\model ->
                            if Model.getSearchInfo model |> ApiData.withDefault { semantic = False, judge = False } |> .semantic then
                                let
                                    job =
                                        { query = String.trim query
                                        , commit = try (route << Route.page << Route.viewedCommitT) model
                                        }

                                    ( newDebounce, debounceCmd ) =
                                        Debounce.push searchDebounceConfig job (Model.getRelatedSearchDebounce model)
                                in
                                Flow.over relatedSearch (\state -> { state | query = job.query, results = ApiData.loading Nothing })
                                    |> Flow.seq (Flow.over relatedSearchDebounce (always newDebounce))
                                    |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)

                            else
                                Flow.pure ()
                        )
            )


relatedSearchDebounceMsg : Debounce.Msg -> Flow Model ()
relatedSearchDebounceMsg msg =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    send job =
                        Task.perform (\_ -> runRelatedSearchJob job) (Task.succeed ())

                    ( newDebounce, debounceCmd ) =
                        Debounce.update searchDebounceConfig (Debounce.takeLast send) msg (Model.getRelatedSearchDebounce model)
                in
                Flow.over relatedSearchDebounce (always newDebounce)
                    |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)
            )


runRelatedSearchJob : Model.RelatedSearchJob -> Flow Model ()
runRelatedSearchJob job =
    Flow.get
        |> Flow.andThen
            (\model ->
                Api.searchSteps
                    job.commit
                    { query = job.query
                    , exclude = List.filterMap (.item >> .id) (Model.getStepSearch model).matches
                    }
            )
        |> Flow.andThen (applyRelatedSearchResult job)


applyRelatedSearchResult : Model.RelatedSearchJob -> Result Http.Error (List ApiDecode.SearchResult) -> Flow Model ()
applyRelatedSearchResult job result =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    state =
                        Model.getRelatedSearch model
                in
                if state.query /= job.query then
                    Flow.pure ()

                else
                    Flow.over relatedSearch
                        (\current ->
                            { current
                                | results =
                                    ApiData.fromResult
                                        (result
                                            |> Result.map
                                                (List.map
                                                    (\entry ->
                                                        { stepId = entry.stepId
                                                        , detail = Model.Lib.relatedDetail entry
                                                        }
                                                    )
                                                )
                                        )
                            }
                        )
            )


clearRelatedSearch : Flow Model ()
clearRelatedSearch =
    Flow.over relatedSearch (always Model.initRelatedSearchState)


chatSearchDebounceConfig : Debounce.Config (Flow Model ())
chatSearchDebounceConfig =
    { strategy = Debounce.later searchDebounceDelay
    , transform = chatSearchDebounceMsg
    }


onChatSearchInput : String -> Flow Model ()
onChatSearchInput input =
    let
        query =
            String.trim input
    in
    Flow.over (agent << chatSearch) (\state -> { state | input = input })
        |> Flow.seq
            (Flow.get
                |> Flow.andThen
                    (\model ->
                        let
                            semantic =
                                Model.getSearchInfo model |> ApiData.withDefault { semantic = False, judge = False } |> .semantic
                        in
                        if String.length query < 3 || not semantic then
                            clearRelatedChats

                        else
                            let
                                ( newDebounce, debounceCmd ) =
                                    Debounce.push chatSearchDebounceConfig query (get (agent << chatSearch) model).debounce
                            in
                            Flow.over (agent << chatSearch) (\state -> { state | relatedQuery = query, related = ApiData.loading Nothing, debounce = newDebounce })
                                |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)
                    )
            )


clearChatSearch : Flow Model ()
clearChatSearch =
    onChatSearchInput ""


clearRelatedChats : Flow Model ()
clearRelatedChats =
    Flow.over (agent << chatSearch) (\state -> { state | relatedQuery = "", related = NotAsked })


chatSearchDebounceMsg : Debounce.Msg -> Flow Model ()
chatSearchDebounceMsg msg =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    send query =
                        Task.perform (\_ -> runChatSearch query) (Task.succeed ())

                    ( newDebounce, debounceCmd ) =
                        Debounce.update chatSearchDebounceConfig (Debounce.takeLast send) msg (get (agent << chatSearch) model).debounce
                in
                Flow.over (agent << chatSearch) (\state -> { state | debounce = newDebounce })
                    |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)
            )


runChatSearch : String -> Flow Model ()
runChatSearch query =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    agentState =
                        get agent model
                in
                AgentApi.searchChats
                    { query = query
                    , exclude = List.map (Tuple.first >> .session >> .sessionId) (Model.Lib.rankChats query agentState)
                    }
            )
        |> Flow.andThen (applyChatSearchResult query)


applyChatSearchResult : String -> Result Http.Error (List AgentApi.ChatSearchResult) -> Flow Model ()
applyChatSearchResult query result =
    Flow.over (agent << chatSearch)
        (\state ->
            if state.relatedQuery /= query then
                state

            else
                { state
                    | related =
                        ApiData.fromResult
                            (Result.map (List.map (\entry -> { sessionId = entry.sessionId, detail = Model.Lib.relatedDetail entry })) result)
                }
        )


autocompleteStateWithJob : Model.AutocompleteJob -> Maybe Model.AutocompleteState -> Model.AutocompleteState
autocompleteStateWithJob job maybeState =
    if String.isEmpty job.query then
        Model.initAutocompleteState

    else
        { query = job.query
        , suggestions = ApiData.loading (maybeState |> Maybe.andThen (.suggestions >> ApiData.toMaybe))
        , activeIndex = 0
        , activeRequest = Just job
        }


clearAutocomplete : String -> Flow Model ()
clearAutocomplete fieldKey =
    Flow.over autocomplete (Dict.insert fieldKey Model.initAutocompleteState)


fetchAutocomplete : String -> Maybe String -> Api.AutocompleteRequest -> Flow Model ()
fetchAutocomplete fieldKey commit autocompleteRequest =
    if String.isEmpty autocompleteRequest.query then
        clearAutocomplete fieldKey

    else
        Flow.get
            |> Flow.andThen
                (\model ->
                    let
                        currentState =
                            Dict.get fieldKey (Model.getAutocomplete model)

                        job : Model.AutocompleteJob
                        job =
                            { fieldKey = fieldKey
                            , commit = commit
                            , template = autocompleteRequest.template
                            , autocomplete = autocompleteRequest.autocomplete
                            , context = autocompleteRequest.context
                            , query = autocompleteRequest.query
                            , limit = autocompleteRequest.limit
                            }

                        loadingState =
                            autocompleteStateWithJob job currentState

                        ( newDebounce, debounceCmd ) =
                            Debounce.push autocompleteDebounceConfig job (Model.getAutocompleteDebounce model)
                    in
                    Flow.over autocomplete (Dict.insert fieldKey loadingState)
                        |> Flow.seq (Flow.over autocompleteDebounce (always newDebounce))
                        |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)
                )


autocompleteDebounceMsg : Debounce.Msg -> Flow Model ()
autocompleteDebounceMsg msg =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    send job =
                        Task.perform (\_ -> runAutocompleteJob job) (Task.succeed ())

                    ( newDebounce, debounceCmd ) =
                        Debounce.update autocompleteDebounceConfig (Debounce.takeLast send) msg (Model.getAutocompleteDebounce model)
                in
                Flow.over autocompleteDebounce (always newDebounce)
                    |> Flow.seq (Flow.lift debounceCmd |> Flow.andThen identity)
            )


autocompleteJobsMatch : Model.AutocompleteJob -> Model.AutocompleteJob -> Bool
autocompleteJobsMatch expected actual =
    expected.fieldKey
        == actual.fieldKey
        && expected.commit
        == actual.commit
        && expected.template
        == actual.template
        && expected.autocomplete
        == actual.autocomplete
        && expected.context
        == actual.context
        && expected.query
        == actual.query
        && expected.limit
        == actual.limit


autocompleteStateMatchesJob : Model.AutocompleteJob -> Model.AutocompleteState -> Bool
autocompleteStateMatchesJob job state =
    case state.activeRequest of
        Just activeRequest ->
            autocompleteJobsMatch job activeRequest

        Nothing ->
            False


runAutocompleteJob : Model.AutocompleteJob -> Flow Model ()
runAutocompleteJob job =
    Flow.get
        |> Flow.andThen
            (\model ->
                case Dict.get job.fieldKey (Model.getAutocomplete model) of
                    Just state ->
                        if autocompleteStateMatchesJob job state then
                            Api.fetchAutocomplete
                                job.commit
                                { template = job.template
                                , autocomplete = job.autocomplete
                                , context = job.context
                                , query = job.query
                                , limit = job.limit
                                }
                                |> Flow.andThen (applyAutocompleteResult job)

                        else
                            Flow.pure ()

                    Nothing ->
                        Flow.pure ()
            )


applyAutocompleteResult : Model.AutocompleteJob -> Result Http.Error (List String) -> Flow Model ()
applyAutocompleteResult job result =
    Flow.get
        |> Flow.andThen
            (\latestModel ->
                case Dict.get job.fieldKey (Model.getAutocomplete latestModel) of
                    Just state ->
                        if autocompleteStateMatchesJob job state then
                            Flow.over autocomplete
                                (Dict.insert job.fieldKey
                                    { query = job.query
                                    , suggestions = ApiData.fromResult result
                                    , activeIndex = 0
                                    , activeRequest = Just job
                                    }
                                )

                        else
                            Flow.pure ()

                    Nothing ->
                        Flow.pure ()
            )


autocompleteValueKey : String -> String -> String
autocompleteValueKey fieldKey value =
    fieldKey ++ ":value:" ++ value


autocompleteValueValidity : String -> Model -> String -> ApiData Bool
autocompleteValueValidity fieldKey model value =
    try (autocomplete << Accessors.key (autocompleteValueKey fieldKey value) << just << suggestions) model
        |> Maybe.withDefault NotAsked
        |> ApiData.map (List.member value)


checkAutocompleteValue : String -> Maybe String -> Api.AutocompleteRequest -> Flow Model ()
checkAutocompleteValue fieldKey commit request =
    fetchAutocomplete (autocompleteValueKey fieldKey request.query) commit request


loadNotices : Int -> Flow Model ()
loadNotices id =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    mCommit_ =
                        try (route << Route.page << Route.viewedCommitT) model

                    key =
                        Model.stepLogKey id mCommit_
                in
                Flow.over notices (Dict.insert key (ApiData.loading Nothing))
                    |> Flow.seq
                        (Api.fetchNotices id mCommit_
                            |> Flow.andThen
                                (\result ->
                                    Flow.over notices (Dict.insert key (ApiData.fromResult result))
                                        |> Flow.seq
                                            (case result of
                                                Ok _ ->
                                                    Flow.pure ()

                                                Err error ->
                                                    addToast False (Http.errorMessage error)
                                            )
                                )
                        )
            )


loadStepDetails : Status -> Int -> Flow Model ()
loadStepDetails status id =
    case status of
        StatusInputsCold _ ->
            loadColdInputs id

        _ ->
            loadStepLog id


loadStepLog : Int -> Flow Model ()
loadStepLog id =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    revision =
                        stepRevisionById id model

                    key =
                        Model.stepLogKey id revision
                in
                Flow.over stepLogs (Dict.insert key (ApiData.loading Nothing))
                    |> Flow.seq
                        (Api.fetchStepLog id revision
                            |> Flow.andThen
                                (\result ->
                                    Flow.over stepLogs (Dict.insert key (ApiData.fromResult result))
                                        |> Flow.seq
                                            (case result of
                                                Ok _ ->
                                                    Flow.pure ()

                                                Err error ->
                                                    addToast False (Http.errorMessage error)
                                            )
                                )
                        )
            )


runStep : StepSpec -> Int -> Flow Model ()
runStep spec id =
    let
        table =
            TableSpec.getLens spec

        setStatus =
            setLocalStepStatus id
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    quotedName =
                        Maybe.unwrap "" (\stepName -> " '" ++ stepName ++ "'") (try (stepRecordById id << name) model)
                in
                Flow.when (model |> has (table << edited << just << recordId << just << where_ ((==) id))) (TableSpec.getUpsertRecord spec)
                    |> Flow.seq (Flow.async (toggleSrcEntry id (Just False) []))
                    |> Flow.seq (Flow.async (toggleOutputEntry id (Just False) []))
                    |> Flow.seq (Flow.get |> Flow.andThen (clearStepDetails id << stepRevisionById id))
                    |> Flow.seq (Flow.over openColdInputs (Set.remove id))
                    |> Flow.seq (Flow.over pendingStops (Set.remove id))
                    |> Flow.seq (setStatus (ApiData.loading <| Just StatusRunning))
                    |> Flow.seq (Flow.whenHas (stepArtifact id) (\_ -> addToast True ("Building step" ++ quotedName ++ "…")))
                    |> Flow.seq
                        (Flow.get
                            |> Flow.andThen
                                (\current ->
                                    let
                                        revision =
                                            stepRevisionById id current
                                    in
                                    trackPendingBuild id Model.RunFromWorkspace revision
                                        |> Flow.seq
                                            (registerStepStatusHook id
                                                (Flow.forAll (stepRecordById id << runState << success << status << success << where_ ((==) StatusSuccess))
                                                    (\_ -> addToast True ("Step" ++ quotedName ++ " completed"))
                                                    |> Flow.seq (Maybe.unwrap (Flow.pure ()) (showBuiltArtifactRevision id) revision)
                                                )
                                                |> Flow.seq (callApi void (Api.runStep id revision))
                                            )
                                )
                        )
            )
        |> FlowError.foldResult
            (\_ -> Flow.pure ())
            (\_ ->
                Flow.over pendingBuilds (Dict.remove id)
                    |> Flow.seq (Flow.over stepStatusHooks (Dict.remove id))
                    |> Flow.seq (setStatus (Success (StatusFailure Nothing)))
            )


trackPendingBuild : Int -> Model.PendingBuildKind -> Maybe String -> Flow Model ()
trackPendingBuild id kind mRevision =
    case mRevision of
        Just revision ->
            Flow.over pendingBuilds (Dict.insert id { revision = revision, kind = kind })

        Nothing ->
            Flow.pure ()


buildViewedRevision : StepSpec -> Int -> Flow Model ()
buildViewedRevision spec id =
    Flow.get
        |> Flow.andThen
            (\model ->
                Flow.fromMaybe (Model.viewedRevision model)
                    (\revision ->
                        Flow.when (model |> has (TableSpec.getLens spec << edited << just << recordId << just << where_ ((==) id))) (TableSpec.getUpsertRecord spec)
                            |> Flow.seq (Flow.over pendingBuilds (Dict.insert id { revision = revision, kind = Model.BuildForReview }))
                            |> Flow.seq (Flow.over openColdInputs (Set.remove id))
                            |> Flow.seq (clearStepDetails id (Just revision))
                            |> Flow.seq (callApi void (Api.runStep id (Just revision)))
                    )
            )
        |> FlowError.foldResult
            (\_ -> Flow.pure ())
            (\error ->
                Flow.over pendingBuilds (Dict.remove id)
                    |> Flow.seq (addToast False (Http.errorMessage error))
            )


stopStep : Int -> Flow Model ()
stopStep id =
    Flow.get |> Flow.andThen (\model -> stopStepAt id (stepRevisionById id model))


stopStepAt : Int -> Maybe String -> Flow Model ()
stopStepAt id commit =
    Flow.over pendingStops (Set.insert id)
        |> Flow.seq (setLocalStepStatus id (Success StatusRunning))
        |> Flow.seq (callApi void (Api.stopStep id commit))
        |> FlowError.foldResult
            (\_ -> Flow.pure ())
            (\_ -> Flow.over pendingStops (Set.remove id))


setAddMode : A_Traversal s (Table (BaseRecord a)) -> BaseRecord a -> AddMode -> Flow s ()
setAddMode lens defaultRecord mode =
    Flow.over lens
        (\t ->
            if t.addMode == mode then
                t

            else
                { t | addMode = mode, edited = Just defaultRecord }
        )


addStepWithArg : StepSpec -> String -> StepArgValue -> Flow Model ()
addStepWithArg spec argName value =
    let
        editedDraft =
            TableSpec.getLens spec << where_ (not << .nameEditOnly) << edited << just
    in
    Flow.unlessHas (editedDraft << where_ (.id >> Maybe.isNothing))
        (toggleAddOrEditRecordForm spec Nothing)
        |> Flow.seq (Flow.setAll (editedDraft << args << Accessors.key argName) (Just value))


cloneStep : StepSpec -> StepRecord -> Flow Model ()
cloneStep spec record =
    let
        generateUniqueCloneName baseName existingNames =
            let
                original =
                    case String.indexes " (Clone" baseName |> List.head of
                        Just i ->
                            String.left i baseName

                        Nothing ->
                            baseName

                findFree index =
                    let
                        candidate =
                            if index == 1 then
                                original ++ " (Clone)"

                            else
                                original ++ " (Clone " ++ String.fromInt index ++ ")"
                    in
                    if Set.member candidate (Set.fromList existingNames) then
                        findFree (index + 1)

                    else
                        candidate
            in
            findFree 1
    in
    Flow.getAll (steps << values << name)
        (\existingNames ->
            createStep record.id spec (set name (generateUniqueCloneName record.name existingNames) { record | runState = NotAsked })
                |> Flow.return ()
        )


shareEntity : Int -> Route.HighlightTarget -> List String -> Maybe Route.LineRange -> Flow Model ()
shareEntity entityId target pathSegments mRange =
    Flow.try (orElseT (route << Route.page << Route.viewedCommitT) (commitHash << success))
        (\mCommit_ ->
            Flow.forAll currentProjectPath
                (\projectPath_ ->
                    Flow.forAll origin
                        (\origin_ ->
                            let
                                route_ =
                                    Route.fromPage
                                        (Route.Project
                                            { projectPath = projectPath_
                                            , mHighlight = Just { id = entityId, target = target, path = pathSegments, range = mRange }
                                            , mCommit = mCommit_
                                            , mCompare = Nothing
                                            }
                                        )
                            in
                            callJs "copyToClipboard" Encode.string (Decode.succeed ()) (origin_ ++ Route.toString route_)
                        )
                )
        )
        |> Flow.seq (addToast True "Share link copied to clipboard")


callApi : An_Optic pr ls Model (ApiData a) -> FlowError Http.Error Model a -> FlowError Http.Error Model a
callApi =
    callApiMerge always


callApiMerge : (a -> a -> a) -> An_Optic pr ls Model (ApiData a) -> FlowError Http.Error Model a -> FlowError Http.Error Model a
callApiMerge merge lens apiCall =
    Flow.over (remkT lens) ApiData.toLoading
        |> Flow.seq apiCall
        |> Flow.andThen
            (\result ->
                Flow.over (remkT lens) (ApiData.update merge (ApiData.fromResult result))
                    |> Flow.return result
                    |> FlowError.catchError
                        (\e ->
                            Flow.batchM
                                [ addToast False (Http.errorMessage e) |> Flow.seq Flow.none
                                , FlowError.throwError e
                                ]
                        )
            )


ignoreResult : FlowError Http.Error Model a -> Flow Model ()
ignoreResult =
    FlowError.foldResult (\_ -> Flow.pure ()) (\_ -> Flow.pure ())


downloadFile : Int -> String -> List String -> Flow Model ()
downloadFile stepId commit filePath =
    Flow.lift (Nav.load (Api.stepFileDownloadUrl stepId (Just commit) filePath))


downloadSrcFile : Int -> Maybe String -> List String -> Flow Model ()
downloadSrcFile id revision filePath =
    Flow.lift (Nav.load (Api.srcFileDownloadUrl id revision filePath))


startCompare : CompareSelection -> Flow Model ()
startCompare sel =
    Flow.setAll compareState (CompareSelecting sel)


cancelCompare : Flow Model ()
cancelCompare =
    Flow.setAll compareState CompareIdle
        |> Flow.seq clearCompareRoute


clearCompareRoute : Flow Model ()
clearCompareRoute =
    overRouteReplace <|
        \currentRoute ->
            case currentRoute.page of
                Route.Project params ->
                    { currentRoute | page = Route.Project { params | mCompare = Nothing } }

                _ ->
                    currentRoute


selectCompareFile : CompareSelection -> Flow Model ()
selectCompareFile right =
    Flow.forAll (compareState << compareSelecting) <|
        \left ->
            Flow.forAll route <|
                \currentRoute ->
                    let
                        comparison =
                            { left = compareSelectionToTarget left
                            , right = compareSelectionToTarget right
                            }

                        nextRoute =
                            case currentRoute.page of
                                Route.Project params ->
                                    { currentRoute | page = Route.Project { params | projectPath = left.projectPath, mCompare = Just comparison } }

                                _ ->
                                    Route.fromPage
                                        (Route.Project
                                            { projectPath = left.projectPath
                                            , mHighlight = Nothing
                                            , mCommit = Nothing
                                            , mCompare = Just comparison
                                            }
                                        )
                    in
                    goToRoute nextRoute


syncCompareFromRoute : Route -> Flow Model ()
syncCompareFromRoute route_ =
    case route_.page of
        Route.Project { projectPath, mCompare } ->
            case Maybe.andThen (compareSelectionsFromRoute projectPath) mCompare of
                Just ( left, right ) ->
                    activateCompare left right

                Nothing ->
                    clearActiveCompareIfNeeded

        _ ->
            clearActiveCompareIfNeeded


compareSelectionsFromRoute : List Int -> Route.Comparison -> Maybe ( CompareSelection, CompareSelection )
compareSelectionsFromRoute projectPath_ comparison =
    Maybe.map2 Tuple.pair
        (compareSelectionFromTarget projectPath_ comparison.left)
        (compareSelectionFromTarget projectPath_ comparison.right)


compareSelectionFromTarget : List Int -> Route.CompareTarget -> Maybe CompareSelection
compareSelectionFromTarget projectPath_ target =
    let
        base =
            { projectPath = projectPath_
            , recordId = target.id
            , path = target.path
            , fileName = List.last target.path |> Maybe.withDefault ""
            , mimeType = target.mimeType
            , source = FromSrc target.commit
            }
    in
    case target.target of
        Route.Output ->
            target.commit
                |> Maybe.map (\commit_ -> { base | source = FromOutput commit_ })

        Route.Source ->
            Just base


compareSelectionToTarget : CompareSelection -> Route.CompareTarget
compareSelectionToTarget sel =
    case sel.source of
        FromOutput commit_ ->
            { id = sel.recordId
            , target = Route.Output
            , path = sel.path
            , commit = Just commit_
            , mimeType = sel.mimeType
            }

        FromSrc commit_ ->
            { id = sel.recordId
            , target = Route.Source
            , path = sel.path
            , commit = commit_
            , mimeType = sel.mimeType
            }


clearActiveCompareIfNeeded : Flow Model ()
clearActiveCompareIfNeeded =
    Flow.get
        |> Flow.andThen
            (\model ->
                if has (compareState << compareActive) model then
                    Flow.setAll compareState CompareIdle
                        |> Flow.seq (closeDialog "compare-dialog")

                else
                    Flow.pure ()
            )


activateCompare : CompareSelection -> CompareSelection -> Flow Model ()
activateCompare left right =
    let
        matchesActiveCompare d =
            d.left == left && d.right == right
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                if has (compareState << compareActive << where_ matchesActiveCompare) model then
                    Flow.pure ()

                else
                    Flow.setAll compareState
                        (CompareActive
                            { left = left
                            , right = right
                            , leftPane = emptyComparePane
                            , rightPane = emptyComparePane
                            }
                        )
                        |> Flow.seq (openDialog "compare-dialog")
                        |> Flow.seq (fetchCompareSide matchesActiveCompare compareLeftContent compareLeftScrollTop "compare-left-text" left)
                        |> Flow.seq (fetchCompareSide matchesActiveCompare compareRightContent compareRightScrollTop "compare-right-text" right)
                        |> Flow.seq (prefetchCompareAdjacent matchesActiveCompare compareLeftContent compareLeftScrollTop "compare-left-text" left Model.Before)
                        |> Flow.seq (prefetchCompareAdjacent matchesActiveCompare compareLeftContent compareLeftScrollTop "compare-left-text" left Model.After)
                        |> Flow.seq (prefetchCompareAdjacent matchesActiveCompare compareRightContent compareRightScrollTop "compare-right-text" right Model.Before)
                        |> Flow.seq (prefetchCompareAdjacent matchesActiveCompare compareRightContent compareRightScrollTop "compare-right-text" right Model.After)
            )


emptyComparePane : Model.ComparePane
emptyComparePane =
    { content = NotAsked
    , scrollTop = 0
    , viewportHeight = 0
    , inspectOpen = False
    }


fetchCompareSide : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Flow Model ()
fetchCompareSide matchesActiveCompare contentLens scrollLens viewerId sel =
    case Model.compareSelectionMode sel of
        CompareText ->
            requestCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel Model.After (Api.AtLine 1) seekChunkSizeInBytes

        _ ->
            Flow.pure ()


requestCompareChunk : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Model.SeekDirection -> Api.SeekAnchor -> Int -> Flow Model ()
requestCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel direction anchor bytes_ =
    let
        contentTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT contentLens

        nextContent current =
            case current of
                Success (Model.CompareSeekedText window_) ->
                    if Maybe.isJust window_.loading then
                        Nothing

                    else
                        Just (Success (Model.CompareSeekedText { window_ | loading = Just direction }))

                Success (Model.CompareFullText _) ->
                    Nothing

                _ ->
                    Just (Loading Nothing)
    in
    Flow.forAll contentTraversal <|
        \current ->
            nextContent current
                |> Maybe.unwrap (Flow.pure ())
                    (\next ->
                        Flow.setAll contentTraversal next
                            |> Flow.seq (fetchCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel anchor bytes_)
                    )


fetchCompareChunk : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Api.SeekAnchor -> Int -> Flow Model ()
fetchCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel anchor bytes_ =
    let
        contentTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT contentLens

        apiCall =
            case sel.source of
                FromOutput commit_ ->
                    Api.fetchFileSeek sel.recordId (Just commit_) sel.path anchor bytes_

                FromSrc commit_ ->
                    Api.fetchSrcFileSeek sel.recordId commit_ sel.path anchor bytes_
    in
    Flow.forAll contentTraversal <|
        \current ->
            apiCall
                |> FlowError.foldResult
                    (applyCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel)
                    (\e ->
                        Flow.setAll contentTraversal
                            (ApiData.toMaybe current
                                |> Maybe.unwrap (ApiData.Error e)
                                    (\content -> Success (stopCompareLoading content))
                            )
                            |> Flow.seq (addToast False (Http.errorMessage e))
                    )


applyCompareChunk : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Model.FileChunk -> Flow Model ()
applyCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel chunk =
    let
        contentTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT contentLens

        scrollTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT scrollLens
    in
    Flow.forAll contentTraversal <|
        \current ->
            let
                oldWindow =
                    case ApiData.toMaybe current of
                        Just (Model.CompareSeekedText window_) ->
                            window_

                        _ ->
                            Model.emptySeekWindow

                merged =
                    Model.insertChunk oldWindow chunk

                deltaLines =
                    Model.windowStartLine oldWindow - Model.windowStartLine merged

                content =
                    if chunk.startOffset == 0 && chunk.eof then
                        Model.CompareFullText (Model.textContentFromFile sel.path sel.mimeType chunk.content)

                    else
                        Model.CompareSeekedText merged
            in
            Flow.setAll contentTraversal (Success content)
                |> Flow.seq
                    (if deltaLines == 0 then
                        Flow.pure ()

                     else
                        Flow.forAll scrollTraversal
                            (\oldScrollTop ->
                                let
                                    newScrollTop =
                                        max 0 (oldScrollTop + toFloat (deltaLines * Model.plainLineHeight))
                                in
                                Flow.setAll scrollTraversal newScrollTop
                                    |> Flow.seq (Flow.attemptTask (Dom.setViewportOf viewerId 0 newScrollTop))
                            )
                    )


stopCompareLoading : Model.CompareContent -> Model.CompareContent
stopCompareLoading content =
    case content of
        Model.CompareSeekedText window_ ->
            Model.CompareSeekedText { window_ | loading = Nothing }

        other ->
            other


prefetchCompareAdjacent : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Model.SeekDirection -> Flow Model ()
prefetchCompareAdjacent matchesActiveCompare contentLens scrollLens viewerId sel direction =
    let
        contentTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT contentLens
    in
    Flow.forAll contentTraversal <|
        \current ->
            case current of
                Success (Model.CompareSeekedText window_) ->
                    requestAdjacentCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel direction window_

                _ ->
                    Flow.pure ()


requestAdjacentCompareChunk : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Model.SeekDirection -> SeekWindow -> Flow Model ()
requestAdjacentCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel direction window_ =
    if Maybe.isJust window_.loading then
        Flow.pure ()

    else
        case direction of
            Model.Before ->
                Model.windowStartOffset window_
                    |> Maybe.filter (\byteOffset -> byteOffset > 0)
                    |> Maybe.unwrap (Flow.pure ())
                        (\byteOffset ->
                            requestCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel direction (Api.AtOffset byteOffset) -seekChunkSizeInBytes
                        )

            Model.After ->
                if Model.windowEof window_ then
                    Flow.pure ()

                else
                    Model.windowEndOffset window_
                        |> Maybe.unwrap (Flow.pure ())
                            (\byteOffset ->
                                requestCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel direction (Api.AtOffset byteOffset) seekChunkSizeInBytes
                            )


onCompareScroll : (CompareActiveData -> Bool) -> An_Optic pr ls CompareActiveData (ApiData Model.CompareContent) -> An_Optic pr ls CompareActiveData Float -> An_Optic pr ls CompareActiveData Float -> String -> CompareSelection -> Model.ScrollMetrics -> Flow Model ()
onCompareScroll matchesActiveCompare contentLens scrollLens viewportLens viewerId sel metrics =
    let
        contentTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT contentLens

        scrollTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT scrollLens

        viewportTraversal =
            compareState << compareActive << where_ matchesActiveCompare << remkT viewportLens

        nearBottom =
            metrics.scrollTop + metrics.clientHeight >= metrics.scrollHeight - toFloat (seekPrefetchDistanceInLines * Model.plainLineHeight)

        nearTop =
            metrics.scrollTop <= toFloat (seekPrefetchDistanceInLines * Model.plainLineHeight)
    in
    Flow.setAll scrollTraversal metrics.scrollTop
        |> Flow.seq (Flow.setAll viewportTraversal metrics.clientHeight)
        |> Flow.seq
            (Flow.forAll contentTraversal <|
                \current ->
                    case current of
                        Success (Model.CompareSeekedText window_) ->
                            if nearBottom && not (Model.windowEof window_) then
                                requestAdjacentCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel Model.After window_

                            else if nearTop then
                                requestAdjacentCompareChunk matchesActiveCompare contentLens scrollLens viewerId sel Model.Before window_

                            else
                                Flow.pure ()

                        _ ->
                            Flow.pure ()
            )


shouldSkipFileContents : { r | mimeType : Maybe String } -> Bool
shouldSkipFileContents file_ =
    has (mimeType << just << where_ (String.startsWith "image/")) file_
        || has (mimeType << just << where_ (String.startsWith "text/html")) file_
        || has (mimeType << just << where_ ((==) "chemical/x-pdb")) file_


decodeTableMeta : Decode.Value -> Maybe Model.TableMeta
decodeTableMeta jsonValue =
    let
        colType =
            Decode.string
                |> Decode.map
                    (\t ->
                        case t of
                            "int" ->
                                Grid.Int

                            "float" ->
                                Grid.Float

                            _ ->
                                Grid.Text
                    )

        decoder =
            Decode.map Model.TableMeta
                (Decode.field "columns"
                    (Decode.list
                        (Decode.map2 Model.ColumnMeta
                            (Decode.field "type" colType)
                            (Decode.field "nullable" Decode.bool)
                        )
                    )
                )
    in
    Decode.decodeValue decoder jsonValue |> Result.toMaybe


toggleFile : Int -> List String -> Flow Model ()
toggleFile recordId path =
    toggleOutputEntry recordId Nothing path
        |> Flow.andThen
            (\isOpen ->
                Flow.when (not isOpen) (clearHighlightedFileOnClose Route.Output recordId path)
            )


toggleSrcFile : Int -> List String -> Flow Model ()
toggleSrcFile recordId path =
    toggleSrcEntry recordId Nothing path
        |> Flow.andThen
            (\isOpen ->
                Flow.when (not isOpen) (clearHighlightedFileOnClose Route.Source recordId path)
            )


updateDelimitedGrid : Int -> List String -> (Grid.State -> Grid.State) -> Flow Model ()
updateDelimitedGrid recordId path =
    Flow.over (fileDelimitedGridAt recordId path << just << gridState)


loadArtifactStatus : Route.ArtifactParams -> Flow Model ()
loadArtifactStatus artifact =
    Flow.setAll artifactStatus (Just { artifact = artifact, availability = NotAsked, buildError = Nothing })
        |> Flow.seq
            (callApi (artifactStatusFor artifact << artifactStatusAvailability)
                (Api.fetchArtifactStatus artifact.stepId artifact.commit artifact.path)
            )
        |> FlowError.foldResult
            (\availability ->
                if availability == Model.ArtifactReady && Model.isDelimitedPath artifact.path then
                    Flow.async (loadArtifactTable artifact)

                else
                    Flow.setAll artifactTable Nothing
            )
            (always (Flow.pure ()))


buildArtifactRevision : Route.ArtifactParams -> Flow Model ()
buildArtifactRevision artifact =
    Flow.setAll artifactTable Nothing
        |> Flow.seq (Flow.setAll (artifactStatusFor artifact << artifactBuildError) Nothing)
        |> Flow.seq (Flow.over pendingBuilds (Dict.insert artifact.stepId { revision = artifact.commit, kind = Model.BuildForArtifact }))
        |> Flow.seq (Flow.over openColdInputs (Set.remove artifact.stepId))
        |> Flow.seq (clearStepDetails artifact.stepId (Just artifact.commit))
        |> Flow.seq (callApi void (Api.runStep artifact.stepId (Just artifact.commit)))
        |> FlowError.foldResult
            (always (Flow.pure ()))
            (\error ->
                let
                    message =
                        Http.errorMessage error
                in
                Flow.over pendingBuilds (Dict.remove artifact.stepId)
                    |> Flow.seq (Flow.setAll (artifactStatusFor artifact << artifactBuildError) (Just message))
                    |> Flow.seq (addToast False message)
            )


rewarmArtifactFile : Route.ArtifactParams -> Flow Model ()
rewarmArtifactFile artifact =
    Api.onloadColdFile artifact.stepId (Just artifact.commit) artifact.path
        |> Flow.andThen
            (\result ->
                case result of
                    Ok () ->
                        addToast True "Rewarming file from cold storage…"
                            |> Flow.seq (Flow.async (loadArtifactStatus artifact))

                    Err error ->
                        addToast False (Http.errorMessage error)
            )


loadArtifactTable : Route.ArtifactParams -> Flow Model ()
loadArtifactTable artifact =
    if not (Model.isDelimitedPath artifact.path) then
        Flow.setAll artifactTable Nothing

    else
        Flow.unlessHas (artifactTableFor artifact)
            (Flow.setAll artifactTable (Just { artifact = artifact, content = NotAsked })
                |> Flow.seq
                    (callApi (artifactTableFor artifact << artifactTableContent)
                        (Api.fetchFileContents artifact.stepId (Just artifact.commit) artifact.path
                            |> Flow.map (Result.map (Model.textContentFromFile artifact.path Nothing))
                        )
                        |> Flow.return ()
                    )
            )


updateArtifactTable : (TextContent -> TextContent) -> Flow Model ()
updateArtifactTable =
    Flow.over (artifactTable << just << artifactTableContent << success)


setArtifactTitle : Maybe String -> Flow Model ()
setArtifactTitle =
    Flow.setAll artifactTitle


setPlainFileScrollTop : Route.HighlightTarget -> Int -> List String -> Float -> Flow Model ()
setPlainFileScrollTop target recordId path scrollTop =
    Flow.setAll (plainScrollTopAt target recordId path) scrollTop


plainLineScrollTop : Int -> Float
plainLineScrollTop line =
    toFloat (max 0 ((line - 1) * Model.plainLineHeight))


scrollPlainFileToLine : Route.HighlightTarget -> Int -> List String -> Int -> Flow Model ()
scrollPlainFileToLine target recordId path line =
    let
        scrollTop =
            plainLineScrollTop line
    in
    setPlainFileScrollTop target recordId path scrollTop
        |> Flow.seq (Flow.attemptTask (Dom.setViewportOf ("viewer-" ++ Route.highlightAnchor target recordId path) 0 scrollTop))


seekChunkSizeInBytes : Int
seekChunkSizeInBytes =
    2 * 1024 * 1024


applySeekChunk : Route.HighlightTarget -> Int -> List String -> Model.FileChunk -> Flow Model ()
applySeekChunk target recordId path chunk =
    let
        apiDataTraversal =
            seekWindowAt target recordId path

        viewTraversal =
            plainScrollTopAt target recordId path
    in
    Flow.forAll apiDataTraversal
        (\currentApiData ->
            let
                oldWindow =
                    ApiData.toMaybe currentApiData |> Maybe.withDefault Model.emptySeekWindow

                merged =
                    Model.insertChunk oldWindow chunk

                deltaLines =
                    Model.windowStartLine oldWindow - Model.windowStartLine merged
            in
            Flow.setAll apiDataTraversal (ApiData.Success merged)
                |> Flow.seq
                    (if deltaLines /= 0 then
                        Flow.forAll viewTraversal
                            (\oldScrollTop ->
                                let
                                    adjustment =
                                        toFloat (deltaLines * Model.plainLineHeight)

                                    newScrollTop =
                                        max 0 (oldScrollTop + adjustment)
                                in
                                setPlainFileScrollTop target recordId path newScrollTop
                                    |> Flow.seq (Flow.attemptTask (Dom.setViewportOf ("viewer-" ++ Route.highlightAnchor target recordId path) 0 newScrollTop))
                            )

                     else
                        Flow.pure ()
                    )
        )


seekAndMerge : Route.HighlightTarget -> Int -> List String -> Api.SeekAnchor -> Int -> Flow Model ()
seekAndMerge target recordId path anchor bytes_ =
    let
        apiDataTraversal =
            seekWindowAt target recordId path

        apiCall =
            case target of
                Route.Output ->
                    Flow.forAll (stepOutputsRevision recordId)
                        (\commit_ ->
                            Api.fetchFileSeek recordId (Just commit_) path anchor bytes_
                        )

                Route.Source ->
                    Flow.forAll (stepShownRevision recordId)
                        (\commit_ ->
                            Api.fetchSrcFileSeek recordId (Just commit_) path anchor bytes_
                        )
    in
    Flow.forAll apiDataTraversal
        (\current ->
            apiCall
                |> FlowError.foldResult
                    (applySeekChunk target recordId path)
                    (\e ->
                        Flow.setAll apiDataTraversal
                            (ApiData.toMaybe current
                                |> Maybe.unwrap (ApiData.Error e) (\w -> ApiData.Success { w | loading = Nothing })
                            )
                            |> Flow.seq (addToast False (Http.errorMessage e))
                    )
        )


scrollPlainFileToHighlightedRange : Route.HighlightTarget -> Int -> List String -> Flow Model ()
scrollPlainFileToHighlightedRange target recordId path =
    Flow.forAll route
        (\route_ ->
            try (Route.page << Route.project << mHighlight << just << where_ (Route.highlightMatches target recordId path)) route_
                |> Maybe.andThen .range
                |> Maybe.unwrap (Flow.pure ()) (.from >> scrollPlainFileToLine target recordId path)
        )


setPlainFileLineCount : Route.HighlightTarget -> Int -> List String -> String -> Flow Model ()
setPlainFileLineCount target recordId path content =
    Flow.setAll (plainLineCountAt target recordId path) (Model.countLines content)
        |> Flow.seq (scrollPlainFileToHighlightedRange target recordId path)


highlightStartLine : Route.HighlightTarget -> Int -> List String -> Route -> Int
highlightStartLine target recordId path route_ =
    try (Route.page << Route.project << mHighlight << just << where_ (Route.highlightMatches target recordId path)) route_
        |> Maybe.andThen .range
        |> Maybe.map .from
        |> Maybe.withDefault 1


seekTargetPaddingInLines : Int
seekTargetPaddingInLines =
    10


requestSeekWindow : Route.HighlightTarget -> Int -> List String -> Api.SeekAnchor -> Flow Model ()
requestSeekWindow target recordId path anchor =
    let
        ( paddedAnchor, targetScrollTop ) =
            case anchor of
                Api.AtLine line ->
                    let
                        paddedLine =
                            max 1 (line - seekTargetPaddingInLines)
                    in
                    ( Api.AtLine paddedLine, plainLineScrollTop (line - paddedLine + 1) )

                Api.AtOffset _ ->
                    ( anchor, 0 )
    in
    Flow.setAll (seekWindowAt target recordId path) (ApiData.Loading Nothing)
        |> Flow.seq (seekAndMerge target recordId path paddedAnchor seekChunkSizeInBytes)
        |> Flow.seq (setPlainFileScrollTop target recordId path targetScrollTop)
        |> Flow.seq (Flow.attemptTask (Dom.setViewportOf ("viewer-" ++ Route.highlightAnchor target recordId path) 0 targetScrollTop))
        |> Flow.seq (prefetchAdjacentChunk target recordId path Model.Before)
        |> Flow.seq (prefetchAdjacentChunk target recordId path Model.After)


scrollSeekableFileToLine : Route.HighlightTarget -> Int -> List String -> Int -> Flow Model ()
scrollSeekableFileToLine target recordId path line =
    let
        scroll window_ =
            let
                startLine =
                    Model.windowStartLine window_

                localLine =
                    max 1 (line - startLine + 1)

                scrollTop =
                    plainLineScrollTop localLine
            in
            setPlainFileScrollTop target recordId path scrollTop
                |> Flow.seq (Flow.attemptTask (Dom.setViewportOf ("viewer-" ++ Route.highlightAnchor target recordId path) 0 scrollTop))
    in
    Flow.forAll (seekWindowAt target recordId path << success) scroll


requestAdjacentChunk : Route.HighlightTarget -> Int -> List String -> Model.SeekDirection -> SeekWindow -> Flow Model ()
requestAdjacentChunk target recordId path direction window_ =
    let
        request byteOffset bytes_ =
            Flow.setAll (seekWindowAt target recordId path)
                (ApiData.Success { window_ | loading = Just direction })
                |> Flow.seq (seekAndMerge target recordId path (Api.AtOffset byteOffset) bytes_)
    in
    if Maybe.isJust window_.loading then
        Flow.pure ()

    else
        case direction of
            Model.Before ->
                Model.windowStartOffset window_
                    |> Maybe.filter (\byteOffset -> byteOffset > 0)
                    |> Maybe.unwrap (Flow.pure ()) (\byteOffset -> request byteOffset -seekChunkSizeInBytes)

            Model.After ->
                if Model.windowEof window_ then
                    Flow.pure ()

                else
                    Model.windowEndOffset window_
                        |> Maybe.unwrap (Flow.pure ()) (\byteOffset -> request byteOffset seekChunkSizeInBytes)


prefetchAdjacentChunk : Route.HighlightTarget -> Int -> List String -> Model.SeekDirection -> Flow Model ()
prefetchAdjacentChunk target recordId path direction =
    Flow.forAll
        (seekWindowAt target recordId path << success)
        (requestAdjacentChunk target recordId path direction)


seekPrefetchDistanceInLines : Int
seekPrefetchDistanceInLines =
    20


onSeekScroll : Route.HighlightTarget -> Int -> List String -> Model.ScrollMetrics -> Flow Model ()
onSeekScroll target recordId path metrics =
    let
        nearBottom =
            metrics.scrollTop + metrics.clientHeight >= metrics.scrollHeight - toFloat (seekPrefetchDistanceInLines * Model.plainLineHeight)

        nearTop =
            metrics.scrollTop <= toFloat (seekPrefetchDistanceInLines * Model.plainLineHeight)

        extendWindow window_ =
            if nearBottom && not (Model.windowEof window_) then
                requestAdjacentChunk target recordId path Model.After window_

            else if nearTop then
                requestAdjacentChunk target recordId path Model.Before window_

            else
                Flow.pure ()
    in
    setPlainFileScrollTop target recordId path metrics.scrollTop
        |> Flow.seq (Flow.forAll (seekWindowAt target recordId path << success) extendWindow)


openHighlightedGridInPlainMode : Route.HighlightTarget -> Int -> List String -> Route -> Model.DelimitedGrid -> Model.DelimitedGrid
openHighlightedGridInPlainMode target recordId path route_ delimitedGrid =
    try (Route.page << Route.project << mHighlight << just << where_ (Route.highlightMatches target recordId path)) route_
        |> Maybe.andThen .range
        |> Maybe.unwrap delimitedGrid (\_ -> { delimitedGrid | grid = Grid.showPlain delimitedGrid.grid })


zoomIframeBy : A_Traversal Model Float -> String -> Float -> Flow Model ()
zoomIframeBy zoomLens iframeId factor =
    Flow.forAll zoomLens
        (\currentZoom ->
            let
                newZoom =
                    clamp 0.5 2.0 (currentZoom * factor)
            in
            Flow.over zoomLens (always newZoom)
                |> Flow.seq (callJs "zoomIframe" (\r -> Encode.object [ ( "id", Encode.string r.id ), ( "zoom", Encode.float r.zoom ) ]) (Decode.succeed ()) { id = iframeId, zoom = newZoom })
        )


toggleOutputEntry :
    Int
    -> Maybe Bool
    -> List String
    -> Flow Model Bool
toggleOutputEntry recordId mOpen path =
    Flow.get
        |> Flow.andThen
            (\model ->
                if has (directoryItemAtPath recordId path << file << fileAvailability << where_ ((/=) Model.Local)) model then
                    Flow.pure False

                else
                    toggleOutputEntryNow recordId mOpen path
            )


toggleOutputEntryNow :
    Int
    -> Maybe Bool
    -> List String
    -> Flow Model Bool
toggleOutputEntryNow recordId mOpen path =
    let
        isExpanded =
            folderExpandedAt recordId path |> orElseT (fileIsViewingAt recordId path)

        stepCommit =
            stepOutputsRevision recordId

        extrasLensFor p =
            if List.isEmpty p then
                rootExtrasAt recordId

            else
                extrasAt recordId p

        folderAction =
            Flow.forAll stepCommit <|
                \commit_ ->
                    Flow.forAll (directoryItemAtPath recordId path << folder)
                        (\_ ->
                            callApi (childrenAt recordId path)
                                (Api.fetchDirectoryContents ApiDecode.directoryItemGeneric recordId (Just commit_) path)
                                |> FlowError.foldResult
                                    (syncColdDirectoryEntries (outputColdFileTarget recordId commit_) path)
                                    (\_ -> Flow.pure ())
                                |> Flow.seq
                                    (callApi (extrasLensFor path)
                                        (Api.fetchExtras recordId (Just commit_) path)
                                    )
                                |> Flow.return ()
                        )

        fileAction =
            Flow.forAll stepCommit <|
                \commit_ ->
                    Flow.forAll (directoryItemAtPath recordId path << file)
                        (\file_ ->
                            let
                                parentPath =
                                    List.take (List.length path - 1) path

                                parentExtrasLens =
                                    extrasLensFor parentPath

                                materializeFileContent content =
                                    setPlainFileLineCount Route.Output recordId path content
                                        |> Flow.seq
                                            (Flow.forAll parentExtrasLens
                                                (\extrasData ->
                                                    let
                                                        mTableMeta =
                                                            ApiData.toMaybe extrasData
                                                                |> Maybe.andThen
                                                                    (\extrasDict ->
                                                                        List.last path
                                                                            |> Maybe.andThen (\fileName -> Dict.get fileName extrasDict)
                                                                            |> Maybe.andThen decodeTableMeta
                                                                    )

                                                        mGrid =
                                                            Model.delimitedGridFromFile path file_.mimeType content mTableMeta
                                                    in
                                                    Flow.forAll route
                                                        (\route_ ->
                                                            Flow.setAll
                                                                (fileDelimitedGridAt recordId path)
                                                                (Maybe.map (openHighlightedGridInPlainMode Route.Output recordId path route_) mGrid)
                                                        )
                                                )
                                            )
                            in
                            if file_.seekable && not (shouldSkipFileContents file_) then
                                Flow.forAll route <|
                                    \route_ ->
                                        let
                                            initialLine =
                                                highlightStartLine Route.Output recordId path route_
                                        in
                                        requestSeekWindow Route.Output recordId path (Api.AtLine initialLine)

                            else
                                let
                                    ensureExtras =
                                        Flow.forAll parentExtrasLens
                                            (\extras ->
                                                case extras of
                                                    ApiData.Success _ ->
                                                        Flow.pure (Ok ())

                                                    ApiData.Error _ ->
                                                        Flow.pure (Ok ())

                                                    _ ->
                                                        callApi parentExtrasLens
                                                            (Api.fetchExtras recordId (Just commit_) parentPath)
                                                            |> Flow.map (Result.map (always ()))
                                            )
                                in
                                Flow.when (file_.viewable && not (shouldSkipFileContents file_))
                                    (ensureExtras
                                        |> Flow.andThen
                                            (\_ ->
                                                callApi (fileContentAt recordId path)
                                                    (Api.fetchFileContents recordId (Just commit_) path)
                                            )
                                        |> FlowError.andThen materializeFileContent
                                        |> Flow.return ()
                                    )
                        )
    in
    Flow.forAll isExpanded
        (\wasExpanded ->
            let
                newlyExpanded =
                    Maybe.withDefault (not wasExpanded) mOpen
            in
            Flow.setAll (childrenAt recordId path) NotAsked
                |> Flow.seq (Flow.setAll isExpanded newlyExpanded)
                |> Flow.seq (Flow.when newlyExpanded <| Flow.batchM [ folderAction, fileAction ])
                |> Flow.return newlyExpanded
        )


type alias ColdFileTarget =
    { stepId : Int
    , revision : String
    , availabilityAt : List String -> A_Traversal Model Model.Availability
    , itemAt : List String -> A_Traversal Model Model.DirectoryItem
    , current : Model -> Bool
    }


outputColdFileTarget : Int -> String -> ColdFileTarget
outputColdFileTarget stepId revision =
    { stepId = stepId
    , revision = revision
    , availabilityAt = fileAvailabilityAt stepId
    , itemAt = directoryItemAtPath stepId
    , current = try (stepOutputsRevision stepId) >> (==) (Just revision)
    }


storageDeleteColdFileTarget : Int -> String -> ColdFileTarget
storageDeleteColdFileTarget stepId revision =
    { stepId = stepId
    , revision = revision
    , availabilityAt = storageDeleteFileAvailabilityAt
    , itemAt = storageDeleteItemAtPath
    , current = storageDeleteTargetCurrent stepId revision
    }


rewarmOutputFile : Int -> List String -> Flow Model ()
rewarmOutputFile recordId path =
    Flow.forAll (stepOutputsRevision recordId) <|
        \commit_ ->
            rewarmColdFile (outputColdFileTarget recordId commit_) path


rewarmFailed : ColdFileTarget -> List String -> String -> Flow Model ()
rewarmFailed target path reason =
    Flow.get
        |> Flow.andThen
            (\model ->
                if target.current model then
                    Flow.setAll (target.availabilityAt path) (Model.RewarmFailed reason)
                        |> Flow.seq (addToast False ("Failed to rewarm " ++ String.join "/" path ++ ": " ++ reason))

                else
                    Flow.pure ()
            )


rewarmColdFile : ColdFileTarget -> List String -> Flow Model ()
rewarmColdFile target path =
    Flow.get
        |> Flow.andThen
            (\model ->
                if target.current model then
                    Flow.setAll (target.availabilityAt path) (Model.Rewarming Nothing)
                        |> Flow.seq
                            (Api.onloadColdFile target.stepId (Just target.revision) path
                                |> FlowError.foldResult
                                    (\() -> refreshColdStatus target [ path ])
                                    (\error -> rewarmFailed target path (Http.errorMessage error))
                            )

                else
                    Flow.pure ()
            )


pollRewarming : Flow Model ()
pollRewarming =
    Flow.get
        |> Flow.andThen
            (\model ->
                Flow.batchM
                    (List.map
                        (\step -> refreshColdStatus (outputColdFileTarget step.id step.commit) step.paths)
                        (Model.stepsRewarming model)
                        ++ storageDeleteRewarming model
                    )
            )


storageDeleteRewarming : Model -> List (Flow Model ())
storageDeleteRewarming model =
    case storageDeleteRewarmingPaths model of
        Nothing ->
            []

        Just { stepId, revision, paths } ->
            [ refreshColdStatus (storageDeleteColdFileTarget stepId revision) paths ]


storageDeleteHasRewarming : Model -> Bool
storageDeleteHasRewarming model =
    case Model.getStorageDeleteUpload model of
        Nothing ->
            False

        Just target ->
            target.directory.hasRewarming


storageDeleteRewarmingPaths : Model -> Maybe { stepId : Int, revision : String, paths : List (List String) }
storageDeleteRewarmingPaths model =
    case Model.getStorageDeleteUpload model of
        Nothing ->
            Nothing

        Just target ->
            if not target.directory.hasRewarming then
                Nothing

            else
                let
                    paths =
                        Model.filePathsWhere (.availability >> Model.isRewarming) [] target.directory
                in
                if List.isEmpty paths then
                    Nothing

                else
                    Just { stepId = target.stepId, revision = target.revision, paths = paths }


refreshColdStatus : ColdFileTarget -> List (List String) -> Flow Model ()
refreshColdStatus target paths =
    Api.fetchColdStatus target.stepId (Just target.revision)
        |> FlowError.foldResult
            (\status_ -> Flow.batchM (List.map (applyColdStatus target status_) paths))
            (\_ -> Flow.pure ())


isRewarmingOrCold : Model.Availability -> Bool
isRewarmingOrCold availability =
    availability == Model.Cold || Model.isRewarming availability


applyColdStatus : ColdFileTarget -> Model.ColdStatus -> List String -> Flow Model ()
applyColdStatus target status_ path =
    applyColdStatusMatching Model.isRewarming target status_ path


applyOpenedColdStatus : ColdFileTarget -> Model.ColdStatus -> List String -> Flow Model ()
applyOpenedColdStatus target status_ path =
    applyColdStatusMatching isRewarmingOrCold target status_ path


applyColdStatusMatching : (Model.Availability -> Bool) -> ColdFileTarget -> Model.ColdStatus -> List String -> Flow Model ()
applyColdStatusMatching matches target status_ path =
    Flow.get
        |> Flow.andThen
            (\model ->
                if not (target.current model) then
                    Flow.pure ()

                else
                    case List.find (\coldFile -> coldFile.path == path) status_.files of
                        Nothing ->
                            refreshColdFile matches target path

                        Just coldFile ->
                            Flow.forAll (target.availabilityAt path << where_ matches)
                                (\availability ->
                                    case coldFile.state of
                                        Model.Onloading done total ->
                                            Flow.setAll (target.availabilityAt path) (Model.Rewarming (Just ( done, total )))

                                        Model.Offloading _ _ ->
                                            Flow.pure ()

                                        Model.OnloadFailed reason ->
                                            if Model.isRewarming availability then
                                                rewarmFailed target path reason

                                            else
                                                Flow.setAll (target.availabilityAt path) (Model.RewarmFailed reason)

                                        Model.Offloaded ->
                                            case availability of
                                                Model.Rewarming (Just _) ->
                                                    Flow.setAll (target.availabilityAt path) Model.Cold

                                                _ ->
                                                    Flow.pure ()
                                )
            )


refreshColdFile : (Model.Availability -> Bool) -> ColdFileTarget -> List String -> Flow Model ()
refreshColdFile matches target path =
    Api.fetchDirectoryContents ApiDecode.directoryItemGeneric target.stepId (Just target.revision) (List.take (List.length path - 1) path)
        |> FlowError.foldResult
            (\entries ->
                Flow.get
                    |> Flow.andThen
                        (\model ->
                            if not (target.current model) then
                                Flow.pure ()

                            else
                                case List.last path |> Maybe.andThen (\name -> Dict.get name entries) of
                                    Just entry ->
                                        let
                                            local =
                                                case entry of
                                                    Model.File fresh ->
                                                        fresh.availability == Model.Local

                                                    Model.Folder _ ->
                                                        True
                                        in
                                        Flow.when local
                                            (Flow.setAll (target.itemAt path << where_ (has (file << fileAvailability << where_ matches))) entry)

                                    Nothing ->
                                        Flow.pure ()
                        )
            )
            (\_ -> Flow.pure ())


syncColdDirectoryEntries : ColdFileTarget -> List String -> Dict String Model.DirectoryItem -> Flow Model ()
syncColdDirectoryEntries target folderPath entries =
    let
        coldPaths =
            Dict.toList entries
                |> List.filterMap
                    (\( name, entry ) ->
                        case entry of
                            Model.File file ->
                                if file.availability == Model.Cold then
                                    Just (folderPath ++ [ name ])

                                else
                                    Nothing

                            Model.Folder _ ->
                                Nothing
                    )
    in
    if List.isEmpty coldPaths then
        Flow.pure ()

    else
        Api.fetchColdStatus target.stepId (Just target.revision)
            |> FlowError.foldResult
                (\status_ -> Flow.batchM (List.map (applyOpenedColdStatus target status_) coldPaths))
                (\_ -> Flow.pure ())


toggleSrcEntry :
    Int
    -> Maybe Bool
    -> List String
    -> Flow Model Bool
toggleSrcEntry recordId mOpen path =
    let
        isExpanded =
            srcFilesFolderExpandedAt recordId path |> orElseT (srcFilesFileIsViewingAt recordId path)

        folderAction =
            Flow.forAll (stepShownRevision recordId)
                (\revision ->
                    Flow.forAll (srcFilesItemAtPath recordId path << folder)
                        (\_ ->
                            callApi (srcFilesChildrenAt recordId path)
                                (Api.fetchSrcDirectoryContents ApiDecode.directoryItemGeneric recordId (Just revision) path)
                                |> Flow.return ()
                        )
                )

        fetchContent =
            Flow.forAll (stepShownRevision recordId)
                (\revision ->
                    callApi (srcFilesFileContentAt recordId path)
                        (Api.fetchSrcFileContents recordId (Just revision) path)
                        |> FlowError.andThen (setPlainFileLineCount Route.Source recordId path)
                        |> Flow.return ()
                )

        fileAction =
            Flow.forAll (srcFilesItemAtPath recordId path << file)
                (\file_ ->
                    if file_.seekable && not (shouldSkipFileContents file_) then
                        Flow.forAll route <|
                            \route_ ->
                                let
                                    initialLine =
                                        highlightStartLine Route.Source recordId path route_
                                in
                                requestSeekWindow Route.Source recordId path (Api.AtLine initialLine)

                    else
                        Flow.when (file_.viewable && not (shouldSkipFileContents file_))
                            (case file_.content of
                                NotAsked ->
                                    fetchContent

                                Error _ ->
                                    fetchContent

                                _ ->
                                    Flow.pure ()
                            )
                )
    in
    Flow.forAll isExpanded
        (\wasExpanded ->
            let
                newlyExpanded =
                    Maybe.withDefault (not wasExpanded) mOpen
            in
            Flow.ifHas (stepRecordById recordId << where_ (\r -> mOpen == Nothing && r.srcFileWriting))
                (\_ -> Flow.pure wasExpanded)
                (Flow.setAll (srcFilesChildrenAt recordId path) NotAsked
                    |> Flow.seq (Flow.setAll isExpanded newlyExpanded)
                    |> Flow.seq (Flow.when newlyExpanded <| Flow.batchM [ folderAction, fileAction ])
                    |> Flow.return newlyExpanded
                )
        )


readSrcFileEdits : String -> Int -> Flow Model (Dict (List String) String)
readSrcFileEdits tableName recordId =
    Flow.get
        |> Flow.map (try (stepRecordById recordId << srcFiles) >> Maybe.unwrap [] (Model.viewedFileContents []))
        |> Flow.andThen
            (Flow.traverse
                (\( path, savedContent ) ->
                    readInput (FormInputs.srcFileInputId tableName recordId path)
                        |> Flow.map (Maybe.filter ((/=) savedContent) >> Maybe.map (Tuple.pair path))
                )
            )
        |> Flow.map (List.filterMap identity >> Dict.fromList)


saveSrcFileChange : Int -> Maybe String -> List String -> Flow Model ()
saveSrcFileChange recordId mTypedContent path =
    let
        fileTraversal =
            srcFilesItemAtPath recordId path << file

        saveContent isNew content =
            predictSrcFileChange recordId
                path
                (Flow.over fileTraversal
                    (\file_ ->
                        { file_
                            | content = Success content
                            , size = String.length content
                            , plainLineCount = Model.countLines content
                            , isNew = False
                        }
                    )
                )
                (if isNew then
                    Api.createSrcFile recordId path content

                 else
                    Api.saveSrcFile recordId path content
                )
    in
    Flow.forAll fileTraversal <|
        \file_ ->
            if file_.isDeleted then
                predictSrcFileChange recordId
                    path
                    (setSrcFileEntry recordId path Nothing)
                    (Api.deleteSrcFile recordId path)

            else
                let
                    contentToSave =
                        if file_.isNew then
                            Maybe.orElse mTypedContent (ApiData.toMaybe file_.content)

                        else
                            mTypedContent
                in
                Maybe.unwrap (Flow.pure ()) (saveContent file_.isNew) contentToSave


saveSrcFileChanges : Int -> Dict (List String) String -> List (List String) -> Flow Model Bool
saveSrcFileChanges recordId typedContents paths =
    case paths of
        [] ->
            Flow.pure True

        path :: remaining ->
            let
                mTypedContent =
                    Dict.get path typedContents

                unsaved file_ =
                    Model.hasFileChanges file_ || Maybe.unwrap False (\typed -> file_.content /= Success typed) mTypedContent

                unsavedFile =
                    srcFilesItemAtPath recordId path
                        << file
                        << where_ unsaved
            in
            Flow.ifHas (stepRecordById recordId << where_ .srcFileWriting)
                (\_ -> Flow.pure False)
                (saveSrcFileChange recordId mTypedContent path
                    |> Flow.seq
                        (Flow.ifHas unsavedFile
                            (\_ -> Flow.pure False)
                            (saveSrcFileChanges recordId typedContents remaining)
                        )
                )


setSrcFileDraftOpen : StepSpec -> Bool -> Flow Model ()
setSrcFileDraftOpen spec open =
    Flow.setAll (TableSpec.getLens spec << edited << just << srcFileDraftOpen) open


openSrcFileDraft : StepSpec -> Int -> Flow Model ()
openSrcFileDraft spec recordId =
    setSrcFileDraftOpen spec True
        |> Flow.seq (focusInput (FormInputs.srcFileDraftNameInputId (TableSpec.getName spec) recordId))


predictSrcFileChange : Int -> List String -> Flow Model () -> FlowError Http.Error Model a -> Flow Model ()
predictSrcFileChange recordId path prediction apiCall =
    let
        stepRecord =
            stepRecordById recordId

        dirPath =
            Maybe.withDefault [] (List.init path)
    in
    Flow.forAll (stepRecord << where_ (not << .srcFileWriting)) <|
        \snapshot ->
            Flow.bracket_
                (Flow.setAll (stepRecord << srcFileWriting) True)
                (Flow.setAll (stepRecord << srcFileWriting) False)
                (prediction
                    |> Flow.seq (callApi void apiCall)
                    |> FlowError.andThen
                        (\_ ->
                            refetchCommitHash
                                |> Flow.seq
                                    (Flow.forAll (stepShownRevision recordId)
                                        (\revision ->
                                            callApiMerge Model.updateDirectoryChildren
                                                (srcFilesChildrenAt recordId dirPath)
                                                (Api.fetchSrcDirectoryContents ApiDecode.directoryItemGeneric recordId (Just revision) dirPath)
                                        )
                                    )
                        )
                    |> FlowError.foldResult (\_ -> Flow.pure ())
                        (\_ ->
                            Flow.setAll (stepRecord << srcFiles) snapshot.srcFiles
                        )
                )


setSrcFileEntry : Int -> List String -> Maybe Model.DirectoryItem -> Flow Model ()
setSrcFileEntry recordId path entry =
    Flow.fromMaybe (List.unconsLast path) <|
        \( name, dirPath ) ->
            Flow.over
                (srcFilesChildrenAt recordId dirPath << success)
                (Dict.update name (always entry))


stageSrcFile : StepSpec -> Int -> Flow Model ()
stageSrcFile spec recordId =
    readInput (FormInputs.srcFileDraftNameInputId (TableSpec.getName spec) recordId)
        |> Flow.andThen
            (\mName ->
                readInput (FormInputs.srcFileDraftContentInputId (TableSpec.getName spec) recordId)
                    |> Flow.andThen (stageSrcFileContent spec recordId (Maybe.withDefault "" mName) << Maybe.withDefault "")
            )


stageSrcFileContent : StepSpec -> Int -> String -> String -> Flow Model ()
stageSrcFileContent spec recordId rawName content =
    case String.trim rawName of
        "" ->
            Flow.none

        fileName ->
            let
                path =
                    [ fileName ]

                predictedSrcFile =
                    Model.File
                        { content = Success content
                        , size = String.length content
                        , viewable = True
                        , seekable = False
                        , seekWindow = NotAsked
                        , mimeType = Nothing
                        , view = { isViewing = False, zoom = 1.0, plainScrollTop = 0 }
                        , delimitedGrid = Nothing
                        , plainLineCount = Model.countLines content
                        , isNew = True
                        , isDeleted = False
                        , availability = Model.Local
                        }

                stagedItem =
                    srcFilesItemAtPath recordId path

                rootChildren =
                    srcFilesChildrenAt recordId [] << success
            in
            Flow.ifHas rootChildren
                (\_ ->
                    Flow.ifHas stagedItem
                        (\_ -> Flow.pure ())
                        (setSrcFileEntry recordId path (Just predictedSrcFile)
                            |> Flow.seq (setSrcFileDraftOpen spec False)
                        )
                )
                (Flow.pure ())


stageSrcFileDeletion : Int -> List String -> Flow Model ()
stageSrcFileDeletion recordId path =
    let
        fileTraversal =
            srcFilesItemAtPath recordId path << file
    in
    Flow.forAll fileTraversal <|
        \file_ ->
            if file_.isNew then
                setSrcFileEntry recordId path Nothing

            else
                Flow.over fileTraversal (\current -> { current | isDeleted = True, view = Model.closeFileView current.view })


restoreSrcFile : Int -> List String -> Flow Model ()
restoreSrcFile recordId path =
    Flow.over
        (srcFilesItemAtPath recordId path << file)
        (\file_ -> { file_ | isDeleted = False })


registerStepStatusHook : Int -> Flow Model () -> Flow Model ()
registerStepStatusHook stepId hook =
    Flow.over (stepStatusHooks << keyI stepId)
        (Just << Flow.seq hook << Maybe.withDefault (Flow.pure ()))


runBuiltStepStatusHooks : Flow Model ()
runBuiltStepStatusHooks =
    Flow.forAll stepStatusHooks (Dict.keys >> List.foldl (Flow.seq << runStepStatusHookIfBuilt) (Flow.pure ()))


runStepStatusHookIfBuilt : Int -> Flow Model ()
runStepStatusHookIfBuilt stepId =
    Flow.whenHas (builtStepStatus stepId) (always (Flow.async (runAndClearStepStatusHook stepId)))


runAndClearStepStatusHook : Int -> Flow Model ()
runAndClearStepStatusHook stepId =
    Flow.forAll (stepStatusHooks << keyI stepId << just)
        ((|>) (Flow.setAll (stepStatusHooks << keyI stepId) Nothing) << Flow.seq)


openHighlightedEntry : Route.Highlight -> Flow Model ()
openHighlightedEntry highlight =
    case highlight.target of
        Route.Output ->
            deepOpenOutputEntryOrDefer highlight.id highlight.path highlight.range

        Route.Source ->
            deepOpenSourceEntry highlight.id highlight.path highlight.range


deepOpenOutputEntryOrDefer : Int -> List String -> Maybe Route.LineRange -> Flow Model ()
deepOpenOutputEntryOrDefer id path mRange =
    Flow.ifHas (builtStepStatus id)
        (always (deepOpenOutputEntry id path mRange))
        (registerStepStatusHook id (Flow.whenHas (route << Route.page << Route.project << mHighlight << just << where_ (Route.highlightMatches Route.Output id path)) (always (deepOpenOutputEntry id path mRange)))
            |> Flow.seq (Flow.attemptTask (Scroll.scrollY (Model.rowDomId StepChild id) 0 0))
        )


deepOpenOutputEntry : Int -> List String -> Maybe Route.LineRange -> Flow Model ()
deepOpenOutputEntry stepId path mRange =
    Flow.forAll (builtStepStatus stepId)
        (\_ ->
            deepOpenEntryWith Route.Output toggleOutputEntry stepId path mRange
        )


deepOpenSourceEntry : Int -> List String -> Maybe Route.LineRange -> Flow Model ()
deepOpenSourceEntry stepId path mRange =
    deepOpenEntryWith Route.Source toggleSrcEntry stepId path mRange


deepOpenEntryWith : Route.HighlightTarget -> (Int -> Maybe Bool -> List String -> Flow Model Bool) -> Int -> List String -> Maybe Route.LineRange -> Flow Model ()
deepOpenEntryWith target toggleEntry stepId path mRange =
    let
        scrollToRange =
            case mRange of
                Just range ->
                    Flow.forAll (directoryItemForTargetAt target stepId path << file)
                        (\file_ ->
                            if file_.seekable then
                                scrollSeekableFileToLine target stepId path range.from

                            else
                                scrollPlainFileToLine target stepId path range.from
                        )

                Nothing ->
                    Flow.pure ()
    in
    List.prefixes path
        |> List.map
            (\pathPart ->
                toggleEntry stepId (Just True) pathPart
                    |> Flow.seq (Flow.attemptTask (Scroll.scrollY (Route.highlightAnchor target stepId pathPart) 0 0))
            )
        |> List.foldl Flow.seq (Flow.attemptTask (Scroll.scrollY (Model.rowDomId StepChild stepId) 0 0))
        |> Flow.seq scrollToRange


startGutterDrag : Route.HighlightTarget -> Int -> List String -> Int -> Flow Model ()
startGutterDrag target recordId path line =
    Flow.forAll route
        (\route_ ->
            let
                clearOnClick =
                    try (Route.page << Route.project << mHighlight << just << where_ (Route.highlightMatches target recordId path)) route_
                        |> Maybe.andThen .range
                        |> Maybe.map (\range -> range.from == line && range.to == line)
                        |> Maybe.withDefault False

                drag =
                    { target = target
                    , recordId = recordId
                    , path = path
                    , anchor = line
                    , current = line
                    , moved = False
                    , clearOnClick = clearOnClick
                    }
            in
            Flow.setAll gutterDrag (Just drag)
                |> Flow.seq
                    (Flow.when (not clearOnClick)
                        (updateGutterRange target recordId path { from = line, to = line })
                    )
        )


extendGutterDrag : Route.HighlightTarget -> Int -> List String -> Int -> Flow Model ()
extendGutterDrag target recordId path line =
    Flow.forAll (gutterDrag << just << where_ (\d -> d.target == target && d.recordId == recordId && d.path == path))
        (\drag ->
            let
                nextDrag =
                    { drag | current = line, moved = drag.moved || line /= drag.current }
            in
            Flow.setAll gutterDrag (Just nextDrag)
                |> Flow.seq (updateGutterRange target recordId path { from = min drag.anchor line, to = max drag.anchor line })
        )


endGutterDrag : Flow Model ()
endGutterDrag =
    Flow.forAll (gutterDrag << just)
        (\drag ->
            Flow.setAll gutterDrag Nothing
                |> Flow.seq
                    (Flow.when (drag.clearOnClick && not drag.moved)
                        (clearHighlightedRange drag.target drag.recordId drag.path)
                    )
        )


clearHighlightedRange : Route.HighlightTarget -> Int -> List String -> Flow Model ()
clearHighlightedRange target recordId path =
    overRouteReplace
        (over
            (Route.page << Route.project << mHighlight << just << where_ (Route.highlightMatches target recordId path))
            (\highlight -> { highlight | range = Nothing })
        )


clearHighlightedFileOnClose : Route.HighlightTarget -> Int -> List String -> Flow Model ()
clearHighlightedFileOnClose target recordId path =
    let
        shouldClear highlight =
            Route.highlightMatches target recordId path highlight && Maybe.isJust highlight.range
    in
    overRouteReplace
        (over (Route.page << Route.project << mHighlight) (Maybe.filter (not << shouldClear)))


updateGutterRange : Route.HighlightTarget -> Int -> List String -> Route.LineRange -> Flow Model ()
updateGutterRange target recordId path range =
    overRouteReplace
        (set (Route.page << Route.project << mHighlight)
            (Just { id = recordId, target = target, path = path, range = Just range })
        )


overRouteReplace : (Route -> Route) -> Flow Model ()
overRouteReplace fn =
    Flow.forAll route
        (\current ->
            let
                next =
                    fn current
            in
            Flow.when (next /= current) (replaceRoute next)
        )


addToast : Bool -> String -> Flow Model ()
addToast isSuccess message =
    addToastAction isSuccess message Nothing


addToastAction : Bool -> String -> Maybe (Toast.ToastAction (Flow Model ())) -> Flow Model ()
addToastAction isSuccess message mAction =
    Flow.performTask Time.now
        |> Flow.andThen
            (\addedAt ->
                Flow.forAll nextToastId
                    (\nextId ->
                        Flow.setAll (toasts << each << needsIntro) False
                            |> Flow.seq (Flow.over toasts ((::) <| Toast message nextId isSuccess True mAction))
                            |> Flow.seq (Flow.over toastHistory (List.take 100 << (::) (Toast.Past message nextId isSuccess addedAt)))
                    )
                    |> Flow.seq (Flow.over nextToastId ((+) 1))
                    |> Flow.seq storeToastHistory
            )


storeToastHistory : Flow Model ()
storeToastHistory =
    Flow.forAll toastHistory
        (callJs "storeToastHistory" (Encode.string << Encode.encode 0 << Encode.list Toast.encodePast) (Decode.succeed ()))


dismissToast : Int -> Flow Model ()
dismissToast toastId =
    Flow.over toasts (List.removeWhen <| (==) toastId << .id)


dismissAllToasts : Flow Model ()
dismissAllToasts =
    Flow.setAll toasts []


resetNeedsIntro : Int -> Flow Model ()
resetNeedsIntro toastId =
    Flow.setAll (toasts << by .id toastId << needsIntro) False


onSelectSearch : Int -> Int -> Flow Model ()
onSelectSearch projectId stepId =
    Flow.get
        |> Flow.andThen
            (\model ->
                try loadedProjects model
                    |> Maybe.unwrap (Flow.pure ())
                        (\_ ->
                            goToRoute
                                (Route.fromPage
                                    (Route.Project
                                        { projectPath = canonicalPathTo model projectId
                                        , mHighlight = Just { id = stepId, target = Route.Output, path = [], range = Nothing }
                                        , mCommit = try (route << Route.page << Route.viewedCommitT) model
                                        , mCompare = Nothing
                                        }
                                    )
                                )
                        )
            )


callJs : String -> (a -> Encode.Value) -> Decode.Decoder b -> a -> Flow Model b
callJs =
    Flow.ffi Ports.ffiOut Ports.ffiIn


readInput : String -> Flow Model (Maybe String)
readInput =
    callJs "readInput" Encode.string (Decode.nullable Decode.string)


setInput : String -> String -> Flow Model ()
setInput inputId value =
    callJs "setInput"
        (\_ -> Encode.object [ ( "id", Encode.string inputId ), ( "value", Encode.string value ) ])
        (Decode.succeed ())
        ()


focusInput : String -> Flow Model ()
focusInput =
    callJs "focusInput" Encode.string (Decode.succeed ())


hidePopover : String -> Flow Model ()
hidePopover popoverId =
    callJs "hidePopover" Encode.string (Decode.succeed ()) popoverId


{-| Shows a popover anchored to the element with id `source`. A source inside an
open popover (such as a row's collapsed action menu) anchors to that menu's
toggle instead, since the menu closes when the new popover opens.
-}
showPopover : String -> String -> Flow Model ()
showPopover popoverId source =
    callJs "showPopover"
        (\_ -> Encode.object [ ( "id", Encode.string popoverId ), ( "source", Encode.string source ) ])
        (Decode.succeed ())
        ()


openDialog : String -> Flow Model ()
openDialog id =
    callJs "openDialog" Encode.string (Decode.succeed ()) id


closeDialog : String -> Flow Model ()
closeDialog id =
    callJs "closeDialog" Encode.string (Decode.succeed ()) id


settingsDialogId : String
settingsDialogId =
    "settings-dialog"


openSettings : Flow Model ()
openSettings =
    clearSettings
        |> Flow.seq (openDialog settingsDialogId)
        |> Flow.seq loadSettings


reloadSettings : Flow Model ()
reloadSettings =
    clearSettings
        |> Flow.seq loadSettings


clearSettings : Flow Model ()
clearSettings =
    Flow.setAll settingsError Nothing
        |> Flow.seq (Flow.setAll settingsConflict False)
        |> Flow.seq (Flow.setAll settingsLoaded (Loading Nothing))


loadSettings : Flow Model ()
loadSettings =
    Api.fetchSettings
        |> Flow.andThen (Flow.setAll settingsLoaded << ApiData.fromResult)


saveSettings : Model.LoadedSettings -> Flow Model ()
saveSettings settings =
    Flow.setAll settingsError Nothing
        |> Flow.seq (Flow.setAll settingsConflict False)
        |> Flow.seq (Api.saveSettings settings)
        |> Flow.andThen
            (\outcome ->
                case outcome of
                    Model.SettingsSaved ->
                        Flow.lift Nav.reload

                    Model.SettingsConflict message ->
                        Flow.setAll settingsError (Just message)
                            |> Flow.seq (Flow.setAll settingsConflict True)

                    Model.SettingsSaveFailed message ->
                        Flow.setAll settingsError (Just message)
            )
        |> Flow.locking settingsSaving


toggleTheme : Flow Model ()
toggleTheme =
    callJs "toggleTheme" (\_ -> Encode.null) (Decode.succeed ()) ()


agentChatId : String
agentChatId =
    "agent-chat"


agentChatEndId : String
agentChatEndId =
    "agent-chat-end"


agentSessionNameInputId : String
agentSessionNameInputId =
    "agent-session-name-input"


agentTurnId : String -> String
agentTurnId turnId =
    "agent-turn-" ++ turnId


shareLink : Route -> Flow Model ()
shareLink linkRoute =
    Flow.forAll origin
        (\origin_ ->
            callJs "copyToClipboard" Encode.string (Decode.succeed ()) (origin_ ++ Route.toString linkRoute)
        )
        |> Flow.seq (addToast True "Share link copied to clipboard")


shareAgentChat : String -> Flow Model ()
shareAgentChat sessionId =
    Flow.forAll route
        (\currentRoute ->
            shareLink { currentRoute | chat = Just { sessionId = sessionId, mTurnId = Nothing } }
        )


agentSessionListed : String -> Model.AgentState -> Bool
agentSessionListed sessionId =
    has (sessionAt sessionId)


applyAgentChatFromUrl : Bool -> Flow Model ()
applyAgentChatFromUrl openPanel =
    pruneBlankAgentChats
        |> Flow.seq (selectAgentChatFromUrl openPanel)


pruneBlankAgentChats : Flow Model ()
pruneBlankAgentChats =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    agentState =
                        Model.getAgent model

                    openChatId =
                        Maybe.map .sessionId (get (route << Route.chat) model)

                    abandoned summary =
                        Just summary.session.sessionId /= openChatId && agentSessionBlank summary agentState

                    chatBeingCreated =
                        List.member agentState.request [ Just Model.CreatingAgentSession, Just Model.StartingAgentChat ]
                in
                Flow.unless chatBeingCreated
                    (ApiData.withDefault [] agentState.sessions
                        |> List.filter abandoned
                        |> Flow.traverse dropBlankAgentChat
                        |> Flow.return ()
                    )
            )


dropBlankAgentChat : Model.AgentSessionSummary -> Flow Model ()
dropBlankAgentChat summary =
    Flow.over agent (dropAgentSession summary.session.sessionId)
        |> Flow.seq (Flow.async (AgentApi.delete_ summary.session.sessionId))


selectAgentChatFromUrl : Bool -> Flow Model ()
selectAgentChatFromUrl openPanel =
    Flow.forAll (route << Route.chat)
        (\mChat ->
            case mChat of
                Nothing ->
                    Flow.over agent
                        (\s ->
                            if s.selectedSessionId == Nothing then
                                s

                            else
                                { s
                                    | selectedSessionId = Nothing
                                    , highlightTurnId = Nothing
                                }
                        )

                Just chat ->
                    Flow.forAll agent
                        (\agentState ->
                            if agentState.selectedSessionId == Just chat.sessionId then
                                Flow.over agent (\s -> { s | highlightTurnId = chat.mTurnId })
                                    |> Flow.seq (scrollToAgentTurn chat.mTurnId)

                            else
                                Flow.over agent (\s -> { s | isPanelOpen = s.isPanelOpen || openPanel })
                                    |> Flow.seq (Flow.when (ApiData.toMaybe agentState.sessions == Nothing) loadAgentSessions)
                                    |> Flow.seq (selectAgentChatIfStillRouted chat)
                        )
        )


selectAgentChatIfStillRouted : Route.ChatRef -> Flow Model ()
selectAgentChatIfStillRouted chat =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    stillRouted =
                        Maybe.map .sessionId (get (route << Route.chat) model) == Just chat.sessionId
                in
                Flow.when (stillRouted && agentSessionListed chat.sessionId (Model.getAgent model))
                    (selectAgentSessionAt chat.sessionId chat.mTurnId)
            )


scrollToAgentTurn : Maybe String -> Flow Model ()
scrollToAgentTurn =
    Maybe.unwrap (Flow.pure ())
        (\turnId -> Flow.attemptTask (Scroll.scrollElementY agentChatId (agentTurnId turnId) 0 0))


scrollAgentChatToBottom : Flow Model ()
scrollAgentChatToBottom =
    Flow.attemptTask (Scroll.scrollElementY agentChatId agentChatEndId 1 1)


agentChatAtBottom : Flow Model Bool
agentChatAtBottom =
    callJs "scrolledToBottom"
        (\slackInPixels -> Encode.object [ ( "id", Encode.string agentChatId ), ( "slack", Encode.int slackInPixels ) ])
        Decode.bool
        80


setAgentSessions : ApiData (List Model.AgentSessionSummary) -> Flow Model ()
setAgentSessions data =
    Flow.over agent (\agentState -> set sessions (withRenames agentState.sessionRenames data) agentState)


withRenames : Dict String ( String, Model.SessionTimestamp ) -> ApiData (List Model.AgentSessionSummary) -> ApiData (List Model.AgentSessionSummary)
withRenames renames =
    ApiData.map (List.map (applySessionRenameOverride renames))


setAgentSessionsLoading : Flow Model ()
setAgentSessionsLoading =
    Flow.get
        |> Flow.map (Model.getAgent >> .sessions >> ApiData.toMaybe)
        |> Flow.andThen (\previous -> setAgentSessions (Loading previous))


withAgentRequest : Model.AgentRequest -> Flow Model () -> Flow Model ()
withAgentRequest =
    withAgentRequestUnless Model.agentMutationPending


withAgentSessionRequest : String -> Model.AgentRequest -> Flow Model () -> Flow Model ()
withAgentSessionRequest sessionId =
    withAgentRequestUnless (agentSessionBlocked sessionId)


withAgentRequestUnless : (Model.AgentState -> Bool) -> Model.AgentRequest -> Flow Model () -> Flow Model ()
withAgentRequestUnless blocked request action =
    Flow.forAll agent
        (\agentState ->
            Flow.when (not (blocked agentState))
                (Flow.over agent (\s -> { s | request = Just request })
                    |> Flow.seq action
                    |> Flow.seq (clearRequestIfMatches request)
                )
        )


clearRequestIfMatches : Model.AgentRequest -> Flow Model ()
clearRequestIfMatches expected =
    Flow.over agent
        (\agentState ->
            if agentState.request == Just expected then
                { agentState | request = Nothing }

            else
                agentState
        )


dropAgentSession : String -> Model.AgentState -> Model.AgentState
dropAgentSession sessionId =
    set (sessionViewDataAt sessionId) Nothing
        >> over sessions (ApiData.map (List.filter (not << Model.isSession sessionId)))


setSessionView : String -> ApiData Model.AgentSessionView -> Model.AgentState -> Model.AgentState
setSessionView sessionId =
    set (sessionViewDataAt sessionId) << Just


markSessionViewLoading : String -> Model.AgentState -> Model.AgentState
markSessionViewLoading sessionId =
    over (sessionViewDataAt sessionId) (Just << ApiData.toLoading << Maybe.withDefault NotAsked)


closeAgentChat : Flow Model ()
closeAgentChat =
    Flow.over (route << Route.chat) (\_ -> Nothing)
        |> Flow.seq replaceCurrentUrl


pushCurrentUrl : Flow Model ()
pushCurrentUrl =
    Flow.forAll route
        (\currentRoute ->
            Flow.forAll key
                (\k -> Flow.async (Flow.lift (Nav.pushUrl k (Route.toString currentRoute))))
        )


replaceCurrentUrl : Flow Model ()
replaceCurrentUrl =
    Flow.forAll route
        (\currentRoute ->
            Flow.forAll key
                (\k -> Flow.async (Flow.lift (Nav.replaceUrl k (Route.toString currentRoute))))
        )


mergeSessionSummary : Model.AgentSessionSummary -> Model.AgentState -> Model.AgentState
mergeSessionSummary summary agentState =
    let
        sessionId =
            summary.session.sessionId

        current =
            all (sessions << orElseT success ApiData.reloading << each) agentState

        merged =
            if List.any (Model.isSession sessionId) current then
                List.map (upsertSession summary) current

            else
                summary :: current
    in
    over sessions
        (ApiData.update always (Success (List.map (applySessionRenameOverride agentState.sessionRenames) (List.sortBy latestTurnFirst merged))))
        agentState


latestTurnFirst : Model.AgentSessionSummary -> Int
latestTurnFirst =
    .lastTurnAt >> Maybe.unwrap 0 (Time.posixToMillis >> negate)


upsertSession : Model.AgentSessionSummary -> Model.AgentSessionSummary -> Model.AgentSessionSummary
upsertSession summary existing =
    if Model.isSession summary.session.sessionId existing then
        summary

    else
        existing


watchAgentTurn : Model.AgentSessionView -> Flow Model ()
watchAgentTurn view =
    case view.session.activeTurnId of
        Just turnId ->
            Flow.unlessHas (agent << liveTurnAt view.session.sessionId << just)
                (Flow.setAll (agent << liveTurnAt view.session.sessionId) (Just (Model.liveTurnFor turnId view))
                    |> Flow.seq (openAgentTurnStream view.session.sessionId turnId)
                )

        Nothing ->
            Flow.pure ()


watchSelectedAgentTurn : Flow Model ()
watchSelectedAgentTurn =
    Flow.get
        |> Flow.andThen
            (\model ->
                case Model.selectedSessionView (Model.getAgent model) of
                    Just view ->
                        watchAgentTurn view

                    Nothing ->
                        Flow.pure ()
            )


openAgentTurnStream : String -> String -> Flow Model ()
openAgentTurnStream sessionId turnId =
    Flow.async (Flow.lift (Ports.openAgentTurnStream { sessionId = sessionId, turnId = turnId }))


closeAgentTurnStream : String -> Flow Model ()
closeAgentTurnStream turnId =
    callJs "closeAgentTurnStream" Encode.string (Decode.succeed ()) turnId


stopWatchingSession : String -> Flow Model ()
stopWatchingSession sessionId =
    Flow.try (agent << liveTurnAt sessionId << just << turnId)
        (\mTurnId ->
            Flow.setAll (agent << liveTurnAt sessionId) Nothing
                |> Flow.seq (closeAgentTurnStream (Maybe.withDefault "" mTurnId))
        )
        |> Flow.seq (forgetSubmittedTurn sessionId)


requestNotificationPermission : Flow Model ()
requestNotificationPermission =
    callJs "requestNotificationPermission" (\_ -> Encode.null) (Decode.succeed ()) ()


trackSubmittedTurn : String -> String -> Flow Model ()
trackSubmittedTurn sessionId submittedTurnId =
    Flow.setAll (agent << submittedTurnAt sessionId) (Just { turnId = submittedTurnId, questionNotified = False })
        |> Flow.seq storeSubmittedTurns


forgetSubmittedTurn : String -> Flow Model ()
forgetSubmittedTurn sessionId =
    Flow.whenHas (agent << submittedTurnAt sessionId << just)
        (\_ ->
            Flow.setAll (agent << submittedTurnAt sessionId) Nothing
                |> Flow.seq storeSubmittedTurns
        )


storeSubmittedTurns : Flow Model ()
storeSubmittedTurns =
    Flow.forAll (agent << submittedTurns)
        (callJs "storeSubmittedTurns" (Encode.dict identity encodeSubmittedTurn) (Decode.succeed ()))


encodeSubmittedTurn : Model.SubmittedTurn -> Encode.Value
encodeSubmittedTurn submitted =
    Encode.object
        [ ( "turnId", Encode.string submitted.turnId )
        , ( "questionNotified", Encode.bool submitted.questionNotified )
        ]


reattachSubmittedTurns : Flow Model ()
reattachSubmittedTurns =
    Flow.forAll (agent << submittedTurns)
        (\turns ->
            Flow.unless (Dict.isEmpty turns)
                (loadAgentSessions
                    |> Flow.seq (Flow.batchM (List.map reattachSubmittedTurn (Dict.toList turns)))
                )
        )


reattachSubmittedTurn : ( String, Model.SubmittedTurn ) -> Flow Model ()
reattachSubmittedTurn ( sessionId, submitted ) =
    refreshAgentSession sessionId
        |> Flow.seq
            (Flow.try (agent << sessionViewDataAt sessionId << just)
                (\mView ->
                    case Maybe.andThen ApiData.toMaybe mView of
                        Just view ->
                            Flow.unless (view.session.activeTurnId == Just submitted.turnId)
                                (notifySubmittedTurnFinished sessionId submitted.turnId)

                        Nothing ->
                            forgetSubmittedTurn sessionId
                )
            )


notifySubmittedTurnQuestion : String -> Flow Model ()
notifySubmittedTurnQuestion sessionId =
    Flow.forAll agent
        (\agentState ->
            case ( Dict.get sessionId agentState.submittedTurns, Dict.get sessionId agentState.liveTurns ) of
                ( Just submitted, Just live ) ->
                    let
                        asking =
                            live.pendingQuestion /= Nothing
                    in
                    Flow.when (live.turnId == submitted.turnId && asking /= submitted.questionNotified)
                        (Flow.setAll (agent << submittedTurnAt sessionId) (Just { submitted | questionNotified = asking })
                            |> Flow.seq storeSubmittedTurns
                            |> Flow.seq (Flow.when asking (notifyAgentTurn sessionId submitted.turnId "Needs your input"))
                        )

                _ ->
                    Flow.pure ()
        )


notifySubmittedTurnFinished : String -> String -> Flow Model ()
notifySubmittedTurnFinished sessionId finishedTurnId =
    Flow.forAll agent
        (\agentState ->
            Flow.when (Maybe.map .turnId (Dict.get sessionId agentState.submittedTurns) == Just finishedTurnId)
                (forgetSubmittedTurn sessionId
                    |> Flow.seq (notifyAgentTurn sessionId finishedTurnId (finishedTurnMessage sessionId finishedTurnId agentState))
                )
        )


finishedTurnMessage : String -> String -> Model.AgentState -> String
finishedTurnMessage sessionId finishedTurnId agentState =
    let
        finishedTurn =
            Dict.get sessionId agentState.sessionViews
                |> Maybe.andThen ApiData.toMaybe
                |> Maybe.andThen (.turns >> List.find (.turnId >> (==) finishedTurnId))
    in
    case Maybe.map Model.chatStatusFromTurn finishedTurn of
        Just (Model.ChatFailed reason) ->
            "Failed: " ++ reason

        Just Model.ChatInterrupted ->
            "Interrupted by a server restart."

        Just Model.ChatStopped ->
            "Stopped"

        _ ->
            "Finished"


notifyAgentTurn : String -> String -> String -> Flow Model ()
notifyAgentTurn sessionId notifiedTurnId message =
    Flow.forAll agent
        (\agentState ->
            callJs "notifyAgentTurn"
                identity
                (Decode.succeed ())
                (Encode.object
                    [ ( "sessionId", Encode.string sessionId )
                    , ( "turnId", Encode.string notifiedTurnId )
                    , ( "title", Encode.string (agentSessionDisplayName sessionId agentState) )
                    , ( "body", Encode.string message )
                    , ( "threadOpen", Encode.bool (agentState.isPanelOpen && agentState.selectedSessionId == Just sessionId) )
                    ]
                )
        )


agentSessionDisplayName : String -> Model.AgentState -> String
agentSessionDisplayName sessionId agentState =
    Model.sessionSummary sessionId agentState
        |> Maybe.orElse (Dict.get sessionId agentState.sessionViews |> Maybe.andThen ApiData.toMaybe |> Maybe.map Model.summaryFromView)
        |> Maybe.unwrap "New chat" Model.displayName


openAgentChatFromNotification : String -> Flow Model ()
openAgentChatFromNotification sessionId =
    Flow.over agent (\s -> { s | isPanelOpen = True })
        |> Flow.seq (Flow.forAll agent (\agentState -> Flow.when (ApiData.toMaybe agentState.sessions == Nothing) loadAgentSessions))
        |> Flow.seq (openAgentChat sessionId)


applyAgentSessionView : Model.AgentSessionView -> Model.AgentState -> Model.AgentState
applyAgentSessionView view =
    mergeSessionSummary (Model.summaryFromView view)
        >> setSessionView view.session.sessionId (Success view)
        >> dropStaleLiveTurn view.session.sessionId view.session.activeTurnId


dropStaleLiveTurn : String -> Maybe String -> Model.AgentState -> Model.AgentState
dropStaleLiveTurn sessionId activeTurnId agentState =
    if try (liveTurnAt sessionId << just) agentState |> Maybe.unwrap True (Model.liveTurnSurvives activeTurnId) then
        agentState

    else
        set (liveTurnAt sessionId) Nothing agentState


handleAgentSessionResult : String -> Result Http.Error Model.AgentSessionView -> Flow Model ()
handleAgentSessionResult sessionId result =
    case result of
        Ok view ->
            agentChatAtBottom
                |> Flow.andThen
                    (\atBottom ->
                        Flow.get
                            |> Flow.andThen
                                (\model ->
                                    let
                                        entriesBefore =
                                            selectedChatEntries model
                                    in
                                    Flow.over agent (applyAgentSessionView view)
                                        |> Flow.seq
                                            (Flow.get
                                                |> Flow.andThen
                                                    (\after ->
                                                        Flow.when (atBottom && entriesBefore /= selectedChatEntries after) (Flow.async scrollAgentChatToBottom)
                                                    )
                                            )
                                        |> Flow.seq (watchAgentTurn view)
                                        |> Flow.seq watchSelectedAgentTurn
                                )
                    )

        Err err ->
            Flow.over (agent << sessionViewDataAt sessionId) (sessionViewAfterError err)
                |> Flow.seq (addToast False (Http.errorMessage err))


sessionViewAfterError : Http.Error -> Maybe (ApiData Model.AgentSessionView) -> Maybe (ApiData Model.AgentSessionView)
sessionViewAfterError err =
    Just << failedSessionView err << Maybe.withDefault NotAsked


failedSessionView : Http.Error -> ApiData Model.AgentSessionView -> ApiData Model.AgentSessionView
failedSessionView err =
    Maybe.unwrap (Error err) Success << ApiData.toMaybe


selectedChatEntries : Model -> List Model.ChatEntry
selectedChatEntries model =
    let
        agentState =
            Model.getAgent model
    in
    Model.selectedSessionView agentState
        |> Maybe.map (\view -> sessionEntries view agentState)
        |> Maybe.withDefault []


fetchAgentSession : String -> Flow Model ()
fetchAgentSession sessionId =
    AgentApi.fetchSession sessionId
        |> Flow.andThen (handleAgentSessionResult sessionId)


refreshAgentSession : String -> Flow Model ()
refreshAgentSession sessionId =
    Flow.over agent (markSessionViewLoading sessionId)
        |> Flow.seq (fetchAgentSession sessionId)


ensureAgentSessionView : String -> Flow Model ()
ensureAgentSessionView sessionId =
    Flow.forAll agent
        (\agentState ->
            Flow.unless (sessionViewFetching sessionId agentState) (refreshAgentSession sessionId)
        )


sessionViewFetching : String -> Model.AgentState -> Bool
sessionViewFetching sessionId =
    has (sessionViewDataAt sessionId << just << ApiData.loadingState)


ensureSelectedAgentSessionView : Flow Model ()
ensureSelectedAgentSessionView =
    Flow.try (agent << selectedSessionId << just)
        (\mSessionId ->
            case mSessionId of
                Just sessionId ->
                    ensureAgentSessionView sessionId

                Nothing ->
                    Flow.pure ()
        )


loadAgentSessions : Flow Model ()
loadAgentSessions =
    setAgentSessionsLoading
        |> Flow.seq AgentApi.listSessions
        |> Flow.andThen
            (\result ->
                case result of
                    Ok summaries ->
                        setAgentSessions (Success summaries)
                            |> Flow.seq pruneBlankAgentChats
                            |> Flow.seq ensureSelectedAgentSessionView
                            |> Flow.seq watchSelectedAgentTurn

                    Err err ->
                        setAgentSessions (Error err)
                            |> Flow.seq (addToast False (Http.errorMessage err))
            )


selectAgentSession : String -> Flow Model ()
selectAgentSession sessionId =
    openAgentChat sessionId


openAgentChat : String -> Flow Model ()
openAgentChat sessionId =
    selectAgentSessionAt sessionId Nothing
        |> Flow.seq (Flow.over (route << Route.chat) (\_ -> Just { sessionId = sessionId, mTurnId = Nothing }))
        |> Flow.seq pushCurrentUrl


selectAgentSessionAt : String -> Maybe String -> Flow Model ()
selectAgentSessionAt sessionId mTurnId =
    Flow.over agent
        (\s ->
            { s
                | selectedSessionId = Just sessionId
                , isSessionListOpen = False
                , sessionNameEdit = Nothing
                , highlightTurnId = mTurnId
                , isRestoringChat = False
            }
        )
        |> Flow.seq scrollAgentChatToBottom
        |> Flow.seq (ensureAgentSessionView sessionId)
        |> Flow.seq watchSelectedAgentTurn
        |> Flow.seq (scrollToAgentTurn mTurnId)
        |> Flow.seq (Flow.over agent (\s -> { s | lastChat = Just sessionId }))
        |> Flow.seq (callJs "storeLastChat" Encode.string (Decode.succeed ()) sessionId)


anchorAgentChatUnlessHighlighting : Flow Model ()
anchorAgentChatUnlessHighlighting =
    Flow.forAll agent
        (\agentState -> Flow.when (agentState.highlightTurnId == Nothing) scrollAgentChatToBottom)


toggleAgentPanel : Flow Model ()
toggleAgentPanel =
    Flow.forAll agent
        (\agentState ->
            let
                nextOpen =
                    not agentState.isPanelOpen

                needsRestore =
                    nextOpen && agentState.selectedSessionId == Nothing
            in
            Flow.over agent
                (\s ->
                    { s
                        | isPanelOpen = nextOpen
                        , isSessionListOpen = False
                        , isFocusMode = False
                        , isRestoringChat = needsRestore
                    }
                )
                |> Flow.seq restoreLastChat
                |> Flow.seq (Flow.when nextOpen loadAgentSessions)
                |> Flow.seq restoreLastChat
                |> Flow.seq (Flow.when (not nextOpen) closeAgentChat)
        )


restoreLastChat : Flow Model ()
restoreLastChat =
    Flow.forAll agent
        (\agentState ->
            let
                restorable =
                    Maybe.filter (\sessionId -> agentSessionListed sessionId agentState) agentState.lastChat
            in
            Flow.when agentState.isRestoringChat
                (case restorable of
                    Just sessionId ->
                        Flow.get
                            |> Flow.andThen
                                (\model ->
                                    if Maybe.map .sessionId (get (route << Route.chat) model) == Just sessionId then
                                        selectAgentSessionAt sessionId Nothing

                                    else
                                        Flow.over (route << Route.chat) (\_ -> Just { sessionId = sessionId, mTurnId = Nothing })
                                            |> Flow.seq replaceCurrentUrl
                                )

                    Nothing ->
                        Flow.when (ApiData.settled agentState.sessions)
                            (Flow.over agent (\s -> { s | isRestoringChat = False }))
                )
        )


toggleAgentFocusMode : Flow Model ()
toggleAgentFocusMode =
    Flow.over agent (\s -> { s | isFocusMode = not s.isFocusMode })


exitAgentFocusMode : Flow Model ()
exitAgentFocusMode =
    Flow.over agent (\s -> { s | isFocusMode = False })


toggleAgentSessionList : Flow Model ()
toggleAgentSessionList =
    Flow.over agent (\s -> { s | isSessionListOpen = not s.isSessionListOpen })


startAgentSessionNameEdit : String -> String -> Flow Model ()
startAgentSessionNameEdit sessionId currentName =
    Flow.over agent
        (\s ->
            { s
                | sessionNameEdit =
                    Just
                        { sessionId = sessionId
                        , value = currentName
                        , saving = False
                        }
            }
        )
        |> Flow.seq (Flow.attemptTask (Dom.focus agentSessionNameInputId))


updateAgentSessionNameEdit : String -> Flow Model ()
updateAgentSessionNameEdit value =
    Flow.over agent
        (\s ->
            { s
                | sessionNameEdit =
                    Maybe.map (\edit -> { edit | value = value }) s.sessionNameEdit
            }
        )


cancelAgentSessionNameEdit : Flow Model ()
cancelAgentSessionNameEdit =
    Flow.over agent (\s -> { s | sessionNameEdit = Nothing })


saveAgentSessionName : Flow Model ()
saveAgentSessionName =
    Flow.forAll agent
        (\agentState ->
            case agentState.sessionNameEdit of
                Nothing ->
                    Flow.pure ()

                Just edit ->
                    let
                        name =
                            String.trim edit.value
                    in
                    if String.isEmpty name then
                        addToast False "Enter a chat name first."

                    else
                        Flow.over agent (setSessionNameEditSaving edit.sessionId True)
                            |> Flow.seq
                                (AgentApi.renameSession edit.sessionId name
                                    |> Flow.andThen
                                        (\result ->
                                            case result of
                                                Ok view ->
                                                    Flow.over agent (applyAgentSessionRename edit.sessionId view)
                                                        |> Flow.seq (Flow.over agent (clearSessionNameEdit edit.sessionId))

                                                Err err ->
                                                    Flow.over agent (setSessionNameEditSaving edit.sessionId False)
                                                        |> Flow.seq (addToast False (Http.errorMessage err))
                                        )
                                )
        )


setSessionNameEditSaving : String -> Bool -> Model.AgentState -> Model.AgentState
setSessionNameEditSaving sessionId saving agentState =
    case agentState.sessionNameEdit of
        Just edit ->
            if edit.sessionId == sessionId then
                { agentState | sessionNameEdit = Just { edit | saving = saving } }

            else
                agentState

        Nothing ->
            agentState


applyAgentSessionRename : String -> Model.AgentSessionView -> Model.AgentState -> Model.AgentState
applyAgentSessionRename sessionId renamedView =
    recordSessionRename sessionId renamedView.session
        >> mergeSessionSummary (Model.summaryFromView renamedView)


recordSessionRename : String -> Model.AgentSession -> Model.AgentState -> Model.AgentState
recordSessionRename sessionId session agentState =
    session.sessionName
        |> Maybe.map (\name -> set (sessionRenames << Dict.Accessors.at sessionId) (Just ( name, session.updatedAt )) agentState)
        |> Maybe.withDefault agentState


applySessionRenameOverride : Dict String ( String, Model.SessionTimestamp ) -> Model.AgentSessionSummary -> Model.AgentSessionSummary
applySessionRenameOverride renames summary =
    Dict.get summary.session.sessionId renames
        |> Maybe.filter (\( _, renamedAt ) -> Model.sessionTimestampAtLeast renamedAt summary.session.updatedAt)
        |> Maybe.map (\( name, _ ) -> summary |> over title (always name) |> over (session << sessionName) (always (Just name)))
        |> Maybe.withDefault summary


clearSessionNameEdit : String -> Model.AgentState -> Model.AgentState
clearSessionNameEdit sessionId agentState =
    case agentState.sessionNameEdit of
        Just edit ->
            if edit.sessionId == sessionId then
                { agentState | sessionNameEdit = Nothing }

            else
                agentState

        Nothing ->
            agentState


archiveAgentSession : String -> Flow Model ()
archiveAgentSession sessionId =
    withAgentSessionRequest sessionId
        (Model.ArchivingAgentSession sessionId)
        (AgentApi.archive sessionId
            |> Flow.andThen
                (\result ->
                    case result of
                        Ok view ->
                            Flow.over agent (applyAgentSessionView view)
                                |> Flow.seq (stopWatchingSession sessionId)
                                |> Flow.seq
                                    (Flow.forAll agent
                                        (\agentState ->
                                            Flow.when (agentState.selectedSessionId == Just sessionId) closeAgentChat
                                        )
                                    )

                        Err err ->
                            clearRequestIfMatches (Model.ArchivingAgentSession sessionId)
                                |> Flow.seq (addToast False (Http.errorMessage err))
                )
        )


deleteAgentSession : String -> Flow Model ()
deleteAgentSession sessionId =
    withAgentSessionRequest sessionId
        (Model.DeletingAgentSession sessionId)
        (AgentApi.delete_ sessionId
            |> Flow.andThen
                (\result ->
                    case result of
                        Ok () ->
                            Flow.over agent (dropAgentSession sessionId)
                                |> Flow.seq (stopWatchingSession sessionId)
                                |> Flow.seq
                                    (Flow.forAll agent
                                        (\agentState ->
                                            Flow.when (agentState.selectedSessionId == Just sessionId) closeAgentChat
                                        )
                                    )

                        Err err ->
                            clearRequestIfMatches (Model.DeletingAgentSession sessionId)
                                |> Flow.seq (addToast False (Http.errorMessage err))
                )
        )


confirmDeleteAgentSession : String -> Flow Model ()
confirmDeleteAgentSession sessionId =
    let
        cfg =
            { id = "modal-confirm"
            , title = "Delete chat"
            , subtitle = Just ("Chat #" ++ String.left 12 sessionId)
            , bodyLines =
                [ "This permanently removes the chat metadata, runner logs, worktree, and agent branch."
                , "This cannot be undone."
                ]
            , confirmLabel = "Delete"
            , isDanger = True
            , onConfirm = deleteAgentSession sessionId
            }
    in
    Flow.modify (\(Model.Model m) -> Model.Model { m | modalConfirm = cfg })
        |> Flow.seq (openDialog "modal-confirm")


toggleAgentArchived : Flow Model ()
toggleAgentArchived =
    Flow.over agent (\s -> { s | showArchived = not s.showArchived })


agentPromptInputId : String
agentPromptInputId =
    "agent-prompt"


restoreAgentPrompt : String -> Flow Model ()
restoreAgentPrompt prompt =
    readInput agentPromptInputId
        |> Flow.andThen (\current -> Flow.when (String.isEmpty (String.trim (Maybe.withDefault "" current))) (setInput agentPromptInputId prompt))


attachAgentImages : List File -> Flow Model ()
attachAgentImages files =
    let
        ( images, rejected ) =
            List.partition (\file -> List.member (File.mime file) AgentApi.imageMimeTypes) files
    in
    Flow.when (not (List.isEmpty rejected)) (addToast False "Only PNG, JPEG, GIF and WebP images can be attached.")
        |> Flow.seq
            (withinAgentImagesBudget (List.sum (List.map encodedFileLength images))
                (Flow.traverse readComposerImage images |> Flow.andThen (appendComposerAttachments << List.map Model.ComposerImageAttachment))
            )


withinAgentImagesBudget : Int -> Flow Model () -> Flow Model ()
withinAgentImagesBudget addedLength attach =
    Flow.getAll (agent << composerAttachments)
        (\attached ->
            if encodedImagesLength (List.concatMap Model.composerAttachmentImages (List.concat attached)) + addedLength > agentImagesBudget then
                addToast False "These images are too large to send together. Attach smaller or fewer images."

            else
                attach
        )


appendComposerAttachments : List Model.ComposerAttachment -> Flow Model ()
appendComposerAttachments attachments =
    Flow.over (agent << composerAttachments) (\current -> current ++ attachments)


agentImagesBudget : Int
agentImagesBudget =
    8 * 1024 * 1024


encodedImagesLength : List Model.ComposerImage -> Int
encodedImagesLength =
    List.sum << List.map (String.length << .url)


encodedFileLength : File -> Int
encodedFileLength file =
    4 * ((File.size file + 2) // 3)


readComposerImage : File -> Flow Model Model.ComposerImage
readComposerImage file =
    Flow.performTask (File.toUrl file)
        |> Flow.map (Model.ComposerImage (File.mime file))


pickAgentImages : Flow Model ()
pickAgentImages =
    Flow.lift (File.Select.files AgentApi.imageMimeTypes (\file files -> attachAgentImages (file :: files)))
        |> Flow.join


removeComposerAttachment : Int -> Flow Model ()
removeComposerAttachment index =
    Flow.over (agent << composerAttachments) (List.removeAt index)


artifactFrameId : String
artifactFrameId =
    "artifact-viewer-frame"


clientPointDecoder : Decode.Decoder Model.AreaPoint
clientPointDecoder =
    Model.areaPointDecoder [ "clientX" ] [ "clientY" ]


startAreaCapture : Flow Model ()
startAreaCapture =
    Flow.setAll areaCapture (Just Model.AreaCaptureArmed)
        |> Flow.seq prepareArtifactArea


cancelAreaCapture : Flow Model ()
cancelAreaCapture =
    Flow.setAll areaCapture Nothing


beginAreaDrag : Model.AreaDrag -> Flow Model ()
beginAreaDrag =
    Flow.setAll areaCapture << Just << Model.AreaCaptureDragging


moveAreaDrag : Model.AreaPoint -> Flow Model ()
moveAreaDrag clientPoint =
    Flow.over (areaCapture << just << areaCaptureDragging) (dragAreaTo clientPoint)


finishAreaDrag : Model.AreaPoint -> Flow Model ()
finishAreaDrag clientPoint =
    Flow.forAll (areaCapture << just << areaCaptureDragging)
        (\drag ->
            let
                rect =
                    Model.areaDragRect (dragAreaTo clientPoint drag)
            in
            if rect.width > 0 && rect.height > 0 then
                askAboutArea { rect = rect, overlaySize = drag.overlaySize, capturedArea = Nothing }

            else
                cancelAreaCapture
        )


dragAreaTo : Model.AreaPoint -> Model.AreaDrag -> Model.AreaDrag
dragAreaTo clientPoint drag =
    { drag
        | cursor =
            { x = clamp 0 drag.overlaySize.x (clientPoint.x - drag.overlayOrigin.x)
            , y = clamp 0 drag.overlaySize.y (clientPoint.y - drag.overlayOrigin.y)
            }
    }


areaQuestionInputId : String
areaQuestionInputId =
    "artifact-area-question"


askAboutArea : Model.AreaQuestion -> Flow Model ()
askAboutArea question =
    let
        stillAsked =
            areaCapture << just << areaCaptureAsking << where_ (.rect >> (==) question.rect)
    in
    Flow.setAll areaCapture (Just (Model.AreaCaptureAsking question))
        |> Flow.seq (Flow.attemptTask (Dom.focus areaQuestionInputId))
        |> Flow.seq (Flow.try (route << Route.page << Route.artifact) (Maybe.unwrap (Flow.pure Nothing) (\artifact -> captureArtifactArea artifact question.rect)))
        |> Flow.andThen
            (\mCapturedArea ->
                Flow.whenHas stillAsked
                    (\_ ->
                        case mCapturedArea of
                            Just capturedArea ->
                                if encodedImagesLength [ capturedArea.overview, capturedArea.selection ] > agentImagesBudget then
                                    cancelAreaCapture
                                        |> Flow.seq (addToast False "This area is too large to send. Select a smaller one.")

                                else
                                    Flow.over stillAsked (\asked -> { asked | capturedArea = Just capturedArea })

                            Nothing ->
                                cancelAreaCapture
                                    |> Flow.seq (addToast False "Couldn't capture this area.")
                    )
            )


prepareArtifactArea : Flow Model ()
prepareArtifactArea =
    callJs "prepareArtifactArea"
        (\frameId -> Encode.object [ ( "frameId", Encode.string frameId ) ])
        (Decode.succeed ())
        artifactFrameId


captureArtifactArea : Route.ArtifactParams -> Model.AreaRect -> Flow Model (Maybe Model.CapturedArea)
captureArtifactArea artifact =
    callJs "captureArtifactArea"
        (\area ->
            Encode.object
                [ ( "frameId", Encode.string artifactFrameId )
                , ( "x", Encode.float area.x )
                , ( "y", Encode.float area.y )
                , ( "width", Encode.float area.width )
                , ( "height", Encode.float area.height )
                ]
        )
        (Decode.nullable (Model.capturedAreaDecoder artifact))


areaQuestionReady : Model.AgentState -> Model.AreaQuestion -> Maybe Model.CapturedArea
areaQuestionReady agentState question =
    if Model.agentMutationPending agentState then
        Nothing

    else
        question.capturedArea


submitAreaQuestion : Flow Model ()
submitAreaQuestion =
    Flow.get
        |> Flow.andThen
            (\model ->
                case try (areaCapture << just << areaCaptureAsking) model |> Maybe.andThen (areaQuestionReady (Model.getAgent model)) of
                    Just capturedArea ->
                        readInput areaQuestionInputId
                            |> Flow.andThen
                                (\rawPrompt ->
                                    case String.trim (Maybe.withDefault "" rawPrompt) of
                                        "" ->
                                            Flow.pure ()

                                        prompt ->
                                            askAgentInNewChat cancelAreaCapture [ Model.ComposerCapturedArea capturedArea ] prompt
                                )

                    Nothing ->
                        Flow.pure ()
            )


agentLightboxId : String
agentLightboxId =
    "agent-lightbox"


openLightbox : List String -> Int -> Flow Model ()
openLightbox images index =
    Flow.setAll (agent << lightbox) (Just { images = images, index = index })
        |> Flow.seq (openDialog agentLightboxId)


stepLightbox : Int -> Flow Model ()
stepLightbox step =
    Flow.over (agent << lightbox << just) (\shown -> { shown | index = modBy (List.length shown.images) (shown.index + step) })


clearLightbox : Flow Model ()
clearLightbox =
    Flow.setAll (agent << lightbox) Nothing


setPendingSteer : String -> Maybe String -> Flow Model ()
setPendingSteer sessionId prompt =
    Flow.setAll (agent << liveTurnAt sessionId << just << pendingSteer) prompt


createAgentSession : Flow Model ()
createAgentSession =
    withAgentRequest Model.CreatingAgentSession
        (Flow.over agent
            (\agentState ->
                { agentState
                    | isSessionListOpen = False
                    , sessionNameEdit = Nothing
                }
            )
            |> Flow.seq
                (AgentApi.createSession
                    |> Flow.andThen
                        (\result ->
                            case result of
                                Ok view ->
                                    Flow.over agent (applyAgentSessionView view)
                                        |> Flow.seq (openAgentChat view.session.sessionId)

                                Err err ->
                                    addToast False (Http.errorMessage err)
                        )
                )
        )


archivedSummary : Model.AgentSessionSummary -> Bool
archivedSummary =
    .session >> .status >> Model.agentSessionArchived


refreshSelectedAgentSession : Flow Model ()
refreshSelectedAgentSession =
    Flow.forAll agent
        (\agentState ->
            agentState
                |> Model.selectedSessionSummary
                |> Maybe.filter (not << archivedSummary)
                |> Maybe.unwrap (Flow.pure ()) (.session >> .sessionId >> ensureAgentSessionView)
        )


refreshVisibleAgentSession : Flow Model ()
refreshVisibleAgentSession =
    Flow.forAll agent
        (\agentState ->
            Flow.when agentState.isPanelOpen
                (Flow.get
                    |> Flow.andThen
                        (\model ->
                            let
                                state =
                                    Model.getAgent model

                                selected =
                                    Model.selectedSessionSummary state
                                        |> Maybe.filter (not << archivedSummary)
                                        |> Maybe.map (.session >> .sessionId)
                                        |> Maybe.toList

                                watched =
                                    all (liveTurns << Dict.Accessors.eachIdx) state
                                        |> List.filterMap unfinishedSession
                            in
                            Flow.batchM (List.map ensureAgentSessionView (List.unique (selected ++ watched)))
                        )
                )
        )


unfinishedSession : ( String, Model.AgentLiveTurn ) -> Maybe String
unfinishedSession ( sessionId, live ) =
    if live.finished then
        Nothing

    else
        Just sessionId


withSelectedAgentSession : (Model.AgentSessionView -> Flow Model ()) -> Flow Model ()
withSelectedAgentSession fn =
    Flow.get
        |> Flow.andThen
            (\model ->
                case Model.selectedSessionView (Model.getAgent model) of
                    Just view ->
                        fn view

                    Nothing ->
                        addToast False "Select or create an agent session first."
            )


stopAgentTurn : Flow Model ()
stopAgentTurn =
    withSelectedAgentSession
        (\view ->
            let
                sessionId =
                    view.session.sessionId

                request =
                    Model.StoppingAgentTurn sessionId
            in
            Flow.over agent (\s -> { s | request = Just request })
                |> Flow.seq (AgentApi.stop sessionId)
                |> FlowError.foldResult
                    (\stoppedView ->
                        Flow.over agent (applyAgentSessionView stoppedView)
                    )
                    (\err -> addToast False (Http.errorMessage err))
                |> Flow.seq (clearRequestIfMatches request)
        )


setAgentAutoApply : Bool -> Flow Model ()
setAgentAutoApply enabled =
    syncAgentAutoApply enabled
        |> Flow.seq (callJs "storeAutoApply" Encode.bool (Decode.succeed ()) enabled)
        |> Flow.seq (Flow.forAll agent AgentApi.setAutoApply)
        |> FlowError.foldResult Flow.pure (Http.errorMessage >> (++) "Couldn't update the turns already running: " >> addToast False)


syncAgentAutoApply : Bool -> Flow Model ()
syncAgentAutoApply =
    Flow.setAll (agent << autoApply)


applyAgentChanges : String -> Flow Model ()
applyAgentChanges sessionId =
    withAgentSessionRequest sessionId
        (Model.ApplyingAgentChanges sessionId)
        (Flow.forAll agent (AgentApi.applyChanges sessionId)
            |> FlowError.foldResult
                (\view ->
                    Flow.over agent (applyAgentSessionView view)
                        |> Flow.seq (watchAgentTurn view)
                        |> Flow.seq (Flow.when (not view.gitState.hasAgentCommits) (Flow.async reloadWorkspaceData))
                )
                (Http.errorMessage >> addToast False >> Flow.seq (refreshAgentSession sessionId))
        )


discardAgentChanges : String -> Flow Model ()
discardAgentChanges sessionId =
    withAgentSessionRequest sessionId
        (Model.DiscardingAgentChanges sessionId)
        (AgentApi.discardSession sessionId
            |> FlowError.foldResult
                (applyAgentSessionView >> Flow.over agent)
                (Http.errorMessage >> addToast False >> Flow.seq (refreshAgentSession sessionId))
        )


compactAgentSession : String -> Flow Model ()
compactAgentSession sessionId =
    withAgentSessionRequest sessionId
        (Model.CompactingAgentSession sessionId)
        (AgentApi.compact sessionId
            |> FlowError.foldResult
                (applyAgentSessionView >> Flow.over agent)
                (Http.errorMessage >> addToast False >> Flow.seq (refreshAgentSession sessionId))
        )


submitAgentPrompt : Flow Model ()
submitAgentPrompt =
    Flow.forAll (agent << composerAttachments)
        (\attachments ->
            withSelectedAgentSession
                (\view ->
                    withAgentPrompt attachments
                        (\prompt ->
                            Flow.forAll agent
                                (\agentState ->
                                    if not (agentSessionRunning view.session.sessionId agentState) then
                                        sendAgentTurn (Flow.pure ()) view attachments prompt

                                    else if List.isEmpty attachments then
                                        steerAgentTurn view prompt

                                    else
                                        addToast False "Images can be sent once the agent finishes."
                                )
                        )
                )
        )


retryAgentTurn : String -> String -> Flow Model ()
retryAgentTurn sessionId prompt =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    agentState =
                        Model.getAgent model

                    sessionView =
                        Dict.get sessionId agentState.sessionViews
                            |> Maybe.andThen ApiData.toMaybe
                in
                case sessionView of
                    Just view ->
                        if canRetryAgentTurn sessionId view.session agentState prompt then
                            sendAgentTurn (Flow.pure ()) view [] prompt

                        else
                            addToast False "This turn cannot be retried right now."

                    Nothing ->
                        addToast False "This chat is still loading."
            )


canRetryAgentTurn : String -> Model.AgentSession -> Model.AgentState -> String -> Bool
canRetryAgentTurn sessionId session agentState prompt =
    not (String.isEmpty (String.trim prompt))
        && not (List.member session.status [ "applied", "discarded", "archived" ])
        && not (Model.agentMutationPending agentState)
        && not (agentSessionRunning sessionId agentState)


withAgentPrompt : List Model.ComposerAttachment -> (String -> Flow Model ()) -> Flow Model ()
withAgentPrompt attachments send =
    readInput agentPromptInputId
        |> Flow.andThen
            (\rawPrompt ->
                case String.trim (Maybe.withDefault "" rawPrompt) of
                    "" ->
                        if List.isEmpty attachments then
                            addToast False "Enter an agent prompt first."

                        else
                            send ""

                    prompt ->
                        send prompt
            )


sendAgentTurn : Flow Model () -> Model.AgentSessionView -> List Model.ComposerAttachment -> String -> Flow Model ()
sendAgentTurn whenPending view attachments prompt =
    let
        sessionId =
            view.session.sessionId
    in
    withAgentRequest (Model.SendingAgentPrompt sessionId)
        (requestNotificationPermission
            |> Flow.seq (Flow.setAll (agent << liveTurnAt sessionId) (Just (Model.liveTurnFor "" view)))
            |> Flow.seq
                (Flow.over (agent << liveTurnAt sessionId << just << entries)
                    (\entriesBefore ->
                        entriesBefore
                            ++ [ Model.ChatTurnEntry { turnId = "", prompt = Just prompt, attachments = Model.sentAttachmentViews attachments, assistant = "", agent = Nothing, status = Model.ChatPending } ]
                    )
                )
            |> Flow.seq whenPending
            |> Flow.seq (setInput agentPromptInputId "")
            |> Flow.seq (Flow.setAll (agent << composerAttachments) [])
            |> Flow.seq scrollAgentChatToBottom
            |> Flow.seq
                (Flow.forAll agent
                    (\agentState ->
                        Flow.try currentProjectId
                            (AgentApi.sendTurn sessionId prompt attachments agentState >> Flow.try (route << Route.page << Route.artifact))
                    )
                )
            |> FlowError.foldResult
                (\turn ->
                    Flow.setAll (agent << liveTurnAt sessionId << just << turnId) turn.turnId
                        |> Flow.seq (trackSubmittedTurn sessionId turn.turnId)
                        |> Flow.seq (openAgentTurnStream sessionId turn.turnId)
                        |> Flow.seq (refreshAgentSession sessionId)
                )
                (\err ->
                    let
                        message =
                            Http.errorMessage err
                    in
                    Flow.setAll (agent << liveTurnAt sessionId << just << finished) True
                        |> Flow.seq (Flow.over (agent << liveTurnAt sessionId << just << entries) (Model.failLatestPendingChatTurn message))
                        |> Flow.seq (addToast False message)
                        |> Flow.seq (restoreAgentPrompt prompt)
                        |> Flow.seq (Flow.over (agent << composerAttachments) (\current -> attachments ++ current))
                )
        )


steerAgentTurn : Model.AgentSessionView -> String -> Flow Model ()
steerAgentTurn view prompt =
    let
        sessionId =
            view.session.sessionId
    in
    withAgentRequest (Model.SteeringAgentTurn sessionId)
        (setInput agentPromptInputId ""
            |> Flow.seq (sendSteer sessionId { wire = prompt, shown = prompt } (restoreAgentPrompt prompt))
        )


sendSteer : String -> { wire : String, shown : String } -> Flow Model () -> Flow Model ()
sendSteer sessionId { wire, shown } onFailed =
    setPendingSteer sessionId (Just shown)
        |> Flow.seq scrollAgentChatToBottom
        |> Flow.seq (AgentApi.steer sessionId wire)
        |> FlowError.foldResult
            (\() -> Flow.pure ())
            (\err ->
                setPendingSteer sessionId Nothing
                    |> Flow.seq (clearRequestIfMatches (Model.SteeringAgentTurn sessionId))
                    |> Flow.seq (addToast False (Http.errorMessage err))
                    |> Flow.seq onFailed
                    |> Flow.seq (refreshAgentSession sessionId)
            )


answerAgentQuestion : String -> String -> String -> Flow Model ()
answerAgentQuestion sessionId wire shown =
    Flow.when (not (String.isEmpty wire))
        (withAgentRequest (Model.SteeringAgentTurn sessionId)
            (sendSteer sessionId { wire = wire, shown = shown } (Flow.pure ()))
        )


pickAgentQuestionOption : String -> Model.PendingQuestion -> Int -> Flow Model ()
pickAgentQuestionOption sessionId question optionNumber =
    if question.multi then
        toggleAgentQuestionOption sessionId optionNumber

    else
        Flow.over (agent << liveTurnAt sessionId << just << pendingQuestion)
            (Maybe.map (\pending -> { pending | picked = Set.singleton optionNumber }))
            |> Flow.seq (answerAgentQuestion sessionId (String.fromInt optionNumber) (Model.questionAnswerLabel question [ optionNumber ]))


toggleAgentQuestionOption : String -> Int -> Flow Model ()
toggleAgentQuestionOption sessionId optionNumber =
    Flow.over (agent << liveTurnAt sessionId << just << pendingQuestion) (Maybe.map (togglePicked optionNumber))


submitAgentQuestion : String -> Model.PendingQuestion -> Flow Model ()
submitAgentQuestion sessionId question =
    answerAgentQuestion sessionId (pickedQuestionNumbers question) (Model.questionAnswerLabel question (Set.toList question.picked))


pickedQuestionNumbers : Model.PendingQuestion -> String
pickedQuestionNumbers =
    String.join "," << List.map String.fromInt << Set.toList << .picked


togglePicked : Int -> Model.PendingQuestion -> Model.PendingQuestion
togglePicked optionNumber question =
    { question
        | picked =
            if Set.member optionNumber question.picked then
                Set.remove optionNumber question.picked

            else
                Set.insert optionNumber question.picked
    }


copyDiagnosticText : String -> Flow Model ()
copyDiagnosticText text =
    callJs "copyToClipboard" Encode.string (Decode.succeed ()) text
        |> Flow.seq (addToast True "Copied to clipboard")


investigateStepWithAgent : Int -> Maybe String -> Maybe Model.StepLog -> Flow Model ()
investigateStepWithAgent stepId statusReason mStepLog =
    askAgentInNewChat (Flow.pure ()) [] (investigateStepFailurePrompt stepId statusReason mStepLog)


investigateStepFailurePrompt : Int -> Maybe String -> Maybe Model.StepLog -> String
investigateStepFailurePrompt stepId statusReason mStepLog =
    case mStepLog of
        Just stepLog ->
            investigateStepPrompt stepId stepLog

        Nothing ->
            let
                reasonText =
                    case statusReason of
                        Just message ->
                            "\nReported failure: " ++ message

                        Nothing ->
                            ""
            in
            "Investigate why step "
                ++ String.fromInt stepId
                ++ " failed."
                ++ reasonText
                ++ "\n\nUse `step_diagnostics` on step "
                ++ String.fromInt stepId
                ++ " to inspect the recorded run status, cause, and log output."


askAgentInNewChat : Flow Model () -> List Model.ComposerAttachment -> String -> Flow Model ()
askAgentInNewChat beforeShowing attachments prompt =
    withAgentRequest Model.StartingAgentChat
        (AgentApi.createSession
            |> FlowError.foldResult
                (\view ->
                    Flow.over agent (applyAgentSessionView view)
                        |> Flow.seq (clearRequestIfMatches Model.StartingAgentChat)
                        |> Flow.seq (sendAgentTurn (beforeShowing |> Flow.seq (showAgentChat view.session.sessionId)) view attachments (String.trim prompt))
                )
                (\err -> addToast False (Http.errorMessage err))
        )


showAgentChat : String -> Flow Model ()
showAgentChat sessionId =
    Flow.forAll agent
        (\agentState ->
            Flow.over agent (\s -> { s | isPanelOpen = True, isSessionListOpen = False })
                |> Flow.seq (openAgentChat sessionId)
                |> Flow.seq (applyAgentChatFromUrl True)
                |> Flow.seq (Flow.unless agentState.isPanelOpen (Flow.async loadAgentSessions))
        )


investigateStepPrompt : Int -> Model.StepLog -> String
investigateStepPrompt stepId stepLog =
    let
        ownFailure =
            case stepLog.failed of
                Model.StepBuild failedId _ _ ->
                    failedId == stepId

                Model.PackageBuild _ ->
                    False

        platformFailure =
            stepLog.domain == Just "infra"

        failure =
            if platformFailure then
                ""

            else
                case stepLog.failed of
                    Model.StepBuild failedId name stage ->
                        if failedId == stepId then
                            "this step (#" ++ String.fromInt failedId ++ " " ++ name ++ ") " ++ buildFailureReason stage

                        else
                            "upstream step #" ++ String.fromInt failedId ++ " " ++ name ++ " " ++ buildFailureReason stage

                    Model.PackageBuild name ->
                        "required package " ++ name ++ " failed to build"

        via =
            if platformFailure || List.isEmpty stepLog.via then
                ""

            else
                "\nNeeded by: " ++ String.join " -> " (List.map buildChainLabel stepLog.via)

        headline =
            if platformFailure then
                "Step " ++ String.fromInt stepId ++ " could not run because of a platform problem."

            else if ownFailure then
                "Investigate why step " ++ String.fromInt stepId ++ " failed."

            else
                "Investigate why step " ++ String.fromInt stepId ++ " could not build."
        reason =
            case stepLog.reason of
                Just message ->
                    "\nReason: " ++ message

                Nothing ->
                    ""

        cause =
            case stepLog.domain of
                Just "infra" ->
                    Just "Cause: platform"

                Just _ ->
                    Just stepCause

                Nothing ->
                    Nothing

        stepCause =
            case stepLog.failed of
                Model.StepBuild failedId _ _ ->
                    if failedId == stepId then
                        "Cause: step"

                    else
                        "Cause: upstream step #" ++ String.fromInt failedId

                Model.PackageBuild _ ->
                    "Cause: step"

        metaParts =
            List.filterMap identity
                [ cause
                , Maybe.map (\c -> "Commit: " ++ String.left 8 c ++ (if stepLog.stale then " (previous commit)" else "")) stepLog.commit
                ]

        meta =
            if List.isEmpty metaParts then
                ""

            else
                "\n" ++ String.join " | " metaParts

        rawBody =
            if String.isEmpty (String.trim stepLog.log) then
                stepLog.output

            else
                stepLog.log

        promptLogLimit =
            16000

        logBody =
            if platformFailure then
                ""

            else if String.length rawBody <= promptLogLimit then
                rawBody

            else
                "[... truncated; call step_diagnostics on step "
                    ++ String.fromInt stepId
                    ++ " with tailLines=0 for the full log ...]\n"
                    ++ String.right promptLogLimit rawBody
    in
    headline
        ++ (if platformFailure then
                ""

            else
                "\n\nFailed build: " ++ failure
           )
        ++ via
        ++ meta
        ++ reason
        ++ (if String.isEmpty (String.trim logBody) then
                ""

            else
                "\n\nBuild log:\n" ++ logBody
           )


buildFailureReason : Model.Stage -> String
buildFailureReason stage =
    case stage of
        Model.BuildStage ->
            "failed"

        Model.TypeCheckStage ->
            "failed its output check"


buildChainLabel : Model.Build -> String
buildChainLabel build =
    case build of
        Model.StepBuild stepId name _ ->
            "#" ++ String.fromInt stepId ++ " " ++ name

        Model.PackageBuild name ->
            "package " ++ name


listenAndProcessAgentTurns : Flow Model Never
listenAndProcessAgentTurns =
    Flow.subscribe onAgentTurnIn Channels.agentTurns


onAgentTurnIn : Decode.Value -> Flow Model ()
onAgentTurnIn value =
    case Decode.decodeValue AgentApi.turnEvent value of
        Ok (Model.AgentTurnChunk { sessionId, chunk }) ->
            Flow.forAll agent
                (\agentState ->
                    Flow.if_ (agentState.selectedSessionId == Just sessionId)
                        agentChatAtBottom
                        (Flow.pure False)
                        |> Flow.andThen
                            (\atBottom ->
                                Flow.over (agent << liveTurnAt sessionId << just) (Model.ingestLiveChunk chunk)
                                    |> Flow.seq (Flow.when atBottom (Flow.async scrollAgentChatToBottom))
                                    |> Flow.seq (notifySubmittedTurnQuestion sessionId)
                            )
                )

        Ok (Model.AgentTurnDone done) ->
            Flow.whenHas (agent << liveTurnAt done.sessionId << just << applying << just) (always (Flow.async reloadWorkspaceData))
                |> Flow.seq (Flow.setAll (agent << liveTurnAt done.sessionId << just << finished) True)
                |> Flow.seq (refreshAgentSession done.sessionId)
                |> Flow.seq (notifySubmittedTurnFinished done.sessionId done.turnId)

        Ok (Model.AgentTurnError { sessionId, message }) ->
            Flow.setAll (agent << liveTurnAt sessionId << just << streamError) (Just message)
                |> Flow.seq (addToast False message)

        Err err ->
            addToast False ("Agent stream decode error: " ++ Decode.errorToString err)


requestProjectStatus : Int -> Maybe String -> Flow Model ()
requestProjectStatus projectId commit =
    callApi void (Api.refreshProjectStatus projectId commit)
        |> ignoreResult


ensureArtifactComparison : Flow Model ()
ensureArtifactComparison =
    Flow.whenHas (route << Route.page << Route.artifact)
        (\artifact ->
            Flow.get
                |> Flow.andThen
                    (\model ->
                        let
                            matches target =
                                target.stepId == artifact.stepId
                                    && target.revision == artifact.commit
                                    && Just target.head == Model.viewedRevision model

                            -- A build can make an unbuilt comparison stale while its
                            -- status hook is consumed off-route, so reload it on entry.
                            isUnbuilt comparison =
                                case comparison of
                                    Model.ViewedOutputUnbuilt ->
                                        True

                                    Model.ReviewedOutputUnbuilt ->
                                        True

                                    _ ->
                                        False

                            trusted comparison =
                                matches comparison && not (isUnbuilt comparison.comparison)
                        in
                        Flow.unless
                            (Maybe.unwrap False matches (Model.getArtifactComparisonPending model)
                                || Maybe.unwrap False trusted (Model.getArtifactComparison model)
                            )
                            (loadArtifactComparison artifact)
                    )
        )


loadArtifactComparison : Route.ArtifactParams -> Flow Model ()
loadArtifactComparison artifact =
    Flow.whenHas (commitHash << success)
        (\head ->
            if head == artifact.commit then
                Flow.setAll artifactComparison Nothing
                    |> Flow.seq (Flow.setAll artifactComparisonPending Nothing)

            else
                Flow.get
                    |> Flow.andThen
                        (\model ->
                            let
                                request =
                                    Model.ArtifactComparisonRequest (Model.getArtifactComparisonRequest model + 1) artifact.stepId artifact.commit head
                            in
                            Flow.setAll artifactComparisonRequest request.request
                                |> Flow.seq (Flow.setAll artifactComparisonPending (Just request))
                                |> Flow.seq (Api.fetchStepComparison artifact.stepId artifact.commit head)
                                |> Flow.andThen (receiveArtifactComparison request (builtAtHead request model))
                        )
        )


builtAtHead : Model.ArtifactComparisonRequest -> Model -> Bool
builtAtHead request =
    has (stepRecordById request.stepId << runState << success << where_ (.commit >> (==) request.head) << status << success << where_ Model.hasBuiltOutput)


receiveArtifactComparison : Model.ArtifactComparisonRequest -> Bool -> Result Http.Error (Maybe Model.ReviewComparison) -> Flow Model ()
receiveArtifactComparison request wasBuilt result =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    target =
                        stepArtifact request.stepId << where_ (.commit >> (==) request.revision)

                    comparison =
                        Maybe.join (Result.toMaybe result)

                    refresh =
                        Flow.whenHas target (\artifact -> Flow.async (loadArtifactComparison artifact))
                in
                Flow.when (Model.getArtifactComparisonPending model == Just request)
                    (Flow.setAll artifactComparisonPending Nothing
                        |> Flow.seq
                            (Flow.when (has target model && Model.viewedRevision model == Just request.head)
                                (Flow.setAll artifactComparison (Maybe.map (Model.ArtifactComparison request.stepId request.revision request.head) comparison)
                                    |> Flow.seq
                                        (Flow.when (comparison == Just Model.ViewedOutputUnbuilt)
                                            (if not wasBuilt && builtAtHead request model then
                                                refresh

                                             else
                                                registerStepStatusHook request.stepId refresh
                                            )
                                        )
                                )
                            )
                    )
            )


showArtifactRevision : String -> Flow Model ()
showArtifactRevision revision =
    Flow.forAll route (set (Route.page << Route.artifact << commit) revision >> goToRoute)


showBuiltArtifactRevision : Int -> String -> Flow Model ()
showBuiltArtifactRevision stepId revision =
    Flow.whenHas (stepArtifact stepId << where_ (.commit >> (/=) revision))
        (\_ -> Flow.whenHas (stepRecordById stepId << runState << success << commit << where_ ((==) revision)) (\_ -> showArtifactRevision revision))


listenAndProcessStepStatus : Flow Model Never
listenAndProcessStepStatus =
    Flow.subscribe onStepStatusIn Channels.stepStatus


onStepStatusIn : String -> Flow Model ()
onStepStatusIn json =
    case Decode.decodeString ApiDecode.snapshot json of
        Ok { commit, steps } ->
            let
                statuses =
                    Dict.fromList (List.map (\step -> ( step.stepId, { commit = commit, status = step.status, certificate = step.certificate } )) steps)
            in
            Flow.get
                |> Flow.andThen
                    (\model ->
                        Flow.when (headMovedRemotely model commit) (Flow.async reloadWorkspaceData)
                            |> Flow.seq (bufferUnlistedStatuses model commit statuses)
                            |> Flow.seq (applyStepStatuses statuses)
                            |> Flow.seq refreshColdInputs
                            |> Flow.seq (Flow.when (rollupAffectedFor model statuses) (Flow.async refreshProjectRollup))
                    )

        Err err ->
            addToast False ("Step status decode error: " ++ Decode.errorToString err)


listenAndProcessBackendConnection : Flow Model Never
listenAndProcessBackendConnection =
    Flow.subscribe
        (\connected ->
            Flow.setAll backendConnection
                (if connected then
                    Model.BackendUp

                 else
                    Model.BackendDown
                )
        )
        Channels.backendConnection


headMovedRemotely : Model -> String -> Bool
headMovedRemotely model snapshotCommit =
    not (isReadOnlyRoute model)
        && (case Model.getCommitHash model of
                Error _ ->
                    True

                known ->
                    Maybe.unwrap False ((/=) snapshotCommit) (ApiData.toMaybe known)
           )


rollupAffectedFor : Model -> Dict Int Model.StatusReport -> Bool
rollupAffectedFor model statuses =
    case ( try currentProjectId model, try loadedProjects model ) of
        ( Just projectId, Just projects_ ) ->
            let
                reachable =
                    stepsBelow projects_ projectId
            in
            Dict.foldl
                (\stepId report acc ->
                    acc
                        || (Set.member stepId reachable
                                && not (has (stepRecordById stepId << runState << success << status << where_ ((==) (Success report.status))) model)
                           )
                )
                False
                statuses

        _ ->
            False


stepsBelow : Dict Int ProjectRecord -> Int -> Set Int
stepsBelow projects_ rootId =
    Model.descendantProjectIds projects_ rootId
        |> Set.foldl
            (\projectId steps ->
                Dict.get projectId projects_
                    |> Maybe.unwrap steps
                        (\project ->
                            List.foldl Set.insert steps (Model.childIdsOf StepChild project)
                        )
            )
            Set.empty


applyStepStatuses : Dict Int Model.StatusReport -> Flow Model ()
applyStepStatuses statuses =
    Flow.get |> Flow.andThen (applyListedStatuses statuses)


bufferUnlistedStatuses : Model -> String -> Dict Int Model.StatusReport -> Flow Model ()
bufferUnlistedStatuses model commit statuses =
    let
        unlisted =
            Dict.filter (always << not << flip has model << stepRecordById) statuses

        isIncomingOrViewed slotCommit =
            slotCommit == commit || Maybe.unwrap True ((==) slotCommit) (Model.viewedRevision model)
    in
    Flow.when (not (Dict.isEmpty unlisted))
        (Flow.over stepStatusBuffer (Dict.filter (always << isIncomingOrViewed))
            |> Flow.seq (Flow.over (stepStatusBuffer << Dict.Accessors.at commit) (Just << Dict.union unlisted << Maybe.withDefault Dict.empty))
        )


applyListedStatuses : Dict Int Model.StatusReport -> Model -> Flow Model ()
applyListedStatuses statuses model =
    let
        statusEntries =
            Dict.toList statuses

        settles =
            List.map (\( stepId, report ) -> settlePendingBuild report.commit stepId report.status) statusEntries

        coldUpdates =
            openColdInputsUpdates model statuses

        reviewReloads =
            List.filterMap
                (\( stepId, _ ) ->
                    Dict.get stepId (get steps model)
                        |> Maybe.andThen
                            (\record ->
                                if renewsReview statuses record then
                                    Just (Flow.async loadProjectReviews)

                                else
                                    Nothing
                            )
                )
                statusEntries
    in
    Flow.over steps (applyStatusesToSteps model statuses)
        |> Flow.seq runBuiltStepStatusHooks
        |> Flow.seq (Flow.batchM (settles ++ coldUpdates ++ reviewReloads))
        |> Flow.seq settlePendingStops


applyStatusesToSteps : Model -> Dict Int Model.StatusReport -> Dict Int StepRecord -> Dict Int StepRecord
applyStatusesToSteps model statuses steps_ =
    Dict.foldl
        (\stepId _ ->
            Dict.update stepId (Maybe.map (applyStatusToStepRecord model statuses))
        )
        steps_
        statuses


openColdInputsUpdates : Model -> Dict Int Model.StatusReport -> List (Flow Model ())
openColdInputsUpdates model statuses =
    Model.getOpenColdInputs model
        |> Set.toList
        |> List.filterMap
            (\stepId ->
                Dict.get stepId statuses
                    |> Maybe.filter (\report -> Maybe.unwrap True ((==) report.commit) (stepRevisionById stepId model))
                    |> Maybe.andThen (\report -> openColdInputsUpdate model stepId report.status)
            )


openColdInputsUpdate : Model -> Int -> Status -> Maybe (Flow Model ())
openColdInputsUpdate model stepId status_ =
    case status_ of
        StatusRunning ->
            Just (Flow.over openColdInputs (Set.remove stepId))

        StatusSuccess ->
            Just (Flow.over openColdInputs (Set.remove stepId))

        _ ->
            if leftColdStatus stepId model status_ then
                Just (loadColdInputs stepId)

            else
                Nothing


leftColdStatus : Int -> Model -> Status -> Bool
leftColdStatus stepId model status_ =
    not (isColdStatus status_)
        && Maybe.unwrap False isColdStatus (try (stepRecordById stepId << runState << success << status << success) model)


isColdStatus : Status -> Bool
isColdStatus status_ =
    case status_ of
        StatusInputsCold _ ->
            True

        _ ->
            False


settlePendingStops : Flow Model ()
settlePendingStops =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    stillRunning stepId =
                        has
                            (stepRecordById stepId
                                << runState
                                << success
                                << status
                                << where_ (ApiData.toMaybe >> (==) (Just StatusRunning))
                            )
                            model
                in
                Flow.over pendingStops (Set.filter stillRunning)
            )


renewsReview : Dict Int Model.StatusReport -> StepRecord -> Bool
renewsReview statuses record =
    has (review << just) record
        && has (runState << success << status << where_ ((==) (Success StatusRunning))) record
        && announcedSuccess statuses record


announcedStatus : Dict Int Model.StatusReport -> StepRecord -> Maybe Model.StatusReport
announcedStatus statuses =
    get recordId >> Maybe.andThen (flip Dict.get statuses)


announcedSuccess : Dict Int Model.StatusReport -> StepRecord -> Bool
announcedSuccess statuses =
    announcedStatus statuses >> Maybe.unwrap False succeeded


succeeded : Model.StatusReport -> Bool
succeeded =
    .status >> (==) StatusSuccess


applyStatusToStepRecord : Model -> Dict Int Model.StatusReport -> StepRecord -> StepRecord
applyStatusToStepRecord model statuses record =
    case announcedStatus statuses record of
        Just report ->
            if acceptsCommit model report.commit record then
                applySnapshotToRecord report record

            else
                record

        Nothing ->
            record


acceptsCommit : Model -> String -> StepRecord -> Bool
acceptsCommit model commit =
    Maybe.unwrap True ((==) commit) << Model.stepRevision model


applySnapshotToRecord : Model.StatusReport -> StepRecord -> StepRecord
applySnapshotToRecord report record =
    let
        current =
            get runState record

        updated =
            applyStatusSnapshot report current
    in
    if updated == current then
        record

    else
        set runState updated record


settlePendingBuild : String -> Int -> Status -> Flow Model ()
settlePendingBuild snapshotCommit stepId status_ =
    if not (settlesBuild status_) then
        Flow.pure ()

    else
        Flow.get
            |> Flow.andThen
                (\model ->
                    case Dict.get stepId (Model.getPendingBuilds model) of
                        Just pending ->
                            if pending.revision == snapshotCommit then
                                Flow.over pendingBuilds (Dict.remove stepId)
                                    |> Flow.seq (settlePendingBuildFor pending.kind stepId status_)

                            else
                                Flow.pure ()

                        Nothing ->
                            Flow.pure ()
                )


settlesBuild : Status -> Bool
settlesBuild status_ =
    case status_ of
        StatusSuccess ->
            True

        StatusFailure _ ->
            True

        StatusInputsCold _ ->
            True

        StatusCertificationFailed _ ->
            True

        _ ->
            False


settlePendingBuildFor : Model.PendingBuildKind -> Int -> Status -> Flow Model ()
settlePendingBuildFor kind stepId status_ =
    case status_ of
        StatusInputsCold mError ->
            let
                message =
                    Maybe.withDefault "This step reads files frozen in cold storage. Click its blue status dot to rewarm them." mError
            in
            Flow.over stepStatusHooks (Dict.remove stepId)
                |> Flow.seq
                    (Flow.when (kind == Model.BuildForArtifact)
                        (recordArtifactBuildError stepId message)
                    )
                |> Flow.seq (addToast False message)

        _ ->
            case kind of
                Model.BuildForReview ->
                    settleReviewedBuild status_

                Model.BuildForArtifact ->
                    settleArtifactBuild stepId status_

                Model.RunFromWorkspace ->
                    settleWorkspaceRun stepId status_


settleReviewedBuild : Status -> Flow Model ()
settleReviewedBuild status_ =
    case status_ of
        StatusSuccess ->
            Flow.async loadProjectReviews
                |> Flow.seq (addToast True "The viewed revision is built. Comparing with the reviewed output.")

        StatusFailure (Just error) ->
            addToast False ("Building this revision failed: " ++ error)

        StatusFailure Nothing ->
            addToast False "Building this revision failed."

        StatusCertificationFailed mError ->
            Flow.async loadProjectReviews
                |> Flow.seq (addToast False ("The viewed revision is built but its certification failed" ++ Maybe.unwrap "." ((++) ": ") mError))

        _ ->
            Flow.pure ()


recordArtifactBuildError : Int -> String -> Flow Model ()
recordArtifactBuildError stepId message =
    Flow.whenHas (stepArtifact stepId)
        (\artifact -> Flow.setAll (artifactStatusFor artifact << artifactBuildError) (Just message))


settleArtifactBuild : Int -> Status -> Flow Model ()
settleArtifactBuild stepId status_ =
    case status_ of
        StatusSuccess ->
            Flow.whenHas (stepArtifact stepId)
                (\artifact ->
                    Flow.async (loadArtifactStatus artifact)
                        |> Flow.seq (Flow.async (loadArtifactComparison artifact))
                )
                |> Flow.seq (addToast True "The artifact at this revision is built.")

        StatusFailure mError ->
            let
                message =
                    Maybe.unwrap "Building this revision failed." ((++) "Building this revision failed: ") mError
            in
            recordArtifactBuildError stepId message
                |> Flow.seq (addToast False message)

        StatusCertificationFailed mError ->
            Flow.whenHas (stepArtifact stepId)
                (\artifact ->
                    Flow.async (loadArtifactStatus artifact)
                        |> Flow.seq (Flow.async (loadArtifactComparison artifact))
                )
                |> Flow.seq (addToast False ("The artifact at this revision is built, but its certification failed" ++ Maybe.unwrap "." ((++) ": ") mError))

        _ ->
            Flow.pure ()


settleWorkspaceRun : Int -> Status -> Flow Model ()
settleWorkspaceRun stepId status_ =
    case status_ of
        StatusFailure _ ->
            Flow.over stepStatusHooks (Dict.remove stepId)

        StatusCertificationFailed _ ->
            Flow.over stepStatusHooks (Dict.remove stepId)

        _ ->
            Flow.pure ()


listenAndProcessClusterStatus : Flow Model Never
listenAndProcessClusterStatus =
    Flow.subscribe onClusterStatusIn Channels.clusterStatus


onClusterStatusIn : String -> Flow Model ()
onClusterStatusIn json =
    case Decode.decodeString ApiDecode.clusterSnapshot json of
        Ok snapshot ->
            Flow.setAll clusterStatus (ApiData.Success snapshot.status)
                |> Flow.seq (Flow.setAll clusterDetail snapshot.detail)
                |> Flow.seq (Flow.setAll activeSteps snapshot.activeSteps)

        Err _ ->
            Flow.pure ()


listenAndProcessStorage : Flow Model Never
listenAndProcessStorage =
    Flow.async (Flow.subscribe onStoragePatchIn Channels.storagePatch)
        |> Flow.seq (Flow.subscribe onStorageIn Channels.storage)


onStorageIn : String -> Flow Model ()
onStorageIn json =
    case Decode.decodeString ApiDecode.storageView json of
        Ok view ->
            applyStreamedStorageView view

        Err _ ->
            Flow.setAll streamedStorageView Nothing


onStoragePatchIn : String -> Flow Model ()
onStoragePatchIn json =
    case Decode.decodeString ApiDecode.storagePatch json of
        Ok patch ->
            Flow.get
                |> Flow.andThen
                    (\model ->
                        case Model.getStreamedStorageView model of
                            Just previous ->
                                applyStoragePatch patch previous
                                    |> applyStreamedStorageView

                            Nothing ->
                                Flow.pure ()
                    )

        Err _ ->
            Flow.pure ()


applyStreamedStorageView : Model.StorageView -> Flow Model ()
applyStreamedStorageView view =
    Flow.setAll streamedStorageView (Just view)
        |> Flow.seq (Flow.setAll storageView (ApiData.Success view))
        |> Flow.seq syncStorageOrder
        |> Flow.seq syncStorageList
        |> Flow.seq refreshColdInputs


applyStoragePatch : Model.StoragePatch -> Model.StorageView -> Model.StorageView
applyStoragePatch patch previous =
    let
        patchedRevisions =
            List.foldl
                (\( index, revision ) revisions ->
                    if index < Array.length revisions then
                        Array.set index revision revisions

                    else
                        Array.push revision revisions
                )
                (Array.fromList previous.revisions)
                patch.changed
    in
    { coldConfigured = patch.coldConfigured
    , local = patch.local
    , cold = patch.cold
    , capacity = patch.capacity
    , coldCapacity = patch.coldCapacity
    , scanning = patch.scanning
    , scanned = patch.scanned
    , history = patch.history
    , revisionCount = patch.revisionCount
    , revisions = Array.slice 0 patch.length patchedRevisions |> Array.toList
    , error = patch.error
    , updatedAt = patch.updatedAt
    }


syncStorageOrder : Flow Model ()
syncStorageOrder =
    Flow.get
        |> Flow.andThen
            (\model ->
                if not (Model.getStorageOpen model) then
                    Flow.pure ()

                else
                    case ApiData.toMaybe (Model.getStorageView model) of
                        Nothing ->
                            Flow.pure ()

                        Just _ ->
                            let
                                query =
                                    Model.getStorageQuery model

                                filterMode =
                                    Model.getStorageFilter model

                                sortMode =
                                    Model.getStorageSort model

                                sortedGroups =
                                    Model.sortStorageGroups sortMode
                                        (Model.filterStorageGroups query filterMode (Model.getStorageGroups model))

                                visibleSteps =
                                    Set.fromList (List.map .stepId sortedGroups)

                                current =
                                    Model.getStorageOrder model

                                changed =
                                    current.sort /= sortMode
                                        || current.query /= query
                                        || current.filter /= filterMode
                                        || current.visibleSteps /= visibleSteps
                            in
                            if changed then
                                Flow.setAll storageOrder
                                    { stepIds = List.map .stepId sortedGroups
                                    , sort = sortMode
                                    , query = query
                                    , filter = filterMode
                                    , visibleSteps = visibleSteps
                                    }

                            else
                                Flow.pure ()
            )


toggleStatusBar : Flow Model ()
toggleStatusBar =
    Flow.over statusBarOpen not
        |> Flow.seq (Flow.setAll statusBarScrollTop 0)
        |> Flow.seq (Flow.setAll storageOpen False)
        |> Flow.seq (Flow.over storageView identity)
        |> Flow.seq (Flow.setAll storageFullscreen False)
        |> Flow.seq (Flow.setAll storageDeleteArmed Set.empty)
        |> Flow.seq (Flow.setAll storageHelpOpen False)


storagePanelId : String
storagePanelId =
    "storage-panel"


storageTriggerId : String
storageTriggerId =
    "storage-trigger"


storageUploadDeleteDialogId : String
storageUploadDeleteDialogId =
    "storage-delete-upload"


toggleStoragePanel : Flow Model ()
toggleStoragePanel =
    Flow.get
        |> Flow.andThen
            (\model ->
                if Model.getStorageOpen model then
                    closeStoragePanel

                else
                    Flow.setAll statusBarOpen False
                        |> Flow.seq (Flow.setAll storageOpen True)
                        |> Flow.seq (Flow.over storageView identity)
                        |> Flow.seq (Flow.setAll storageOrder Model.defaultStorageOrder)
                        |> Flow.seq syncStorageOrder
                        |> Flow.seq (Flow.async loadStorage)
                        |> Flow.seq (Flow.attemptTask (Dom.focus storagePanelId))
            )


closeStoragePanel : Flow Model ()
closeStoragePanel =
    Flow.get
        |> Flow.andThen
            (\model ->
                if Model.getStorageOpen model then
                    Flow.setAll storageOpen False
                        |> Flow.seq (Flow.over storageView identity)
                        |> Flow.seq (Flow.setAll storageFullscreen False)
                        |> Flow.seq (Flow.setAll storageDeleteArmed Set.empty)
                        |> Flow.seq (Flow.setAll storageHelpOpen False)
                        |> Flow.seq (Flow.attemptTask (Dom.focus storageTriggerId))

                else
                    Flow.pure ()
            )


escapeStoragePanel : Flow Model ()
escapeStoragePanel =
    Flow.get
        |> Flow.andThen
            (\model ->
                if not (Set.isEmpty (Model.getStorageDeleteArmed model)) then
                    Flow.setAll storageDeleteArmed Set.empty
                        |> Flow.seq syncStorageList

                else if Model.getStorageHelpOpen model then
                    Flow.setAll storageHelpOpen False
                        |> Flow.seq syncStorageList

                else if Model.getStorageFullscreen model then
                    Flow.setAll storageFullscreen False
                        |> Flow.seq syncStorageList

                else
                    closeStoragePanel
            )


toggleStorageFullscreen : Flow Model ()
toggleStorageFullscreen =
    Flow.over storageFullscreen not


refreshStorage : Flow Model ()
refreshStorage =
    loadStorage


setStorageQuery : String -> Flow Model ()
setStorageQuery query =
    Flow.setAll storageQuery query
        |> Flow.seq syncStorageOrder
        |> Flow.seq
            (if String.isEmpty (String.trim query) then
                Flow.pure ()

             else
                expandMatchingStorageSteps
            )


setStorageSort : Model.StorageSort -> Flow Model ()
setStorageSort sortMode =
    Flow.setAll storageSort sortMode
        |> Flow.seq syncStorageOrder


setStorageFilter : Model.StorageFilter -> Flow Model ()
setStorageFilter filterMode =
    Flow.setAll storageFilter filterMode
        |> Flow.seq syncStorageOrder
        |> Flow.seq
            (if filterMode == Model.FilterStorageAll then
                Flow.pure ()

             else
                expandMatchingStorageSteps
            )


expandMatchingStorageSteps : Flow Model ()
expandMatchingStorageSteps =
    Flow.get
        |> Flow.andThen
            (\model ->
                case ApiData.toMaybe (Model.getStorageView model) of
                    Nothing ->
                        Flow.pure ()

                    Just view ->
                        let
                            tokens =
                                String.words (String.toLower (String.trim (Model.getStorageQuery model)))

                            filterMode =
                                Model.getStorageFilter model

                            matchesFilter revision =
                                case filterMode of
                                    Model.FilterStorageAll ->
                                        True

                                    Model.FilterStorageFreezing ->
                                        revision.state == Model.StorageOffloading

                                    Model.FilterStorageRewarming ->
                                        revision.state == Model.StorageOnloading

                                    Model.FilterStorageInUse ->
                                        Model.storageRevisionInUse revision

                                    Model.FilterStorageIssues ->
                                        Model.storageRevisionHasIssue revision

                            matchesTokens revision =
                                List.all
                                    (\token ->
                                        String.contains token (String.toLower revision.name)
                                            || String.contains token (String.toLower (Maybe.withDefault "" revision.currentName))
                                            || String.contains token (String.toLower revision.revision)
                                            || String.contains token ("#" ++ String.fromInt revision.step)
                                    )
                                    tokens

                            matchingSteps =
                                view.revisions
                                    |> List.filter (\revision -> matchesFilter revision && matchesTokens revision)
                                    |> List.map .step
                        in
                        Flow.over storageExpandedSteps (\expanded -> List.foldl Set.insert expanded matchingSteps)
            )


clearStorageFilters : Flow Model ()
clearStorageFilters =
    Flow.setAll storageQuery ""
        |> Flow.seq (Flow.setAll storageFilter Model.FilterStorageAll)
        |> Flow.seq syncStorageOrder


toggleStorageHelp : Flow Model ()
toggleStorageHelp =
    Flow.over storageHelpOpen not


disarmStorageDelete : Model.StorageRevision -> Flow Model ()
disarmStorageDelete revision =
    Flow.over storageDeleteArmed (Set.remove (Model.storageRevisionKey revision))


toggleAllStorageSteps : List Int -> Flow Model ()
toggleAllStorageSteps visibleStepIds =
    Flow.over storageExpandedSteps
        (\expanded ->
            if List.all (\stepId -> Set.member stepId expanded) visibleStepIds then
                List.foldl Set.remove expanded visibleStepIds

            else
                List.foldl Set.insert expanded visibleStepIds
        )


loadStorage : Flow Model ()
loadStorage =
    Flow.over storageView ApiData.toLoading
        |> Flow.seq Api.fetchStorage
        |> Flow.andThen
            (\result ->
                Flow.over storageView
                    (\current ->
                        case ( result, ApiData.toMaybe current ) of
                            ( Ok view, _ ) ->
                                ApiData.Success view

                            ( Err _, Just view ) ->
                                ApiData.Success view

                            ( Err error, Nothing ) ->
                                ApiData.Error error
                    )
                    |> Flow.seq syncStorageOrder
                    |> Flow.seq syncStorageList
            )


toggleStorageStepExpanded : Int -> Flow Model ()
toggleStorageStepExpanded stepId =
    Flow.over storageExpandedSteps
        (\expanded ->
            if Set.member stepId expanded then
                Set.remove stepId expanded

            else
                Set.insert stepId expanded
        )


storageRewarmKey : Model.StorageRevision -> String
storageRewarmKey revision =
    "rewarm:" ++ Model.storageRevisionKey revision


storageRewarmStepKey : Int -> String
storageRewarmStepKey stepId =
    "rewarm:" ++ Model.storageStepKey stepId


storageDeleteRequestKey : Model.StorageRevision -> String
storageDeleteRequestKey revision =
    storageDeleteTargetRequestKey revision.step revision.revision


storageDeleteTargetRequestKey : Int -> String -> String
storageDeleteTargetRequestKey stepId revision =
    "delete:" ++ String.fromInt stepId ++ "@" ++ revision


storageRevisionActionPending : Model -> Model.StorageRevision -> Bool
storageRevisionActionPending model revision =
    let
        pending =
            Model.getStorageMoving model
    in
    Set.member (Model.storageRevisionKey revision) pending
        || Set.member (storageRewarmKey revision) pending
        || Set.member (storageDeleteRequestKey revision) pending
        || Set.member (Model.storageStepKey revision.step) pending
        || Set.member (storageRewarmStepKey revision.step) pending


storageStepRevisionsPending : Model -> Int -> Bool
storageStepRevisionsPending model stepId =
    case ApiData.toMaybe (Model.getStorageView model) of
        Just view ->
            List.any (storageRevisionActionPending model) (List.filter (.step >> (==) stepId) view.revisions)

        Nothing ->
            False


storageMoveInFlight : Set String -> Bool
storageMoveInFlight pending =
    List.any
        (\key -> not (String.startsWith "rewarm:" key) && not (String.startsWith "delete:" key))
        (Set.toList pending)


storageRewarmInFlight : Set String -> Bool
storageRewarmInFlight pending =
    List.any (String.startsWith "rewarm:") (Set.toList pending)


storageDeleteInFlight : Set String -> Int
storageDeleteInFlight pending =
    Set.size (Set.filter (String.startsWith "delete:") pending)


storageViewWithoutRevision : Int -> String -> ApiData Model.StorageView -> ApiData Model.StorageView
storageViewWithoutRevision stepId revision =
    ApiData.map
        (\view ->
            let
                ( removed, remaining ) =
                    List.partition
                        (\candidate -> candidate.step == stepId && candidate.revision == revision)
                        view.revisions

                freedLocal =
                    List.sum (List.map (\item -> min item.local item.frees) removed)

                updatedCapacity =
                    Maybe.map
                        (\capacity ->
                            if capacity.kind == Model.CapacityQuota then
                                case capacity.usedBytes of
                                    Just used ->
                                        let
                                            nextUsed =
                                                max 0 (used - freedLocal)
                                        in
                                        { capacity
                                            | usedBytes = Just nextUsed
                                            , availableBytes = max 0 (capacity.totalBytes - nextUsed)
                                        }

                                    Nothing ->
                                        capacity

                            else
                                capacity
                        )
                        view.capacity
            in
            { view
                | revisions = remaining
                , local = max 0 (view.local - freedLocal)
                , cold = List.sum (List.map .cold remaining)
                , capacity = updatedCapacity
                , revisionCount = List.length remaining
            }
        )


storageDeleteRevision : Model.StorageRevision -> Flow Model ()
storageDeleteRevision revision =
    case revision.kind of
        Model.StorageUpload ->
            openStorageDeleteUpload revision

        Model.StorageDerived ->
            armStorageDelete revision

        Model.StorageDownload ->
            armStorageDelete revision


armStorageDelete : Model.StorageRevision -> Flow Model ()
armStorageDelete revision =
    let
        armedKey =
            Model.storageRevisionKey revision

        requestKey =
            storageDeleteRequestKey revision
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                if storageRevisionActionPending model revision then
                    Flow.over storageDeleteArmed (Set.remove armedKey)

                else if Set.member armedKey (Model.getStorageDeleteArmed model) then
                    Flow.over storageDeleteArmed (Set.remove armedKey)
                        |> Flow.seq (Flow.over storageMoving (Set.insert requestKey))
                        |> Flow.seq (Api.deleteStorageRevision revision.step revision.revision)
                        |> Flow.andThen
                            (\result ->
                                Flow.over storageMoving (Set.remove requestKey)
                                    |> Flow.seq
                                        (case result of
                                            Ok () ->
                                                Flow.over storageView
                                                    (storageViewWithoutRevision revision.step revision.revision)
                                                    |> Flow.seq syncStorageOrder
                                                    |> Flow.seq syncStorageList

                                            Err error ->
                                                addToast False (storageDeleteErrorMessage error)
                                        )
                            )

                else
                    Flow.over storageDeleteArmed (Set.insert armedKey)
            )


storageDeleteErrorMessage : Http.Error -> String
storageDeleteErrorMessage error =
    case error of
        Http.BadBody body ->
            body

        Http.BadStatus 409 ->
            "The output was not deleted. It may be running, in use, or changing between local and cold storage."

        Http.BadStatus 503 ->
            "Storage status is unavailable. Try again in a moment."

        _ ->
            Http.errorMessage error


storageRewarmRevision : Model.StorageRevision -> Flow Model ()
storageRewarmRevision revision =
    let
        key =
            storageRewarmKey revision
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                if storageRevisionActionPending model revision then
                    Flow.pure ()

                else
                    Flow.over storageMoving (Set.insert key)
                        |> Flow.seq (Api.onloadStorageRevision revision.step revision.revision)
                        |> Flow.andThen
                            (\result ->
                                Flow.over storageMoving (Set.remove key)
                                    |> Flow.seq
                                        (case result of
                                            Ok () ->
                                                Flow.pure ()

                                            Err error ->
                                                addToast False (storageRewarmErrorMessage error)
                                        )
                            )
            )


storageRewarmStepRevisions : Int -> Flow Model ()
storageRewarmStepRevisions stepId =
    let
        key =
            storageRewarmStepKey stepId
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                if Set.member key (Model.getStorageMoving model) || Set.member (Model.storageStepKey stepId) (Model.getStorageMoving model) || storageStepRevisionsPending model stepId then
                    Flow.pure ()

                else
                    Flow.over storageMoving (Set.insert key)
                        |> Flow.seq (Api.onloadStorageStep stepId)
                        |> Flow.andThen
                            (\result ->
                                Flow.over storageMoving (Set.remove key)
                                    |> Flow.seq
                                        (case result of
                                            Ok () ->
                                                Flow.pure ()

                                            Err error ->
                                                addToast False (storageRewarmErrorMessage error)
                                        )
                            )
            )


storageRewarmErrorMessage : Http.Error -> String
storageRewarmErrorMessage error =
    case error of
        Http.BadBody body ->
            body

        Http.BadStatus 409 ->
            "The revision cannot be rewarmed while the step or a step that reads it is running."

        Http.BadStatus 503 ->
            "Cold storage status is unavailable. Try again in a moment."

        _ ->
            Http.errorMessage error


openStorageDeleteUpload : Model.StorageRevision -> Flow Model ()
openStorageDeleteUpload revision =
    let
        target =
            { stepId = revision.step
            , name = revision.name
            , revision = revision.revision
            , frees = revision.frees
            , directory = Model.blankStorageDirectory
            }
    in
    Flow.setAll storageDeleteUpload (Just target)
        |> Flow.seq (openDialog storageUploadDeleteDialogId)
        |> Flow.seq (loadStorageDeleteDirectory target)


storageDeleteTargetCurrent : Int -> String -> Model -> Bool
storageDeleteTargetCurrent stepId revision model =
    case Model.getStorageDeleteUpload model of
        Just target ->
            target.stepId == stepId && target.revision == revision

        Nothing ->
            False


loadStorageDeleteDirectory : Model.StorageDeleteUpload -> Flow Model ()
loadStorageDeleteDirectory target =
    loadStorageDeleteChildren target.stepId target.revision []


loadStorageDeleteChildren : Int -> String -> List String -> Flow Model ()
loadStorageDeleteChildren stepId revision path =
    Flow.get
        |> Flow.andThen
            (\model ->
                if storageDeleteTargetCurrent stepId revision model then
                    Flow.setAll (storageDeleteChildrenAt path) (ApiData.Loading Nothing)
                        |> Flow.seq (fetchStorageDeleteChildren stepId revision path)

                else
                    Flow.pure ()
            )


fetchStorageDeleteChildren : Int -> String -> List String -> Flow Model ()
fetchStorageDeleteChildren stepId revision path =
    Api.fetchDirectoryContents ApiDecode.directoryItemGeneric stepId (Just revision) path
        |> Flow.andThen
            (\result ->
                Flow.get
                    |> Flow.andThen
                        (\model ->
                            if storageDeleteTargetCurrent stepId revision model then
                                Flow.setAll (storageDeleteChildrenAt path) (ApiData.fromResult result)
                                    |> Flow.seq
                                        (case result of
                                            Ok entries ->
                                                syncColdDirectoryEntries (storageDeleteColdFileTarget stepId revision) path entries

                                            Err error ->
                                                addToast False (Http.errorMessage error)
                                        )

                            else
                                Flow.pure ()
                        )
            )


closeStorageDeleteUpload : Flow Model ()
closeStorageDeleteUpload =
    Flow.setAll storageDeleteUpload Nothing
        |> Flow.seq (closeDialog storageUploadDeleteDialogId)


clearStorageDeleteUpload : Flow Model ()
clearStorageDeleteUpload =
    Flow.setAll storageDeleteUpload Nothing


confirmStorageDeleteUpload : Flow Model ()
confirmStorageDeleteUpload =
    Flow.get
        |> Flow.andThen
            (\model ->
                case Model.getStorageDeleteUpload model of
                    Nothing ->
                        Flow.pure ()

                    Just target ->
                        let
                            key =
                                storageDeleteTargetRequestKey target.stepId target.revision
                        in
                        if Set.member key (Model.getStorageMoving model) then
                            Flow.pure ()

                        else
                            Flow.over storageMoving (Set.insert key)
                                |> Flow.seq closeStorageDeleteUpload
                                |> Flow.seq (Api.deleteStorageRevision target.stepId target.revision)
                                |> Flow.andThen
                                    (\result ->
                                        Flow.over storageMoving (Set.remove key)
                                            |> Flow.seq
                                                (case result of
                                                    Ok () ->
                                                        Flow.over storageView
                                                            (storageViewWithoutRevision target.stepId target.revision)
                                                            |> Flow.seq syncStorageOrder
                                                            |> Flow.seq syncStorageList

                                                    Err error ->
                                                        addToast False (storageDeleteErrorMessage error)
                                                )
                                    )
            )


toggleStorageDeleteEntry : Maybe Bool -> List String -> Flow Model Bool
toggleStorageDeleteEntry mOpen path =
    Flow.forAll (storageDeleteUpload << just)
        (\target ->
            Flow.forAll (storageDeleteFolderExpandedAt path)
                (\wasExpanded ->
                    let
                        newlyExpanded =
                            Maybe.withDefault (not wasExpanded) mOpen
                    in
                    Flow.setAll (storageDeleteChildrenAt path) ApiData.NotAsked
                        |> Flow.seq (Flow.setAll (storageDeleteFolderExpandedAt path) newlyExpanded)
                        |> Flow.seq
                            (Flow.when newlyExpanded
                                (loadStorageDeleteChildren target.stepId target.revision path)
                            )
                        |> Flow.return newlyExpanded
                )
        )


rewarmStorageDeleteFile : List String -> Flow Model ()
rewarmStorageDeleteFile path =
    Flow.forAll (storageDeleteUpload << just)
        (\target ->
            rewarmColdFile (storageDeleteColdFileTarget target.stepId target.revision) path
        )


confirmOffload : Model.StorageRevision -> Flow Model ()
confirmOffload revision =
    let
        config =
            { id = "modal-confirm"
            , title = "Freeze revision"
            , subtitle = Just (revision.name ++ " · " ++ String.left 7 revision.revision)
            , bodyLines =
                [ "Moves " ++ Model.formatStorageSize revision.local ++ " of output files to cold storage to free space on this server."
                , "Files stay listed, but must be rewarmed before they can be opened or run."
                ]
            , confirmLabel = "Freeze"
            , isDanger = False
            , onConfirm = offloadStorageRevision revision
            }
    in
    Flow.modify (\(Model.Model m) -> Model.Model { m | modalConfirm = config })
        |> Flow.seq (openDialog "modal-confirm")


confirmStorageStepOffload : Int -> String -> Int -> Int -> Flow Model ()
confirmStorageStepOffload stepId name movableLocal localRevisionCount =
    let
        revisionCount =
            String.fromInt localRevisionCount

        revisionWord =
            if localRevisionCount == 1 then
                " revision"

            else
                " revisions"

        config =
            { id = "modal-confirm"
            , title = "Freeze step outputs"
            , subtitle = Just (name ++ " · #" ++ String.fromInt stepId)
            , bodyLines =
                [ "Moves "
                    ++ revisionCount
                    ++ revisionWord
                    ++ " ("
                    ++ Model.formatStorageSize movableLocal
                    ++ ") to cold storage to free space on this server."
                , "Files stay listed, but must be rewarmed before they can be opened or run."
                ]
            , confirmLabel = "Freeze"
            , isDanger = False
            , onConfirm = offloadStorageStepRevisions stepId
            }
    in
    Flow.modify (\(Model.Model m) -> Model.Model { m | modalConfirm = config })
        |> Flow.seq (openDialog "modal-confirm")


confirmStorageStepFreezeOld : Int -> String -> List Model.StorageRevision -> Flow Model ()
confirmStorageStepFreezeOld stepId name revisions =
    let
        totalLocal =
            List.sum (List.map .local revisions)

        count =
            List.length revisions

        revisionWord =
            if count == 1 then
                " old revision"

            else
                " old revisions"

        config =
            { id = "modal-confirm"
            , title = "Freeze old revisions"
            , subtitle = Just (name ++ " · #" ++ String.fromInt stepId)
            , bodyLines =
                [ "Moves "
                    ++ String.fromInt count
                    ++ revisionWord
                    ++ " ("
                    ++ Model.formatStorageSize totalLocal
                    ++ ") to cold storage, keeping the current revision local."
                , "Frozen files stay listed, but must be rewarmed before they can be opened or run."
                ]
            , confirmLabel = "Freeze old"
            , isDanger = False
            , onConfirm = freezeStorageRevisions stepId revisions
            }
    in
    Flow.modify (\(Model.Model m) -> Model.Model { m | modalConfirm = config })
        |> Flow.seq (openDialog "modal-confirm")


confirmStorageStepDeleteOld : Int -> String -> List Model.StorageRevision -> Flow Model ()
confirmStorageStepDeleteOld stepId name revisions =
    let
        minFrees =
            List.sum (List.map .frees revisions)

        count =
            List.length revisions

        revisionWord =
            if count == 1 then
                " old revision"

            else
                " old revisions"

        config =
            { id = "modal-confirm"
            , title = "Delete old revisions"
            , subtitle = Just (name ++ " · #" ++ String.fromInt stepId)
            , bodyLines =
                [ "Deletes "
                    ++ String.fromInt count
                    ++ revisionWord
                    ++ " (reclaims at least "
                    ++ Model.formatStorageSize minFrees
                    ++ ")."
                , "Current and uploaded revisions are kept. Deleted derived or downloaded outputs can be re-created if their inputs or sources still exist."
                ]
            , confirmLabel = "Delete old"
            , isDanger = True
            , onConfirm = deleteStorageRevisions stepId revisions
            }
    in
    Flow.modify (\(Model.Model m) -> Model.Model { m | modalConfirm = config })
        |> Flow.seq (openDialog "modal-confirm")


freezeStorageRevisions : Int -> List Model.StorageRevision -> Flow Model ()
freezeStorageRevisions stepId =
    runStorageRevisionBatch
        { pendingKey = Model.storageRevisionKey
        , send = Api.offloadStorageRevisions stepId
        , onApplied = always (Flow.pure ())
        , errorMessage = Http.errorMessage
        }


deleteStorageRevisions : Int -> List Model.StorageRevision -> Flow Model ()
deleteStorageRevisions stepId =
    runStorageRevisionBatch
        { pendingKey = storageDeleteRequestKey
        , send = Api.deleteStorageRevisions stepId
        , onApplied =
            \applied ->
                Flow.over storageView (\view -> List.foldl (storageViewWithoutRevision stepId) view applied)
                    |> Flow.seq syncStorageOrder
                    |> Flow.seq syncStorageList
        , errorMessage = storageDeleteErrorMessage
        }


runStorageRevisionBatch :
    { pendingKey : Model.StorageRevision -> String
    , send : List String -> Flow Model (Result Http.Error Model.StorageBatch)
    , onApplied : List String -> Flow Model ()
    , errorMessage : Http.Error -> String
    }
    -> List Model.StorageRevision
    -> Flow Model ()
runStorageRevisionBatch batch revisions =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    ready =
                        List.filter (not << storageRevisionActionPending model) revisions

                    keys =
                        Set.fromList (List.map batch.pendingKey ready)

                    toastRefusal refusal =
                        addToast False ("Revision " ++ String.left 7 refusal.revision ++ ": " ++ refusal.message)
                in
                Flow.when (not (List.isEmpty ready))
                    (Flow.over storageMoving (Set.union keys)
                        |> Flow.seq (batch.send (List.map .revision ready))
                        |> Flow.andThen
                            (\result ->
                                Flow.over storageMoving (\pending -> Set.diff pending keys)
                                    |> Flow.seq
                                        (case result of
                                            Ok outcome ->
                                                batch.onApplied outcome.applied
                                                    |> Flow.seq (Flow.traverse toastRefusal outcome.refused)
                                                    |> Flow.map (always ())

                                            Err error ->
                                                addToast False (batch.errorMessage error)
                                        )
                            )
                    )
            )


offloadStorageRevision : Model.StorageRevision -> Flow Model ()
offloadStorageRevision revision =
    let
        key =
            Model.storageRevisionKey revision
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                if storageRevisionActionPending model revision then
                    Flow.pure ()

                else
                    Flow.over storageMoving (Set.insert key)
                        |> Flow.seq (Api.offloadStorage revision.step revision.revision)
                        |> Flow.andThen
                            (\result ->
                                Flow.over storageMoving (Set.remove key)
                                    |> Flow.seq
                                        (case result of
                                            Ok () ->
                                                Flow.pure ()

                                            Err error ->
                                                addToast False (Http.errorMessage error)
                                        )
                            )
            )


offloadStorageStepRevisions : Int -> Flow Model ()
offloadStorageStepRevisions stepId =
    let
        key =
            Model.storageStepKey stepId
    in
    Flow.get
        |> Flow.andThen
            (\model ->
                if Set.member key (Model.getStorageMoving model) || storageStepRevisionsPending model stepId then
                    Flow.pure ()

                else
                    Flow.over storageMoving (Set.insert key)
                        |> Flow.seq (Api.offloadStorageStep stepId)
                        |> Flow.andThen
                            (\result ->
                                Flow.over storageMoving (Set.remove key)
                                    |> Flow.seq
                                        (case result of
                                            Ok () ->
                                                Flow.pure ()

                                            Err error ->
                                                addToast False (Http.errorMessage error)
                                        )
                            )
            )


setStatusBarScrollTop : Float -> Flow Model ()
setStatusBarScrollTop =
    Flow.setAll statusBarScrollTop


toggleStatusBarGroup : String -> Flow Model ()
toggleStatusBarGroup group =
    Flow.over statusBarCollapsed
        (\collapsed ->
            if Set.member group collapsed then
                Set.remove group collapsed

            else
                Set.insert group collapsed
        )


type alias StepLocation =
    { projectId : Int
    , step : StepRecord
    }


stepLocations : (Int -> Bool) -> Model.ProjectIndex -> Dict Int StepRecord -> Dict Int (List StepLocation)
stepLocations wanted index steps_ =
    Dict.foldl
        (\stepId step locations ->
            if wanted stepId then
                case Model.parentLinks StepChild stepId index of
                    [] ->
                        locations

                    links ->
                        Dict.insert stepId (List.map (\( projectId, _ ) -> { projectId = projectId, step = step }) links) locations

            else
                locations
        )
        Dict.empty
        steps_


stepOutputLocation : Maybe Int -> Dict Int (List StepLocation) -> Int -> Maybe StepLocation
stepOutputLocation openProjectId locations stepId =
    Dict.get stepId locations
        |> Maybe.andThen
            (\candidates ->
                openProjectId
                    |> Maybe.andThen (\open -> List.find (.projectId >> (==) open) candidates)
                    |> Maybe.orElse (List.head candidates)
            )


stepOutputRoute : List Int -> Int -> Route
stepOutputRoute projectPath_ stepId =
    Route.fromPage
        (Route.Project
            { projectPath = projectPath_
            , mHighlight = Just { id = stepId, target = Route.Output, path = [], range = Nothing }
            , mCommit = Nothing
            , mCompare = Nothing
            }
        )


projectPageRoute : List Int -> Route
projectPageRoute projectPath_ =
    Route.fromPage (Route.projectPage projectPath_ Nothing)


openStep : Int -> Flow Model ()
openStep stepId =
    openStepAt stepId Nothing


openStepAt : Int -> Maybe String -> Flow Model ()
openStepAt stepId mCommit_ =
    Flow.get
        |> Flow.andThen
            (\model ->
                case try loadedProjects model of
                    Just _ ->
                        stepOutputLocation (try currentProjectId model) (stepLocations ((==) stepId) (Model.getProjectIndex model) (Model.getSteps model)) stepId
                            |> Maybe.unwrap (Flow.pure ())
                                (\location ->
                                    let
                                        targetRoute =
                                            case (stepOutputRoute (canonicalPathTo model location.projectId) stepId).page of
                                                Route.Project params ->
                                                    Route.fromPage (Route.Project { params | mCommit = mCommit_ })

                                                other ->
                                                    Route.fromPage other
                                    in
                                    Flow.setAll statusBarOpen False
                                        |> Flow.seq (goToRoute targetRoute)
                                )

                    Nothing ->
                        Flow.pure ()
            )


storageListElementId : String
storageListElementId =
    "storage-panel-list"


storageColumnsHeaderId : String
storageColumnsHeaderId =
    "storage-panel-columns"


storageRowElementId : String -> String
storageRowElementId key =
    "storage-row-" ++ key


adjustStorageListScroll : Float -> Flow Model (Maybe Float)
adjustStorageListScroll delta =
    callJs "adjustStorageScrollTop"
        (\_ ->
            Encode.object
                [ ( "id", Encode.string storageListElementId )
                , ( "delta", Encode.float delta )
                ]
        )
        (Decode.nullable Decode.float)
        ()


toggleStoragePanelAndList : Flow Model ()
toggleStoragePanelAndList =
    toggleStoragePanel
        |> Flow.seq
            (Flow.get
                |> Flow.andThen
                    (\model ->
                        if Model.getStorageOpen model then
                            Flow.over storageList (\state -> { state | scrollTop = 0, focusedRow = Nothing })
                                |> Flow.seq syncStorageList

                        else
                            Flow.over storageList (\state -> { state | focusedRow = Nothing })
                    )
            )


setStorageScroll : Float -> Float -> Float -> Flow Model ()
setStorageScroll scrollTop viewportHeight width =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    state =
                        Model.getStorageList model

                    nextScrollTop =
                        max 0 scrollTop

                    nextViewportHeight =
                        if viewportHeight > 0 then
                            max 1 (viewportHeight - state.headerHeight)

                        else
                            state.viewportHeight

                    scrollChanged =
                        abs (nextScrollTop - state.scrollTop) > Model.storageRowOverscan / 2

                    viewportChanged =
                        abs (nextViewportHeight - state.viewportHeight) > 0.5

                    widthChanged =
                        width > 0 && state.width > 0 && abs (width - state.width) > 0.5
                in
                if not scrollChanged && not viewportChanged && not widthChanged then
                    Flow.pure ()

                else
                    Flow.over storageList
                        (\current ->
                            { current
                                | scrollTop = nextScrollTop
                                , viewportHeight = nextViewportHeight
                                , width =
                                    if width > 0 then
                                        width

                                    else
                                        current.width
                                , generation =
                                    if widthChanged then
                                        current.generation + 1

                                    else
                                        current.generation
                            }
                        )
                        |> Flow.seq measureStorageWindow
            )


syncStorageList : Flow Model ()
syncStorageList =
    Flow.get
        |> Flow.andThen
            (\model ->
                if not (Model.getStorageOpen model) then
                    Flow.pure ()

                else
                    let
                        headerHeight =
                            (Model.getStorageList model).headerHeight
                    in
                    if headerHeight <= 0 then
                        Flow.attemptTaskWith
                            (\result ->
                                case result of
                                    Ok ( viewport, columns ) ->
                                        applyStorageListViewport viewport columns.element.height

                                    Err _ ->
                                        Flow.over storageList (\state -> { state | scrollTop = 0 })
                                            |> Flow.seq measureStorageWindow
                            )
                            (Task.map2 Tuple.pair (Dom.getViewportOf storageListElementId) (Dom.getElement storageColumnsHeaderId))

                    else
                        Flow.attemptTaskWith
                            (\result ->
                                case result of
                                    Ok viewport ->
                                        applyStorageListViewport viewport headerHeight

                                    Err _ ->
                                        Flow.over storageList (\state -> { state | scrollTop = 0 })
                                            |> Flow.seq measureStorageWindow
                            )
                            (Dom.getViewportOf storageListElementId)
            )


applyStorageListViewport : Dom.Viewport -> Float -> Flow Model ()
applyStorageListViewport viewport headerHeight =
    Flow.over storageList
        (\state ->
            { state
                | scrollTop = max 0 viewport.viewport.y
                , headerHeight = headerHeight
                , viewportHeight =
                    if viewport.viewport.height > 0 then
                        max 1 (viewport.viewport.height - headerHeight)

                    else
                        state.viewportHeight
                , width = viewport.viewport.width
                , generation = state.generation + 1
            }
        )
        |> Flow.seq measureStorageWindow


measureStorageWindow : Flow Model ()
measureStorageWindow =
    Flow.get
        |> Flow.andThen
            (\model ->
                if not (Model.getStorageOpen model) then
                    Flow.pure ()

                else
                    let
                        state =
                            Model.getStorageList model

                        rows =
                            Model.storageRows model

                        rendered =
                            (Model.storageRowWindow state rows).rendered

                        validKeys =
                            Set.fromList (List.map Model.storageRowKey rows)

                        prunedHeights =
                            Dict.filter (\key _ -> Set.member key validKeys) state.heights

                        staleKeys =
                            rendered
                                |> List.filter
                                    (\view ->
                                        case Dict.get (Model.storageRowKey view.row) prunedHeights of
                                            Just metrics ->
                                                metrics.generation /= state.generation

                                            Nothing ->
                                                True
                                    )
                                |> List.map (\view -> Model.storageRowKey view.row)
                    in
                    if List.isEmpty staleKeys then
                        if prunedHeights /= state.heights then
                            Flow.over storageList (\current -> { current | heights = prunedHeights })

                        else
                            Flow.pure ()

                    else
                        let
                            measuredGeneration =
                                state.generation

                            measurementCodec =
                                Flow.Codec
                                    (\entry ->
                                        case entry of
                                            Just ( key, height ) ->
                                                Encode.object
                                                    [ ( "key", Encode.string key )
                                                    , ( "height", Encode.float height )
                                                    ]

                                            Nothing ->
                                                Encode.null
                                    )
                                    (Decode.nullable
                                        (Decode.map2 Tuple.pair
                                            (Decode.field "key" Decode.string)
                                            (Decode.field "height" Decode.float)
                                        )
                                    )
                        in
                        Flow.batch staleKeys
                            |> Flow.andThen
                                (\key ->
                                    Flow.attemptTaskWith
                                        (\result ->
                                            case result of
                                                Ok element ->
                                                    Flow.pure (Just ( key, element.element.height ))

                                                Err _ ->
                                                    Flow.pure Nothing
                                        )
                                        (Dom.getElement (storageRowElementId key))
                                )
                            |> Flow.gather measurementCodec
                            |> Flow.andThen
                                (\entries ->
                                    Flow.get
                                        |> Flow.andThen
                                            (\currentModel ->
                                                let
                                                    currentState =
                                                        Model.getStorageList currentModel
                                                in
                                                if currentState.generation /= measuredGeneration then
                                                    Flow.pure ()

                                                else
                                                    let
                                                        updatedHeights =
                                                            List.foldl
                                                                (\entry heights ->
                                                                    case entry of
                                                                        Just ( key, height ) ->
                                                                            Dict.insert key { height = height, generation = measuredGeneration } heights

                                                                        Nothing ->
                                                                            heights
                                                                )
                                                                (Dict.filter (\key _ -> Set.member key validKeys) currentState.heights)
                                                                entries
                                                    in
                                                    Flow.over storageList
                                                        (\current ->
                                                            { current | heights = updatedHeights }
                                                        )
                                                        |> Flow.seq
                                                            (Flow.attemptTaskWith
                                                                (\viewportResult ->
                                                                    case viewportResult of
                                                                        Ok viewport ->
                                                                            let
                                                                                scrollDelta =
                                                                                    Model.storageScrollDeltaAfterHeights
                                                                                        { currentState | scrollTop = viewport.viewport.y }
                                                                                        rows
                                                                                        updatedHeights
                                                                            in
                                                                            if abs scrollDelta > 0.5 then
                                                                                adjustStorageListScroll scrollDelta
                                                                                    |> Flow.andThen
                                                                                        (\maybeScrollTop ->
                                                                                            case maybeScrollTop of
                                                                                                Just scrollTop ->
                                                                                                    Flow.over storageList
                                                                                                        (\current ->
                                                                                                            { current | scrollTop = scrollTop }
                                                                                                        )

                                                                                                Nothing ->
                                                                                                    Flow.pure ()
                                                                                        )

                                                                            else
                                                                                Flow.pure ()

                                                                        Err _ ->
                                                                            Flow.pure ()
                                                                )
                                                                (Dom.getViewportOf storageListElementId)
                                                            )
                                            )
                                )
            )


setStorageRowFocused : String -> Flow Model ()
setStorageRowFocused key =
    Flow.over storageList
        (\state ->
            if state.focusedRow == Just key then
                state

            else
                { state | focusedRow = Just key }
        )


clearStorageRowFocused : String -> Flow Model ()
clearStorageRowFocused key =
    Flow.over storageList
        (\state ->
            if state.focusedRow == Just key then
                { state | focusedRow = Nothing }

            else
                state
        )


stepHistoryPopoverId : String
stepHistoryPopoverId =
    "step-history-popover"


stepHistoryTriggerId : String -> Int -> String
stepHistoryTriggerId context stepId =
    "step-history-trigger-" ++ context ++ "-" ++ String.fromInt stepId


withStepHistory : (Model -> Model.StepHistoryState -> Flow Model ()) -> Flow Model ()
withStepHistory action =
    Flow.get
        |> Flow.andThen (\model -> Maybe.unwrap (Flow.pure ()) (action model) (Model.getStepHistory model))


updateStepHistory : Int -> (Model.StepHistoryState -> Model.StepHistoryState) -> Flow Model ()
updateStepHistory request change =
    Flow.over stepHistory <|
        Maybe.map <|
            \state ->
                if state.request == request then
                    change state

                else
                    state


stepHistoryCanRestore : Model -> Model.StepHistoryState -> Model.StepHistoryRevision -> Bool
stepHistoryCanRestore model state revision =
    case ( (Model.getRoute model).page, Dict.get state.stepId (Model.getSteps model) ) of
        ( Route.Project params, Just step ) ->
            params.mCommit == Nothing
                && step.review == Nothing
                && not revision.current
                && not (Model.stepHistoryDeleted revision)

        _ ->
            False


stepHistoryActionPending : Model.StepHistoryState -> Bool
stepHistoryActionPending state =
    Maybe.unwrap False .pending state.action


{-| Opens the history popover anchored to the trigger with id `source`, or
closes it when that trigger opened the popover that is showing.
-}
openStepHistory : String -> Int -> String -> Flow Model ()
openStepHistory source stepId name =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    request =
                        Model.getStepHistoryRequest model + 1

                    viewedCommit =
                        Route.viewedCommit (Model.getRoute model).page

                    stepName =
                        if String.isEmpty name then
                            "Step #" ++ String.fromInt stepId

                        else
                            name

                    state =
                        { stepId = stepId
                        , stepName = stepName
                        , source = source
                        , viewedCommit = viewedCommit
                        , request = request
                        , data = ApiData.Loading Nothing
                        , compare = Nothing
                        , restoreConfirm = Nothing
                        , action = Nothing
                        }
                in
                if Maybe.map .source (Model.getStepHistory model) == Just source then
                    closeStepHistory

                else
                    Flow.setAll stepHistoryRequest request
                        |> Flow.seq (Flow.setAll stepHistory (Just state))
                        |> Flow.seq (showPopover stepHistoryPopoverId source)
                        |> Flow.seq (fetchStepHistory request stepId viewedCommit)
            )


{-| The popover closed itself (light dismiss or Escape). -}
stepHistoryToggled : String -> Flow Model ()
stepHistoryToggled newState =
    Flow.when (newState == "closed") (Flow.setAll stepHistory Nothing)


refreshStepHistory : Flow Model ()
refreshStepHistory =
    withStepHistory <|
        \model state ->
            if stepHistoryActionPending state then
                Flow.pure ()

            else
                let
                    request =
                        Model.getStepHistoryRequest model + 1

                    refreshed =
                        { state
                            | data = ApiData.toLoading state.data
                            , request = request
                            , compare = Nothing
                            , restoreConfirm = Nothing
                            , action = Nothing
                        }
                in
                Flow.setAll stepHistoryRequest request
                    |> Flow.seq (Flow.setAll stepHistory (Just refreshed))
                    |> Flow.seq (fetchStepHistory request state.stepId state.viewedCommit)


fetchStepHistory : Int -> Int -> Maybe String -> Flow Model ()
fetchStepHistory request stepId viewedCommit =
    Api.fetchStepHistory stepId viewedCommit
        |> Flow.andThen
            (\result -> updateStepHistory request (\state -> { state | data = ApiData.fromResult result }))


closeStepHistory : Flow Model ()
closeStepHistory =
    Flow.setAll stepHistory Nothing
        |> Flow.seq (hidePopover stepHistoryPopoverId)


toggleStepHistoryCompare : String -> Flow Model ()
toggleStepHistoryCompare commit =
    withStepHistory <|
        \model state ->
            if Maybe.map .commit state.compare == Just commit then
                updateStepHistory state.request (\s -> { s | compare = Nothing })

            else
                loadHistoryDiff model state commit


loadHistoryDiff : Model -> Model.StepHistoryState -> String -> Flow Model ()
loadHistoryDiff model state commit =
    case state.data of
        ApiData.Success history_ ->
            let
                request =
                    Model.getStepHistoryRequest model + 1

                pending =
                    { request = request, commit = commit, diff = ApiData.Loading Nothing }

                finish result current =
                    if Maybe.map .request current.compare == Just request then
                        { current | compare = Just { pending | diff = ApiData.fromResult result } }

                    else
                        current
            in
            Flow.setAll stepHistoryRequest request
                |> Flow.seq (updateStepHistory state.request (\s -> { s | compare = Just pending }))
                |> Flow.seq (Api.fetchStepHistoryDiff state.stepId commit history_.head)
                |> Flow.andThen (finish >> updateStepHistory state.request)

        _ ->
            Flow.pure ()


requestStepHistoryRestore : Maybe String -> Flow Model ()
requestStepHistoryRestore selected =
    withStepHistory <|
        \_ state ->
            if stepHistoryActionPending state then
                Flow.pure ()

            else
                updateStepHistory state.request (\s -> { s | restoreConfirm = selected, action = Nothing })


performHistoryAction : Model.StepHistoryActionKind -> String -> Flow Model ()
performHistoryAction kind commit =
    withStepHistory <|
        \model state ->
            case state.data of
                ApiData.Success history_ ->
                    let
                        allowed revision =
                            case kind of
                                Model.StepHistoryRestore ->
                                    state.restoreConfirm == Just commit && stepHistoryCanRestore model state revision

                                Model.StepHistoryRewarm ->
                                    Model.stepHistoryRewarmable revision

                                Model.StepHistoryRun ->
                                    revision.kind /= Just Model.StorageUpload

                                Model.StepHistoryView ->
                                    True

                        valid revision =
                            revision.commit == commit && not (Model.stepHistoryDeleted revision) && allowed revision

                        action =
                            { commit = commit, kind = kind, pending = True, error = Nothing }

                        start current =
                            { current
                                | action = Just action
                                , restoreConfirm =
                                    if kind == Model.StepHistoryRestore then
                                        Just commit

                                    else
                                        Nothing
                            }
                    in
                    if stepHistoryActionPending state || not (List.any valid history_.revisions) then
                        Flow.pure ()

                    else
                        updateStepHistory state.request start
                            |> Flow.seq (runHistoryAction state.stepId history_.head action)
                            |> Flow.andThen (finishHistoryAction state action)

                _ ->
                    Flow.pure ()


runHistoryAction : Int -> String -> Model.StepHistoryActionState -> Flow Model (Result Http.Error (Maybe Route))
runHistoryAction stepId base action =
    let
        submit =
            Flow.map (Result.map (always Nothing))
    in
    case action.kind of
        Model.StepHistoryRun ->
            submit (Api.runStep stepId (Just action.commit))

        Model.StepHistoryRewarm ->
            submit (Api.onloadStorageRevision stepId action.commit)

        Model.StepHistoryRestore ->
            submit (Api.restoreStepHistory stepId action.commit base)

        Model.StepHistoryView ->
            historyRoute stepId action.commit |> Flow.map (Result.map Just)


historyRoute : Int -> String -> Flow Model (Result Http.Error Route)
historyRoute stepId commit =
    let
        routeAt path =
            Route.fromPage <|
                Route.Project
                    { projectPath = path
                    , mHighlight = Just { id = stepId, target = Route.Output, path = [], range = Nothing }
                    , mCommit = Just commit
                    , mCompare = Nothing
                    }

        loaded model =
            let
                openPath =
                    try currentProjectPath model

                index =
                    Model.getProjectIndex model
            in
            stepOutputLocation (Maybe.map Route.pathProjectId openPath) (stepLocations ((==) stepId) index (Model.getSteps model)) stepId
                |> Maybe.map (\location -> routeAt (Model.canonicalProjectPath (Maybe.withDefault [] openPath) index location.projectId))

        resolve projects_ =
            let
                index =
                    Model.indexProjects (Dict.map (\_ decoded -> decoded.record) projects_)
            in
            case List.filterMap (\( parent, _ ) -> Dict.get parent index.pathsFromRoot) (Model.parentLinks StepChild stepId index) of
                path :: _ ->
                    Ok (routeAt path)

                [] ->
                    Err (Http.BadBody "This step has no reachable folder at this revision.")

        fetched =
            Api.fetchStepConfig (Just commit)
                |> Flow.andThen
                    (\result ->
                        case result of
                            Err error ->
                                Flow.pure (Err error)

                            Ok config ->
                                Api.fetchProjects (Just commit) config
                                    |> Flow.map (Result.andThen resolve)
                    )
    in
    Flow.get
        |> Flow.andThen (\model -> Maybe.unwrap fetched (Flow.pure << Ok) (loaded model))


finishHistoryAction : Model.StepHistoryState -> Model.StepHistoryActionState -> Result Http.Error (Maybe Route) -> Flow Model ()
finishHistoryAction state action result =
    Flow.get
        |> Flow.andThen
            (\model ->
                let
                    active =
                        Maybe.map .request (Model.getStepHistory model) == Just state.request

                    fail message =
                        if active then
                            updateStepHistory state.request (\s -> { s | action = Just { action | pending = False, error = Just message } })

                        else
                            addToast False message

                    succeed message =
                        updateStepHistory state.request (\s -> { s | action = Nothing })
                            |> Flow.seq (addToast True message)

                    label =
                        "step #" ++ String.fromInt state.stepId ++ " at " ++ String.left 7 action.commit
                in
                case result of
                    Err error ->
                        if not active && action.kind == Model.StepHistoryView then
                            Flow.pure ()

                        else
                            fail (Http.errorMessage error)

                    Ok (Just target) ->
                        if active then
                            closeStepHistory
                                |> Flow.seq closeStoragePanel
                                |> Flow.seq (Flow.setAll statusBarOpen False)
                                |> Flow.seq (goToRoute target)

                        else
                            Flow.pure ()

                    Ok Nothing ->
                        case action.kind of
                            Model.StepHistoryRestore ->
                                (if active then
                                    updateStepHistory state.request (\s -> { s | action = Nothing })
                                        |> Flow.seq refreshStepHistory

                                 else
                                    Flow.pure ()
                                )
                                    |> Flow.seq (Flow.async reloadWorkspaceData)
                                    |> Flow.seq (addToast True ("Restored settings and source files of " ++ label ++ "."))

                            Model.StepHistoryRewarm ->
                                succeed ("Rewarm requested for " ++ label ++ ". Refresh to check availability.")

                            _ ->
                                succeed ("Run requested for " ++ label ++ ".")
            )
