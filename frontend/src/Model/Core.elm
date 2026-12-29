module Model.Core exposing (..)

import Api.AgentPaths as AgentPaths
import Api.ApiData as ApiData exposing (ApiData(..))
import Array
import ConfigForm
import Browser.Navigation
import Components.Select exposing (Item, Ranked, SelectState, initSelectState)
import Csv.Parser
import Debounce exposing (Debounce)
import Dict exposing (Dict)
import Extra.Filesize as Filesize
import Flow exposing (Flow)
import Fuzzy
import Grid
import Json.Decode as Decode exposing (Value)
import List.Extra as List
import Maybe.Extra as Maybe
import Model.Shadow exposing (Presets, StepArgValue, StepConfig, stepArgStepIds)
import Route exposing (Route)
import Set exposing (Set)
import String.Extra
import Time
import Toast exposing (Toast)


type Status
    = StatusNotStarted
    | StatusRunning
    | StatusSuccess
    | StatusFailure (Maybe String)
    | StatusInputsCold (Maybe String)
    | StatusBuiltNotCertified
    | StatusCertificationFailed (Maybe String)


hasBuiltOutput : Status -> Bool
hasBuiltOutput status =
    case status of
        StatusNotStarted ->
            False

        StatusRunning ->
            False

        StatusSuccess ->
            True

        StatusFailure _ ->
            False

        StatusInputsCold _ ->
            False

        StatusBuiltNotCertified ->
            True

        StatusCertificationFailed _ ->
            True


isRunnable : Status -> Bool
isRunnable status =
    case status of
        StatusNotStarted ->
            True

        StatusRunning ->
            False

        StatusSuccess ->
            False

        StatusFailure _ ->
            True

        StatusInputsCold _ ->
            True

        StatusBuiltNotCertified ->
            True

        StatusCertificationFailed _ ->
            True


type alias RollupStatuses =
    { notStarted : Int
    , running : Int
    , success : Int
    , failure : Int
    , inputsCold : Int
    , builtNotCertified : Int
    , certificationFailed : Int
    }


type alias RollupChild =
    { id : Int
    , steps : Int
    , statuses : RollupStatuses
    }


type alias ProjectRollup =
    { projectId : Int
    , children : List RollupChild
    }


rollupChildById : ProjectRollup -> Int -> Maybe RollupChild
rollupChildById rollup childId =
    List.find (\child -> child.id == childId) rollup.children


rollupStatusEntries : RollupStatuses -> List ( Status, Int )
rollupStatusEntries counts =
    [ ( StatusRunning, counts.running )
    , ( StatusFailure Nothing, counts.failure )
    , ( StatusInputsCold Nothing, counts.inputsCold )
    , ( StatusCertificationFailed Nothing, counts.certificationFailed )
    , ( StatusBuiltNotCertified, counts.builtNotCertified )
    , ( StatusNotStarted, counts.notStarted )
    , ( StatusSuccess, counts.success )
    ]


statusAttentionRank : Status -> Int
statusAttentionRank status =
    case status of
        StatusRunning ->
            0

        StatusSuccess ->
            1

        StatusBuiltNotCertified ->
            2

        StatusNotStarted ->
            3

        _ ->
            4


rollupStatusRank : RollupStatuses -> Int
rollupStatusRank counts =
    rollupStatusEntries counts
        |> List.filter (\( _, count ) -> count > 0)
        |> List.map (Tuple.first >> statusAttentionRank)
        |> List.minimum
        |> Maybe.withDefault 5


type ClusterStatus
    = ClusterAvailable
    | ClusterDegraded
    | ClusterUnavailable
    | ClusterUnknown


type StepPhase
    = PhasePreparing
    | PhaseQueued
    | PhaseRunning
    | PhaseSaving


type alias StepActivity =
    { stepId : Int
    , phase : StepPhase
    , since : Time.Posix
    , reason : Maybe String
    , commits : List String
    }


type alias ClusterSnapshot =
    { status : ClusterStatus
    , detail : Maybe String
    , activeSteps : List StepActivity
    }


type AddMode
    = AddNew
    | LinkExisting


type TemplateSource
    = FromPreset String
    | CustomTemplates (List String)


type alias BaseRecord a =
    { a
        | id : Maybe Int
        , clientId : Maybe Int
        , name : String
        , isUpdating : Bool
        , lastModifiedAt : Maybe Time.Posix
        , createdAt : Maybe Time.Posix
    }


type alias StepRunState =
    { commit : String
    , certificate : Maybe String
    , status : ApiData Status
    , outputsCommit : String
    , directoryView : DirectoryFolder
    }


type Availability
    = Local
    | Cold
    | Rewarming (Maybe ( Int, Int ))
    | RewarmFailed String


type alias ColdStatus =
    { files : List ColdFile
    }


type alias ColdFile =
    { path : List String
    , state : ColdFileState
    }


type ColdFileState
    = Offloaded
    | Offloading Int Int
    | Onloading Int Int
    | OnloadFailed String


type alias StorageCapacity =
    { kind : StorageCapacityKind
    , label : String
    , totalBytes : Int
    , usedBytes : Maybe Int
    , availableBytes : Int
    }


type StorageCapacityKind
    = CapacityFilesystem
    | CapacityQuota


type alias StorageView =
    { coldConfigured : Bool
    , local : Int
    , cold : Int
    , capacity : Maybe StorageCapacity
    , coldCapacity : Maybe StorageCapacity
    , scanning : Bool
    , scanned : Int
    , history : Int
    , revisionCount : Int
    , revisions : List StorageRevision
    , error : Maybe String
    , updatedAt : Time.Posix
    }


type alias StoragePatch =
    { coldConfigured : Bool
    , local : Int
    , cold : Int
    , capacity : Maybe StorageCapacity
    , coldCapacity : Maybe StorageCapacity
    , scanning : Bool
    , scanned : Int
    , history : Int
    , revisionCount : Int
    , error : Maybe String
    , updatedAt : Time.Posix
    , length : Int
    , changed : List ( Int, StorageRevision )
    }


type StorageBlocker
    = StorageBlockerStep Int String String
    | StorageBlockerError String


type alias StorageRevision =
    { step : Int
    , name : String
    , currentName : Maybe String
    , current : Bool
    , revision : String
    , kind : StorageKind
    , committedAt : Time.Posix
    , local : Int
    , cold : Int
    , frees : Int
    , state : StorageState
    , done : Int
    , total : Int
    , error : Maybe String
    , blocked : Maybe StorageBlocker
    }


type alias StorageBatch =
    { applied : List String
    , refused : List StorageRefusal
    }


type alias StorageRefusal =
    { revision : String
    , message : String
    }


type StorageKind
    = StorageDerived
    | StorageDownload
    | StorageUpload


type StorageState
    = StorageLocal
    | StorageOffloading
    | StorageOnloading
    | StorageFailed
    | StorageCold
    | StorageUnknown


type StorageSort
    = SortStorageSize
    | SortStorageLocal
    | SortStorageCold
    | SortStorageFrees
    | SortStorageNewest
    | SortStorageRevisions


type StorageFilter
    = FilterStorageAll
    | FilterStorageFreezing
    | FilterStorageRewarming
    | FilterStorageInUse
    | FilterStorageIssues


type alias StorageGroup =
    { stepId : Int
    , name : String
    , removed : Bool
    , local : Int
    , cold : Int
    , maxFrees : Int
    , newestCommittedAt : Int
    , totalRevisionCount : Int
    , revisionCount : Int
    , localRevisionCount : Int
    , coldRevisionCount : Int
    , inUseCount : Int
    , issueCount : Int
    , movableLocal : Int
    , blocked : Maybe StorageBlocker
    , revisions : List StorageRevision
    }


type alias StorageOrder =
    { stepIds : List Int
    , sort : StorageSort
    , query : String
    , filter : StorageFilter
    , visibleSteps : Set Int
    }


defaultStorageOrder : StorageOrder
defaultStorageOrder =
    { stepIds = []
    , sort = SortStorageSize
    , query = ""
    , filter = FilterStorageAll
    , visibleSteps = Set.empty
    }


storageRevisionMovable : StorageRevision -> Bool
storageRevisionMovable revision =
    revision.state == StorageLocal


summarizeStorageGroups : StorageView -> List StorageGroup
summarizeStorageGroups snapshot =
    let
        revisionsByStep =
            List.foldr
                (\revision accumulated ->
                    Dict.update revision.step
                        (\current ->
                            Just (revision :: Maybe.withDefault [] current)
                        )
                        accumulated
                )
                Dict.empty
                snapshot.revisions
    in
    Dict.toList revisionsByStep
        |> List.map (\( stepId, revisions ) -> summarizeStorageGroup stepId (List.length revisions) revisions)


filterStorageGroups : String -> StorageFilter -> List StorageGroup -> List StorageGroup
filterStorageGroups rawQuery filterMode groups =
    let
        tokens =
            String.words (String.toLower (String.trim rawQuery))
    in
    List.filterMap (filterStorageGroup tokens filterMode) groups


filterStorageGroup : List String -> StorageFilter -> StorageGroup -> Maybe StorageGroup
filterStorageGroup tokens filterMode group =
    let
        stepMatchesTokens =
            List.all
                (\token ->
                    String.contains token (String.toLower group.name)
                        || String.contains token ("#" ++ String.fromInt group.stepId)
                )
                tokens

        matchesRevision revision =
            let
                stateMatches =
                    case filterMode of
                        FilterStorageAll ->
                            True

                        FilterStorageFreezing ->
                            revision.state == StorageOffloading

                        FilterStorageRewarming ->
                            revision.state == StorageOnloading

                        FilterStorageInUse ->
                            storageRevisionInUse revision

                        FilterStorageIssues ->
                            storageRevisionHasIssue revision

                queryMatches =
                    stepMatchesTokens
                        || List.all
                            (\token ->
                                String.contains token (String.toLower revision.name)
                                    || String.contains token (String.toLower revision.revision)
                                    || String.contains token (String.toLower group.name)
                                    || String.contains token ("#" ++ String.fromInt group.stepId)
                            )
                            tokens
            in
            stateMatches && queryMatches

        filteredRevisions =
            List.filter matchesRevision group.revisions
    in
    if List.isEmpty filteredRevisions then
        Nothing

    else if List.length filteredRevisions == List.length group.revisions then
        Just group

    else
        Just (rebuildStorageGroup group filteredRevisions)


rebuildStorageGroup : StorageGroup -> List StorageRevision -> StorageGroup
rebuildStorageGroup original revisions =
    let
        movableRevisions =
            List.filter storageRevisionMovable revisions
    in
    { original
        | local = List.sum (List.map .local revisions)
        , cold = List.sum (List.map .cold revisions)
        , maxFrees = List.maximum (List.map .frees revisions) |> Maybe.withDefault 0
        , newestCommittedAt = List.maximum (List.map (.committedAt >> Time.posixToMillis) revisions) |> Maybe.withDefault 0
        , revisionCount = List.length revisions
        , localRevisionCount = List.length movableRevisions
        , coldRevisionCount = List.length (List.filter (\revision -> revision.state == StorageCold) revisions)
        , inUseCount = List.length (List.filter storageRevisionInUse revisions)
        , issueCount = List.length (List.filter storageRevisionHasIssue revisions)
        , movableLocal = List.sum (List.map .local movableRevisions)
        , blocked = List.filterMap .blocked revisions |> List.head
        , revisions = revisions
    }


summarizeStorageGroup : Int -> Int -> List StorageRevision -> StorageGroup
summarizeStorageGroup stepId totalCount rawRevisions =
    let
        revisions =
            List.sortWith compareStorageRevisions rawRevisions

        name =
            case List.filterMap .currentName revisions |> List.find (\current -> not (String.isEmpty (String.trim current))) of
                Just current ->
                    current

                Nothing ->
                    case List.head revisions of
                        Just newest ->
                            if String.isEmpty (String.trim newest.name) then
                                "Step " ++ String.fromInt stepId

                            else
                                newest.name

                        Nothing ->
                            "Step " ++ String.fromInt stepId

        movableRevisions =
            List.filter storageRevisionMovable revisions
    in
    { stepId = stepId
    , name = name
    , removed = False
    , local = List.sum (List.map .local revisions)
    , cold = List.sum (List.map .cold revisions)
    , maxFrees = List.maximum (List.map .frees revisions) |> Maybe.withDefault 0
    , newestCommittedAt = List.maximum (List.map (.committedAt >> Time.posixToMillis) revisions) |> Maybe.withDefault 0
    , totalRevisionCount = totalCount
    , revisionCount = List.length revisions
    , localRevisionCount = List.length movableRevisions
    , coldRevisionCount = List.length (List.filter (\revision -> revision.state == StorageCold) revisions)
    , inUseCount = List.length (List.filter storageRevisionInUse revisions)
    , issueCount = List.length (List.filter storageRevisionHasIssue revisions)
    , movableLocal = List.sum (List.map .local movableRevisions)
    , blocked = List.filterMap .blocked revisions |> List.head
    , revisions = revisions
    }


compareStorageRevisions : StorageRevision -> StorageRevision -> Order
compareStorageRevisions first second =
    case compare (Time.posixToMillis second.committedAt) (Time.posixToMillis first.committedAt) of
        EQ ->
            case compare (max second.local second.cold) (max first.local first.cold) of
                EQ ->
                    compare first.revision second.revision

                order ->
                    order

        order ->
            order


sortStorageGroups : StorageSort -> List StorageGroup -> List StorageGroup
sortStorageGroups sortMode groups =
    List.sortWith (compareStorageGroups sortMode) groups


orderStorageGroups : StorageSort -> List Int -> List StorageGroup -> List StorageGroup
orderStorageGroups sortMode stepIds groups =
    let
        byId =
            Dict.fromList (List.map (\group -> ( group.stepId, group )) groups)

        addStored stepId ( seenIds, ordered ) =
            case Dict.get stepId byId of
                Just group ->
                    if Set.member stepId seenIds then
                        ( seenIds, ordered )

                    else
                        ( Set.insert stepId seenIds, group :: ordered )

                Nothing ->
                    ( seenIds, ordered )

        ( storedIds, reversed ) =
            List.foldl addStored ( Set.empty, [] ) stepIds

        remaining =
            groups
                |> List.filter (\group -> not (Set.member group.stepId storedIds))
                |> sortStorageGroups sortMode
    in
    List.reverse reversed ++ remaining


compareStorageGroups : StorageSort -> StorageGroup -> StorageGroup -> Order
compareStorageGroups sortMode first second =
    let
        primary =
            case sortMode of
                SortStorageSize ->
                    compare (largerTier second) (largerTier first)

                SortStorageLocal ->
                    compare second.local first.local

                SortStorageCold ->
                    compare second.cold first.cold

                SortStorageFrees ->
                    compare second.maxFrees first.maxFrees

                SortStorageNewest ->
                    compare second.newestCommittedAt first.newestCommittedAt

                SortStorageRevisions ->
                    compare second.revisionCount first.revisionCount
    in
    case primary of
        EQ ->
            case compare (largerTier second) (largerTier first) of
                EQ ->
                    case compare (second.local + second.cold) (first.local + first.cold) of
                        EQ ->
                            compare first.stepId second.stepId

                        order ->
                            order

                order ->
                    order

        order ->
            order


largerTier : StorageGroup -> Int
largerTier group =
    max group.local group.cold


{-| Errors and failed storage operations only; active build locks use 'storageRevisionInUse'.
-}
storageRevisionHasIssue : StorageRevision -> Bool
storageRevisionHasIssue revision =
    case revision.blocked of
        Just (StorageBlockerError _) ->
            True

        _ ->
            revision.state == StorageFailed || revision.error /= Nothing


{-| Whether a running or queued Slurm build currently reads this output.
-}
storageRevisionInUse : StorageRevision -> Bool
storageRevisionInUse revision =
    case revision.blocked of
        Just (StorageBlockerStep _ _ _) ->
            True

        _ ->
            False


type alias StorageDeleteUpload =
    { stepId : Int
    , name : String
    , revision : String
    , frees : Int
    , directory : DirectoryFolder
    }


blankStorageDirectory : DirectoryFolder
blankStorageDirectory =
    { children = ApiData.NotAsked
    , expanded = True
    , extras = ApiData.NotAsked
    , size = Nothing
    , mimeType = Nothing
    , hasRewarming = False
    }


storageRevisionKey : StorageRevision -> String
storageRevisionKey revision =
    String.fromInt revision.step ++ "@" ++ revision.revision


storageStepKey : Int -> String
storageStepKey stepId =
    "step#" ++ String.fromInt stepId


storageCapacityFraction : Int -> Maybe StorageCapacity -> Maybe Int
storageCapacityFraction used capacity =
    let
        fraction usedBytes total =
            if total > 0 then
                Just (clamp 0 100 (usedBytes * 100 // total))

            else
                Nothing
    in
    case capacity of
        Just cap ->
            case cap.kind of
                CapacityQuota ->
                    fraction (Maybe.withDefault used cap.usedBytes) cap.totalBytes

                CapacityFilesystem ->
                    fraction used (used + cap.availableBytes)

        Nothing ->
            Nothing


formatStorageSize : Int -> String
formatStorageSize bytes =
    Filesize.formatBase2 (max 0 bytes)


getStorageOpen : Model -> Bool
getStorageOpen (Model model) =
    model.storageOpen


getStorageView : Model -> ApiData StorageView
getStorageView (Model model) =
    model.storageView


getStorageGroups : Model -> List StorageGroup
getStorageGroups (Model model) =
    model.storageGroups


getStreamedStorageView : Model -> Maybe StorageView
getStreamedStorageView (Model model) =
    model.streamedStorageView


withStorageView : ApiData StorageView -> Model -> Model
withStorageView view (Model model) =
    Model
        { model
            | storageView = view
            , storageGroups =
                if model.storageOpen then
                    view
                        |> ApiData.toMaybe
                        |> Maybe.map summarizeStorageGroups
                        |> Maybe.withDefault []

                else
                    []
        }


getStorageOrder : Model -> StorageOrder
getStorageOrder (Model model) =
    model.storageOrder


getStorageMoving : Model -> Set String
getStorageMoving (Model model) =
    model.storageMoving


getStorageExpandedSteps : Model -> Set Int
getStorageExpandedSteps (Model model) =
    model.storageExpandedSteps


getStorageDeleteArmed : Model -> Set String
getStorageDeleteArmed (Model model) =
    model.storageDeleteArmed


getStorageDeleteUpload : Model -> Maybe StorageDeleteUpload
getStorageDeleteUpload (Model model) =
    model.storageDeleteUpload


getStorageQuery : Model -> String
getStorageQuery (Model model) =
    model.storageQuery


getStorageSort : Model -> StorageSort
getStorageSort (Model model) =
    model.storageSort


getStorageFilter : Model -> StorageFilter
getStorageFilter (Model model) =
    model.storageFilter


getStorageHelpOpen : Model -> Bool
getStorageHelpOpen (Model model) =
    model.storageHelpOpen


getStorageFullscreen : Model -> Bool
getStorageFullscreen (Model model) =
    model.storageFullscreen


type alias ColdInputFile =
    { path : String
    , size : Int
    , state : ColdFileState
    }


type alias ColdInputSource =
    { stepId : Int
    , files : List ColdInputFile
    }


type alias ColdInputs =
    { blocked : List Int
    , sources : List ColdInputSource
    }


type alias ColdInputEntry =
    { state : ApiData ColdInputs
    , starting : Bool
    , seen : Dict ( Int, String ) Int
    }


type alias ColdInputTotals =
    { files : Int
    , bytes : Int
    , sources : Int
    }


noColdInputs : ColdInputEntry
noColdInputs =
    { state = NotAsked, starting = False, seen = Dict.empty }


coldInputFiles : ColdInputs -> List ColdInputFile
coldInputFiles inputs =
    List.concatMap .files inputs.sources


coldInputFileMap : ColdInputs -> Dict ( Int, String ) Int
coldInputFileMap inputs =
    inputs.sources
        |> List.concatMap (\source -> List.map (\file -> ( ( source.stepId, file.path ), file.size )) source.files)
        |> Dict.fromList


recordColdInputSnapshot : ColdInputs -> ColdInputEntry -> ColdInputEntry
recordColdInputSnapshot inputs entry =
    let
        current =
            coldInputFileMap inputs

        copying =
            List.any (.state >> isOnloading) (coldInputFiles inputs)

        seen =
            if copying || Dict.isEmpty current then
                Dict.union current entry.seen

            else
                current
    in
    { entry | state = Success inputs, seen = seen }


coldInputsReturned : ColdInputEntry -> ColdInputs -> List Int
coldInputsReturned entry inputs =
    Dict.diff entry.seen (coldInputFileMap inputs)
        |> Dict.values


coldInputsTotal : ColdInputEntry -> ColdInputs -> ColdInputTotals
coldInputsTotal entry inputs =
    let
        tracked =
            Dict.union (coldInputFileMap inputs) entry.seen

        sources =
            Dict.keys tracked
                |> List.map Tuple.first
                |> Set.fromList
                |> Set.size
    in
    { files = Dict.size tracked
    , bytes = List.sum (Dict.values tracked)
    , sources = sources
    }


isOnloading : ColdFileState -> Bool
isOnloading state =
    case state of
        Onloading _ _ ->
            True

        _ ->
            False


isOffloading : ColdFileState -> Bool
isOffloading state =
    case state of
        Offloading _ _ ->
            True

        _ ->
            False


coldInputsAt : Int -> Maybe String -> Model -> ColdInputEntry
coldInputsAt id commit model =
    Dict.get (stepLogKey id commit) (getColdInputs model)
        |> Maybe.withDefault noColdInputs


type alias StatusReport =
    { commit : String
    , status : Status
    , certificate : Maybe String
    }


type PendingBuildKind
    = RunFromWorkspace
    | BuildForReview
    | BuildForArtifact


type alias PendingBuild =
    { revision : String
    , kind : PendingBuildKind
    }


type ReviewComparison
    = SameOutPath
    | SameContent
    | DifferentContent
    | ViewedOutputUnbuilt
    | ReviewedOutputUnbuilt


type alias Review =
    { revision : String
    , reviewedBy : String
    , comments : String
    , comparison : ApiData ReviewComparison
    }


type alias ReviewReport =
    { review : Maybe Review
    , reviewedStatus : Maybe Status
    , reviewedCertificate : Maybe String
    }


type alias ArtifactComparison =
    { stepId : Int
    , revision : String
    , head : String
    , comparison : ReviewComparison
    }


type alias ArtifactComparisonRequest =
    { request : Int
    , stepId : Int
    , revision : String
    , head : String
    }


type alias ReviewDraft =
    { stepId : Int
    , reviewedBy : String
    , comments : String
    }


type ChildKind
    = StepChild
    | ProjectChild


childKindName : ChildKind -> String
childKindName kind =
    case kind of
        StepChild ->
            "step"

        ProjectChild ->
            "project"


rowDomId : ChildKind -> Int -> String
rowDomId kind id =
    childKindName kind ++ "-" ++ String.fromInt id


type alias ChildLink =
    { kind : ChildKind
    , id : Int
    , hidden : Bool
    , sortKey : Maybe Int
    }


compareChildLinks : ChildLink -> ChildLink -> Order
compareChildLinks a b =
    let
        rank link =
            if Maybe.isJust link.sortKey then
                0

            else
                1

        key link =
            ( rank link, Maybe.withDefault 0 link.sortKey, link.id )
    in
    compare (key a) (key b)


sortChildLinks : List ChildLink -> List ChildLink
sortChildLinks =
    List.sortWith compareChildLinks


type alias ChildRef =
    { kind : ChildKind
    , id : Int
    }


childRefOf : ChildLink -> ChildRef
childRefOf link =
    { kind = link.kind, id = link.id }


childLinkOf : ChildRef -> ChildLink
childLinkOf ref =
    { kind = ref.kind, id = ref.id, hidden = False, sortKey = Nothing }


sameEntity : { a | kind : ChildKind, id : Int } -> { b | kind : ChildKind, id : Int } -> Bool
sameEntity a b =
    a.kind == b.kind && a.id == b.id


type TreeOp
    = LinkOp Int ChildRef
    | UnlinkOp Int ChildRef
    | OrderOp Int (List ChildRef)
    | HideOp Int ChildRef Bool
    | DeleteOp ChildRef


type alias TreeOpUndo =
    { id : Int
    , label : String
    , ops : List TreeOp
    }


type alias OrganizeQueue =
    { pending : List TreeOp
    , inFlight : List TreeOp
    , undo : List TreeOpUndo
    , nextUndoId : Int
    , debounce : Debounce ()
    }


noOrganizeQueue : OrganizeQueue
noOrganizeQueue =
    { pending = [], inFlight = [], undo = [], nextUndoId = 0, debounce = Debounce.init }


type alias ListingSelection =
    { scope : ListingScope
    , refs : List ChildRef
    , anchor : Maybe ChildRef
    }


type alias ListingScope =
    Int


type ClipboardMode
    = ClipboardCut
    | ClipboardCopy


type alias OrganizeClipboard =
    { mode : ClipboardMode
    , sourceScope : ListingScope
    , refs : List ChildRef
    }


type OrganizeDialogMode
    = OrganizeMove
    | OrganizeLinkTo
    | OrganizeGroup
    | OrganizeDelete


type alias OrganizeDialog =
    { mode : OrganizeDialogMode
    , sourceScope : ListingScope
    , refs : List ChildRef
    , query : String
    , targetId : Maybe Int
    , name : String
    }


type alias OrganizeContextMenu =
    { x : Int
    , y : Int
    , ref : Maybe ChildRef
    }


type alias OrganizeDrag =
    { sourceScope : ListingScope
    , refs : List ChildRef
    }


type OrganizeDropTarget
    = OrganizeDropFolder { folderId : Int }
    | OrganizeDropEdge { parentScope : ListingScope, ref : ChildRef, before : Bool }


type OrganizeDropAction
    = OrganizeDropMove
    | OrganizeDropLink


type OrganizeAction
    = OrganizeMoveAction
    | OrganizeLinkAction
    | OrganizeGroupAction
    | OrganizeCutAction
    | OrganizeCopyAction
    | OrganizeHideAction
    | OrganizeRemoveAction
    | OrganizeDuplicateAction
    | OrganizeDeleteAction
    | OrganizeClearAction
    | OrganizePasteAction
    | OrganizeClearClipboardAction
    | OrganizeNewFolderAction


type OrganizeDragEvent
    = OrganizeDragStart { sourceScope : ListingScope, refs : List ChildRef }
    | OrganizeDragEnd
    | OrganizeDragDrop { target : OrganizeDropTarget, linkModifier : Bool }


type ListingSort
    = SortManual
    | SortName
    | SortType
    | SortCreated
    | SortModified
    | SortStatus


type alias ListingPreferences =
    { sort : ListingSort
    , descending : Bool
    , foldersFirst : Bool
    , showHidden : Bool
    , groupByType : Bool
    }


defaultListingPreferences : ListingPreferences
defaultListingPreferences =
    { sort = SortManual
    , descending = False
    , foldersFirst = True
    , showHidden = False
    , groupByType = True
    }


type alias StepRecord =
    BaseRecord
        { type_ : String
        , note : String
        , about : List String
        , runState : ApiData StepRunState
        , review : Maybe Review
        , args : Dict String StepArgValue
        , srcFiles : DirectoryFolder
        , srcFileDraftOpen : Bool
        , srcFileWriting : Bool
        }


type NoticeSeverity
    = Info


type alias Notice =
    { field : Maybe String
    , severity : NoticeSeverity
    , message : String
    }


type Stage
    = BuildStage
    | TypeCheckStage


type Build
    = StepBuild Int String Stage
    | PackageBuild String


type alias StepLog =
    { failed : Build
    , via : List Build
    , reason : Maybe String
    , output : String
    , log : String
    , domain : Maybe String
    , kind : Maybe String
    , commit : Maybe String
    , stale : Bool
    , jobId : Maybe String
    , occurredAt : Maybe String
    }


type StepHistoryChange
    = HistoryCreated
    | HistoryDefinition
    | HistorySource
    | HistoryUpstream
    | HistoryOutput
    | HistoryDeleted


type OutputAvailability
    = OutputAvailable
    | OutputUnavailable
    | OutputCold
    | OutputFreezing
    | OutputRewarming
    | OutputFailed
    | OutputUnknown


type alias StepHistoryRevision =
    { commit : String
    , author : String
    , committedAt : String
    , subject : String
    , name : Maybe String
    , kind : Maybe StorageKind
    , changes : List StepHistoryChange
    , availability : OutputAvailability
    , sameOutput : Maybe Bool
    , current : Bool
    , viewing : Bool
    }


stepHistoryDeleted : StepHistoryRevision -> Bool
stepHistoryDeleted revision =
    List.member HistoryDeleted revision.changes


{-| A frozen output, or one whose freeze or rewarm failed, can be rewarmed. -}
stepHistoryRewarmable : StepHistoryRevision -> Bool
stepHistoryRewarmable revision =
    List.member revision.availability [ OutputCold, OutputFailed ]


{-| Like `isRunnable` for the workspace: an output that is not there, or whose state is unknown, can be run; an existing one cannot. -}
stepHistoryRunnable : StepHistoryRevision -> Bool
stepHistoryRunnable revision =
    revision.kind /= Just StorageUpload && List.member revision.availability [ OutputUnavailable, OutputUnknown ]


type alias StepHistory =
    { head : String
    , scanning : Bool
    , revisions : List StepHistoryRevision
    }


type StepHistoryActionKind
    = StepHistoryView
    | StepHistoryRun
    | StepHistoryRewarm
    | StepHistoryRestore


type alias StepHistoryActionState =
    { commit : String
    , kind : StepHistoryActionKind
    , pending : Bool
    , error : Maybe String
    }


type alias StepHistoryCompareState =
    { commit : String
    , request : Int
    , diff : ApiData String
    }


type alias StepHistoryState =
    { stepId : Int
    , stepName : String
    , source : String
    , viewedCommit : Maybe String
    , request : Int
    , data : ApiData StepHistory
    , compare : Maybe StepHistoryCompareState
    , restoreConfirm : Maybe String
    , action : Maybe StepHistoryActionState
    }


type alias ProjectRecord =
    BaseRecord
        { children : List ChildLink
        , templateSource : TemplateSource
        , validationErrors : List String
        , presetSelect : SelectState ChildRef
        , templatesSelect : SelectState ChildRef
        }


blankStep : String -> StepRecord
blankStep type_ =
    { id = Nothing
    , clientId = Nothing
    , name = type_
    , note = ""
    , about = []
    , type_ = type_
    , args = Dict.empty
    , runState = NotAsked
    , review = Nothing
    , isUpdating = False
    , lastModifiedAt = Nothing
    , createdAt = Nothing
    , srcFiles =
        { children = NotAsked
        , expanded = False
        , extras = NotAsked
        , size = Nothing
        , mimeType = Nothing
        , hasRewarming = False
        }
    , srcFileDraftOpen = False
    , srcFileWriting = False
    }


blankProject : ProjectRecord
blankProject =
    { id = Nothing
    , clientId = Nothing
    , name = ""
    , children = []
    , templateSource = CustomTemplates []
    , validationErrors = []
    , presetSelect = initSelectState
    , templatesSelect = initSelectState
    , isUpdating = False
    , lastModifiedAt = Nothing
    , createdAt = Nothing
    }


projectChildren : ProjectRecord -> List ChildLink
projectChildren project =
    sortChildLinks project.children


childIdsOf : ChildKind -> ProjectRecord -> List Int
childIdsOf kind project =
    projectChildren project
        |> List.filterMap
            (\link ->
                if link.kind == kind then
                    Just link.id

                else
                    Nothing
            )


descendantProjectIds : Dict Int ProjectRecord -> Int -> Set Int
descendantProjectIds projects rootId =
    let
        childIds id =
            Dict.get id projects
                |> Maybe.unwrap [] (childIdsOf ProjectChild)

        expand visited queue =
            case queue of
                [] ->
                    visited

                current :: rest ->
                    if Set.member current visited then
                        expand visited rest

                    else
                        expand (Set.insert current visited) (rest ++ childIds current)
    in
    expand Set.empty (childIds rootId)


canonicalProjectPath : List Int -> ProjectIndex -> Int -> List Int
canonicalProjectPath currentPath index targetId =
    if targetId == Route.rootProjectId then
        []

    else
        case List.findIndex ((==) targetId) currentPath of
            Just position ->
                List.take (position + 1) currentPath

            Nothing ->
                Dict.get targetId index.pathsFromRoot
                    |> Maybe.withDefault [ targetId ]


projectAtPath : Dict Int ProjectRecord -> List Int -> Maybe ProjectRecord
projectAtPath projects projectPath =
    let
        validPath =
            List.foldl
                (\childId acc ->
                    acc
                        |> Maybe.andThen
                            (\parent ->
                                if List.any (sameEntity { kind = ProjectChild, id = childId }) (projectChildren parent) then
                                    Dict.get childId projects

                                else
                                    Nothing
                            )
                )
                (Dict.get Route.rootProjectId projects)
                projectPath
    in
    case validPath of
        Just project ->
            Just project

        Nothing ->
            List.head (List.reverse projectPath) |> Maybe.andThen (\id -> Dict.get id projects)


type alias Table a =
    { edited : Maybe a
    , addMode : AddMode
    , nameEditOnly : Bool
    , selectExistingSteps : SelectState ChildRef
    , argSelectStates : Dict String (SelectState ChildRef)
    , isUpdating : Bool
    }


type alias ModalConfirmConfig =
    { id : String
    , title : String
    , subtitle : Maybe String
    , bodyLines : List String
    , confirmLabel : String
    , isDanger : Bool
    , onConfirm : Flow Model ()
    }


initModalConfirmConfig : ModalConfirmConfig
initModalConfirmConfig =
    { id = "modal-confirm"
    , title = ""
    , subtitle = Nothing
    , bodyLines = []
    , confirmLabel = "Confirm"
    , isDanger = True
    , onConfirm = Flow.pure ()
    }


type alias UploadProgress =
    { sent : Int
    , size : Int
    }


type IngestSource
    = IngestUpload
    | IngestScratch


type IngestState
    = IngestRunning
    | IngestSucceeded
    | IngestFailed


type alias IngestJob =
    { id : Int
    , stepId : Int
    , source : IngestSource
    , path : Maybe String
    , state : IngestState
    , done : Maybe Int
    , total : Maybe Int
    , hash : Maybe String
    , error : Maybe String
    }


type alias ScratchEntry =
    { name : String
    , directory : Bool
    , size : Maybe Int
    }


type alias ScratchListing =
    { path : String
    , entries : List ScratchEntry
    }


type alias ScratchState =
    { root : ApiData (Maybe String)
    , pickerStepId : Maybe Int
    , listing : ApiData ScratchListing
    , error : Maybe String
    }


initScratchState : ScratchState
initScratchState =
    { root = NotAsked
    , pickerStepId = Nothing
    , listing = NotAsked
    , error = Nothing
    }


type alias UserRepoInfo =
    { url : String
    , branch : String
    }


type alias TokenSession =
    { account : String
    , user : Maybe String
    }


type alias SettingsPanel =
    { loaded : ApiData LoadedSettings
    , saving : Bool
    , error : Maybe String
    , conflict : Bool
    }


type alias LoadedSettings =
    { version : String
    , original : ConfigForm.Form
    , form : ConfigForm.Form
    , providerKeyStatus : List ProviderKeyStatus
    }


type alias ProviderKeyStatus =
    { name : String
    , env : String
    , set : Bool
    }


type SettingsSaveOutcome
    = SettingsSaved
    | SettingsConflict String
    | SettingsSaveFailed String


type alias SessionTimestamp =
    { posix : Time.Posix
    , nanos : Int
    }


sessionTimestampAtLeast : SessionTimestamp -> SessionTimestamp -> Bool
sessionTimestampAtLeast a b =
    Time.posixToMillis a.posix
        > Time.posixToMillis b.posix
        || (Time.posixToMillis a.posix == Time.posixToMillis b.posix && a.nanos >= b.nanos)


type alias AgentSession =
    { sessionId : String
    , sessionName : Maybe String
    , targetBranch : String
    , agentBranch : String
    , baseCommit : String
    , worktreePath : String
    , status : String
    , activeTurnId : Maybe String
    , lastError : Maybe String
    , updatedAt : SessionTimestamp
    , autoApply : Bool
    , autoApplyClient : Maybe String
    }


type alias AgentGitState =
    { headCommit : String
    , commitLog : String
    , branchDiff : String
    , hasAgentCommits : Bool
    }


type alias AgentTurn =
    { turnId : String
    , turnSessionId : String
    , turnPrompt : String
    , turnAttachments : List Attachment
    , turnAutomatic : Bool
    , turnStatus : String
    , turnExitCode : Maybe Int
    , turnStartedAt : Time.Posix
    , turnLogPath : String
    , turnLog : String
    }


type alias AgentSessionView =
    { session : AgentSession
    , gitState : AgentGitState
    , turns : List AgentTurn
    }


type alias AgentSessionSummary =
    { session : AgentSession
    , title : String
    , turnCount : Int
    , lastTurnAt : Maybe Time.Posix
    , hasCommits : Bool
    }


summaryFromView : AgentSessionView -> AgentSessionSummary
summaryFromView view =
    { session = view.session
    , title = chatTitle view.session view.turns
    , turnCount = List.length view.turns
    , lastTurnAt = List.last view.turns |> Maybe.map .turnStartedAt
    , hasCommits = view.gitState.hasAgentCommits
    }


chatTitle : AgentSession -> List AgentTurn -> String
chatTitle session turns_ =
    session.sessionName
        |> Maybe.andThen normalizeChatName
        |> Maybe.orElse (firstPrompt turns_)
        |> Maybe.withDefault ""


firstPrompt : List AgentTurn -> Maybe String
firstPrompt =
    List.filterMap (.turnPrompt >> normalizeChatName) >> List.head


displayName : AgentSessionSummary -> String
displayName =
    .title >> normalizeChatName >> Maybe.withDefault "New chat"


isSession : String -> AgentSessionSummary -> Bool
isSession sessionId =
    .session >> .sessionId >> (==) sessionId


sessionSummary : String -> AgentState -> Maybe AgentSessionSummary
sessionSummary sessionId =
    .sessions >> ApiData.toMaybe >> Maybe.andThen (List.find (isSession sessionId))


normalizeChatName : String -> Maybe String
normalizeChatName =
    String.words >> String.join " " >> String.left chatNameMaxLength >> String.Extra.nonEmpty


chatNameMaxLength : Int
chatNameMaxLength =
    80


type ChatTurnStatus
    = ChatPending
    | ChatDone
    | ChatStopped
    | ChatInterrupted
    | ChatFailed String


type alias ChatTurn =
    { turnId : String
    , prompt : Maybe String
    , attachments : List Attachment
    , assistant : String
    , agent : Maybe String
    , status : ChatTurnStatus
    }


type ChatChangesetState
    = ChatChangesetPending
    | ChatChangesetApplying
    | ChatChangesetConflicted
    | ChatChangesetRejected
    | ChatChangesetApplied
    | ChatChangesetDiscarded


type alias ChatChangeset =
    { state : ChatChangesetState
    , description : String
    , diff : String
    }


type ChatEntry
    = ChatTurnEntry ChatTurn
    | ChatChangesetEntry ChatChangeset


type alias ContextUsage =
    { tokens : Int
    , capacity : Int
    }


type ContextState
    = ContextKnown ContextUsage
    | ContextCompacting
    | ContextFailed String


type alias AgentSessionNameEdit =
    { sessionId : String
    , value : String
    , saving : Bool
    }


type AgentRequest
    = CreatingAgentSession
    | StartingAgentChat
    | SendingAgentPrompt String
    | SteeringAgentTurn String
    | ArchivingAgentSession String
    | DeletingAgentSession String
    | StoppingAgentTurn String
    | ApplyingAgentChanges String
    | DiscardingAgentChanges String
    | CompactingAgentSession String


type alias PendingQuestion =
    { multi : Bool
    , options : List String
    , picked : Set Int
    }


questionAnswerLabel : PendingQuestion -> List Int -> String
questionAnswerLabel question numbers =
    numbers
        |> List.filterMap (\number -> List.getAt (number - 1) question.options)
        |> String.join ", "


keepPicksForSameQuestion : Maybe PendingQuestion -> Maybe PendingQuestion -> Maybe PendingQuestion
keepPicksForSameQuestion previous next =
    case ( previous, next ) of
        ( Just before, Just after ) ->
            if ( before.multi, before.options ) == ( after.multi, after.options ) then
                Just { after | picked = before.picked }

            else
                next

        _ ->
            next


type alias ComposerImage =
    { mimeType : String
    , url : String
    }


type ComposerAttachment
    = ComposerImageAttachment ComposerImage
    | ComposerCapturedArea CapturedArea


type Attachment
    = ImageAttachment String
    | CapturedAreaAttachment { overviewUrl : String, selectionUrl : String, artifact : Maybe Route.ArtifactParams }


composerAttachmentImages : ComposerAttachment -> List ComposerImage
composerAttachmentImages attachment =
    case attachment of
        ComposerImageAttachment image ->
            [ image ]

        ComposerCapturedArea area ->
            [ area.overview, area.selection ]


composerAttachmentView : ComposerAttachment -> Attachment
composerAttachmentView attachment =
    case attachment of
        ComposerImageAttachment image ->
            ImageAttachment image.url

        ComposerCapturedArea area ->
            CapturedAreaAttachment { overviewUrl = area.overview.url, selectionUrl = area.selection.url, artifact = Just area.artifact }


composerPlainImages : List ComposerAttachment -> List ComposerImage
composerPlainImages =
    List.filterMap
        (\attachment ->
            case attachment of
                ComposerImageAttachment image ->
                    Just image

                ComposerCapturedArea _ ->
                    Nothing
        )


composerCapturedAreas : List ComposerAttachment -> List CapturedArea
composerCapturedAreas =
    List.filterMap
        (\attachment ->
            case attachment of
                ComposerImageAttachment _ ->
                    Nothing

                ComposerCapturedArea area ->
                    Just area
        )


sentAttachmentViews : List ComposerAttachment -> List Attachment
sentAttachmentViews attachments =
    List.map composerAttachmentView (List.map ComposerImageAttachment (composerPlainImages attachments) ++ List.map ComposerCapturedArea (composerCapturedAreas attachments))


type alias Lightbox =
    { images : List String
    , index : Int
    }


type alias AgentLiveTurn =
    { turnId : String
    , finished : Bool
    , entries : List ChatEntry
    , chunkBuffer : String
    , pendingQuestion : Maybe PendingQuestion
    , contextState : Maybe ContextState
    , streamError : Maybe String
    , pendingSteer : Maybe String
    , applying : Maybe String
    }


liveTurnFor : String -> AgentSessionView -> AgentLiveTurn
liveTurnFor turnId view =
    { turnId = turnId
    , finished = False
    , entries = persistedTranscript view
    , chunkBuffer = ""
    , pendingQuestion = persistedQuestion view
    , contextState = persistedContextState view
    , streamError = Nothing
    , pendingSteer = Nothing
    , applying = Nothing
    }


liveTurnSurvives : Maybe String -> AgentLiveTurn -> Bool
liveTurnSurvives activeTurnId live =
    String.isEmpty live.turnId || Just live.turnId == activeTurnId


type alias SubmittedTurn =
    { turnId : String
    , questionNotified : Bool
    }


submittedTurnsDecoder : Decode.Decoder (Dict String SubmittedTurn)
submittedTurnsDecoder =
    Decode.dict
        (Decode.map2 SubmittedTurn
            (Decode.field "turnId" Decode.string)
            (Decode.field "questionNotified" Decode.bool)
        )


type alias AgentState =
    { sessions : ApiData (List AgentSessionSummary)
    , sessionViews : Dict String (ApiData AgentSessionView)
    , liveTurns : Dict String AgentLiveTurn
    , submittedTurns : Dict String SubmittedTurn
    , selectedSessionId : Maybe String
    , isPanelOpen : Bool
    , isSessionListOpen : Bool
    , isFocusMode : Bool
    , showArchived : Bool
    , request : Maybe AgentRequest
    , sessionNameEdit : Maybe AgentSessionNameEdit
    , sessionRenames : Dict String ( String, SessionTimestamp )
    , highlightTurnId : Maybe String
    , lastChat : Maybe String
    , isRestoringChat : Bool
    , autoApply : Bool
    , clientId : String
    , composerAttachments : List ComposerAttachment
    , lightbox : Maybe Lightbox
    , chatSearch : ChatSearchState
    }


initAgentState : AgentState
initAgentState =
    { sessions = NotAsked
    , sessionViews = Dict.empty
    , liveTurns = Dict.empty
    , submittedTurns = Dict.empty
    , selectedSessionId = Nothing
    , isPanelOpen = False
    , isSessionListOpen = False
    , isFocusMode = False
    , showArchived = False
    , request = Nothing
    , sessionNameEdit = Nothing
    , sessionRenames = Dict.empty
    , highlightTurnId = Nothing
    , lastChat = Nothing
    , isRestoringChat = False
    , autoApply = True
    , clientId = ""
    , composerAttachments = []
    , lightbox = Nothing
    , chatSearch = initChatSearchState
    }


type alias RelatedChat =
    { sessionId : String
    , detail : String
    }


type alias ChatSearchState =
    { input : String
    , relatedQuery : String
    , related : ApiData (List RelatedChat)
    , debounce : Debounce String
    }


initChatSearchState : ChatSearchState
initChatSearchState =
    { input = "", relatedQuery = "", related = NotAsked, debounce = Debounce.init }


agentMutationPending : AgentState -> Bool
agentMutationPending agentState =
    (agentState.request /= Nothing)
        || (agentState.sessionNameEdit
                |> Maybe.map .saving
                |> Maybe.withDefault False
           )


failLatestPendingChatTurn : String -> List ChatEntry -> List ChatEntry
failLatestPendingChatTurn error =
    mapLastChatTurn (finishPending (ChatFailed error))


ingestLiveChunk : String -> AgentLiveTurn -> AgentLiveTurn
ingestLiveChunk chunk live =
    let
        combined =
            live.chunkBuffer ++ chunk

        ( completeBlock, remainder ) =
            splitOnLastNewline combined

        rawLines =
            if String.isEmpty completeBlock then
                []

            else
                String.split "\n" completeBlock

        keptLines =
            List.filter (not << String.isEmpty) rawLines
    in
    { live
        | chunkBuffer = remainder
        , entries = List.foldl appendChatLine live.entries keptLines
        , pendingQuestion = List.foldl pendingQuestionAfterLine live.pendingQuestion keptLines
        , contextState = List.foldl contextStateAfterLine live.contextState keptLines
        , pendingSteer = List.foldl pendingSteerAfterLine live.pendingSteer keptLines
        , applying = List.foldl applyingDiffAfterLine live.applying keptLines
        , streamError = Nothing
    }


persistedTranscript : AgentSessionView -> List ChatEntry
persistedTranscript view =
    List.foldl appendPersistedTurn [] (replayedTurns view)


persistedQuestion : AgentSessionView -> Maybe PendingQuestion
persistedQuestion =
    List.foldl pendingQuestionAfterLine Nothing << replayedTurnLogLines


persistedContextState : AgentSessionView -> Maybe ContextState
persistedContextState view =
    List.foldl contextStateAfterLine Nothing (List.concatMap turnLogLines view.turns)


replayedTurnLogLines : AgentSessionView -> List String
replayedTurnLogLines =
    List.concatMap turnLogLines << replayedTurns


replayedTurns : AgentSessionView -> List AgentTurn
replayedTurns view =
    List.map (withoutLiveStreamedLog view) view.turns


withoutLiveStreamedLog : AgentSessionView -> AgentTurn -> AgentTurn
withoutLiveStreamedLog view turn =
    if Just turn.turnId == view.session.activeTurnId then
        { turn | turnLog = "" }

    else
        turn


turnLogLines : AgentTurn -> List String
turnLogLines =
    List.filter (not << String.isEmpty) << String.split "\n" << .turnLog


isChangesetLifecycleTurn : AgentTurn -> Bool
isChangesetLifecycleTurn turn =
    turn.turnPrompt == "Apply proposed changeset" || turn.turnPrompt == "Discard proposed changeset"


appendPersistedTurn : AgentTurn -> List ChatEntry -> List ChatEntry
appendPersistedTurn turn entries =
    if isChangesetLifecycleTurn turn then
        entries ++ [ ChatChangesetEntry (changesetFromLifecycleTurn turn) ]

    else
        let
            prompt =
                if turn.turnAutomatic then
                    Nothing

                else if String.isEmpty (String.trim turn.turnPrompt) && List.isEmpty turn.turnAttachments then
                    Just "Prompt unavailable"

                else
                    Just turn.turnPrompt

            seeded =
                entries ++ [ ChatTurnEntry { turnId = turn.turnId, prompt = prompt, attachments = turn.turnAttachments, assistant = "", agent = Nothing, status = chatStatusFromTurn turn } ]

            logLines =
                turnLogLines turn

            replayed =
                List.foldl appendChatLine seeded logLines
        in
        if turn.turnStatus == "running" then
            replayed

        else
            mapLastChatTurn (finishPending (chatStatusFromTurn turn)) replayed


changesetFromLifecycleTurn : AgentTurn -> ChatChangeset
changesetFromLifecycleTurn turn =
    let
        state =
            if turn.turnPrompt == "Discard proposed changeset" then
                ChatChangesetDiscarded

            else
                ChatChangesetApplied

        ( description, diff ) =
            parseChangesetLog turn.turnLog
    in
    { state = state
    , description =
        if not (String.isEmpty description) then
            description

        else if state == ChatChangesetDiscarded then
            "This changeset was discarded. No changes were applied."

        else
            "This changeset was applied."
    , diff = diff
    }


parseChangesetLog : String -> ( String, String )
parseChangesetLog logText =
    let
        ( descriptionLines, diffLines ) =
            splitChangesetDiffMarker (String.split "\n" logText)

        description =
            descriptionLines
                |> List.map changesetLogLineBody
                |> List.filter (not << String.isEmpty)
                |> String.join "\n"
                |> String.trim
    in
    ( description, String.trimRight (String.join "\n" diffLines) )


changesetDiffMarker : String
changesetDiffMarker =
    "[system] changeset-diff"


changesetApplyingMarker : String
changesetApplyingMarker =
    "[system] changeset-applying"


splitChangesetDiffMarker : List String -> ( List String, List String )
splitChangesetDiffMarker lines =
    case lines of
        [] ->
            ( [], [] )

        line :: rest ->
            if line == changesetDiffMarker then
                ( [], rest )

            else
                let
                    ( before, after ) =
                        splitChangesetDiffMarker rest
                in
                ( line :: before, after )


changesetLogLineBody : String -> String
changesetLogLineBody line =
    let
        ( prefix, body ) =
            splitLogPrefix line
    in
    case prefix of
        "stdout" ->
            body

        "stderr" ->
            body

        "system" ->
            ""

        _ ->
            line


chatStatusFromTurn : AgentTurn -> ChatTurnStatus
chatStatusFromTurn turn =
    case turn.turnStatus of
        "running" ->
            ChatPending

        "interrupted" ->
            ChatInterrupted

        "failed" ->
            ChatFailed (turnFailureMessage turn)

        "stopped" ->
            ChatStopped

        _ ->
            ChatDone


displayAgentError : String -> Maybe String
displayAgentError err =
    case err of
        "runner_failed" ->
            Nothing

        "runner exited while backend was offline" ->
            Just "The backend restarted while the last turn was running."

        _ ->
            if String.startsWith "auto_commit_failed: " err then
                Just ("The agent's changes could not be saved. " ++ String.dropLeft 20 err)

            else
                Just err


turnFailureMessage : AgentTurn -> String
turnFailureMessage turn =
    case turn.turnExitCode of
        Just code ->
            "exit code " ++ String.fromInt code

        Nothing ->
            "agent failed"


appendChatLine : String -> List ChatEntry -> List ChatEntry
appendChatLine rawLine entries =
    let
        ( prefix, body ) =
            splitLogPrefix rawLine
    in
    case prefix of
        "stdout" ->
            appendAssistantLine body entries

        "stderr" ->
            appendAssistantLine body entries

        "steering" ->
            case Decode.decodeString Decode.string (String.trim body) of
                Ok prompt ->
                    mapLastChatTurn (finishPending ChatDone) entries
                        ++ [ ChatTurnEntry { turnId = "", prompt = Just prompt, attachments = [], assistant = "", agent = lastChatTurnAgent entries, status = ChatPending } ]

                Err _ ->
                    entries

        "image" ->
            case Decode.decodeString shownImageUrlDecoder (String.trim body) of
                Ok url ->
                    appendToCurrentAssistant ("\n![Image shown by the agent](" ++ url ++ ")\n") entries

                Err _ ->
                    entries

        "agent" ->
            mapLastChatTurn (\last -> { last | agent = Just (String.trim body) }) entries

        "runner" ->
            entries

        _ ->
            entries


shownImageUrlDecoder : Decode.Decoder String
shownImageUrlDecoder =
    Decode.map2 AgentPaths.shownImageUrl
        (Decode.field "turnId" Decode.string)
        (Decode.field "file" Decode.string)


splitLogPrefix : String -> ( String, String )
splitLogPrefix line =
    if String.startsWith "[stdout] " line then
        ( "stdout", String.dropLeft 9 line )

    else if String.startsWith "[stderr] " line then
        ( "stderr", String.dropLeft 9 line )

    else if String.startsWith "[runner] " line then
        ( "runner", String.dropLeft 9 line )

    else if String.startsWith "[steering] " line then
        ( "steering", String.dropLeft 11 line )

    else if String.startsWith "[question] " line then
        ( "question", String.dropLeft 11 line )

    else if String.startsWith "[context] " line then
        ( "context", String.dropLeft 10 line )

    else if String.startsWith "[system] " line then
        ( "system", String.dropLeft 9 line )

    else if String.startsWith "[image] " line then
        ( "image", String.dropLeft 8 line )

    else if String.startsWith "[agent] " line then
        ( "agent", String.dropLeft 8 line )

    else
        ( "unknown", line )


appendToCurrentAssistant : String -> List ChatEntry -> List ChatEntry
appendToCurrentAssistant body =
    mapLastChatTurn
        (\last ->
            { last
                | assistant =
                    if String.isEmpty last.assistant then
                        body

                    else
                        last.assistant ++ "\n" ++ body
            }
        )


appendAssistantLine : String -> List ChatEntry -> List ChatEntry
appendAssistantLine body entries =
    if isRetiredAssistantLine body then
        entries

    else
        appendToCurrentAssistant body entries


isRetiredAssistantLine : String -> Bool
isRetiredAssistantLine body =
    List.member (String.trim body) retiredNarrationMarkers
        || String.startsWith "**Context warning:**" (String.trim body)


retiredNarrationMarkers : List String
retiredNarrationMarkers =
    [ "*Loading the project context*"
    , "*Thinking*"
    ]


pendingQuestionAfterLine : String -> Maybe PendingQuestion -> Maybe PendingQuestion
pendingQuestionAfterLine rawLine pending =
    case splitLogPrefix rawLine of
        ( "question", body ) ->
            Decode.decodeString pendingQuestionDecoder (String.trim body)
                |> Result.toMaybe
                |> keepPicksForSameQuestion pending

        ( "steering", _ ) ->
            Nothing

        ( "system", body ) ->
            if isTurnFinishedLine body then
                Nothing

            else
                pending

        _ ->
            pending


contextStateAfterLine : String -> Maybe ContextState -> Maybe ContextState
contextStateAfterLine rawLine current =
    case splitLogPrefix rawLine of
        ( "context", body ) ->
            case Decode.decodeString contextLogDecoder (String.trim body) of
                Ok next ->
                    next

                Err _ ->
                    current

        _ ->
            current


contextLogDecoder : Decode.Decoder (Maybe ContextState)
contextLogDecoder =
    Decode.oneOf
        [ Decode.map2
            (\tokens capacity -> Just (ContextKnown { tokens = tokens, capacity = capacity }))
            (Decode.field "tokens" Decode.int)
            (Decode.field "capacity" Decode.int)
        , Decode.field "state" Decode.string
            |> Decode.andThen
                (\state ->
                    case state of
                        "compacting" ->
                            Decode.succeed (Just ContextCompacting)

                        "compacted" ->
                            Decode.succeed Nothing

                        "failed" ->
                            Decode.map (\message -> Just (ContextFailed message))
                                (Decode.field "message" Decode.string)

                        _ ->
                            Decode.fail ("unknown context state " ++ state)
                )
        ]


contextWarning : ContextState -> Bool
contextWarning state =
    case state of
        ContextKnown usage ->
            usage.tokens * 2 >= usage.capacity

        _ ->
            False


pendingSteerAfterLine : String -> Maybe String -> Maybe String
pendingSteerAfterLine rawLine pending =
    case splitLogPrefix rawLine of
        ( "steering", _ ) ->
            Nothing

        ( "system", body ) ->
            if isTurnFinishedLine body then
                Nothing

            else
                pending

        _ ->
            pending


pendingQuestionDecoder : Decode.Decoder PendingQuestion
pendingQuestionDecoder =
    Decode.map3 PendingQuestion
        (Decode.field "multi" Decode.bool)
        (Decode.field "options" (Decode.list Decode.string))
        (Decode.succeed Set.empty)


isTurnFinishedLine : String -> Bool
isTurnFinishedLine =
    String.startsWith "Agent turn finished with exit code "


applyingDiffAfterLine : String -> Maybe String -> Maybe String
applyingDiffAfterLine rawLine applying =
    if String.startsWith changesetApplyingMarker rawLine then
        Decode.decodeString Decode.string (String.dropLeft (String.length changesetApplyingMarker) rawLine)
            |> Result.withDefault ""
            |> Just

    else
        applying


splitOnLastNewline : String -> ( String, String )
splitOnLastNewline text =
    case String.indexes "\n" text |> List.reverse |> List.head of
        Just idx ->
            ( String.left idx text, String.dropLeft (idx + 1) text )

        Nothing ->
            ( "", text )


mapLastChatTurn : (ChatTurn -> ChatTurn) -> List ChatEntry -> List ChatEntry
mapLastChatTurn update entries =
    case List.reverse entries of
        (ChatTurnEntry last) :: rest ->
            List.reverse (ChatTurnEntry (update last) :: rest)

        (ChatChangesetEntry _) :: _ ->
            entries

        [] ->
            entries


lastChatTurnAgent : List ChatEntry -> Maybe String
lastChatTurnAgent entries =
    case List.reverse entries of
        (ChatTurnEntry last) :: _ ->
            last.agent

        _ ->
            Nothing


finishPending : ChatTurnStatus -> ChatTurn -> ChatTurn
finishPending status turn =
    if turn.status == ChatPending then
        { turn | status = status }

    else
        turn


agentSessionArchived : String -> Bool
agentSessionArchived status =
    status == "archived" || status == "discarded" || status == "applied"


selectedSessionSummary : AgentState -> Maybe AgentSessionSummary
selectedSessionSummary agentState =
    agentState.selectedSessionId |> Maybe.andThen (\sessionId -> sessionSummary sessionId agentState)


selectedSessionView : AgentState -> Maybe AgentSessionView
selectedSessionView =
    selectedSessionViewData >> Maybe.andThen ApiData.toMaybe


selectedSessionViewData : AgentState -> Maybe (ApiData AgentSessionView)
selectedSessionViewData agentState =
    agentState.selectedSessionId |> Maybe.andThen (\sessionId -> Dict.get sessionId agentState.sessionViews)


type alias AutocompleteJob =
    { fieldKey : String
    , commit : Maybe String
    , template : String
    , autocomplete : String
    , context : Dict String String
    , query : String
    , limit : Int
    }


type alias AutocompleteState =
    { query : String
    , suggestions : ApiData (List String)
    , activeIndex : Int
    , activeRequest : Maybe AutocompleteJob
    }


initAutocompleteState : AutocompleteState
initAutocompleteState =
    { query = "", suggestions = NotAsked, activeIndex = 0, activeRequest = Nothing }


type alias SearchInfo =
    { semantic : Bool
    , judge : Bool
    }


type alias RelatedSearchJob =
    { query : String
    , commit : Maybe String
    }


type SearchField
    = SearchName
    | SearchId
    | SearchType
    | SearchFolder Int
    | SearchNote
    | SearchArg String


type alias StepSearchState =
    { entries : List ( Item ChildRef, Fuzzy.Indexed SearchField )
    , input : String
    , matches : List (Ranked ChildRef SearchField)
    }


initStepSearchState : StepSearchState
initStepSearchState =
    { entries = [], input = "", matches = [] }


type alias RelatedStep =
    { stepId : Int
    , detail : String
    }


type alias RelatedSearchState =
    { query : String
    , results : ApiData (List RelatedStep)
    }


initRelatedSearchState : RelatedSearchState
initRelatedSearchState =
    { query = "", results = NotAsked }


type Model
    = Model
        { projects : ApiData (Dict Int ProjectRecord)
        , projectIndex : ProjectIndex
        , steps : Dict Int StepRecord
        , projectForms : Table ProjectRecord
        , stepForms : Dict String (Table StepRecord)
        , listingPreferences : ListingPreferences
        , route : Route
        , origin : String
        , artifactComparison : Maybe ArtifactComparison
        , artifactComparisonRequest : Int
        , artifactComparisonPending : Maybe ArtifactComparisonRequest
        , key : Browser.Navigation.Key
        , toasts : List (Toast (Flow Model ()))
        , nextToastId : Int
        , toastHistory : List Toast.Past
        , nextClientId : Int
        , modalConfirm : ModalConfirmConfig
        , downstreamEntities : Dict Int (List Int)
        , searchBox : SelectState ChildRef
        , stepSearch : StepSearchState
        , searchInfo : ApiData SearchInfo
        , relatedSearch : RelatedSearchState
        , relatedSearchDebounce : Debounce RelatedSearchJob
        , stepConfig : ApiData StepConfig
        , presets : ApiData Presets
        , commitHash : ApiData String
        , commitHashRequest : Int
        , workspaceRevision : Maybe String
        , workspaceReloadRevision : Maybe String
        , workspaceRefreshPending : Bool
        , userRepoInfo : ApiData UserRepoInfo
        , uploadProgress : Dict Int UploadProgress
        , ingestJobs : Dict Int IngestJob
        , pendingIngestSteps : Set Int
        , scratch : ScratchState
        , stepLogs : Dict String (ApiData StepLog)
        , coldInputs : Dict String ColdInputEntry
        , openColdInputs : Set Int
        , notices : Dict String (ApiData (List Notice))
        , stepStatusHooks : Dict Int (Flow Model ())
        , stepStatusBuffer : Dict String (Dict Int StatusReport)
        , pendingBuilds : Dict Int PendingBuild
        , pendingStops : Set Int
        , openDiff : Maybe ( Int, Float )
        , stepHistory : Maybe StepHistoryState
        , stepHistoryRequest : Int
        , reviewDraft : Maybe ReviewDraft
        , autocomplete : Dict String AutocompleteState
        , autocompleteDebounce : Debounce AutocompleteJob
        , organizeQueue : OrganizeQueue
        , listingSelection : Maybe ListingSelection
        , organizeClipboard : Maybe OrganizeClipboard
        , organizeDialog : Maybe OrganizeDialog
        , organizeContextMenu : Maybe OrganizeContextMenu
        , organizeDrag : Maybe OrganizeDrag
        , gutterDrag : Maybe GutterDrag
        , artifactStatus : Maybe ArtifactStatus
        , artifactTable : Maybe ArtifactTable
        , artifactTitle : Maybe String
        , areaCapture : Maybe AreaCapture
        , compareState : CompareState
        , now : Time.Posix
        , agent : AgentState
        , clusterStatus : ApiData ClusterStatus
        , clusterDetail : Maybe String
        , activeSteps : List StepActivity
        , statusBarCollapsed : Set String
        , statusBarOpen : Bool
        , storageOpen : Bool
        , storageView : ApiData StorageView
        , streamedStorageView : Maybe StorageView
        , storageGroups : List StorageGroup
        , storageOrder : StorageOrder
        , storageMoving : Set String
        , storageExpandedSteps : Set Int
        , storageDeleteArmed : Set String
        , storageDeleteUpload : Maybe StorageDeleteUpload
        , storageQuery : String
        , storageSort : StorageSort
        , storageFilter : StorageFilter
        , storageHelpOpen : Bool
        , storageFullscreen : Bool
        , storageList : StorageListState
        , backendConnection : BackendConnection
        , statusBarScrollTop : Float
        , sidebarOpen : Bool
        , sidebarScroll : SidebarScroll
        , sidebarExpanded : Set Int
        , projectRollups : Dict Int (ApiData ProjectRollup)
        , projectsRequest : Int
        , rollupRequests : Dict Int Int
        , rollupInFlight : Dict Int Bool
        , tokenSession : Maybe TokenSession
        , settingsPanel : SettingsPanel
        }


type BackendConnection
    = BackendUp
    | BackendDown


type alias GutterDrag =
    { target : Route.HighlightTarget
    , recordId : Int
    , path : List String
    , anchor : Int
    , current : Int
    , moved : Bool
    , clearOnClick : Bool
    }


type AreaCapture
    = AreaCaptureArmed
    | AreaCaptureDragging AreaDrag
    | AreaCaptureAsking AreaQuestion


type alias AreaDrag =
    { overlayOrigin : AreaPoint
    , overlaySize : AreaPoint
    , anchor : AreaPoint
    , cursor : AreaPoint
    }


type alias AreaQuestion =
    { rect : AreaRect
    , overlaySize : AreaPoint
    , capturedArea : Maybe CapturedArea
    }


type alias AreaPoint =
    { x : Float
    , y : Float
    }


type alias AreaRect =
    { x : Float
    , y : Float
    , width : Float
    , height : Float
    }


type alias AreaSize =
    { width : Float
    , height : Float
    }


type alias CapturedArea =
    { overview : ComposerImage
    , selection : ComposerImage
    , documentSize : AreaSize
    , selectionRect : AreaRect
    , context : Value
    , artifact : Route.ArtifactParams
    }


capturedAreaDecoder : Route.ArtifactParams -> Decode.Decoder CapturedArea
capturedAreaDecoder artifact =
    Decode.map6 CapturedArea
        (Decode.field "overview" (Decode.map (ComposerImage "image/png") Decode.string))
        (Decode.field "selection" (Decode.map (ComposerImage "image/png") Decode.string))
        (Decode.field "documentSize" (Decode.map2 AreaSize (Decode.field "width" Decode.float) (Decode.field "height" Decode.float)))
        (Decode.field "selectionRect"
            (Decode.map4 AreaRect
                (Decode.field "x" Decode.float)
                (Decode.field "y" Decode.float)
                (Decode.field "width" Decode.float)
                (Decode.field "height" Decode.float)
            )
        )
        (Decode.field "context" Decode.value)
        (Decode.succeed artifact)


areaPointDecoder : List String -> List String -> Decode.Decoder AreaPoint
areaPointDecoder xPath yPath =
    Decode.map2 AreaPoint (Decode.at xPath Decode.float) (Decode.at yPath Decode.float)


areaDragRect : AreaDrag -> AreaRect
areaDragRect drag =
    { x = min drag.anchor.x drag.cursor.x
    , y = min drag.anchor.y drag.cursor.y
    , width = abs (drag.cursor.x - drag.anchor.x)
    , height = abs (drag.cursor.y - drag.anchor.y)
    }


type ArtifactAvailability
    = ArtifactReady
    | ArtifactNotBuilt
    | ArtifactCold String
    | ArtifactMissingFile String
    | ArtifactUnresolvable String


type alias ArtifactStatus =
    { artifact : Route.ArtifactParams
    , availability : ApiData ArtifactAvailability
    , buildError : Maybe String
    }


type alias ArtifactTable =
    { artifact : Route.ArtifactParams
    , content : ApiData TextContent
    }


type CompareState
    = CompareIdle
    | CompareSelecting CompareSelection
    | CompareActive CompareActiveData


type alias CompareActiveData =
    { left : CompareSelection
    , right : CompareSelection
    , leftPane : ComparePane
    , rightPane : ComparePane
    }


type alias ComparePane =
    { content : ApiData CompareContent
    , scrollTop : Float
    , viewportHeight : Float
    , inspectOpen : Bool
    }


type CompareContent
    = CompareFullText TextContent
    | CompareSeekedText SeekWindow


type alias CompareSelection =
    { projectPath : List Int
    , recordId : Int
    , path : List String
    , fileName : String
    , mimeType : Maybe String
    , source : CompareSource
    }


type CompareSource
    = FromOutput String
    | FromSrc (Maybe String)


type CompareMode
    = CompareImage
    | CompareHtml
    | CompareText


compareSelectionMode : CompareSelection -> CompareMode
compareSelectionMode sel =
    let
        mime =
            Maybe.withDefault "" sel.mimeType

        extension =
            String.toLower sel.fileName
                |> String.split "."
                |> List.last
                |> Maybe.withDefault ""
    in
    if String.startsWith "image/" mime then
        CompareImage

    else if mime == "text/html" || extension == "html" || extension == "htm" then
        CompareHtml

    else
        CompareText


getProjects : Model -> ApiData (Dict Int ProjectRecord)
getProjects (Model model) =
    model.projects


getProjectIndex : Model -> ProjectIndex
getProjectIndex (Model model) =
    model.projectIndex


setProjects : ApiData (Dict Int ProjectRecord) -> Model -> Model
setProjects projects (Model model) =
    Model
        { model
            | projects = projects
            , projectIndex = indexProjects (ApiData.toMaybe projects |> Maybe.withDefault Dict.empty)
        }


stopProjectsLoading : Model -> Model
stopProjectsLoading (Model model) =
    Model { model | projects = ApiData.stopLoading model.projects }


getSteps : Model -> Dict Int StepRecord
getSteps (Model model) =
    model.steps


stepsRewarming : Model -> List { id : Int, commit : String, paths : List (List String) }
stepsRewarming model =
    getSteps model
        |> Dict.values
        |> List.filterMap
            (\step ->
                case ( step.id, ApiData.toMaybe step.runState ) of
                    ( Just id, Just runState_ ) ->
                        if runState_.directoryView.hasRewarming then
                            case filePathsWhere (.availability >> isRewarming) [] runState_.directoryView of
                                [] ->
                                    Nothing

                                paths ->
                                    Just { id = id, commit = runState_.outputsCommit, paths = paths }

                        else
                            Nothing

                    _ ->
                        Nothing
            )


stepsHaveRewarming : Model -> Bool
stepsHaveRewarming model =
    getSteps model
        |> Dict.foldl
            (\_ step found ->
                found
                    || case ( step.id, ApiData.toMaybe step.runState ) of
                        ( Just _, Just runState_ ) ->
                            runState_.directoryView.hasRewarming

                        _ ->
                            False
            )
            False


isRewarming : Availability -> Bool
isRewarming availability =
    case availability of
        Rewarming _ ->
            True

        _ ->
            False


getProjectForms : Model -> Table ProjectRecord
getProjectForms (Model model) =
    model.projectForms


getStepForms : Model -> Dict String (Table StepRecord)
getStepForms (Model model) =
    model.stepForms


getListingPreferences : Model -> ListingPreferences
getListingPreferences (Model model) =
    model.listingPreferences


getRoute : Model -> Route
getRoute (Model model) =
    model.route


getClusterStatus : Model -> ApiData ClusterStatus
getClusterStatus (Model model) =
    model.clusterStatus


getClusterDetail : Model -> Maybe String
getClusterDetail (Model model) =
    model.clusterDetail


getActiveSteps : Model -> List StepActivity
getActiveSteps (Model model) =
    model.activeSteps


getStatusBarCollapsed : Model -> Set String
getStatusBarCollapsed (Model model) =
    model.statusBarCollapsed


getStatusBarOpen : Model -> Bool
getStatusBarOpen (Model model) =
    model.statusBarOpen


getBackendConnection : Model -> BackendConnection
getBackendConnection (Model model) =
    model.backendConnection


getStatusBarScrollTop : Model -> Float
getStatusBarScrollTop (Model model) =
    model.statusBarScrollTop


getSidebarOpen : Model -> Bool
getSidebarOpen (Model model) =
    model.sidebarOpen


getSidebarScroll : Model -> SidebarScroll
getSidebarScroll (Model model) =
    model.sidebarScroll


getSidebarExpanded : Model -> Set Int
getSidebarExpanded (Model model) =
    model.sidebarExpanded


getProjectRollups : Model -> Dict Int (ApiData ProjectRollup)
getProjectRollups (Model model) =
    model.projectRollups


getProjectsRequest : Model -> Int
getProjectsRequest (Model model) =
    model.projectsRequest


getRollupRequests : Model -> Dict Int Int
getRollupRequests (Model model) =
    model.rollupRequests


getRollupInFlight : Model -> Dict Int Bool
getRollupInFlight (Model model) =
    model.rollupInFlight


getTokenSession : Model -> Maybe TokenSession
getTokenSession (Model model) =
    model.tokenSession


getSettingsPanel : Model -> SettingsPanel
getSettingsPanel (Model model) =
    model.settingsPanel


getOrigin : Model -> String
getOrigin (Model model) =
    model.origin


getKey : Model -> Browser.Navigation.Key
getKey (Model model) =
    model.key


getToasts : Model -> List (Toast (Flow Model ()))
getToasts (Model model) =
    model.toasts


getNextToastId : Model -> Int
getNextToastId (Model model) =
    model.nextToastId


getToastHistory : Model -> List Toast.Past
getToastHistory (Model model) =
    model.toastHistory


getNextClientId : Model -> Int
getNextClientId (Model model) =
    model.nextClientId


getArtifactComparison : Model -> Maybe ArtifactComparison
getArtifactComparison (Model model) =
    model.artifactComparison


getArtifactComparisonRequest : Model -> Int
getArtifactComparisonRequest (Model model) =
    model.artifactComparisonRequest


getArtifactComparisonPending : Model -> Maybe ArtifactComparisonRequest
getArtifactComparisonPending (Model model) =
    model.artifactComparisonPending


getStepConfig : Model -> ApiData StepConfig
getStepConfig (Model model) =
    model.stepConfig


getPresets : Model -> ApiData Presets
getPresets (Model model) =
    model.presets


effectiveTemplates : Presets -> TemplateSource -> List String
effectiveTemplates presets source =
    case source of
        FromPreset name ->
            Dict.get name presets |> Maybe.unwrap [] .templates

        CustomTemplates templates ->
            templates


defaultTemplateSource : Presets -> TemplateSource
defaultTemplateSource presets =
    Dict.toList presets
        |> List.sortBy (Tuple.second >> .sortKey >> Maybe.withDefault 999999)
        |> List.head
        |> Maybe.unwrap (CustomTemplates []) (FromPreset << Tuple.first)


getCommitHash : Model -> ApiData String
getCommitHash (Model model) =
    model.commitHash


getCommitHashRequest : Model -> Int
getCommitHashRequest (Model model) =
    model.commitHashRequest


getWorkspaceRevision : Model -> Maybe String
getWorkspaceRevision (Model model) =
    model.workspaceRevision


getWorkspaceReloadRevision : Model -> Maybe String
getWorkspaceReloadRevision (Model model) =
    model.workspaceReloadRevision


getWorkspaceRefreshPending : Model -> Bool
getWorkspaceRefreshPending (Model model) =
    model.workspaceRefreshPending


stepRevision : Model -> StepRecord -> Maybe String
stepRevision model record =
    Maybe.orElse (viewedRevision model) (Maybe.map .revision record.review)


viewedRevision : Model -> Maybe String
viewedRevision model =
    Maybe.orElse (ApiData.toMaybe (getCommitHash model)) (Route.viewedCommit (getRoute model).page)


getUserRepoInfo : Model -> ApiData UserRepoInfo
getUserRepoInfo (Model model) =
    model.userRepoInfo


getStepLogs : Model -> Dict String (ApiData StepLog)
getStepLogs (Model model) =
    model.stepLogs


getStepHistory : Model -> Maybe StepHistoryState
getStepHistory (Model model) =
    model.stepHistory


getStepHistoryRequest : Model -> Int
getStepHistoryRequest (Model model) =
    model.stepHistoryRequest


getColdInputs : Model -> Dict String ColdInputEntry
getColdInputs (Model model) =
    model.coldInputs


getOpenColdInputs : Model -> Set Int
getOpenColdInputs (Model model) =
    model.openColdInputs


getNotices : Model -> Dict String (ApiData (List Notice))
getNotices (Model model) =
    model.notices


stepLogKey : Int -> Maybe String -> String
stepLogKey id commit =
    String.fromInt id
        ++ "@"
        ++ (case commit of
                Just hash ->
                    "commit:" ++ hash

                Nothing ->
                    "current"
           )


getUploadProgress : Model -> Dict Int UploadProgress
getUploadProgress (Model model) =
    model.uploadProgress


getIngestJobs : Model -> Dict Int IngestJob
getIngestJobs (Model model) =
    model.ingestJobs


getPendingIngestSteps : Model -> Set Int
getPendingIngestSteps (Model model) =
    model.pendingIngestSteps


getScratchState : Model -> ScratchState
getScratchState (Model model) =
    model.scratch


getStepStatusHooks : Model -> Dict Int (Flow Model ())
getStepStatusHooks (Model model) =
    model.stepStatusHooks


getStepStatusBuffer : Model -> Dict String (Dict Int StatusReport)
getStepStatusBuffer (Model model) =
    model.stepStatusBuffer


getPendingBuilds : Model -> Dict Int PendingBuild
getPendingBuilds (Model model) =
    model.pendingBuilds


getPendingStops : Model -> Set Int
getPendingStops (Model model) =
    model.pendingStops


getOpenDiff : Model -> Maybe ( Int, Float )
getOpenDiff (Model model) =
    model.openDiff


getAutocomplete : Model -> Dict String AutocompleteState
getAutocomplete (Model model) =
    model.autocomplete


getAutocompleteDebounce : Model -> Debounce AutocompleteJob
getAutocompleteDebounce (Model model) =
    model.autocompleteDebounce


getOrganizeQueue : Model -> OrganizeQueue
getOrganizeQueue (Model model) =
    model.organizeQueue


getListingSelection : Model -> Maybe ListingSelection
getListingSelection (Model model) =
    model.listingSelection


getOrganizeClipboard : Model -> Maybe OrganizeClipboard
getOrganizeClipboard (Model model) =
    model.organizeClipboard


getOrganizeDialog : Model -> Maybe OrganizeDialog
getOrganizeDialog (Model model) =
    model.organizeDialog


getOrganizeContextMenu : Model -> Maybe OrganizeContextMenu
getOrganizeContextMenu (Model model) =
    model.organizeContextMenu


getOrganizeDrag : Model -> Maybe OrganizeDrag
getOrganizeDrag (Model model) =
    model.organizeDrag


getGutterDrag : Model -> Maybe GutterDrag
getGutterDrag (Model model) =
    model.gutterDrag


getAreaCapture : Model -> Maybe AreaCapture
getAreaCapture (Model model) =
    model.areaCapture


getArtifactStatus : Model -> Maybe ArtifactStatus
getArtifactStatus (Model model) =
    model.artifactStatus


getArtifactTable : Model -> Maybe ArtifactTable
getArtifactTable (Model model) =
    model.artifactTable


getArtifactTitle : Model -> Maybe String
getArtifactTitle (Model model) =
    model.artifactTitle


getCompareState : Model -> CompareState
getCompareState (Model model) =
    model.compareState


getAgent : Model -> AgentState
getAgent (Model model) =
    model.agent


getNow : Model -> Time.Posix
getNow (Model model) =
    model.now


initialTable : Table a
initialTable =
    { edited = Nothing
    , addMode = AddNew
    , nameEditOnly = False
    , selectExistingSteps = initSelectState
    , argSelectStates = Dict.empty
    , isUpdating = False
    }


type alias Flags =
    { origin : String
    , lastChat : Maybe String
    , autoApply : Bool
    , clientId : String
    , isNarrow : Bool
    , now : Int
    , submittedTurns : Value
    , toastHistory : Maybe String
    }


type AgentTurnEvent
    = AgentTurnChunk { sessionId : String, chunk : String }
    | AgentTurnDone { sessionId : String, turnId : String }
    | AgentTurnError { sessionId : String, message : String }


initialModel : Browser.Navigation.Key -> Route -> Flags -> Model
initialModel key route flags =
    let
        storedToastHistory =
            Maybe.withDefault "[]" flags.toastHistory
                |> Decode.decodeString (Decode.list Toast.pastDecoder)
                |> Result.withDefault []
    in
    Model
        { projects = NotAsked
        , projectIndex = indexProjects Dict.empty
        , steps = Dict.empty
        , projectForms = initialTable
        , stepForms = Dict.empty
        , listingPreferences = defaultListingPreferences
        , route = route
        , origin = flags.origin
        , artifactComparison = Nothing
        , artifactComparisonRequest = 0
        , artifactComparisonPending = Nothing
        , key = key
        , toasts = []
        , nextToastId = Maybe.unwrap 0 ((+) 1 << .id) (List.head storedToastHistory)
        , toastHistory = storedToastHistory
        , nextClientId = 0
        , modalConfirm = initModalConfirmConfig
        , downstreamEntities = Dict.empty
        , searchBox = initSelectState
        , stepSearch = initStepSearchState
        , searchInfo = NotAsked
        , relatedSearch = initRelatedSearchState
        , relatedSearchDebounce = Debounce.init
        , stepConfig = NotAsked
        , presets = NotAsked
        , commitHash = NotAsked
        , commitHashRequest = 0
        , workspaceRevision = Nothing
        , workspaceReloadRevision = Nothing
        , workspaceRefreshPending = False
        , userRepoInfo = NotAsked
        , stepLogs = Dict.empty
        , coldInputs = Dict.empty
        , openColdInputs = Set.empty
        , notices = Dict.empty
        , uploadProgress = Dict.empty
        , ingestJobs = Dict.empty
        , pendingIngestSteps = Set.empty
        , scratch = initScratchState
        , stepStatusHooks = Dict.empty
        , stepStatusBuffer = Dict.empty
        , pendingBuilds = Dict.empty
        , pendingStops = Set.empty
        , openDiff = Nothing
        , stepHistory = Nothing
        , stepHistoryRequest = 0
        , reviewDraft = Nothing
        , autocomplete = Dict.empty
        , autocompleteDebounce = Debounce.init
        , organizeQueue = noOrganizeQueue
        , listingSelection = Nothing
        , organizeClipboard = Nothing
        , organizeDialog = Nothing
        , organizeContextMenu = Nothing
        , organizeDrag = Nothing
        , gutterDrag = Nothing
        , areaCapture = Nothing
        , artifactStatus = Nothing
        , artifactTable = Nothing
        , artifactTitle = Nothing
        , compareState = CompareIdle
        , now = Time.millisToPosix flags.now
        , agent =
            { initAgentState
                | lastChat = flags.lastChat
                , autoApply = flags.autoApply
                , clientId = flags.clientId
                , submittedTurns = Decode.decodeValue submittedTurnsDecoder flags.submittedTurns |> Result.withDefault Dict.empty
            }
        , clusterStatus = ApiData.Loading Nothing
        , clusterDetail = Nothing
        , activeSteps = []
        , statusBarCollapsed = Set.empty
        , statusBarOpen = False
        , storageOpen = False
        , storageView = ApiData.NotAsked
        , streamedStorageView = Nothing
        , storageGroups = []
        , storageOrder = defaultStorageOrder
        , storageMoving = Set.empty
        , storageExpandedSteps = Set.empty
        , storageDeleteArmed = Set.empty
        , storageDeleteUpload = Nothing
        , storageQuery = ""
        , storageSort = SortStorageSize
        , storageFilter = FilterStorageAll
        , storageHelpOpen = False
        , storageFullscreen = False
        , storageList = defaultStorageList
        , backendConnection = BackendUp
        , statusBarScrollTop = 0
        , sidebarOpen = not flags.isNarrow
        , sidebarScroll = { top = False, left = False, right = False }
        , sidebarExpanded = Set.empty
        , projectRollups = Dict.empty
        , projectsRequest = 0
        , rollupRequests = Dict.empty
        , rollupInFlight = Dict.empty
        , tokenSession = Nothing
        , settingsPanel = { loaded = NotAsked, saving = False, error = Nothing, conflict = False }
        }


plainLineHeight : Int
plainLineHeight =
    17


type alias SidebarScroll =
    { top : Bool
    , left : Bool
    , right : Bool
    }


type alias ScrollMetrics =
    { scrollTop : Float
    , clientHeight : Float
    , scrollHeight : Float
    }


countLines : String -> Int
countLines text =
    String.foldl
        (\char count ->
            if char == '\n' then
                count + 1

            else
                count
        )
        1
        text


type alias FileView =
    { isViewing : Bool
    , zoom : Float
    , plainScrollTop : Float
    }


type SeekDirection
    = Before
    | After


type alias SeekWindow =
    { chunks : List FileChunk
    , loading : Maybe SeekDirection
    }


emptySeekWindow : SeekWindow
emptySeekWindow =
    { chunks = [], loading = Nothing }


insertChunk : SeekWindow -> FileChunk -> SeekWindow
insertChunk window chunk =
    let
        append existingChunks =
            case existingChunks of
                [ _, _, _ ] ->
                    List.drop 1 existingChunks ++ [ chunk ]

                _ ->
                    existingChunks ++ [ chunk ]

        updatedChunks =
            case ( List.head window.chunks, List.last window.chunks ) of
                ( Nothing, Nothing ) ->
                    [ chunk ]

                ( Just first, Just last ) ->
                    if List.any (\existing -> existing.startOffset == chunk.startOffset) window.chunks then
                        window.chunks

                    else if chunk.endOffset == first.startOffset then
                        List.take 3 (chunk :: window.chunks)

                    else if last.endOffset == chunk.startOffset then
                        append window.chunks

                    else
                        window.chunks

                _ ->
                    [ chunk ]
    in
    { chunks = updatedChunks, loading = Nothing }


windowLineCount : SeekWindow -> Int
windowLineCount window =
    case ( List.head window.chunks, List.last window.chunks ) of
        ( Just first, Just last ) ->
            max 1 (last.endLine - first.startLine + 1)

        _ ->
            1


windowStartOffset : SeekWindow -> Maybe Int
windowStartOffset window =
    List.head window.chunks |> Maybe.map .startOffset


windowEndOffset : SeekWindow -> Maybe Int
windowEndOffset window =
    List.last window.chunks |> Maybe.map .endOffset


windowEof : SeekWindow -> Bool
windowEof window =
    List.last window.chunks |> Maybe.unwrap False .eof


windowStartLine : SeekWindow -> Int
windowStartLine window =
    List.head window.chunks |> Maybe.unwrap 1 .startLine


type alias FileChunk =
    { content : String
    , startOffset : Int
    , endOffset : Int
    , startLine : Int
    , endLine : Int
    , eof : Bool
    }


type alias DirectoryFile =
    { content : ApiData String
    , size : Int
    , viewable : Bool
    , seekable : Bool
    , seekWindow : ApiData SeekWindow
    , mimeType : Maybe String
    , view : FileView
    , delimitedGrid : Maybe DelimitedGrid
    , plainLineCount : Int
    , isNew : Bool
    , isDeleted : Bool
    , availability : Availability
    }


type alias DirectoryFolder =
    { children : ApiData (Dict String DirectoryItem)
    , expanded : Bool
    , extras : ApiData (Dict String Value)
    , size : Maybe Int
    , mimeType : Maybe String
    , hasRewarming : Bool
    }


type DirectoryItem
    = File DirectoryFile
    | Folder DirectoryFolder


childrenHaveRewarming : ApiData (Dict String DirectoryItem) -> Bool
childrenHaveRewarming children_ =
    children_
        |> ApiData.toMaybe
        |> Maybe.unwrap False
            (Dict.foldl
                (\_ item found ->
                    found
                        || case item of
                            File file_ ->
                                isRewarming file_.availability

                            Folder child ->
                                child.hasRewarming
                )
                False
            )


withFolderChildren : ApiData (Dict String DirectoryItem) -> DirectoryFolder -> DirectoryFolder
withFolderChildren children_ folder_ =
    { folder_
        | children = children_
        , hasRewarming = childrenHaveRewarming children_
    }


hasFileChanges : DirectoryFile -> Bool
hasFileChanges file_ =
    file_.isNew || file_.isDeleted


srcFileChangePaths : List String -> DirectoryFolder -> List (List String)
srcFileChangePaths =
    filePathsWhere hasFileChanges


filePathsWhere : (DirectoryFile -> Bool) -> List String -> DirectoryFolder -> List (List String)
filePathsWhere matches parent folder_ =
    folder_.children
        |> ApiData.toMaybe
        |> Maybe.unwrap []
            (Dict.toList
                >> List.concatMap
                    (\( name, item ) ->
                        let
                            path =
                                parent ++ [ name ]
                        in
                        case item of
                            File file_ ->
                                if matches file_ then
                                    [ path ]

                                else
                                    []

                            Folder child ->
                                filePathsWhere matches path child
                    )
            )


viewedFileContents : List String -> DirectoryFolder -> List ( List String, String )
viewedFileContents parent folder_ =
    folder_.children
        |> ApiData.toMaybe
        |> Maybe.unwrap []
            (Dict.toList
                >> List.concatMap
                    (\( name, item ) ->
                        let
                            path =
                                parent ++ [ name ]
                        in
                        case item of
                            File file_ ->
                                case ( file_.view.isViewing, file_.content ) of
                                    ( True, Success content ) ->
                                        [ ( path, content ) ]

                                    _ ->
                                        []

                            Folder child ->
                                viewedFileContents path child
                    )
            )


closeDirectoryFileViews : DirectoryFolder -> DirectoryFolder
closeDirectoryFileViews folder_ =
    withFolderChildren
        (ApiData.map (Dict.map (always closeDirectoryFileView)) folder_.children)
        folder_


closeDirectoryFileView : DirectoryItem -> DirectoryItem
closeDirectoryFileView item =
    case item of
        File file_ ->
            File { file_ | view = closeFileView file_.view }

        Folder child ->
            Folder (closeDirectoryFileViews child)


closeFileView : FileView -> FileView
closeFileView view_ =
    { view_ | isViewing = False }


discardDirectoryFileChanges : DirectoryFolder -> DirectoryFolder
discardDirectoryFileChanges folder_ =
    withFolderChildren
        (ApiData.map
            (Dict.toList
                >> List.filterMap
                    (\( name, item ) ->
                        case item of
                            File file_ ->
                                if file_.isNew then
                                    Nothing

                                else
                                    Just ( name, File { file_ | isDeleted = False, view = closeFileView file_.view } )

                            Folder child ->
                                Just ( name, Folder (discardDirectoryFileChanges child) )
                    )
                >> Dict.fromList
            )
            folder_.children
        )
        folder_


updateDirectoryChildren : Dict String DirectoryItem -> Dict String DirectoryItem -> Dict String DirectoryItem
updateDirectoryChildren fetched previous =
    Dict.union
        (Dict.map
            (\key fetchedItem ->
                case ( fetchedItem, Dict.get key previous ) of
                    ( File new, Just (File old) ) ->
                        File
                            { new
                                | content = old.content
                                , view = old.view
                                , delimitedGrid = old.delimitedGrid
                                , plainLineCount = old.plainLineCount
                                , isDeleted = old.isDeleted
                            }

                    ( Folder new, Just (Folder old) ) ->
                        Folder
                            { new
                                | children = old.children
                                , expanded = old.expanded
                                , extras = old.extras
                                , hasRewarming = old.hasRewarming
                            }

                    _ ->
                        fetchedItem
            )
            fetched
        )
        (Dict.filter (always directoryItemIsNew) previous)


directoryItemIsNew : DirectoryItem -> Bool
directoryItemIsNew item =
    case item of
        File file_ ->
            file_.isNew

        Folder _ ->
            False


type alias ColumnMeta =
    { columnType : Grid.ColumnType
    , nullable : Bool
    }


type alias TableMeta =
    { columns : List ColumnMeta
    }


type alias DelimitedGrid =
    { grid : Grid.State
    }


type alias TextContent =
    { text : String
    , lineCount : Int
    , delimitedGrid : Maybe DelimitedGrid
    , plainScrollTop : Float
    , plainViewportHeight : Float
    }


textContentFromFile : List String -> Maybe String -> String -> TextContent
textContentFromFile path mimeType text =
    { text = text
    , lineCount = countLines text
    , delimitedGrid = delimitedGridFromFile path mimeType text Nothing
    , plainScrollTop = 0
    , plainViewportHeight = 0
    }


isDelimitedPath : List String -> Bool
isDelimitedPath path =
    Maybe.isJust (detectDelimitedFile path Nothing)


type DelimitedFileKind
    = CsvFile
    | TsvFile


delimitedGridFromFile : List String -> Maybe String -> String -> Maybe TableMeta -> Maybe DelimitedGrid
delimitedGridFromFile path mimeType content mTableMeta =
    detectDelimitedFile path mimeType
        |> Maybe.andThen
            (\fileKind ->
                case Csv.Parser.parse { fieldSeparator = delimitedSeparator fileKind } content of
                    Ok (header :: rows) ->
                        Just (buildDelimitedGrid header rows mTableMeta)

                    _ ->
                        Nothing
            )


detectDelimitedFile : List String -> Maybe String -> Maybe DelimitedFileKind
detectDelimitedFile path mimeType =
    let
        fileName =
            path
                |> List.reverse
                |> List.head
                |> Maybe.withDefault ""
                |> String.toLower

        normalizedMimeType =
            mimeType
                |> Maybe.withDefault ""
                |> String.toLower
    in
    if String.endsWith ".tsv" fileName || String.startsWith "text/tab-separated-values" normalizedMimeType then
        Just TsvFile

    else if String.endsWith ".csv" fileName || String.startsWith "text/csv" normalizedMimeType || String.startsWith "application/csv" normalizedMimeType then
        Just CsvFile

    else
        Nothing


delimitedSeparator : DelimitedFileKind -> Char
delimitedSeparator fileKind =
    case fileKind of
        CsvFile ->
            ','

        TsvFile ->
            '\t'


buildDelimitedGrid : List String -> List (List String) -> Maybe TableMeta -> DelimitedGrid
buildDelimitedGrid header rows mTableMeta =
    let
        columnCount =
            (header :: rows)
                |> List.map List.length
                |> List.foldl max 0

        normalizedHeader =
            padDelimitedCells columnCount header

        normalizedRows =
            List.map (padDelimitedCells columnCount) rows

        effectiveColMetas =
            case mTableMeta of
                Just meta ->
                    meta.columns
                        ++ List.repeat (max 0 (columnCount - List.length meta.columns)) { columnType = Grid.Text, nullable = True }

                Nothing ->
                    List.repeat columnCount { columnType = Grid.Text, nullable = False }

        maxCharsByColumn =
            maxLengthsByColumn normalizedRows normalizedHeader

        delimitedColumns =
            List.map2 Tuple.pair normalizedHeader maxCharsByColumn
                |> List.indexedMap
                    (\index ( title, maxChars ) ->
                        let
                            colMeta =
                                List.getAt index effectiveColMetas
                                    |> Maybe.withDefault { columnType = Grid.Text, nullable = True }
                        in
                        { id = "column-" ++ String.fromInt index
                        , title =
                            if String.isEmpty (String.trim title) then
                                "Column " ++ String.fromInt (index + 1)

                            else
                                title
                        , width = delimitedColumnWidth maxChars
                        , type_ = colMeta.columnType
                        }
                    )
    in
    { grid = Grid.init delimitedColumns (List.map Array.fromList normalizedRows)
    }


padDelimitedCells : Int -> List String -> List String
padDelimitedCells targetLength cells =
    if List.length cells >= targetLength then
        cells

    else
        cells ++ List.repeat (targetLength - List.length cells) ""


maxLengthsByColumn : List (List String) -> List String -> List Int
maxLengthsByColumn rows header =
    List.foldl
        (List.map2 max << List.map String.length)
        (List.map String.length header)
        rows


delimitedColumnWidth : Int -> Int
delimitedColumnWidth maxChars =
    max 88 ((maxChars + 2) * 9)


downstreamStepIds : Int -> Dict Int StepRecord -> Set Int
downstreamStepIds stepId steps_ =
    let
        dependents =
            Dict.foldl
                (\dependentId step acc ->
                    List.foldl
                        (\upstreamId -> Dict.update upstreamId (Just << Set.insert dependentId << Maybe.withDefault Set.empty))
                        acc
                        (List.concatMap stepArgStepIds (Dict.values step.args))
                )
                Dict.empty
                steps_

        visit frontier seen =
            case frontier of
                [] ->
                    seen

                current :: rest ->
                    let
                        fresh =
                            Dict.get current dependents
                                |> Maybe.unwrap [] Set.toList
                                |> List.filter (\id -> not (Set.member id seen))
                    in
                    visit (fresh ++ rest) (List.foldl Set.insert seen fresh)
    in
    Set.remove stepId (visit [ stepId ] Set.empty)


mergeSteps : Dict Int StepRecord -> Dict Int StepRecord -> Dict Int StepRecord
mergeSteps fetched previous =
    Dict.map
        (\id step ->
            case Dict.get id previous of
                Just old ->
                    { step
                        | runState = old.runState
                        , review = Maybe.orElse step.review old.review
                        , srcFiles = old.srcFiles
                        , srcFileWriting = old.srcFileWriting
                    }

                Nothing ->
                    step
        )
        fetched


mergeProjects : Dict Int ProjectRecord -> Dict Int ProjectRecord -> Dict Int ProjectRecord
mergeProjects fetched previous =
    Dict.map
        (\id project ->
            case Dict.get id previous of
                Just old ->
                    { project | presetSelect = old.presetSelect, templatesSelect = old.templatesSelect }

                Nothing ->
                    project
        )
        fetched


type alias ProjectIndex =
    { projects : Dict Int ProjectRecord
    , stepParents : Dict Int (List ( Int, ChildLink ))
    , folderParents : Dict Int (List ( Int, ChildLink ))
    , pathsFromRoot : Dict Int (List Int)
    }


indexProjects : Dict Int ProjectRecord -> ProjectIndex
indexProjects projects =
    let
        addParent parentId link =
            Dict.update link.id (\existing -> Just (( parentId, link ) :: Maybe.withDefault [] existing))

        ( stepParents, folderParents ) =
            Dict.foldr
                (\parentId project acc ->
                    List.foldr
                        (\link ( steps, folders ) ->
                            case link.kind of
                                StepChild ->
                                    ( addParent parentId link steps, folders )

                                ProjectChild ->
                                    ( steps, addParent parentId link folders )
                        )
                        acc
                        project.children
                )
                ( Dict.empty, Dict.empty )
                projects
    in
    { projects = projects
    , stepParents = stepParents
    , folderParents = folderParents
    , pathsFromRoot = pathsFromRoot projects
    }


pathsFromRoot : Dict Int ProjectRecord -> Dict Int (List Int)
pathsFromRoot projects =
    let
        childIds id =
            Dict.get id projects
                |> Maybe.unwrap [] (childIdsOf ProjectChild)

        discover path childId ( paths, next ) =
            if Dict.member childId paths then
                ( paths, next )

            else
                let
                    childPath =
                        path ++ [ childId ]
                in
                ( Dict.insert childId childPath paths, ( childId, childPath ) :: next )

        expand frontier paths =
            if List.isEmpty frontier then
                paths

            else
                let
                    ( expanded, next ) =
                        List.foldl (\( id, path ) acc -> List.foldl (discover path) acc (childIds id)) ( paths, [] ) frontier
                in
                expand (List.reverse next) expanded
    in
    expand [ ( Route.rootProjectId, [] ) ] (Dict.singleton Route.rootProjectId [])


parentLinks : ChildKind -> Int -> ProjectIndex -> List ( Int, ChildLink )
parentLinks kind id index =
    Dict.get id
        (case kind of
            StepChild ->
                index.stepParents

            ProjectChild ->
                index.folderParents
        )
        |> Maybe.withDefault []


isAncestorProject : ProjectIndex -> Int -> Int -> Bool
isAncestorProject index ancestorId targetId =
    let
        climb visited frontier =
            let
                parents =
                    List.concatMap (\id -> parentLinks ProjectChild id index) frontier
                        |> List.map Tuple.first
                        |> List.filter (\parentId -> not (Set.member parentId visited))
                        |> List.unique
            in
            if List.isEmpty parents then
                False

            else if List.member ancestorId parents then
                True

            else
                climb (List.foldl Set.insert visited parents) parents
    in
    targetId /= ancestorId && climb (Set.singleton targetId) [ targetId ]


applyTreeOp : TreeOp -> ( Dict Int ProjectRecord, Dict Int StepRecord ) -> ( Dict Int ProjectRecord, Dict Int StepRecord )
applyTreeOp op ( projects, steps ) =
    let
        dense children_ =
            List.indexedMap (\index link -> { link | sortKey = Just index }) children_

        changeChildren parentId change =
            ( Dict.update parentId (Maybe.map (\project -> { project | children = dense (change (sortChildLinks project.children)) })) projects, steps )

        removeChildFromAll ref =
            Dict.map (\_ project -> { project | children = List.filter (not << sameEntity ref) project.children }) projects
    in
    case op of
        LinkOp parentId ref ->
            changeChildren parentId
                (\children_ ->
                    if List.any (sameEntity ref) children_ then
                        children_

                    else
                        children_ ++ [ childLinkOf ref ]
                )

        UnlinkOp parentId ref ->
            changeChildren parentId (List.filter (not << sameEntity ref))

        OrderOp parentId refs ->
            changeChildren parentId
                (\children_ ->
                    List.filterMap (\wanted -> List.find (sameEntity wanted) children_) refs
                        ++ List.filter (\link -> not (List.any (sameEntity link) refs)) children_
                )

        HideOp parentId ref hidden_ ->
            changeChildren parentId
                (List.map
                    (\link ->
                        if sameEntity ref link then
                            { link | hidden = hidden_ }

                        else
                            link
                    )
                )

        DeleteOp ref ->
            case ref.kind of
                StepChild ->
                    ( removeChildFromAll ref, Dict.remove ref.id steps )

                ProjectChild ->
                    ( if ref.id == Route.rootProjectId then
                        projects

                      else
                        Dict.remove ref.id (removeChildFromAll ref)
                    , steps
                    )


applyTreeOps : List TreeOp -> ( Dict Int ProjectRecord, Dict Int StepRecord ) -> ( Dict Int ProjectRecord, Dict Int StepRecord )
applyTreeOps ops store =
    List.foldl applyTreeOp store ops


invertTreeOps : ( Dict Int ProjectRecord, Dict Int StepRecord ) -> List TreeOp -> List TreeOp
invertTreeOps before ops =
    let
        ( afterProjects, _ ) =
            applyTreeOps ops before

        parentOf op =
            case op of
                LinkOp parentId _ ->
                    Just parentId

                UnlinkOp parentId _ ->
                    Just parentId

                OrderOp parentId _ ->
                    Just parentId

                HideOp parentId _ _ ->
                    Just parentId

                DeleteOp _ ->
                    Nothing

        touchedParents =
            List.filterMap parentOf ops

        inverseFor parentId =
            let
                pre =
                    Dict.get parentId (Tuple.first before) |> Maybe.unwrap [] .children

                post =
                    Dict.get parentId afterProjects |> Maybe.unwrap [] .children

                removed =
                    List.filter (\link -> not (List.any (sameEntity link) post)) pre

                added =
                    List.filter (\link -> not (List.any (sameEntity link) pre)) post

                removedHiddenRestores =
                    List.filter .hidden removed
                        |> List.map (\link -> HideOp parentId (childRefOf link) True)

                hiddenRestores =
                    List.filterMap
                        (\link ->
                            List.find (sameEntity link) pre
                                |> Maybe.filter (\old -> old.hidden /= link.hidden)
                                |> Maybe.map (\old -> HideOp parentId (childRefOf link) old.hidden)
                        )
                        post

                preOrder =
                    List.map childRefOf (sortChildLinks pre)

                orderChanged =
                    preOrder /= List.map childRefOf (sortChildLinks post)

                inverseOrder =
                    if orderChanged then
                        [ OrderOp parentId preOrder ]

                    else
                        []
            in
            List.map (\link -> UnlinkOp parentId (childRefOf link)) added
                ++ List.map (\link -> LinkOp parentId (childRefOf link)) removed
                ++ removedHiddenRestores
                ++ hiddenRestores
                ++ inverseOrder
    in
    List.concatMap inverseFor (List.reverse (List.unique touchedParents))


type TrayState
    = TrayRunning Time.Posix
    | TraySaving Time.Posix
    | TrayQueued Time.Posix (Maybe String)
    | TrayStarting (Maybe Time.Posix)
    | TrayTransferring (Maybe Float)


type alias TrayStep =
    { stepId : Int
    , stepName : String
    , projectId : Maybe Int
    , state : TrayState
    , commits : List String
    }


getTraySteps : Model -> List TrayStep
getTraySteps (Model model) =
    let
        projects =
            ApiData.withDefault Dict.empty model.projects

        ratio done total =
            if total > 0 then
                Just (clamp 0 1 (toFloat done / toFloat total))

            else
                Nothing

        transfer stepId =
            case ( Dict.get stepId model.uploadProgress, Dict.get stepId model.ingestJobs |> Maybe.filter (.state >> (==) IngestRunning) ) of
                ( Just upload, _ ) ->
                    Just (TrayTransferring (ratio upload.sent upload.size))

                ( Nothing, Just job ) ->
                    Just (TrayTransferring (Maybe.join (Maybe.map2 ratio job.done job.total)))

                ( Nothing, Nothing ) ->
                    if Set.member stepId model.pendingIngestSteps then
                        Just (TrayTransferring Nothing)

                    else
                        Nothing

        transfers =
            (Dict.keys model.uploadProgress ++ Dict.keys model.ingestJobs ++ Set.toList model.pendingIngestSteps)
                |> List.filterMap (\stepId -> transfer stepId |> Maybe.map (\state -> ( stepId, state, [] )))

        activityState activity =
            case activity.phase of
                PhaseRunning ->
                    TrayRunning activity.since

                PhaseSaving ->
                    TraySaving activity.since

                PhaseQueued ->
                    TrayQueued activity.since activity.reason

                PhasePreparing ->
                    TrayStarting (Just activity.since)

        building =
            List.map (\activity -> ( activity.stepId, activityState activity, activity.commits )) model.activeSteps

        requestedRuns =
            model.steps
                |> Dict.filter (\_ step -> ApiData.unwrap False (.status >> (==) (Loading (Just StatusRunning))) step.runState)
                |> Dict.keys
                |> List.map (\stepId -> ( stepId, TrayStarting Nothing, [] ))

        routeProjectIds =
            case model.route.page of
                Route.Project params ->
                    params.projectPath

                _ ->
                    []

        entries =
            (transfers ++ building ++ requestedRuns)
                |> List.uniqueBy (\( stepId, _, _ ) -> stepId)

        entryStepIds =
            Set.fromList (List.map (\( stepId, _, _ ) -> stepId) entries)

        parentIdsByStep =
            Dict.foldl
                (\parentId project parents ->
                    List.foldl
                        (\link parents_ ->
                            if link.kind == StepChild && Set.member link.id entryStepIds then
                                Dict.update link.id (\parentIds -> Just (parentId :: Maybe.withDefault [] parentIds)) parents_

                            else
                                parents_
                        )
                        parents
                        project.children
                )
                Dict.empty
                projects

        containingProject stepId =
            Dict.get stepId parentIdsByStep
                |> Maybe.withDefault []
                |> List.sortBy
                    (\parentId ->
                        if List.member parentId routeProjectIds then
                            0

                        else
                            1
                    )
                |> List.head
                |> Maybe.andThen (\parentId -> Dict.get parentId projects)

        trayStep ( stepId, state, commits ) =
            Dict.get stepId model.steps
                |> Maybe.map
                    (\step ->
                        let
                            project =
                                containingProject stepId
                        in
                        { stepId = stepId
                        , stepName = step.name
                        , projectId = Maybe.map (.id >> Maybe.withDefault Route.rootProjectId) project
                        , state = state
                        , commits = commits
                        }
                    )
    in
    List.filterMap trayStep entries


getModalConfirm : Model -> ModalConfirmConfig
getModalConfirm (Model model) =
    model.modalConfirm


getReviewDraft : Model -> Maybe ReviewDraft
getReviewDraft (Model model) =
    model.reviewDraft


getSearchBox : Model -> SelectState ChildRef
getSearchBox (Model model) =
    model.searchBox


getStepSearch : Model -> StepSearchState
getStepSearch (Model model) =
    model.stepSearch


getSearchInfo : Model -> ApiData SearchInfo
getSearchInfo (Model model) =
    model.searchInfo


getRelatedSearch : Model -> RelatedSearchState
getRelatedSearch (Model model) =
    model.relatedSearch


getRelatedSearchDebounce : Model -> Debounce RelatedSearchJob
getRelatedSearchDebounce (Model model) =
    model.relatedSearchDebounce


type alias StorageRowMetrics =
    { height : Float
    , generation : Int
    }


type alias StorageListState =
    { scrollTop : Float
    , viewportHeight : Float
    , headerHeight : Float
    , width : Float
    , focusedRow : Maybe String
    , generation : Int
    , heights : Dict String StorageRowMetrics
    }


defaultStorageList : StorageListState
defaultStorageList =
    { scrollTop = 0
    , viewportHeight = 720
    , headerHeight = 0
    , width = 0
    , focusedRow = Nothing
    , generation = 0
    , heights = Dict.empty
    }


getStorageList : Model -> StorageListState
getStorageList (Model model) =
    model.storageList


type StorageRow
    = StorageGroupRow Int StorageGroup
    | StorageRevisionRow Int Int StorageGroup StorageRevision


type alias StorageRowView =
    { row : StorageRow
    , top : Float
    }


type alias StorageRowWindow =
    { totalHeight : Float
    , rendered : List StorageRowView
    }


storageRowOverscan : Float
storageRowOverscan =
    400


storageRevisionBucketSize : Int
storageRevisionBucketSize =
    32


storageRowKey : StorageRow -> String
storageRowKey row =
    case row of
        StorageGroupRow _ group ->
            "g" ++ String.fromInt group.stepId

        StorageRevisionRow _ _ group revision ->
            "r" ++ String.fromInt group.stepId ++ "-" ++ revision.revision


storageRowEstimatedHeight : StorageRow -> Float
storageRowEstimatedHeight row =
    case row of
        StorageGroupRow _ _ ->
            55

        StorageRevisionRow _ _ _ _ ->
            48


storageRowHeight : StorageListState -> StorageRow -> Float
storageRowHeight state row =
    case Dict.get (storageRowKey row) state.heights of
        Just metrics ->
            metrics.height

        Nothing ->
            storageRowEstimatedHeight row


storageVisibleGroups : Model -> List StorageGroup
storageVisibleGroups (Model model) =
    filterStorageGroups model.storageQuery model.storageFilter model.storageGroups
        |> orderStorageGroups model.storageSort model.storageOrder.stepIds


storageRowsForGroups : Set Int -> List StorageGroup -> List StorageRow
storageRowsForGroups expandedSteps groups =
    groups
        |> List.indexedMap
            (\groupIndex group ->
                StorageGroupRow groupIndex group
                    :: (if Set.member group.stepId expandedSteps then
                            List.indexedMap
                                (\revisionIndex -> StorageRevisionRow groupIndex revisionIndex group)
                                group.revisions

                        else
                            []
                       )
            )
        |> List.concat


storageRows : Model -> List StorageRow
storageRows (Model model) =
    storageRowsForGroups model.storageExpandedSteps (storageVisibleGroups (Model model))


storageRevisionBucket : StorageRow -> Maybe ( Int, Int )
storageRevisionBucket row =
    case row of
        StorageGroupRow _ _ ->
            Nothing

        StorageRevisionRow groupIndex revisionIndex _ _ ->
            Just ( groupIndex, revisionIndex // storageRevisionBucketSize )


storageRowWindow : StorageListState -> List StorageRow -> StorageRowWindow
storageRowWindow state rows =
    let
        heightOf row =
            storageRowHeight state row

        totalHeight =
            List.foldl (\row total -> total + heightOf row) 0 rows

        viewport =
            max 1 state.viewportHeight

        maxScroll =
            toFloat (max 0 (ceiling (totalHeight - viewport)))

        scrollTop =
            clamp 0 maxScroll state.scrollTop

        topThreshold =
            scrollTop - storageRowOverscan

        bottomThreshold =
            scrollTop + viewport + storageRowOverscan

        scanRow row acc =
            let
                height =
                    heightOf row

                endOffset =
                    acc.prefix + height

                started =
                    case acc.start of
                        Just _ ->
                            acc

                        Nothing ->
                            if endOffset > topThreshold then
                                { acc | start = Just acc.index, top = acc.prefix }

                            else
                                acc

                ended =
                    if acc.prefix < bottomThreshold then
                        { started | end = acc.index + 1 }

                    else
                        started

                focused =
                    case state.focusedRow of
                        Just focusedKey ->
                            if focusedKey == storageRowKey row then
                                { ended | focused = Just ( acc.index, acc.prefix ) }

                            else
                                ended

                        Nothing ->
                            ended
            in
            { focused
                | index = acc.index + 1
                , prefix = endOffset
            }

        scanned =
            List.foldl scanRow
                { index = 0
                , prefix = 0
                , start = Nothing
                , top = 0
                , end = 0
                , focused = Nothing
                }
                rows

        startIndex =
            Maybe.withDefault scanned.index scanned.start

        endIndex =
            max startIndex scanned.end

        inRawWindow index =
            (index >= startIndex && index < endIndex)
                || (case scanned.focused of
                        Just ( focusedIndex, _ ) ->
                            index == focusedIndex

                        Nothing ->
                            False
                   )

        indexedRows =
            List.indexedMap Tuple.pair rows

        renderedBuckets =
            indexedRows
                |> List.filterMap
                    (\( index, row ) ->
                        if inRawWindow index then
                            storageRevisionBucket row

                        else
                            Nothing
                    )
                |> Set.fromList

        includeRow index row =
            inRawWindow index
                || (case storageRevisionBucket row of
                        Just bucket ->
                            Set.member bucket renderedBuckets

                        Nothing ->
                            False
                   )

        ( _, reversedViews ) =
            List.foldl
                (\( index, row ) ( prefix, acc ) ->
                    let
                        nextPrefix =
                            prefix + heightOf row
                    in
                    if includeRow index row then
                        ( nextPrefix, { row = row, top = prefix } :: acc )

                    else
                        ( nextPrefix, acc )
                )
                ( 0, [] )
                indexedRows
    in
    { totalHeight = totalHeight
    , rendered = List.reverse reversedViews
    }


storageScrollDeltaAfterHeights : StorageListState -> List StorageRow -> Dict String StorageRowMetrics -> Float
storageScrollDeltaAfterHeights state rows newHeights =
    let
        oldHeightOf row =
            storageRowHeight state row

        newState =
            { state | heights = newHeights }

        newHeightOf row =
            storageRowHeight newState row

        oldTotal =
            List.foldl (\row total -> total + oldHeightOf row) 0 rows

        viewport =
            max 1 state.viewportHeight

        oldMax =
            toFloat (max 0 (ceiling (oldTotal - viewport)))

        oldScroll =
            clamp 0 oldMax state.scrollTop

        anchorScan row ( oldPrefix, accumulatedDelta, found ) =
            if found then
                ( oldPrefix, accumulatedDelta, True )

            else
                let
                    oldHeight =
                        oldHeightOf row

                    oldEnd =
                        oldPrefix + oldHeight
                in
                if oldEnd > oldScroll then
                    ( oldEnd, accumulatedDelta, True )

                else
                    ( oldEnd
                    , accumulatedDelta + (newHeightOf row - oldHeight)
                    , False
                    )
    in
    if oldMax > 0 && oldScroll >= oldMax - 0.5 then
        let
            newTotal =
                List.foldl (\row total -> total + newHeightOf row) 0 rows
        in
        toFloat (max 0 (ceiling (newTotal - viewport))) - oldMax

    else
        let
            ( _, deltaAbove, _ ) =
                List.foldl anchorScan ( 0, 0, False ) rows
        in
        deltaAbove
