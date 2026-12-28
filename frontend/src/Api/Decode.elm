module Api.Decode exposing (..)

import Api.ApiData exposing (ApiData(..))
import ConfigForm
import Dict exposing (Dict)
import Extra.Iso8601Fast as Iso8601Fast
import Http
import Json.Decode as Decode exposing (Decoder, maybe)
import Json.Decode.Pipeline exposing (custom, optional, required)
import Model.Core as Model exposing (ArtifactAvailability(..), DirectoryItem(..), FileView, Status(..), StepRecord, TemplateSource(..), blankProject, blankStep)
import Model.Shadow exposing (Artifact, Field, Preset, Presets, StepArgValue(..), StepConfig, StepConfigEntry, StepRef, StepType(..), Widget(..), WithSrcFiles(..))


userRepoInfo : Decoder Model.UserRepoInfo
userRepoInfo =
    Decode.succeed Model.UserRepoInfo
        |> required "url" Decode.string
        |> required "branch" Decode.string


loadedSettings : Decoder Model.LoadedSettings
loadedSettings =
    Decode.map2
        (\version ( form, statuses ) -> Model.LoadedSettings version form form statuses)
        (Decode.field "version" Decode.string)
        (Decode.map2 Tuple.pair
            ConfigForm.decoder
            (Decode.field "providerKeyStatus" (Decode.list providerKeyStatus))
        )


providerKeyStatus : Decoder Model.ProviderKeyStatus
providerKeyStatus =
    Decode.map3 Model.ProviderKeyStatus
        (Decode.field "name" Decode.string)
        (Decode.field "env" Decode.string)
        (Decode.field "set" Decode.bool)


tokenSession : Decoder Model.TokenSession
tokenSession =
    Decode.succeed Model.TokenSession
        |> required "account" Decode.string
        |> required "user" (Decode.nullable Decode.string)


type alias SearchInfo =
    { semantic : Bool
    , judge : Bool
    }


searchInfo : Decoder SearchInfo
searchInfo =
    Decode.succeed SearchInfo
        |> required "semantic" Decode.bool
        |> required "judge" Decode.bool


type alias SearchResult =
    { stepId : Int
    , similarity : Float
    , relevance : Maybe Float
    }


searchResults : Decoder (List SearchResult)
searchResults =
    Decode.field "results" (Decode.list searchResult)


searchResult : Decoder SearchResult
searchResult =
    Decode.succeed SearchResult
        |> required "step_id" Decode.int
        |> required "similarity" Decode.float
        |> optional "relevance" (maybe Decode.float) Nothing


snapshot : Decoder { projectId : Int, commit : String, steps : List { stepId : Int, status : Status, certificate : Maybe String } }
snapshot =
    Decode.succeed (\pid c s -> { projectId = pid, commit = c, steps = s })
        |> required "projectId" Decode.int
        |> required "commit" Decode.string
        |> required "steps"
            (Decode.list
                (Decode.succeed (\sid st mErr mCertificate -> { stepId = sid, status = applyError st mErr, certificate = mCertificate })
                    |> required "stepId" Decode.int
                    |> required "status" status
                    |> optional "error" (Decode.map Just Decode.string) Nothing
                    |> optional "certificate" (Decode.map Just Decode.string) Nothing
                )
            )


applyError : Status -> Maybe String -> Status
applyError st mErr =
    case st of
        StatusFailure _ ->
            StatusFailure mErr

        StatusInputsCold _ ->
            StatusInputsCold mErr

        StatusCertificationFailed _ ->
            StatusCertificationFailed mErr

        other ->
            other


status : Decoder Status
status =
    Decode.string
        |> Decode.andThen
            (\str ->
                case str of
                    "not-started" ->
                        Decode.succeed StatusNotStarted

                    "running" ->
                        Decode.succeed StatusRunning

                    "success" ->
                        Decode.succeed StatusSuccess

                    "failure" ->
                        Decode.succeed (StatusFailure Nothing)

                    "inputs-cold" ->
                        Decode.succeed (StatusInputsCold Nothing)

                    "built-not-certified" ->
                        Decode.succeed StatusBuiltNotCertified

                    "certification-failed" ->
                        Decode.succeed (StatusCertificationFailed Nothing)

                    _ ->
                        Decode.fail ("Unknown status: " ++ str)
            )


preset : Decoder Preset
preset =
    Decode.succeed Preset
        |> required "displayName" Decode.string
        |> optional "description" (maybe Decode.string) Nothing
        |> optional "sortKey" (maybe Decode.int) Nothing
        |> required "templates" (Decode.list Decode.string)


presets : Decoder Presets
presets =
    Decode.dict preset


stepValueOnlyFromConfig : StepConfig -> Decoder StepRecord
stepValueOnlyFromConfig stepConfig_ =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\typeName ->
                case Dict.get typeName stepConfig_ of
                    Just entry ->
                        stepValueOnly entry.stepType

                    Nothing ->
                        Decode.fail ("Unknown step type: " ++ typeName)
            )


stepValueOnly : StepType -> Decoder StepRecord
stepValueOnly stepType_ =
    Decode.succeed
        (\id name type_ note about args reviewedRevision reviewedBy comments lastModifiedAt createdAt ->
            let
                base =
                    blankStep type_
            in
            { base
                | id = Just id
                , name = name
                , note = note
                , about = about
                , review = Maybe.map (\revision -> { revision = revision, reviewedBy = reviewedBy, comments = comments, comparison = NotAsked }) reviewedRevision
                , args = args
                , lastModifiedAt = lastModifiedAt
                , createdAt = createdAt
            }
        )
        |> required "id" Decode.int
        |> required "name" Decode.string
        |> required "type" Decode.string
        |> optional "note" Decode.string ""
        |> optional "about" (Decode.list Decode.string) []
        |> required "args" (stepArgs stepType_)
        |> optional "reviewedRevision" (maybe Decode.string) Nothing
        |> optional "reviewedBy" Decode.string ""
        |> optional "reviewComments" Decode.string ""
        |> optional "lastModifiedAt" (maybe Iso8601Fast.decoder) Nothing
        |> optional "createdAt" (maybe Iso8601Fast.decoder) Nothing


stepDefs : List ( Model.ChildLink, Maybe StepRecord ) -> Dict Int StepRecord
stepDefs entries =
    List.filterMap (\( link, mDef ) -> Maybe.map (\def -> ( link.id, def )) mDef) entries
        |> Dict.fromList


type alias ProjectDecode =
    { record : Model.ProjectRecord
    , stepDefs : Dict Int StepRecord
    }


projectDecodes : StepConfig -> Decoder (Dict Int ProjectDecode)
projectDecodes stepConfig_ =
    Decode.dict (projectDecode stepConfig_)
        |> Decode.map
            (Dict.values
                >> List.filterMap (\decode -> Maybe.map (\id -> ( id, decode )) decode.record.id)
                >> Dict.fromList
            )


projectDecode : StepConfig -> Decoder ProjectDecode
projectDecode stepConfig_ =
    let
        resolveSource id_ mPreset mTemplates =
            case ( mPreset, mTemplates ) of
                ( Just _, Just _ ) ->
                    Err ("Project `" ++ String.fromInt id_ ++ "` cannot define both `preset` and `templates`.")

                ( Nothing, Nothing ) ->
                    Err ("Project `" ++ String.fromInt id_ ++ "` must define either `preset` or `templates`.")

                ( Just p, Nothing ) ->
                    Ok (FromPreset p)

                ( Nothing, Just ts ) ->
                    Ok (CustomTemplates ts)

        build fields source =
            { record =
                { blankProject
                    | id = Just fields.id
                    , name = fields.name
                    , children = Model.sortChildLinks (List.map Tuple.first fields.entries)
                    , templateSource = source
                    , validationErrors = fields.validationErrors
                    , lastModifiedAt = fields.lastModifiedAt
                    , createdAt = fields.createdAt
                }
            , stepDefs = stepDefs fields.entries
            }
    in
    Decode.succeed
        (\id name lastModifiedAt createdAt mPreset mTemplates entries validationErrors ->
            { id = id
            , name = name
            , lastModifiedAt = lastModifiedAt
            , createdAt = createdAt
            , mPreset = mPreset
            , mTemplates = mTemplates
            , entries = entries
            , validationErrors = validationErrors
            }
        )
        |> required "id" Decode.int
        |> required "name" Decode.string
        |> optional "lastModifiedAt" (maybe Iso8601Fast.decoder) Nothing
        |> optional "createdAt" (maybe Iso8601Fast.decoder) Nothing
        |> required "preset" (maybe Decode.string)
        |> required "templates" (maybe (Decode.list Decode.string))
        |> required "children" (Decode.list (childEntry stepConfig_))
        |> optional "validationErrors" (Decode.list Decode.string) []
        |> Decode.andThen
            (\fields ->
                case resolveSource fields.id fields.mPreset fields.mTemplates of
                    Ok source ->
                        Decode.succeed (build fields source)

                    Err msg ->
                        Decode.fail msg
            )


projectRollup : Decoder Model.ProjectRollup
projectRollup =
    Decode.succeed
        (\projectId children ->
            { projectId = projectId
            , children = children
            }
        )
        |> required "project_id" Decode.int
        |> required "children" (Decode.list rollupChild)


rollupChild : Decoder Model.RollupChild
rollupChild =
    Decode.succeed
        (\id steps_ statuses ->
            { id = id
            , steps = steps_
            , statuses = statuses
            }
        )
        |> required "id" Decode.int
        |> required "steps" Decode.int
        |> required "statuses" rollupStatuses


rollupStatuses : Decoder Model.RollupStatuses
rollupStatuses =
    Decode.succeed Model.RollupStatuses
        |> required "not-started" Decode.int
        |> required "running" Decode.int
        |> required "success" Decode.int
        |> required "failure" Decode.int
        |> required "inputs-cold" Decode.int
        |> required "built-not-certified" Decode.int
        |> required "certification-failed" Decode.int


childEntry : StepConfig -> Decoder ( Model.ChildLink, Maybe StepRecord )
childEntry stepConfig_ =
    let
        linkOf kind =
            Decode.succeed (\id hidden sortKey -> { kind = kind, id = id, hidden = hidden, sortKey = sortKey })
                |> required "id" Decode.int
                |> required "hidden" Decode.bool
                |> required "sortKey" (maybe Decode.int)
    in
    Decode.oneOf
        [ Decode.field "step"
            (Decode.map2 Tuple.pair
                (linkOf Model.StepChild)
                (Decode.field "def" (stepValueOnlyFromConfig stepConfig_) |> Decode.map Just)
            )
        , Decode.field "project"
            (Decode.map (\link -> ( link, Nothing )) (linkOf Model.ProjectChild))
        ]


reviewComparison : String -> Maybe String -> Decoder (Maybe (ApiData Model.ReviewComparison))
reviewComparison comparison detail =
    case comparison of
        "no-review" ->
            Decode.succeed Nothing

        "same-out-path" ->
            Decode.succeed (Just (Success Model.SameOutPath))

        "same-content" ->
            Decode.succeed (Just (Success Model.SameContent))

        "different-content" ->
            Decode.succeed (Just (Success Model.DifferentContent))

        "viewed-output-unbuilt" ->
            Decode.succeed (Just (Success Model.ViewedOutputUnbuilt))

        "reviewed-output-unbuilt" ->
            Decode.succeed (Just (Success Model.ReviewedOutputUnbuilt))

        "unresolvable" ->
            Decode.succeed (Just (Error (Http.BadBody (Maybe.withDefault "The review check failed." detail))))

        other ->
            Decode.fail ("Unknown step review comparison: " ++ other)


stepComparison : Decoder (Maybe Model.ReviewComparison)
stepComparison =
    Decode.field "comparison" Decode.string
        |> Decode.andThen (\comparison -> reviewComparison comparison Nothing)
        |> Decode.map (Maybe.andThen Api.ApiData.toMaybe)


reviewReport : Decoder Model.ReviewReport
reviewReport =
    Decode.succeed (\revision reviewedBy comments reviewedStatus_ reviewedStatusError reviewedCertificate comparison detail -> { revision = revision, reviewedBy = reviewedBy, comments = comments, reviewedStatus = Maybe.map (\status_ -> applyError status_ reviewedStatusError) reviewedStatus_, reviewedCertificate = reviewedCertificate, comparison = comparison, detail = detail })
        |> optional "reviewedRevision" (maybe Decode.string) Nothing
        |> optional "reviewedBy" Decode.string ""
        |> optional "reviewComments" Decode.string ""
        |> optional "reviewedStatus" (maybe status) Nothing
        |> optional "reviewedStatusError" (maybe Decode.string) Nothing
        |> optional "reviewedCertificate" (maybe Decode.string) Nothing
        |> required "comparison" Decode.string
        |> optional "comparisonDetail" (maybe Decode.string) Nothing
        |> Decode.andThen
            (\fields ->
                reviewComparison fields.comparison fields.detail
                    |> Decode.map
                        (\mComparison ->
                            { review = Maybe.map2 (\revision comparison -> { revision = revision, reviewedBy = fields.reviewedBy, comments = fields.comments, comparison = comparison }) fields.revision mComparison
                            , reviewedStatus = Maybe.andThen (always fields.reviewedStatus) mComparison
                            , reviewedCertificate = fields.reviewedCertificate
                            }
                        )
            )


reviewReports : Decoder (Dict Int Model.ReviewReport)
reviewReports =
    Decode.keyValuePairs reviewReport
        |> Decode.map (List.filterMap (\( key, outcome ) -> Maybe.map (\stepId -> ( stepId, outcome )) (String.toInt key)) >> Dict.fromList)


noticeSeverity : Decoder Model.NoticeSeverity
noticeSeverity =
    Decode.string
        |> Decode.andThen
            (\severity ->
                case severity of
                    "info" ->
                        Decode.succeed Model.Info

                    _ ->
                        Decode.fail ("Unknown notice severity: " ++ severity)
            )


notice : Decoder Model.Notice
notice =
    Decode.succeed
        (\field severity message ->
            { field = field
            , severity = severity
            , message = message
            }
        )
        |> optional "field" (maybe Decode.string) Nothing
        |> required "severity" noticeSeverity
        |> required "message" Decode.string


directoryItem : FileView -> Decoder ( String, DirectoryItem )
directoryItem fileView =
    Decode.succeed Tuple.pair
        |> required "isDir" Decode.bool
        |> optional "cold" Decode.bool False
        |> Decode.andThen
            (\( isDir, cold ) ->
                if isDir && not cold then
                    Decode.succeed
                        (\name size mimeType ->
                            ( name
                            , Folder
                                { children = NotAsked
                                , expanded = False
                                , extras = NotAsked
                                , size =
                                    if mimeType == Just "application/zip" then
                                        Just size

                                    else
                                        Nothing
                                , mimeType = mimeType
                                , hasRewarming = False
                                }
                            )
                        )
                        |> required "name" Decode.string
                        |> required "size" Decode.int
                        |> required "mimeType" (Decode.nullable Decode.string)

                else
                    Decode.succeed
                        (\name size viewable seekable mimeType ->
                            ( name
                            , File
                                { content = NotAsked
                                , size = size
                                , viewable = viewable
                                , seekable = seekable
                                , seekWindow = NotAsked
                                , mimeType = mimeType
                                , view = fileView
                                , delimitedGrid = Nothing
                                , plainLineCount = 1
                                , isNew = False
                                , isDeleted = False
                                , availability =
                                    if cold then
                                        Model.Cold

                                    else
                                        Model.Local
                                }
                            )
                        )
                        |> required "name" Decode.string
                        |> required "size" Decode.int
                        |> required "viewable" Decode.bool
                        |> optional "seekable" Decode.bool False
                        |> required "mimeType" (Decode.nullable Decode.string)
            )


fileChunk : Decoder Model.FileChunk
fileChunk =
    Decode.succeed Model.FileChunk
        |> required "content" Decode.string
        |> required "startOffset" Decode.int
        |> required "endOffset" Decode.int
        |> required "startLine" Decode.int
        |> required "endLine" Decode.int
        |> required "eof" Decode.bool


artifactAvailability : Decoder ArtifactAvailability
artifactAvailability =
    Decode.map2 Tuple.pair
        (Decode.field "artifactState" Decode.string)
        (Decode.maybe (Decode.field "artifactMessage" Decode.string))
        |> Decode.andThen
            (\( state, mMessage ) ->
                case state of
                    "ready" ->
                        Decode.succeed ArtifactReady

                    "not-built" ->
                        Decode.succeed ArtifactNotBuilt

                    "cold" ->
                        Decode.succeed (ArtifactCold (Maybe.withDefault "This artifact is frozen in cold storage." mMessage))

                    "missing-file" ->
                        Decode.succeed (ArtifactMissingFile (Maybe.withDefault "This file was not found in this revision's built output." mMessage))

                    "unresolvable" ->
                        Decode.succeed (ArtifactUnresolvable (Maybe.withDefault "Cannot evaluate this revision." mMessage))

                    other ->
                        Decode.fail ("Unknown artifact status: " ++ other)
            )


directoryItemGeneric : Decoder ( String, DirectoryItem )
directoryItemGeneric =
    directoryItem { isViewing = False, zoom = 1.0, plainScrollTop = 0 }


widget : Decoder Widget
widget =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "text" ->
                        Decode.map WText (maybe (Decode.field "hook" Decode.string))

                    "textarea" ->
                        Decode.succeed WTextarea

                    "code" ->
                        Decode.map WCode (Decode.field "language" Decode.string)

                    "command" ->
                        Decode.map WCommand (Decode.field "prefix" Decode.string)

                    "number" ->
                        Decode.succeed WNumber

                    "checkbox" ->
                        Decode.succeed WCheckbox

                    "select" ->
                        Decode.succeed (WSelect [])

                    "tokens" ->
                        Decode.map WTokens (maybe (Decode.field "hook" Decode.string))

                    "list" ->
                        Decode.succeed (WList (WText Nothing))

                    "step" ->
                        Decode.succeed (WStep emptyArtifact)

                    "steps" ->
                        Decode.succeed (WSteps emptyArtifact)

                    "record" ->
                        Decode.succeed (WRecord [])

                    "datetime" ->
                        Decode.succeed WDatetime

                    other ->
                        Decode.fail ("Unknown widget: " ++ other)
            )


emptyArtifact : Artifact
emptyArtifact =
    { accepts = Nothing, proven = Nothing, create = False }


artifact : Decoder Artifact
artifact =
    Decode.succeed Artifact
        |> required "accepts" (maybe (Decode.list Decode.string))
        |> optional "proven" (maybe (Decode.list Decode.string)) Nothing
        |> optional "create" Decode.bool False


option : Decoder ( String, String )
option =
    Decode.map2 (\value label -> ( value, Maybe.withDefault value label ))
        (Decode.field "value" Decode.string)
        (maybe (Decode.field "label" Decode.string))


fieldWidget : Decoder Widget
fieldWidget =
    Decode.map2 Tuple.pair (Decode.field "widget" widget) (Decode.field "shape" (Decode.field "kind" Decode.string))
        |> Decode.andThen
            (\( control, kind ) ->
                case ( control, kind ) of
                    ( WText hook, "text" ) ->
                        Decode.succeed (WText hook)

                    ( WTextarea, "text" ) ->
                        Decode.succeed WTextarea

                    ( WCode language, "text" ) ->
                        Decode.succeed (WCode language)

                    ( WCommand prefix, "text" ) ->
                        Decode.succeed (WCommand prefix)

                    ( WDatetime, "text" ) ->
                        Decode.succeed WDatetime

                    ( WNumber, "int" ) ->
                        Decode.succeed WNumber

                    ( WCheckbox, "bool" ) ->
                        Decode.succeed WCheckbox

                    ( WSelect _, "choice" ) ->
                        Decode.map WSelect (Decode.field "shape" (Decode.field "options" (Decode.list option)))

                    ( WTokens hook, "list" ) ->
                        Decode.map2 Tuple.pair
                            (Decode.field "shape" (Decode.field "element" (Decode.field "shape" (Decode.field "kind" Decode.string))))
                            (Decode.field "shape" (Decode.field "element" (Decode.field "widget" (maybe (Decode.field "hook" Decode.string)))))
                            |> Decode.andThen
                                (\( elementShape, elementHook ) ->
                                    if elementShape == "text" then
                                        Decode.succeed (WTokens (declaredHook hook elementHook))

                                    else
                                        Decode.fail "A token list needs a text element"
                                )

                    ( WList _, "list" ) ->
                        Decode.map WList (Decode.field "shape" (Decode.field "element" (Decode.lazy (\() -> fieldWidget))))

                    ( WSteps _, "list" ) ->
                        Decode.map WSteps (Decode.field "shape" (Decode.field "element" (Decode.field "shape" artifact)))

                    ( WStep _, "artifact" ) ->
                        Decode.map WStep (Decode.field "shape" artifact)

                    ( WRecord _, "record" ) ->
                        Decode.map WRecord (Decode.field "shape" (Decode.field "fields" (Decode.list (Decode.lazy (\() -> argField)))))

                    ( _, other ) ->
                        Decode.fail ("Unsupported value shape: " ++ other)
            )


declaredHook : Maybe String -> Maybe String -> Maybe String
declaredHook fieldHook elementHook =
    case fieldHook of
        Just _ ->
            fieldHook

        Nothing ->
            elementHook


argField : Decoder Field
argField =
    Decode.succeed Field
        |> required "name" Decode.string
        |> optional "label" (maybe Decode.string) Nothing
        |> optional "help" Decode.string ""
        |> optional "readOnly" Decode.bool False
        |> optional "path" (maybe (Decode.list Decode.string)) Nothing
        |> custom (Decode.lazy (\() -> fieldWidget))


uploadHash : Decoder StepArgValue
uploadHash =
    Decode.map TUploadHashValue (Decode.field "hash" Decode.string)


stepRef : Decoder StepRef
stepRef =
    Decode.succeed StepRef
        |> optional "path" (Decode.list Decode.int) []
        |> required "step" Decode.int


stepArgValue : Widget -> Decoder StepArgValue
stepArgValue widget_ =
    case widget_ of
        WNumber ->
            Decode.map TIntValue Decode.int

        WCheckbox ->
            Decode.map TBoolValue Decode.bool

        WSelect _ ->
            Decode.map TEnumValue Decode.string

        WTokens _ ->
            Decode.map (TListValue << List.map TStringValue) (Decode.list Decode.string)

        WList element ->
            Decode.list (Decode.lazy (\() -> stepArgValue element))
                |> Decode.map TListValue

        WStep _ ->
            Decode.map TStepValue stepRef

        WSteps _ ->
            Decode.map (TListValue << List.map TStepValue) (Decode.list stepRef)

        WRecord fields ->
            let
                fieldTypes =
                    Dict.fromList (List.map (\f -> ( f.name, f )) fields)

                decodeField fieldName fieldJson =
                    case Dict.get fieldName fieldTypes of
                        Nothing ->
                            Decode.fail ("Unknown record field: " ++ fieldName)

                        Just f ->
                            case Decode.decodeValue (Decode.lazy (\() -> stepArgValue f.widget)) fieldJson of
                                Ok value ->
                                    Decode.succeed value

                                Err err ->
                                    Decode.fail ("Invalid value for field '" ++ fieldName ++ "': " ++ Decode.errorToString err)
            in
            Decode.dict Decode.value
                |> Decode.andThen
                    (Dict.foldl
                        (\fieldName fieldJson ->
                            Decode.map2 (Dict.insert fieldName) (decodeField fieldName fieldJson)
                        )
                        (Decode.succeed Dict.empty)
                    )
                |> Decode.map TRecordValue

        _ ->
            Decode.map TStringValue Decode.string


stepArgs : StepType -> Decoder (Dict String StepArgValue)
stepArgs stepType_ =
    case stepType_ of
        FileUpload _ ->
            Decode.dict uploadHash

        Derivation fields _ ->
            stepArgsFromFields fields

        Download fields ->
            stepArgsFromFields fields


stepArgsFromFields : List Field -> Decoder (Dict String StepArgValue)
stepArgsFromFields fields =
    let
        fieldByName =
            Dict.fromList (List.map (\f -> ( f.name, f )) fields)

        pathHeads =
            List.filterMap (.argsPath >> Maybe.andThen List.head) fields

        valueFor raw f =
            case f.argsPath of
                Just argsPath ->
                    Decode.decodeValue (Decode.at argsPath Decode.value) raw

                Nothing ->
                    Decode.decodeValue (Decode.field f.name Decode.value) raw

        decodeField raw f =
            case valueFor raw f of
                Err _ ->
                    Decode.succeed Nothing

                Ok valueJson ->
                    case Decode.decodeValue (Decode.lazy (\() -> stepArgValue f.widget)) valueJson of
                        Ok value ->
                            Decode.succeed (Just value)

                        Err err ->
                            Decode.fail ("Invalid value for arg '" ++ f.name ++ "': " ++ Decode.errorToString err)
    in
    Decode.value
        |> Decode.andThen
            (\raw ->
                case Decode.decodeValue (Decode.dict Decode.value) raw of
                    Err err ->
                        Decode.fail ("Invalid args object: " ++ Decode.errorToString err)

                    Ok dict ->
                        let
                            unknown =
                                Dict.keys dict
                                    |> List.filter
                                        (\key ->
                                            not (Dict.member key fieldByName)
                                                && not (List.member key pathHeads)
                                        )
                        in
                        if List.isEmpty unknown then
                            fields
                                |> List.map (\f -> Decode.map (Maybe.map (Tuple.pair f.name)) (decodeField raw f))
                                |> List.foldl (\decoder acc -> Decode.map2 (::) decoder acc) (Decode.succeed [])
                                |> Decode.map (List.filterMap identity >> Dict.fromList)

                        else
                            Decode.fail ("Unknown step arg(s): " ++ String.join ", " unknown)
            )


stepConfig : Decoder StepConfig
stepConfig =
    Decode.field "version" Decode.int
        |> Decode.andThen
            (\version ->
                if version == 4 then
                    Decode.field "templates" (Decode.dict stepConfigEntry)

                else
                    Decode.fail ("Unsupported step-config version: " ++ String.fromInt version)
            )


stepConfigEntry : Decoder StepConfigEntry
stepConfigEntry =
    Decode.succeed
        (\stepType_ sortKey displayName description icon ->
            { stepType = stepType_
            , sortKey = sortKey
            , displayName = displayName
            , description = description
            , icon = icon
            }
        )
        |> custom stepType
        |> optional "sortKey" (maybe Decode.int) Nothing
        |> optional "displayName" (maybe Decode.string) Nothing
        |> optional "description" (maybe Decode.string) Nothing
        |> optional "icon" (maybe Decode.string) Nothing


stepType : Decoder StepType
stepType =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "derivation" ->
                        Decode.map2 Derivation
                            (Decode.field "fields" (Decode.list (Decode.lazy (\() -> argField))))
                            (Decode.maybe (Decode.field "withSrcFiles" withSrcFiles)
                                |> Decode.map (Maybe.withDefault WithoutSrcFiles)
                            )

                    "upload" ->
                        Decode.map FileUpload (maybe (Decode.field "accepts" (Decode.list Decode.string)))

                    "download" ->
                        Decode.map Download (Decode.field "fields" (Decode.list (Decode.lazy (\() -> argField))))

                    other ->
                        Decode.fail ("Unknown step kind: " ++ other)
            )


withSrcFiles : Decoder WithSrcFiles
withSrcFiles =
    Decode.bool
        |> Decode.map
            (\x ->
                if x then
                    WithSrcFiles

                else
                    WithoutSrcFiles
            )


ingestJobs : Decoder (List Model.IngestJob)
ingestJobs =
    Decode.field "jobs" (Decode.list ingestJob)


ingestJob : Decoder Model.IngestJob
ingestJob =
    Decode.succeed Model.IngestJob
        |> required "id" Decode.int
        |> required "stepId" Decode.int
        |> required "source" ingestSource
        |> optional "path" (Decode.nullable Decode.string) Nothing
        |> required "state" ingestState
        |> optional "done" (Decode.nullable Decode.int) Nothing
        |> optional "total" (Decode.nullable Decode.int) Nothing
        |> optional "hash" (Decode.nullable Decode.string) Nothing
        |> optional "error" (Decode.nullable Decode.string) Nothing


ingestSource : Decoder Model.IngestSource
ingestSource =
    Decode.string
        |> Decode.andThen
            (\source ->
                case source of
                    "upload" ->
                        Decode.succeed Model.IngestUpload

                    "scratch" ->
                        Decode.succeed Model.IngestScratch

                    other ->
                        Decode.fail ("Unknown ingest source: " ++ other)
            )


ingestState : Decoder Model.IngestState
ingestState =
    Decode.string
        |> Decode.andThen
            (\state ->
                case state of
                    "running" ->
                        Decode.succeed Model.IngestRunning

                    "succeeded" ->
                        Decode.succeed Model.IngestSucceeded

                    "failed" ->
                        Decode.succeed Model.IngestFailed

                    other ->
                        Decode.fail ("Unknown ingest state: " ++ other)
            )


clusterSnapshot : Decoder Model.ClusterSnapshot
clusterSnapshot =
    Decode.succeed Model.ClusterSnapshot
        |> required "status" clusterStatus
        |> optional "detail" (Decode.nullable Decode.string) Nothing
        |> required "activeSteps" (Decode.list stepActivity)


clusterStatus : Decoder Model.ClusterStatus
clusterStatus =
    Decode.string
        |> Decode.map
            (\reported ->
                case reported of
                    "available" ->
                        Model.ClusterAvailable

                    "degraded" ->
                        Model.ClusterDegraded

                    "unavailable" ->
                        Model.ClusterUnavailable

                    _ ->
                        Model.ClusterUnknown
            )


stepActivity : Decoder Model.StepActivity
stepActivity =
    Decode.succeed Model.StepActivity
        |> required "stepId" Decode.int
        |> required "phase" stepPhase
        |> required "since" Iso8601Fast.decoder
        |> optional "reason" (Decode.nullable Decode.string) Nothing
        |> required "commits" (Decode.list Decode.string)


stepPhase : Decoder Model.StepPhase
stepPhase =
    Decode.string
        |> Decode.andThen
            (\phase ->
                case phase of
                    "preparing" ->
                        Decode.succeed Model.PhasePreparing

                    "queued" ->
                        Decode.succeed Model.PhaseQueued

                    "running" ->
                        Decode.succeed Model.PhaseRunning

                    "saving" ->
                        Decode.succeed Model.PhaseSaving

                    other ->
                        Decode.fail ("Unknown step phase: " ++ other)
            )


scratchRoot : Decoder (Maybe String)
scratchRoot =
    Decode.maybe (Decode.field "root" Decode.string)


scratchListing : Decoder Model.ScratchListing
scratchListing =
    Decode.succeed Model.ScratchListing
        |> required "path" Decode.string
        |> required "entries" (Decode.list scratchEntry)


scratchEntry : Decoder Model.ScratchEntry
scratchEntry =
    Decode.succeed Model.ScratchEntry
        |> required "name" Decode.string
        |> required "directory" Decode.bool
        |> optional "size" (Decode.nullable Decode.int) Nothing


coldStatus : Decoder Model.ColdStatus
coldStatus =
    Decode.succeed Model.ColdStatus
        |> required "files" (Decode.list coldFile)


coldFile : Decoder Model.ColdFile
coldFile =
    Decode.map2 Model.ColdFile
        (Decode.field "path" coldPath)
        (Decode.field "state" Decode.string |> Decode.andThen coldFileState)


coldFileState : String -> Decoder Model.ColdFileState
coldFileState state =
    case state of
        "offloaded" ->
            Decode.succeed Model.Offloaded

        "offloading" ->
            Decode.map2 Model.Offloading (Decode.field "done" Decode.int) (Decode.field "total" Decode.int)

        "onloading" ->
            Decode.map2 Model.Onloading (Decode.field "done" Decode.int) (Decode.field "total" Decode.int)

        "failed" ->
            Decode.map Model.OnloadFailed (Decode.field "error" Decode.string)

        other ->
            Decode.fail ("unknown cold storage file state " ++ other)


coldPath : Decoder (List String)
coldPath =
    Decode.map (String.split "/" >> List.filter (not << String.isEmpty)) Decode.string


coldInputs : Decoder Model.ColdInputs
coldInputs =
    Decode.succeed Model.ColdInputs
        |> required "blocked" (Decode.list Decode.int)
        |> required "sources" (Decode.list coldInputSource)


coldInputSource : Decoder Model.ColdInputSource
coldInputSource =
    Decode.succeed Model.ColdInputSource
        |> required "step" Decode.int
        |> required "files" (Decode.list coldInputFile)


coldInputFile : Decoder Model.ColdInputFile
coldInputFile =
    Decode.succeed Model.ColdInputFile
        |> required "path" Decode.string
        |> required "size" Decode.int
        |> custom (Decode.field "state" Decode.string |> Decode.andThen coldFileState)


stepLog : Decoder Model.StepLog
stepLog =
    Decode.succeed Model.StepLog
        |> required "failed" buildRef
        |> required "via" (Decode.list buildRef)
        |> required "reason" (Decode.nullable Decode.string)
        |> required "output" Decode.string
        |> required "log" Decode.string
        |> optional "domain" (Decode.nullable Decode.string) Nothing
        |> optional "kind" (Decode.nullable Decode.string) Nothing
        |> optional "commit" (Decode.nullable Decode.string) Nothing
        |> optional "stale" Decode.bool False
        |> optional "jobId" (Decode.nullable Decode.string) Nothing
        |> optional "occurredAt" (Decode.nullable Decode.string) Nothing


buildRef : Decoder Model.Build
buildRef =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "step" ->
                        Decode.succeed Model.StepBuild
                            |> required "stepId" Decode.int
                            |> required "name" Decode.string
                            |> required "stage" stage

                    "package" ->
                        Decode.map Model.PackageBuild (Decode.field "name" Decode.string)

                    other ->
                        Decode.fail ("Unknown build kind: " ++ other)
            )


stage : Decoder Model.Stage
stage =
    Decode.string
        |> Decode.andThen
            (\value ->
                case value of
                    "build" ->
                        Decode.succeed Model.BuildStage

                    "typeCheck" ->
                        Decode.succeed Model.TypeCheckStage

                    other ->
                        Decode.fail ("Unknown build stage: " ++ other)
            )


storageView : Decoder Model.StorageView
storageView =
    Decode.succeed Model.StorageView
        |> required "coldConfigured" Decode.bool
        |> required "local" Decode.int
        |> required "cold" Decode.int
        |> required "capacity" (Decode.nullable storageCapacity)
        |> required "coldCapacity" (Decode.nullable storageCapacity)
        |> required "scanning" Decode.bool
        |> required "scanned" Decode.int
        |> required "history" Decode.int
        |> required "revisionCount" Decode.int
        |> required "revisions" (Decode.list storageRevision)
        |> optional "error" (maybe Decode.string) Nothing
        |> required "updatedAt" Iso8601Fast.decoder


storagePatch : Decoder Model.StoragePatch
storagePatch =
    Decode.succeed Model.StoragePatch
        |> required "coldConfigured" Decode.bool
        |> required "local" Decode.int
        |> required "cold" Decode.int
        |> required "capacity" (Decode.nullable storageCapacity)
        |> required "coldCapacity" (Decode.nullable storageCapacity)
        |> required "scanning" Decode.bool
        |> required "scanned" Decode.int
        |> required "history" Decode.int
        |> required "revisionCount" Decode.int
        |> optional "error" (maybe Decode.string) Nothing
        |> required "updatedAt" Iso8601Fast.decoder
        |> required "length" Decode.int
        |> required "changed" (Decode.list storagePatchChange)


storagePatchChange : Decoder ( Int, Model.StorageRevision )
storagePatchChange =
    Decode.map2 Tuple.pair
        (Decode.index 0 Decode.int)
        (Decode.index 1 storageRevision)


storageCapacity : Decoder Model.StorageCapacity
storageCapacity =
    Decode.succeed Model.StorageCapacity
        |> required "kind" (Decode.string |> Decode.andThen storageCapacityKind)
        |> required "label" Decode.string
        |> required "totalBytes" Decode.int
        |> optional "usedBytes" (maybe Decode.int) Nothing
        |> required "availableBytes" Decode.int


storageCapacityKind : String -> Decoder Model.StorageCapacityKind
storageCapacityKind kind =
    case kind of
        "filesystem" ->
            Decode.succeed Model.CapacityFilesystem

        "quota" ->
            Decode.succeed Model.CapacityQuota

        other ->
            Decode.fail ("unknown storage capacity kind " ++ other)


storageRevision : Decoder Model.StorageRevision
storageRevision =
    Decode.succeed Model.StorageRevision
        |> required "step" Decode.int
        |> required "name" Decode.string
        |> optional "currentName" (Decode.nullable Decode.string) Nothing
        |> optional "current" Decode.bool False
        |> required "revision" Decode.string
        |> required "kind" (Decode.string |> Decode.andThen storageKind)
        |> required "committedAt" Iso8601Fast.decoder
        |> required "local" Decode.int
        |> required "cold" Decode.int
        |> required "frees" Decode.int
        |> required "state" (Decode.string |> Decode.andThen storageState)
        |> required "done" Decode.int
        |> required "total" Decode.int
        |> optional "error" (maybe Decode.string) Nothing
        |> optional "blocked" (maybe storageBlocker) Nothing


storageBlocker : Decoder Model.StorageBlocker
storageBlocker =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "step" ->
                        Decode.succeed Model.StorageBlockerStep
                            |> required "step" Decode.int
                            |> required "name" Decode.string
                            |> required "state" Decode.string

                    "error" ->
                        Decode.map Model.StorageBlockerError (Decode.field "message" Decode.string)

                    other ->
                        Decode.fail ("unknown storage blocker kind " ++ other)
            )


storageBatch : Decoder Model.StorageBatch
storageBatch =
    Decode.succeed Model.StorageBatch
        |> required "applied" (Decode.list Decode.string)
        |> required "refused" (Decode.list storageRefusal)


storageRefusal : Decoder Model.StorageRefusal
storageRefusal =
    Decode.succeed Model.StorageRefusal
        |> required "revision" Decode.string
        |> required "message" Decode.string


storageKind : String -> Decoder Model.StorageKind
storageKind kind =
    case kind of
        "derived" ->
            Decode.succeed Model.StorageDerived

        "download" ->
            Decode.succeed Model.StorageDownload

        "upload" ->
            Decode.succeed Model.StorageUpload

        other ->
            Decode.fail ("unknown storage kind " ++ other)


storageState : String -> Decoder Model.StorageState
storageState state =
    case state of
        "local" ->
            Decode.succeed Model.StorageLocal

        "offloading" ->
            Decode.succeed Model.StorageOffloading

        "onloading" ->
            Decode.succeed Model.StorageOnloading

        "failed" ->
            Decode.succeed Model.StorageFailed

        "cold" ->
            Decode.succeed Model.StorageCold

        "unknown" ->
            Decode.succeed Model.StorageUnknown

        other ->
            Decode.fail ("unknown storage state " ++ other)


stepHistory : Decoder Model.StepHistory
stepHistory =
    Decode.succeed Model.StepHistory
        |> required "head" Decode.string
        |> required "scanning" Decode.bool
        |> required "revisions" (Decode.list stepHistoryRevision)


stepHistoryRevision : Decoder Model.StepHistoryRevision
stepHistoryRevision =
    Decode.succeed Model.StepHistoryRevision
        |> required "commit" Decode.string
        |> required "author" Decode.string
        |> required "committedAt" Decode.string
        |> required "subject" Decode.string
        |> required "name" (Decode.nullable Decode.string)
        |> required "kind" (Decode.nullable (Decode.string |> Decode.andThen storageKind))
        |> required "changes" (Decode.list (Decode.string |> Decode.andThen stepHistoryChange))
        |> required "availability" (Decode.string |> Decode.andThen outputAvailability)
        |> required "sameOutput" (Decode.nullable Decode.bool)
        |> required "current" Decode.bool
        |> required "viewing" Decode.bool


stepHistoryChange : String -> Decoder Model.StepHistoryChange
stepHistoryChange change =
    case change of
        "created" ->
            Decode.succeed Model.HistoryCreated

        "definition" ->
            Decode.succeed Model.HistoryDefinition

        "source" ->
            Decode.succeed Model.HistorySource

        "upstream" ->
            Decode.succeed Model.HistoryUpstream

        "output" ->
            Decode.succeed Model.HistoryOutput

        "deleted" ->
            Decode.succeed Model.HistoryDeleted

        other ->
            Decode.fail ("unknown history change " ++ other)


outputAvailability : String -> Decoder Model.OutputAvailability
outputAvailability availability =
    case availability of
        "available" ->
            Decode.succeed Model.OutputAvailable

        "unavailable" ->
            Decode.succeed Model.OutputUnavailable

        "cold" ->
            Decode.succeed Model.OutputCold

        "freezing" ->
            Decode.succeed Model.OutputFreezing

        "rewarming" ->
            Decode.succeed Model.OutputRewarming

        "failed" ->
            Decode.succeed Model.OutputFailed

        "unknown" ->
            Decode.succeed Model.OutputUnknown

        other ->
            Decode.fail ("unknown output availability " ++ other)
