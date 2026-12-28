module Api.Api exposing
    ( AutocompleteRequest
    , SeekAnchor(..)
    , batchProjectsUrl
    , createProject
    , createSrcFile
    , createStep
    , deleteSrcFile
    , deleteStorageRevision
    , deleteStorageRevisions
    , fetchAutocomplete
    , fetchArtifactStatus
    , fetchColdStatus
    , fetchCommitHash
    , fetchDirectoryContents
    , fetchExtras
    , fetchFileContents
    , fetchFileSeek
    , fetchNotices
    , fetchPresets
    , fetchProjectReviews
    , fetchProjectRollup
    , fetchProjects
    , fetchScratchListing
    , fetchScratchRoot
    , fetchSearchInfo
    , fetchSrcDirectoryContents
    , fetchSrcFileContents
    , fetchSrcFileSeek
    , fetchStepComparison
    , fetchStepConfig
    , fetchStepHistory
    , fetchStepHistoryDiff
    , fetchStepInputsCold
    , fetchStepLog
    , fetchStorage
    , fetchSettings
    , fetchTokenSession
    , fetchUserRepoInfo
    , offloadStorage
    , offloadStorageRevisions
    , offloadStorageStep
    , onloadStorageRevision
    , onloadStorageStep
    , onloadColdFile
    , onloadStepInputs
    , postTreeOps
    , refreshProjectStatus
    , removeReview
    , restoreStepHistory
    , reviewDiffUrl
    , reviewStep
    , runStep
    , saveRecord
    , saveSrcFile
    , searchSteps
    , srcFileDownloadUrl
    , srcFileRawUrl
    , stepFileBundleUrl
    , stepFileDownloadUrl
    , saveSettings
    , stopStep
    , uploadFiles
    , wrapScratch
    )

import Api.Decode as Decode
import Api.Encode as Encode
import ConfigForm
import Dict exposing (Dict)
import Extra.Http as ExtraHttp
import File exposing (File)
import Flow exposing (Flow)
import Http
import Json.Decode
import Json.Encode
import Maybe.Extra as Maybe
import Model.Core exposing (ArtifactAvailability, BaseRecord, ColdInputs, ColdStatus, DirectoryItem, FileChunk, Notice, ProjectRecord, ProjectRollup, ReviewComparison, ReviewDraft, ReviewReport, ScratchListing, StepHistory, StepLog, StepRecord, StorageBatch, StorageView, TreeOp)
import Model.Shadow exposing (Presets, StepConfig, StepType)
import Model.TableSpec as TableSpec exposing (TableSpec)
import Url.Builder as UrlBuilder


type alias AutocompleteRequest =
    { template : String
    , autocomplete : String
    , context : Dict String String
    , query : String
    , limit : Int
    }


type SeekAnchor
    = AtLine Int
    | AtOffset Int


seekQueryParams : SeekAnchor -> Int -> List UrlBuilder.QueryParameter
seekQueryParams anchor bytes_ =
    let
        anchorParam =
            case anchor of
                AtLine n ->
                    UrlBuilder.int "line" n

                AtOffset n ->
                    UrlBuilder.int "offset" n
    in
    [ anchorParam, UrlBuilder.int "bytes" bytes_ ]


collectionPath : TableSpec a -> String
collectionPath tableSpec =
    "/backend" ++ TableSpec.getApiPath tableSpec


recordUrl : TableSpec a -> Int -> String
recordUrl tableSpec id =
    collectionPath tableSpec ++ "?id=" ++ String.fromInt id


appendCommitQuery : String -> Maybe String -> String
appendCommitQuery url commit =
    case commit of
        Just c ->
            if String.contains "?" url then
                url ++ "&commit=" ++ c

            else
                url ++ "?commit=" ++ c

        Nothing ->
            url


stepFileQuery : Int -> Maybe String -> List UrlBuilder.QueryParameter
stepFileQuery stepId commit =
    UrlBuilder.int "id" stepId
        :: (case commit of
                Just c ->
                    [ UrlBuilder.string "commit" c ]

                Nothing ->
                    []
           )


stepFileDownloadUrl : Int -> Maybe String -> List String -> String
stepFileDownloadUrl stepId commit filePath =
    UrlBuilder.absolute [ "backend", "step-files", "download" ]
        (stepFileQuery stepId commit ++ [ UrlBuilder.string "path" (String.join "/" filePath) ])


srcFileRawUrl : Int -> Maybe String -> List String -> String
srcFileRawUrl id commit filePath =
    appendCommitQuery ("/backend/src-files/raw?id=" ++ String.fromInt id ++ "&path=" ++ String.join "/" filePath) commit


stepFileBundleUrl : Int -> String -> List String -> String
stepFileBundleUrl stepId commit filePath =
    UrlBuilder.absolute ([ "backend", "step-files", "bundle", String.fromInt stepId, commit ] ++ filePath) []


srcFileDownloadUrl : Int -> Maybe String -> List String -> String
srcFileDownloadUrl id commit filePath =
    appendCommitQuery ("/backend/src-files/download?id=" ++ String.fromInt id ++ "&path=" ++ String.join "/" filePath) commit


stringResponse : (String -> a) -> Http.Response String -> Result Http.Error a
stringResponse onSuccess response =
    case response of
        Http.BadUrl_ badUrl ->
            Err (Http.BadUrl badUrl)

        Http.Timeout_ ->
            Err Http.Timeout

        Http.NetworkError_ ->
            Err Http.NetworkError

        Http.BadStatus_ metadata body ->
            if metadata.statusCode == 401 || String.isEmpty (String.trim body) then
                Err (Http.BadStatus metadata.statusCode)

            else
                Err (Http.BadBody body)

        Http.GoodStatus_ _ body ->
            Ok (onSuccess body)


jsonResponse : Json.Decode.Decoder a -> Http.Response String -> Result Http.Error a
jsonResponse decoder response =
    stringResponse (Json.Decode.decodeString decoder >> Result.mapError (Json.Decode.errorToString >> Http.BadBody)) response
        |> Result.andThen identity


request : String -> String -> Http.Body -> Flow s (Result Http.Error ())
request method url body =
    Flow.lift <|
        Http.request
            { method = method
            , headers = []
            , url = url
            , body = body
            , expect = Http.expectStringResponse identity (stringResponse (always ()))
            , timeout = Nothing
            , tracker = Nothing
            }


stepAction : String -> Int -> Maybe String -> Flow s (Result Http.Error ())
stepAction action id commit =
    Flow.lift <|
        Http.post
            { url = appendCommitQuery ("/backend/" ++ action ++ "?id=" ++ String.fromInt id) commit
            , body = Http.emptyBody
            , expect = Http.expectStringResponse identity (stringResponse (always ()))
            }


reviewDiffUrl : Int -> Maybe String -> String
reviewDiffUrl id commit =
    appendCommitQuery ("/backend/step-review-diff?id=" ++ String.fromInt id) commit


fetchProjectReviews : Int -> String -> Flow s (Result Http.Error (Dict Int ReviewReport))
fetchProjectReviews projectId commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery ("/backend/project-review?project_id=" ++ String.fromInt projectId) (Just commit)
            , expect = Http.expectJson identity Decode.reviewReports
            }


fetchStepComparison : Int -> String -> String -> Flow s (Result Http.Error (Maybe ReviewComparison))
fetchStepComparison stepId revision commit =
    Flow.lift <|
        Http.get
            { url = UrlBuilder.absolute [ "backend", "step-comparison" ] [ UrlBuilder.int "id" stepId, UrlBuilder.string "revision" revision, UrlBuilder.string "commit" commit ]
            , expect = Http.expectJson identity Decode.stepComparison
            }


fetchStepHistory : Int -> Maybe String -> Flow s (Result Http.Error StepHistory)
fetchStepHistory id commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery ("/backend/step-history?id=" ++ String.fromInt id) commit
            , expect = Http.expectStringResponse identity (jsonResponse Decode.stepHistory)
            }


fetchStepHistoryDiff : Int -> String -> String -> Flow s (Result Http.Error String)
fetchStepHistoryDiff id commit base =
    Flow.lift <|
        Http.get
            { url =
                UrlBuilder.absolute [ "backend", "step-history", "diff" ]
                    [ UrlBuilder.int "id" id
                    , UrlBuilder.string "commit" commit
                    , UrlBuilder.string "base" base
                    ]
            , expect = Http.expectStringResponse identity (stringResponse identity)
            }


restoreStepHistory : Int -> String -> String -> Flow s (Result Http.Error ())
restoreStepHistory id commit base =
    request "POST"
        ("/backend/step-history/restore?id=" ++ String.fromInt id)
        (Http.jsonBody <|
            Json.Encode.object
                [ ( "commit", Json.Encode.string commit )
                , ( "base", Json.Encode.string base )
                ]
        )


fetchProjectRollup : Int -> Maybe String -> Flow s (Result Http.Error ProjectRollup)
fetchProjectRollup projectId commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery ("/backend/project-rollup?project_id=" ++ String.fromInt projectId) commit
            , expect = Http.expectJson identity Decode.projectRollup
            }


reviewStep : ReviewDraft -> Maybe String -> Flow s (Result Http.Error Bool)
reviewStep draft commit =
    Flow.lift <|
        Http.post
            { url = appendCommitQuery ("/backend/step-review?id=" ++ String.fromInt draft.stepId) commit
            , body = Http.jsonBody (Encode.reviewDraft draft)
            , expect =
                Http.expectStringResponse identity
                    (stringResponse identity
                        >> Result.andThen
                            (Json.Decode.decodeString Json.Decode.bool
                                >> Result.mapError (Json.Decode.errorToString >> Http.BadBody)
                            )
                    )
            }


removeReview : Int -> Flow s (Result Http.Error ())
removeReview id =
    request "DELETE" ("/backend/step-review?id=" ++ String.fromInt id) Http.emptyBody


createProject : StepConfig -> Int -> ProjectRecord -> Flow s (Result Http.Error ProjectRecord)
createProject stepConfig parentId record =
    Flow.lift <|
        Http.post
            { url = UrlBuilder.absolute [ "backend", "projects" ] [ UrlBuilder.int "parent_id" parentId ]
            , body = Http.jsonBody <| Encode.projectRecord record
            , expect = Http.expectJson identity (Json.Decode.map .record (Decode.projectDecode stepConfig))
            }


createStep : Maybe Int -> Maybe Int -> StepType -> StepRecord -> Flow s (Result Http.Error StepRecord)
createStep mProjectId mSourceId stepType record =
    let
        url =
            UrlBuilder.absolute [ "backend", "step" ]
                (List.filterMap identity
                    [ Maybe.map (UrlBuilder.int "project_id") mProjectId
                    , Maybe.map (UrlBuilder.int "source_id") mSourceId
                    ]
                )
    in
    Flow.lift <|
        Http.post
            { url = url
            , body = Http.jsonBody (Encode.stepValue stepType record)
            , expect = Http.expectJson identity (Decode.stepValueOnly stepType)
            }


saveRecord : TableSpec (BaseRecord a) -> BaseRecord a -> Flow s (Result Http.Error ())
saveRecord tableSpec record =
    Maybe.unwrap (Flow.pure <| Ok ())
        (\id ->
            request "PATCH" (recordUrl tableSpec id) (Http.jsonBody (TableSpec.getEncodeRecord tableSpec record))
        )
        record.id


uploadFiles : Int -> List File -> Flow s (Result Http.Error ())
uploadFiles stepId files =
    Flow.lift <|
        Http.request
            { method = "POST"
            , headers = []
            , url = "/backend/upload?id=" ++ String.fromInt stepId
            , body = Http.multipartBody (List.map (Http.filePart "files") files)
            , expect = Http.expectWhatever identity
            , timeout = Nothing
            , tracker = Just ("upload-" ++ String.fromInt stepId)
            }


fetchScratchRoot : Flow s (Result Http.Error (Maybe String))
fetchScratchRoot =
    Flow.lift <|
        Http.get
            { url = "/backend/scratch"
            , expect = Http.expectJson identity Decode.scratchRoot
            }


fetchScratchListing : String -> Flow s (Result Http.Error ScratchListing)
fetchScratchListing path =
    Flow.lift <|
        Http.request
            { method = "GET"
            , headers = []
            , url = UrlBuilder.absolute [ "backend", "scratch", "list" ] [ UrlBuilder.string "path" path ]
            , body = Http.emptyBody
            , expect =
                Http.expectStringResponse (Result.andThen identity)
                    (stringResponse (Json.Decode.decodeString Decode.scratchListing >> Result.mapError (Json.Decode.errorToString >> Http.BadBody)))
            , timeout = Nothing
            , tracker = Nothing
            }


wrapScratch : Int -> String -> Flow s (Result Http.Error ())
wrapScratch stepId path =
    request "POST"
        ("/backend/scratch/wrap?id=" ++ String.fromInt stepId)
        (Http.jsonBody (Json.Encode.object [ ( "path", Json.Encode.string path ) ]))


fetchProjects : Maybe String -> StepConfig -> Flow s (Result Http.Error (Dict Int Decode.ProjectDecode))
fetchProjects commit stepConfig =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery "/backend/projects" commit
            , expect = Http.expectStringResponse identity (jsonResponse (Decode.projectDecodes stepConfig))
            }


fetchStepConfig : Maybe String -> Flow s (Result Http.Error StepConfig)
fetchStepConfig commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery "/backend/step-config" commit
            , expect = Http.expectStringResponse identity (jsonResponse Decode.stepConfig)
            }


fetchPresets : Maybe String -> Flow s (Result Http.Error Presets)
fetchPresets commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery "/backend/presets" commit
            , expect = Http.expectStringResponse identity (jsonResponse Decode.presets)
            }


fetchAutocomplete : Maybe String -> AutocompleteRequest -> Flow s (Result Http.Error (List String))
fetchAutocomplete commit autocompleteRequest =
    Flow.lift <|
        Http.post
            { url = appendCommitQuery "/backend/autocomplete" commit
            , body =
                Http.jsonBody <|
                    Json.Encode.object
                        [ ( "template", Json.Encode.string autocompleteRequest.template )
                        , ( "autocomplete", Json.Encode.string autocompleteRequest.autocomplete )
                        , ( "context", Json.Encode.dict identity Json.Encode.string autocompleteRequest.context )
                        , ( "query", Json.Encode.string autocompleteRequest.query )
                        , ( "limit", Json.Encode.int autocompleteRequest.limit )
                        ]
            , expect = Http.expectJson identity (Json.Decode.list Json.Decode.string)
            }


fetchCommitHash : Flow s (Result Http.Error String)
fetchCommitHash =
    Flow.lift <|
        Http.get
            { url = "/backend/commit-hash"
            , expect = Http.expectString identity
            }


fetchSearchInfo : Flow s (Result Http.Error Decode.SearchInfo)
fetchSearchInfo =
    Flow.lift <|
        Http.get
            { url = "/backend/step-search/info"
            , expect = Http.expectJson identity Decode.searchInfo
            }


searchSteps : Maybe String -> { query : String, exclude : List Int } -> Flow s (Result Http.Error (List Decode.SearchResult))
searchSteps commit searchRequest =
    Flow.lift <|
        Http.post
            { url = appendCommitQuery "/backend/step-search" commit
            , body =
                Http.jsonBody <|
                    Json.Encode.object
                        [ ( "query", Json.Encode.string searchRequest.query )
                        , ( "exclude", Json.Encode.list Json.Encode.int searchRequest.exclude )
                        ]
            , expect = Http.expectJson identity Decode.searchResults
            }


batchProjectsUrl : String
batchProjectsUrl =
    "/backend/projects/batch"


postTreeOps : List TreeOp -> Flow s (Result Http.Error ())
postTreeOps ops =
    request "POST" batchProjectsUrl (Http.jsonBody (Encode.treeOps ops))


runStep : Int -> Maybe String -> Flow s (Result Http.Error ())
runStep id commit =
    stepAction "run-step" id commit


refreshProjectStatus : Int -> Maybe String -> Flow s (Result Http.Error ())
refreshProjectStatus projectId commit =
    request "POST" (appendCommitQuery ("/backend/project-status?project_id=" ++ String.fromInt projectId) commit) Http.emptyBody


stopStep : Int -> Maybe String -> Flow s (Result Http.Error ())
stopStep id commit =
    stepAction "stop-step" id commit


fetchStepLog : Int -> Maybe String -> Flow s (Result Http.Error StepLog)
fetchStepLog id commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery ("/backend/step-log?id=" ++ String.fromInt id) commit
            , expect = Http.expectStringResponse identity (jsonResponse Decode.stepLog)
            }


fetchStepInputsCold : Int -> Maybe String -> Flow s (Result Http.Error ColdInputs)
fetchStepInputsCold id commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery ("/backend/step-inputs/cold?id=" ++ String.fromInt id) commit
            , expect = Http.expectStringResponse identity (jsonResponse Decode.coldInputs)
            }


onloadStepInputs : Int -> Maybe String -> Flow s (Result Http.Error ColdInputs)
onloadStepInputs id commit =
    Flow.lift <|
        Http.request
            { method = "POST"
            , headers = []
            , url = appendCommitQuery ("/backend/step-inputs/onload?id=" ++ String.fromInt id) commit
            , body = Http.emptyBody
            , expect = Http.expectStringResponse identity (jsonResponse Decode.coldInputs)
            , timeout = Nothing
            , tracker = Nothing
            }


fetchNotices : Int -> Maybe String -> Flow s (Result Http.Error (List Notice))
fetchNotices id commit =
    Flow.lift <|
        Http.get
            { url = appendCommitQuery ("/backend/notices?id=" ++ String.fromInt id) commit
            , expect = Http.expectJson identity (Json.Decode.list Decode.notice)
            }


fetchDirectoryContents : Json.Decode.Decoder ( String, DirectoryItem ) -> Int -> Maybe String -> List String -> Flow s (Result Http.Error (Dict String DirectoryItem))
fetchDirectoryContents itemDecoder stepId commit folderPath =
    Flow.lift <|
        Http.get
            { url = UrlBuilder.absolute [ "backend", "step-files" ] (stepFileQuery stepId commit ++ [ UrlBuilder.string "path" (String.join "/" folderPath) ])
            , expect = Http.expectJson identity (Json.Decode.map Dict.fromList <| Json.Decode.list itemDecoder)
            }


fetchArtifactStatus : Int -> String -> List String -> Flow s (Result Http.Error ArtifactAvailability)
fetchArtifactStatus stepId commit filePath =
    Flow.lift <|
        Http.get
            { url =
                UrlBuilder.absolute [ "backend", "step-files", "artifact-status" ]
                    (stepFileQuery stepId (Just commit) ++ [ UrlBuilder.string "path" (String.join "/" filePath) ])
            , expect = Http.expectStringResponse identity (jsonResponse Decode.artifactAvailability)
            }


fetchColdStatus : Int -> Maybe String -> Flow s (Result Http.Error ColdStatus)
fetchColdStatus stepId commit =
    Flow.lift <|
        Http.get
            { url = UrlBuilder.absolute [ "backend", "step-files", "cold" ] (stepFileQuery stepId commit)
            , expect = Http.expectJson identity Decode.coldStatus
            }


onloadColdFile : Int -> Maybe String -> List String -> Flow s (Result Http.Error ())
onloadColdFile stepId commit path =
    request "POST"
        (UrlBuilder.absolute [ "backend", "step-files", "onload" ]
            (stepFileQuery stepId commit ++ [ UrlBuilder.string "path" (String.join "/" path) ])
        )
        Http.emptyBody


fetchExtras : Int -> Maybe String -> List String -> Flow s (Result Http.Error (Dict String Json.Decode.Value))
fetchExtras stepId commit folderPath =
    Flow.lift <|
        Http.get
            { url =
                UrlBuilder.absolute [ "backend", "step-files", "extras" ]
                    (stepFileQuery stepId commit
                        ++ [ UrlBuilder.string "path" (String.join "/" folderPath) ]
                    )
            , expect = Http.expectJson identity (Json.Decode.dict Json.Decode.value)
            }


fetchFileContents : Int -> Maybe String -> List String -> Flow s (Result Http.Error String)
fetchFileContents stepId commit filePath =
    Flow.lift <|
        Http.get
            { url = stepFileDownloadUrl stepId commit filePath
            , expect = Http.expectStringResponse identity (stringResponse identity)
            }


fetchFileSeek : Int -> Maybe String -> List String -> SeekAnchor -> Int -> Flow s (Result Http.Error FileChunk)
fetchFileSeek stepId commit filePath anchor bytes_ =
    Flow.lift <|
        Http.get
            { url =
                UrlBuilder.absolute [ "backend", "step-files", "seek" ]
                    (stepFileQuery stepId commit
                        ++ [ UrlBuilder.string "path" (String.join "/" filePath) ]
                        ++ seekQueryParams anchor bytes_
                    )
            , expect = Http.expectJson identity Decode.fileChunk
            }


fetchSrcFileSeek : Int -> Maybe String -> List String -> SeekAnchor -> Int -> Flow s (Result Http.Error FileChunk)
fetchSrcFileSeek recordId commit filePath anchor bytes_ =
    Flow.lift <|
        Http.get
            { url =
                UrlBuilder.absolute [ "backend", "src-files", "seek" ]
                    (stepFileQuery recordId commit
                        ++ [ UrlBuilder.string "path" (String.join "/" filePath) ]
                        ++ seekQueryParams anchor bytes_
                    )
            , expect = Http.expectJson identity Decode.fileChunk
            }


fetchTokenSession : Flow s (Maybe Model.Core.TokenSession)
fetchTokenSession =
    Flow.lift <|
        Http.get
            { url = "/backend/token-session"
            , expect = Http.expectJson Result.toMaybe Decode.tokenSession
            }


fetchSettings : Flow s (Result Http.Error Model.Core.LoadedSettings)
fetchSettings =
    Flow.lift <|
        Http.get
            { url = "/backend/settings"
            , expect = Http.expectStringResponse identity (jsonResponse Decode.loadedSettings)
            }


saveSettings : Model.Core.LoadedSettings -> Flow s Model.Core.SettingsSaveOutcome
saveSettings settings =
    Flow.lift <|
        Http.request
            { method = "PUT"
            , headers = []
            , url = "/backend/settings"
            , body = Http.jsonBody (Json.Encode.object [ ( "version", Json.Encode.string settings.version ), ( "values", ConfigForm.encode settings.form ) ])
            , expect = Http.expectStringResponse (Result.withDefault Model.Core.SettingsSaved) settingsSaveOutcome
            , timeout = Nothing
            , tracker = Nothing
            }


settingsSaveOutcome : Http.Response String -> Result Never Model.Core.SettingsSaveOutcome
settingsSaveOutcome response =
    Ok <|
        case ( response, stringResponse (always ()) response ) of
            ( _, Ok () ) ->
                Model.Core.SettingsSaved

            ( Http.BadStatus_ metadata _, Err error ) ->
                if metadata.statusCode == 409 then
                    Model.Core.SettingsConflict (ExtraHttp.errorMessage error)

                else
                    Model.Core.SettingsSaveFailed (ExtraHttp.errorMessage error)

            ( _, Err error ) ->
                Model.Core.SettingsSaveFailed (ExtraHttp.errorMessage error)


fetchUserRepoInfo : Flow s (Result Http.Error Model.Core.UserRepoInfo)
fetchUserRepoInfo =
    Flow.lift <|
        Http.get
            { url = "/backend/user-repo-info"
            , expect = Http.expectJson identity Decode.userRepoInfo
            }


fetchSrcDirectoryContents : Json.Decode.Decoder ( String, DirectoryItem ) -> Int -> Maybe String -> List String -> Flow s (Result Http.Error (Dict String DirectoryItem))
fetchSrcDirectoryContents itemDecoder id commit folderPath =
    Flow.lift <|
        Http.get
            { url =
                appendCommitQuery
                    ("/backend/src-files?id="
                        ++ String.fromInt id
                        ++ (if List.isEmpty folderPath then
                                ""

                            else
                                "&path=" ++ String.join "/" folderPath
                           )
                    )
                    commit
            , expect = Http.expectJson identity (Json.Decode.map Dict.fromList <| Json.Decode.list itemDecoder)
            }


fetchSrcFileContents : Int -> Maybe String -> List String -> Flow s (Result Http.Error String)
fetchSrcFileContents id commit filePath =
    Flow.lift <|
        Http.get
            { url = srcFileDownloadUrl id commit filePath
            , expect = Http.expectString identity
            }


srcFileRequest : String -> Int -> List String -> Http.Body -> Flow s (Result Http.Error ())
srcFileRequest method id filePath =
    request method <|
        UrlBuilder.absolute
            [ "backend", "src-files" ]
            [ UrlBuilder.int "id" id
            , UrlBuilder.string "path" (String.join "/" filePath)
            ]


saveSrcFile : Int -> List String -> String -> Flow s (Result Http.Error ())
saveSrcFile id filePath content =
    srcFileRequest "PUT" id filePath (Http.stringBody "text/plain; charset=utf-8" content)


createSrcFile : Int -> List String -> String -> Flow s (Result Http.Error ())
createSrcFile id filePath content =
    srcFileRequest "POST" id filePath (Http.stringBody "text/plain; charset=utf-8" content)


deleteSrcFile : Int -> List String -> Flow s (Result Http.Error ())
deleteSrcFile id filePath =
    srcFileRequest "DELETE" id filePath Http.emptyBody


fetchStorage : Flow s (Result Http.Error StorageView)
fetchStorage =
    Flow.lift <|
        Http.get
            { url = "/backend/storage"
            , expect = Http.expectJson identity Decode.storageView
            }


offloadStorage : Int -> String -> Flow s (Result Http.Error ())
offloadStorage stepId revision =
    request "POST"
        ("/backend/storage/offload?id=" ++ String.fromInt stepId ++ "&commit=" ++ revision)
        Http.emptyBody


offloadStorageStep : Int -> Flow s (Result Http.Error ())
offloadStorageStep stepId =
    request "POST"
        ("/backend/storage/offload-step?id=" ++ String.fromInt stepId)
        Http.emptyBody


onloadStorageRevision : Int -> String -> Flow s (Result Http.Error ())
onloadStorageRevision stepId revision =
    request "POST"
        ("/backend/storage/onload?id=" ++ String.fromInt stepId ++ "&commit=" ++ revision)
        Http.emptyBody


onloadStorageStep : Int -> Flow s (Result Http.Error ())
onloadStorageStep stepId =
    request "POST"
        ("/backend/storage/onload-step?id=" ++ String.fromInt stepId)
        Http.emptyBody


deleteStorageRevision : Int -> String -> Flow s (Result Http.Error ())
deleteStorageRevision stepId revision =
    request "POST"
        ("/backend/storage/delete?id=" ++ String.fromInt stepId ++ "&commit=" ++ revision)
        Http.emptyBody


deleteStorageRevisions : Int -> List String -> Flow s (Result Http.Error StorageBatch)
deleteStorageRevisions =
    storageRevisionBatch "delete-revisions"


offloadStorageRevisions : Int -> List String -> Flow s (Result Http.Error StorageBatch)
offloadStorageRevisions =
    storageRevisionBatch "offload-revisions"


storageRevisionBatch : String -> Int -> List String -> Flow s (Result Http.Error StorageBatch)
storageRevisionBatch action stepId revisions =
    Flow.lift <|
        Http.post
            { url = "/backend/storage/" ++ action ++ "?id=" ++ String.fromInt stepId
            , body = Http.jsonBody (Json.Encode.list Json.Encode.string revisions)
            , expect = Http.expectStringResponse identity (jsonResponse Decode.storageBatch)
            }
