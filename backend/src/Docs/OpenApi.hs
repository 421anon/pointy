{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Docs.OpenApi (pointyOpenApi) where

import Agent.Git (AgentGitState, AgentSessionView, AgentUsage)
import Agent.Session (AgentSession, AgentSessionSummary, AgentTurn, PreparedApply, StoredAreaCapture)
import Api (API)
import ApiTypes (DynamicJson)
import Control.Lens (ALens', cloneLens, imap, (%~), (&), (.~), (?~), _Just)
import Data.Aeson (object)
import qualified Data.ByteString as BS
import Data.OpenApi hiding (Header)
import Data.Text (Text, pack)
import Data.Typeable (Typeable)
import GHC.Exts (fromList, toList)
import GHC.TypeLits (KnownSymbol)
import Handlers.Agent (ApplyRequest, AutoApplyRequest, RenameSessionRequest, SessionRequest, TurnRequest)
import Handlers.Settings (SettingsDocument)
import Handlers.TokenAuth (TokenLoginForm, TokenSession)
import ProjectTree (ChildRef, ProjectFields, TreeOp)
import Handlers.Autocomplete (AutocompleteRequest)
import ColdProvider (ColdStatus)
import Handlers.History (HistoryEntry, HistoryView)
import Handlers.RevisionRestore (RestoreRequest)
import Handlers.StepInputs (ColdInputsView)
import Handlers.Scratch (ScratchEntry, ScratchListing, ScratchRootResponse, ScratchWrapRequest)
import Handlers.SrcFiles (UserRepoInfo)
import Handlers.StepReview (ReviewRequest, StepComparison, StepReviewReport)
import Handlers.ChatSearch (ChatSearchRequest, ChatSearchResponse)
import Handlers.StepSearch (StepSearchInfo, StepSearchRequest, StepSearchResponse)
import StorageBus (RevisionBatch, RevisionRefusal, StorageBlocker, StorageCapacity, StorageRevision, StorageView)
import Handlers.Store (ArtifactStatus, ByteOffset, DirEntry, FileChunk, LineOffset)
import Network.HTTP.Media ((//))
import Servant
import Servant.Multipart (MultipartData, MultipartForm', Tmp)
import Servant.OpenApi (HasOpenApi (..))
import Servant.Types.SourceT (SourceT)
import StepLog (StepLogView)

instance ToSchema DynamicJson where
    declareNamedSchema _ = pure (NamedSchema (Just "DynamicJson") (mempty & example ?~ object []))

instance ToSchema ProjectFields where
    declareNamedSchema _ =
        pure . NamedSchema (Just "ProjectFields") $
            mempty
                & type_ ?~ OpenApiObject
                & required .~ ["name"]
                & properties .~ fromList [("name", stringField), ("preset", stringField), ("templates", arrayOf stringField)]
                & description ?~ "A project's name and exactly one of preset or templates."

instance ToSchema ChildRef where
    declareNamedSchema _ =
        pure . NamedSchema (Just "ChildRef") $
            mempty
                & oneOf ?~ [childSchema "step" [("id", integerField)], childSchema "project" [("id", integerField)]]
                & description ?~ "A step or project child of a project."

instance ToSchema TreeOp where
    declareNamedSchema _ = do
        fieldsSchema <- declareSchemaRef (Proxy :: Proxy ProjectFields)
        refSchema <- declareSchemaRef (Proxy :: Proxy ChildRef)
        pure . NamedSchema (Just "TreeOp") $
            mempty
                & type_ ?~ OpenApiObject
                & required .~ ["op"]
                & properties
                    .~ fromList
                        [ ("op", Inline (mempty & type_ ?~ OpenApiString & description ?~ "One of update, link, unlink, order, hide, delete."))
                        , ("project", integerField)
                        , ("parent", integerField)
                        , ("child", refSchema)
                        , ("children", arrayOf refSchema)
                        , ("hidden", Inline (mempty & type_ ?~ OpenApiBoolean))
                        , ("fields", fieldsSchema)
                        ]
                & description ?~ "One project tree operation: update {project,fields}; link or unlink {parent,child}; order {parent,children}; hide {parent,child,hidden}; delete {child}."

instance {-# OVERLAPPING #-} ToSchema (SourceT IO BS.ByteString) where
    declareNamedSchema _ =
        pure . NamedSchema (Just "StreamingBody") $
            mempty
                & type_ ?~ OpenApiString
                & format ?~ "binary"
                & description ?~ "Streaming response body."

instance {-# OVERLAPPING #-} (Typeable hs) => ToSchema (Headers hs (SourceT IO BS.ByteString)) where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy (SourceT IO BS.ByteString))

instance {-# OVERLAPPING #-} forall sym a. (KnownSymbol sym, ToParamSchema a) => HasOpenApi (CaptureAll sym a :> Raw) where
    toOpenApi _ = toOpenApi (Proxy :: Proxy (Capture sym a :> Get '[OctetStream] FileDownload))

instance forall sub. (HasOpenApi sub) => HasOpenApi (MultipartForm' '[] Tmp (MultipartData Tmp) :> sub) where
    toOpenApi _ =
        toOpenApi (Proxy :: Proxy sub)
            & allOperations . requestBody ?~ Inline multipartRequestBody

data FileDownload

instance ToSchema FileDownload where
    declareNamedSchema _ =
        pure . NamedSchema (Just "FileDownload") $
            mempty
                & type_ ?~ OpenApiString
                & format ?~ "binary"

multipartRequestBody :: RequestBody
multipartRequestBody =
    mempty
        & content
            .~ fromList
                [
                    ( "multipart" // "form-data"
                    , mempty & schema ?~ Inline uploadFormSchema
                    )
                ]

uploadFormSchema :: Schema
uploadFormSchema =
    mempty
        & type_ ?~ OpenApiObject
        & properties .~ [("files", Inline filesField)]
        & required .~ ["files"]
  where
    filesField =
        mempty
            & type_ ?~ OpenApiArray
            & items ?~ OpenApiItemsObject (Inline binaryFile)
    binaryFile = mempty & type_ ?~ OpenApiString & format ?~ "binary"


stringField :: Referenced Schema
stringField = Inline (mempty & type_ ?~ OpenApiString)

nullableField :: OpenApiType -> Referenced Schema
nullableField openApiType = Inline (mempty & type_ ?~ openApiType & nullable ?~ True)

integerField :: Referenced Schema
integerField = Inline (mempty & type_ ?~ OpenApiInteger)

numberField :: Referenced Schema
numberField = Inline (mempty & type_ ?~ OpenApiNumber)

boolField :: Referenced Schema
boolField = Inline (mempty & type_ ?~ OpenApiBoolean)

arrayOf :: Referenced Schema -> Referenced Schema
arrayOf itemSchema = Inline (mempty & type_ ?~ OpenApiArray & items ?~ OpenApiItemsObject itemSchema)

childSchema :: Text -> [(Text, Referenced Schema)] -> Referenced Schema
childSchema kind fields =
    Inline $
        mempty
            & type_ ?~ OpenApiObject
            & required .~ [kind]
            & properties .~ fromList [(kind, Inline (mempty & type_ ?~ OpenApiObject & required .~ ["id"] & properties .~ fromList fields))]

objectSchema :: Text -> [(Text, Referenced Schema)] -> NamedSchema
objectSchema typeName fields =
    NamedSchema (Just typeName) $
        mempty
            & type_ ?~ OpenApiObject
            & properties .~ fromList fields
            & required .~ map fst fields

imageField :: Referenced Schema
imageField = Inline (mempty & type_ ?~ OpenApiObject & required .~ ["mimeType", "data"] & properties .~ fromList [("mimeType", stringField), ("data", stringField)])

documentSizeField :: Referenced Schema
documentSizeField = Inline (mempty & type_ ?~ OpenApiObject & required .~ ["width", "height"] & properties .~ fromList [("width", integerField), ("height", integerField)])

selectionRectField :: Referenced Schema
selectionRectField = Inline (mempty & type_ ?~ OpenApiObject & required .~ ["x", "y", "width", "height"] & properties .~ fromList [("x", integerField), ("y", integerField), ("width", integerField), ("height", integerField)])

areaContextField :: Referenced Schema
areaContextField =
    Inline $
        mempty
            & type_ ?~ OpenApiObject
            & nullable ?~ True
            & required .~ ["heading", "svgLabel", "classes"]
            & properties .~ fromList [("heading", stringField), ("svgLabel", stringField), ("classes", arrayOf stringField)]
            & description ?~ "Nearest heading and SVG label (up to 200 characters each) and up to eight sampled CSS classes (64 characters each)."

capturedArtifactSchema :: Schema
capturedArtifactSchema =
    mempty
        & type_ ?~ OpenApiObject
        & required .~ ["projectPath", "stepId", "commit", "path"]
        & properties .~ fromList [("projectPath", arrayOf integerField), ("stepId", integerField), ("commit", stringField), ("path", arrayOf stringField)]
        & description ?~ "The artifact the area was captured from, as the parts of its permalink."

instance ToSchema StoredAreaCapture where
    declareNamedSchema _ =
        pure $
            objectSchema
                "StoredAreaCapture"
                [ ("overviewImage", integerField)
                , ("selectionImage", integerField)
                , ("documentSize", documentSizeField)
                , ("selectionRect", selectionRectField)
                , ("artifact", Inline (capturedArtifactSchema & nullable ?~ True))
                ]

instance ToSchema TurnRequest where
    declareNamedSchema _ =
        pure $
            objectSchema
                "TurnRequest"
                [ ("sessionId", stringField)
                , ("prompt", stringField)
                , ("images", arrayOf imageField)
                , ("areaCaptures", arrayOf (Inline (mempty & type_ ?~ OpenApiObject & required .~ ["overview", "selection", "documentSize", "selectionRect", "artifact"] & properties .~ fromList [("overview", imageField), ("selection", imageField), ("documentSize", documentSizeField), ("selectionRect", selectionRectField), ("artifact", Inline capturedArtifactSchema), ("context", areaContextField)] & description ?~ "A selected area of the embedded document: the whole document scaled down with the area outlined in red, the area at native resolution, their sizes and position in CSS pixels, and the artifact they were captured from.")))
                , ("currentProjectId", nullableField OpenApiInteger)
                , ("viewedArtifact", Inline (mempty & type_ ?~ OpenApiObject & nullable ?~ True & required .~ ["stepId", "commit", "path"] & properties .~ fromList [("stepId", integerField), ("commit", stringField), ("path", arrayOf stringField)]))
                , ("autoApply", boolField)
                , ("clientId", stringField)
                ]
                & schema . required .~ ["sessionId", "prompt"]

instance ToSchema SessionRequest where
    declareNamedSchema _ =
        pure $ objectSchema "SessionRequest" [("sessionId", stringField)]

instance ToSchema RenameSessionRequest where
    declareNamedSchema _ =
        pure $ objectSchema "RenameSessionRequest" [("sessionId", stringField), ("name", stringField)]

instance ToSchema TokenLoginForm where
    declareNamedSchema _ =
        pure $ objectSchema "TokenLoginForm" [("token", stringField), ("redirect", nullableField OpenApiString)]

instance ToSchema TokenSession where
    declareNamedSchema _ =
        pure $
            objectSchema "TokenSession" [("account", stringField), ("user", nullableField OpenApiString)]
                & schema . required .~ ["account", "user"]

instance ToSchema SettingsDocument where
    declareNamedSchema _ =
        pure . NamedSchema (Just "SettingsDocument") $
            mempty
                & type_ ?~ OpenApiObject
                & description ?~ "Settings as { form, values, version, providerKeyStatus } from GET and { version, values } for PUT. GET includes providerKeyStatus entries { name, env, set } and omits form fields listed by the settings command's omitPaths. A stale version answers 409; a settings command's exit 2 also answers 409."

instance ToSchema ApplyRequest where
    declareNamedSchema _ =
        pure $
            objectSchema "ApplyRequest" [("sessionId", stringField), ("autoApply", boolField), ("clientId", stringField)]
                & schema . required .~ ["sessionId", "autoApply"]

instance ToSchema AutoApplyRequest where
    declareNamedSchema _ =
        pure $ objectSchema "AutoApplyRequest" [("clientId", stringField), ("autoApply", boolField)]

instance ToSchema LineOffset where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Int)

instance ToSchema ByteOffset where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Int)

instance ToSchema ArtifactStatus
instance ToSchema DirEntry
instance ToSchema FileChunk

coldFileSchema :: Referenced Schema
coldFileSchema =
    Inline $
        mempty
            & type_ ?~ OpenApiObject
            & required .~ ["path", "size", "state"]
            & properties
                .~ fromList
                    [ ("path", stringField)
                    , ("size", integerField)
                    , ("state", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["offloaded", "offloading", "onloading", "failed"]))
                    , ("done", integerField)
                    , ("total", integerField)
                    , ("error", stringField)
                    ]
            & description ?~ "A file that is not local. `size` is the file's bytes; `done` and `total` are bytes, present while offloading or onloading; `error` is present when the last onload failed."

instance ToSchema ColdStatus where
    declareNamedSchema _ =
        pure . NamedSchema (Just "ColdStatus") $
            mempty
                & type_ ?~ OpenApiObject
                & required .~ ["files"]
                & properties
                    .~ fromList
                        [ ("files", arrayOf coldFileSchema)
                        , ("capacityBytes", integerField)
                        ]

instance ToSchema HistoryEntry where
    declareNamedSchema _ =
        pure $
            objectSchema
                "HistoryEntry"
                [ ("commit", stringField)
                , ("author", stringField)
                , ("committedAt", Inline (mempty & type_ ?~ OpenApiString & format ?~ "date-time"))
                , ("subject", stringField)
                , ("changes", arrayOf (Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["created", "definition", "source", "upstream", "output", "deleted"])))
                , ("current", boolField)
                , ("viewing", boolField)
                , ("name", nullableField OpenApiString)
                , ("kind", nullableField OpenApiString)
                , ("availability", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["available", "unavailable", "cold", "freezing", "rewarming", "failed", "unknown"]))
                , ("sameOutput", nullableField OpenApiBoolean)
                ]

instance ToSchema HistoryView where
    declareNamedSchema _ = do
        entrySchema <- declareSchemaRef (Proxy :: Proxy HistoryEntry)
        pure $ objectSchema "HistoryView" [("head", stringField), ("scanning", boolField), ("revisions", arrayOf entrySchema)]

instance ToSchema RestoreRequest where
    declareNamedSchema _ =
        pure $ objectSchema "RestoreRequest" [("commit", stringField), ("base", stringField)]

instance ToSchema ColdInputsView where
    declareNamedSchema _ =
        pure $
            objectSchema
                "ColdInputsView"
                [ ("blocked", arrayOf integerField)
                , ("sources", arrayOf sourceSchema)
                ]
      where
        sourceSchema =
            Inline $
                mempty
                    & type_ ?~ OpenApiObject
                    & required .~ ["step", "files"]
                    & properties
                        .~ fromList
                            [ ("step", integerField)
                            , ("files", arrayOf coldFileSchema)
                            ]
                    & description ?~ "An upstream step whose output holds files read by the run that are still offloaded."

instance ToSchema StorageBlocker where
    declareNamedSchema _ =
        pure . NamedSchema (Just "StorageBlocker") $
            mempty
                & oneOf ?~ [stepBlockerSchema, errorBlockerSchema]
                & description ?~ "A step that directly reads the output, or an error that prevents telling which steps read it."
      where
        stepBlockerSchema =
            Inline $
                mempty
                    & type_ ?~ OpenApiObject
                    & required .~ ["kind", "step", "name", "state"]
                    & properties
                        .~ fromList
                            [ ("kind", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["step"]))
                            , ("step", integerField)
                            , ("name", stringField)
                            , ("state", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["running", "queued"]))
                            ]
        errorBlockerSchema =
            Inline $
                mempty
                    & type_ ?~ OpenApiObject
                    & required .~ ["kind", "message"]
                    & properties
                        .~ fromList
                            [ ("kind", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["error"]))
                            , ("message", stringField)
                            ]

instance ToSchema StorageRevision where
    declareNamedSchema _ = do
        blockerSchema <- declareSchemaRef (Proxy :: Proxy StorageBlocker)
        let nullableBlocker =
                Inline (mempty & type_ ?~ OpenApiObject & nullable ?~ True & allOf ?~ [blockerSchema])
        pure $
            objectSchema
                "StorageRevision"
                [ ("step", integerField)
                , ("name", stringField)
                , ("currentName", nullableField OpenApiString)
                , ("current", boolField)
                , ("kind", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["derived", "download", "upload"]))
                , ("revision", stringField)
                , ("committedAt", stringField)
                , ("local", integerField)
                , ("cold", integerField)
                , ("state", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["local", "offloading", "onloading", "failed", "cold", "unknown"]))
                , ("done", integerField)
                , ("total", integerField)
                , ("error", nullableField OpenApiString)
                , ("blocked", nullableBlocker)
                ]

instance ToSchema StorageCapacity where
    declareNamedSchema _ =
        pure $
            objectSchema
                "StorageCapacity"
                [ ("kind", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["filesystem", "quota"]))
                , ("label", stringField)
                , ("totalBytes", integerField)
                , ("usedBytes", integerField)
                , ("availableBytes", integerField)
                ]

instance ToSchema StorageView where
    declareNamedSchema _ = do
        revisionSchema <- declareSchemaRef (Proxy :: Proxy StorageRevision)
        capacitySchema <- declareSchemaRef (Proxy :: Proxy StorageCapacity)
        let nullableCapacity =
                Inline (mempty & type_ ?~ OpenApiObject & nullable ?~ True & allOf ?~ [capacitySchema])
        pure $
            objectSchema
                "StorageView"
                [ ("coldConfigured", boolField)
                , ("local", integerField)
                , ("cold", integerField)
                , ("capacity", nullableCapacity)
                , ("coldCapacity", nullableCapacity)
                , ("scanning", boolField)
                , ("scanned", integerField)
                , ("history", integerField)
                , ("revisionCount", integerField)
                , ("revisions", arrayOf revisionSchema)
                , ("error", nullableField OpenApiString)
                , ("updatedAt", stringField)
                ]

instance ToSchema RevisionRefusal where
    declareNamedSchema _ =
        pure $
            objectSchema
                "RevisionRefusal"
                [ ("revision", stringField)
                , ("message", stringField)
                ]

instance ToSchema RevisionBatch where
    declareNamedSchema _ = do
        refusalSchema <- declareSchemaRef (Proxy :: Proxy RevisionRefusal)
        pure $
            objectSchema
                "RevisionBatch"
                [ ("applied", arrayOf stringField)
                , ("refused", arrayOf refusalSchema)
                ]

instance ToSchema StepLogView where
    declareNamedSchema _ =
        pure $
            objectSchema
                "StepLogView"
                [ ("failed", buildSchema)
                , ("via", arrayOf buildSchema)
                , ("reason", nullableField OpenApiString)
                , ("output", stringField)
                , ("log", stringField)
                , ("domain", nullableField OpenApiString)
                , ("kind", nullableField OpenApiString)
                , ("commit", nullableField OpenApiString)
                , ("stale", Inline (mempty & type_ ?~ OpenApiBoolean))
                , ("jobId", nullableField OpenApiString)
                , ("occurredAt", nullableField OpenApiString)
                ]
      where
        buildSchema =
            Inline $
                mempty
                    & type_ ?~ OpenApiObject
                    & required .~ ["kind", "name"]
                    & properties
                        .~ fromList
                            [ ("kind", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["step", "package"]))
                            , ("name", stringField)
                            , ("stepId", integerField)
                            , ("stage", Inline (mempty & type_ ?~ OpenApiString & enum_ ?~ ["build", "typeCheck"]))
                            ]
                    & description ?~ "A build: a step (`stepId`, `stage` is its own computation `build` or its output check `typeCheck`) or a package."
instance ToSchema ScratchRootResponse where
    declareNamedSchema _ =
        pure $ objectSchema "ScratchRootResponse" [("root", nullableField OpenApiString)]

instance ToSchema ScratchEntry where
    declareNamedSchema _ =
        pure $
            objectSchema
                "ScratchEntry"
                [ ("name", stringField)
                , ("directory", Inline (mempty & type_ ?~ OpenApiBoolean))
                , ("size", nullableField OpenApiInteger)
                ]

instance ToSchema ScratchListing where
    declareNamedSchema _ = do
        entrySchema <- declareSchemaRef (Proxy :: Proxy ScratchEntry)
        pure $
            objectSchema
                "ScratchListing"
                [ ("path", stringField)
                , ("entries", Inline (mempty & type_ ?~ OpenApiArray & items ?~ OpenApiItemsObject entrySchema))
                ]

instance ToSchema ScratchWrapRequest where
    declareNamedSchema _ = pure $ objectSchema "ScratchWrapRequest" [("path", stringField)]

instance ToSchema UserRepoInfo
instance ToSchema AutocompleteRequest
instance ToSchema PreparedApply
instance ToSchema AgentSession
instance ToSchema AgentTurn
instance ToSchema AgentGitState
instance ToSchema AgentSessionSummary
instance ToSchema AgentSessionView
instance ToSchema AgentUsage

instance ToSchema ReviewRequest where
    declareNamedSchema _ =
        pure $ objectSchema "ReviewRequest" [("reviewedBy", stringField), ("reviewComments", stringField)]

instance ToSchema StepComparison where
    declareNamedSchema _ =
        pure $ objectSchema "StepComparison" [("comparison", stringField)]

instance ToSchema StepReviewReport where
    declareNamedSchema _ =
        pure $
            objectSchema
                "StepReviewReport"
                [("reviewedRevision", stringField), ("reviewedBy", stringField), ("reviewComments", stringField), ("reviewedStatus", stringField), ("reviewedStatusError", stringField), ("reviewedCertificate", stringField), ("comparison", stringField), ("comparisonDetail", stringField)]

pointyOpenApi :: OpenApi
pointyOpenApi =
    withPathTags $
        withPathSummaries $
            withoutAgentApi $
                toOpenApi (Proxy :: Proxy API)
                & info . title .~ "Pointy Backend API"
                & info . version .~ "1.0.0"
                & info . description ?~ "HTTP API served by the Pointy backend. All routes are mounted under the `/backend` prefix by the reverse proxy."
                & servers .~ ["/backend"]

withoutAgentApi :: OpenApi -> OpenApi
withoutAgentApi = paths %~ fromList . filter ((/= "agent") . firstPathSegment . fst) . toList

methodLenses :: [ALens' PathItem (Maybe Operation)]
methodLenses = [get, put, post, delete, options, head_, patch, trace]

withPathTags :: OpenApi -> OpenApi
withPathTags = paths %~ imap tagOperations
  where
    tagOperations path item = foldr setTags item methodLenses
      where
        section = firstPathSegment path
        setTags :: ALens' PathItem (Maybe Operation) -> PathItem -> PathItem
        setTags methodLens =
            cloneLens methodLens . _Just %~ \operation ->
                operation{_operationTags = fromList [section]}

firstPathSegment :: FilePath -> Text
firstPathSegment path =
    case takeWhile (/= '/') (dropWhile (== '/') path) of
        "" -> "root"
        segment -> pack segment

withPathSummaries :: OpenApi -> OpenApi
withPathSummaries = paths %~ imap nameOperations
  where
    nameOperations path item = foldr setSummary item methodLenses
      where
        setSummary :: ALens' PathItem (Maybe Operation) -> PathItem -> PathItem
        setSummary methodLens = cloneLens methodLens . _Just . summary ?~ pack path

instance ToSchema StepSearchRequest where
    declareNamedSchema _ =
        pure $
            objectSchema
                "StepSearchRequest"
                [ ("query", stringField)
                , ("exclude", arrayOf integerField)
                ]
                & schema . required .~ ["query"]

instance ToSchema StepSearchResponse where
    declareNamedSchema _ =
        pure $ objectSchema "StepSearchResponse" [("results", arrayOf (Inline (mempty & type_ ?~ OpenApiObject & properties .~ fromList [("step_id", integerField), ("similarity", numberField), ("relevance", nullableField OpenApiNumber)])))]

instance ToSchema StepSearchInfo where
    declareNamedSchema _ =
        pure $ objectSchema "StepSearchInfo" [("semantic", boolField), ("judge", boolField)]

instance ToSchema ChatSearchRequest where
    declareNamedSchema _ =
        pure $
            objectSchema
                "ChatSearchRequest"
                [ ("query", stringField)
                , ("exclude", arrayOf stringField)
                ]
                & schema . required .~ ["query"]

instance ToSchema ChatSearchResponse where
    declareNamedSchema _ =
        pure $ objectSchema "ChatSearchResponse" [("results", arrayOf (Inline (mempty & type_ ?~ OpenApiObject & properties .~ fromList [("session_id", stringField), ("similarity", numberField), ("relevance", nullableField OpenApiNumber)])))]
