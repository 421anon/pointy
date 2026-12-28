{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module Api (API) where

import Agent.Git (AgentSessionView, AgentUsage)
import Agent.Session (AgentSessionSummary, AgentTurn)
import ApiTypes (DynamicJson, RawJSON, Turtle)
import qualified Data.ByteString as BS
import Data.Map (Map)
import Data.Text (Text)
import Handlers.Agent (ApplyRequest, AutoApplyRequest, RenameSessionRequest, SessionRequest, TurnRequest)
import Handlers.Autocomplete (AutocompleteRequest)
import ColdProvider (ColdStatus)
import Handlers.History (HistoryView)
import Handlers.RevisionRestore (RestoreRequest)
import Handlers.Settings (SettingsDocument)
import Handlers.TokenAuth (SessionRedirect, TokenLoginForm, TokenSession)
import ProjectTree (ProjectFields, TreeOp)
import Handlers.Scratch (ScratchListing, ScratchRootResponse, ScratchWrapRequest)
import Handlers.SrcFiles (UserRepoInfo)
import Handlers.StepReview (ReviewRequest, StepComparison, StepReviewReport)
import Handlers.StepInputs (ColdInputsView)
import Handlers.ChatSearch (ChatSearchRequest, ChatSearchResponse)
import Handlers.StepSearch (StepSearchInfo, StepSearchRequest, StepSearchResponse)
import Handlers.Store (ArtifactStatus, DirEntry, FileChunk)
import StorageBus (RevisionBatch, StorageView)
import Servant
import Servant.Multipart (MultipartData, MultipartForm, Tmp)
import Servant.Types.SourceT (SourceT)
import Sse (EventStream, SseResponse)
import StepLog (StepLogView)

type ReqId = QueryParam' '[Required, Strict] "id" Int

type ReqProjectId = QueryParam' '[Required, Strict] "project_id" Int

type AcceptedText = Verb 'POST 202 '[PlainText] Text

type SseStream =
    StreamGet NoFraming EventStream SseResponse

type GetCommitHash =
    "commit-hash"
        :> Description "Returns the commit hash the user repository is currently checked out at."
        :> Get '[PlainText] Text

type GetUserRepoInfo =
    "user-repo-info"
        :> Description "Returns the configured user repository URL and branch."
        :> Get '[JSON] UserRepoInfo

type ListStepFiles =
    "step-files"
        :> Description "Lists files in a step's output directory."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam "path" FilePath
        :> Get '[JSON] [DirEntry]

type GetStepColdStatus =
    "step-files"
        :> "cold"
        :> Description "Lists the files of a step's output that are not local, with each one's cold storage state: offloaded, onloading with its progress, or failed with the error. Returns 503 when the cold storage provider cannot report a status."
        :> ReqId
        :> QueryParam "commit" Text
        :> Get '[JSON] ColdStatus

type OnloadStepFile =
    "step-files"
        :> "onload"
        :> Description "Asks the cold storage provider to start onloading one offloaded file of a step's output. Progress is reported by the cold status route."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> Post '[JSON] NoContent

type ListSrcFiles =
    "src-files"
        :> Description "Lists source files available to a step, optionally at a specific user-repo commit."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam "path" FilePath
        :> Get '[JSON] [DirEntry]

type UpdateSrcFile =
    "src-files"
        :> Description "Updates a source file and commits it to the user repository."
        :> ReqId
        :> QueryParam' '[Required] "path" FilePath
        :> ReqBody '[PlainText] Text
        :> Put '[JSON] NoContent

type CreateSrcFile =
    "src-files"
        :> Description "Creates a source file and commits it to the user repository."
        :> ReqId
        :> QueryParam' '[Required] "path" FilePath
        :> ReqBody '[PlainText] Text
        :> Post '[JSON] NoContent

type DeleteSrcFile =
    "src-files"
        :> Description "Deletes a source file and commits it to the user repository."
        :> ReqId
        :> QueryParam' '[Required] "path" FilePath
        :> Delete '[JSON] NoContent

type Autocomplete =
    "autocomplete"
        :> Description "Returns autocomplete suggestions for a field, evaluated against the user repository."
        :> QueryParam "commit" Text
        :> ReqBody '[JSON] AutocompleteRequest
        :> Post '[JSON] [Text]

type RunStep =
    "run-step"
        :> Description "Triggers a build of a step."
        :> ReqId
        :> QueryParam "commit" Text
        :> Post '[PlainText] NoContent

type StopStep =
    "stop-step"
        :> Description "Stops a running step build."
        :> ReqId
        :> QueryParam "commit" Text
        :> Post '[PlainText] NoContent

type StepLog =
    "step-log"
        :> Description "Returns the failed build behind a step's status: which build failed (the step itself, an upstream step, or a package), the builds linking it to the step, the output of the phases its template defines, and the full raw log."
        :> ReqId
        :> QueryParam "commit" Text
        :> Get '[JSON] StepLogView

type StepHistory =
    "step-history"
        :> ( Description "Lists a step's changes through the branch tip, including edits without a build. With a commit, also marks the step's version at that commit as viewing. Output availability is for this notebook now."
                :> ReqId
                :> QueryParam "commit" Text
                :> Get '[JSON] HistoryView
                :<|> "diff"
                    :> Description "Shows the Git diff from commit to base for the step definition and source files only."
                    :> ReqId
                    :> QueryParam' '[Required, Strict] "commit" Text
                    :> QueryParam' '[Required, Strict] "base" Text
                    :> Get '[PlainText] Text
                :<|> "restore"
                    :> Description "Restores the selected step definition and source files to the current branch. Refuses a stale base or a reviewed step."
                    :> ReqId
                    :> ReqBody '[JSON] RestoreRequest
                    :> Post '[JSON] NoContent
           )

type StepInputsCold =
    "step-inputs"
        :> "cold"
        :> Description "Lists the offloaded files that the run of a step reads, grouped by the step whose output holds them, together with the steps that refuse to start because of them."
        :> ReqId
        :> QueryParam "commit" Text
        :> Get '[JSON] ColdInputsView

type OnloadStepInputs =
    "step-inputs"
        :> "onload"
        :> Description "Starts copying back the offloaded inputs that the cold inputs route lists and returns their new status. Files already copying are skipped, so repeated calls are safe."
        :> ReqId
        :> QueryParam "commit" Text
        :> Post '[JSON] ColdInputsView

type CreateAgentSession =
    "agent"
        :> "session"
        :> Description "Creates a new agent session."
        :> Post '[JSON] AgentSessionView

type ListAgentSessions =
    "agent"
        :> "sessions"
        :> Description "Lists all agent sessions."
        :> Get '[JSON] [AgentSessionSummary]

type GetAgentSession =
    "agent"
        :> "session"
        :> Description "Returns a single agent session by id."
        :> Capture "id" Text
        :> Get '[JSON] AgentSessionView

type AgentTurnEndpoint =
    "agent"
        :> "turn"
        :> Description "Starts an agent turn in an existing session."
        :> ReqBody '[JSON] TurnRequest
        :> Post '[JSON] AgentTurn

type StopTurn =
    "agent"
        :> "stop"
        :> Description "Stops the agent turn running in a session."
        :> ReqBody '[JSON] SessionRequest
        :> Post '[JSON] AgentSessionView

type SteerTurn =
    "agent"
        :> "steer"
        :> Description "Sends steering input to the agent turn running in a session."
        :> ReqBody '[JSON] TurnRequest
        :> PostNoContent

type CompactSession =
    "agent"
        :> "compact"
        :> Description "Summarises a session's conversation to free context and returns the session."
        :> ReqBody '[JSON] SessionRequest
        :> Post '[JSON] AgentSessionView

type ApplyChanges =
    "agent"
        :> "apply"
        :> Description "Applies the agent's changes that are not applied yet. When the apply is refused, a turn starts that fixes the changes."
        :> ReqBody '[JSON] ApplyRequest
        :> Post '[JSON] AgentSessionView

type SetAutoApply =
    "agent"
        :> "auto-apply"
        :> Description "Sets whether the changes of the running agent turns that this client started are applied when they end."
        :> ReqBody '[JSON] AutoApplyRequest
        :> PostNoContent

type DiscardSession =
    "agent"
        :> "discard"
        :> Description "Discards the agent's changes that are not applied yet."
        :> ReqBody '[JSON] SessionRequest
        :> Post '[JSON] AgentSessionView

type ArchiveSession =
    "agent"
        :> "archive"
        :> Description "Archives an agent session."
        :> ReqBody '[JSON] SessionRequest
        :> Post '[JSON] AgentSessionView

type RenameSession =
    "agent"
        :> "rename"
        :> Description "Renames an agent session."
        :> ReqBody '[JSON] RenameSessionRequest
        :> Post '[JSON] AgentSessionView

type DeleteSession =
    "agent"
        :> "delete"
        :> Description "Permanently deletes an agent session."
        :> ReqBody '[JSON] SessionRequest
        :> Post '[JSON] NoContent

type AgentUsageEndpoint =
    "agent"
        :> "usage"
        :> Description "Returns aggregate counts of agent sessions by state."
        :> Get '[JSON] AgentUsage

type ChatSearch =
    "agent"
        :> "chat-search"
        :> Description "Returns chats related to a search query, ranked by embedding similarity and optionally filtered by the judge."
        :> ReqBody '[JSON] ChatSearchRequest
        :> Post '[JSON] ChatSearchResponse

type DownloadStepFile =
    "step-files"
        :> "download"
        :> Description "Downloads a single file from a step's output directory."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> StreamGet NoFraming OctetStream (Headers '[Header "Content-Disposition" Text, Header "Content-Length" Integer] (SourceT IO BS.ByteString))

type StepFileSeek =
    "step-files"
        :> "seek"
        :> Description "Returns a bounded file chunk. Specify exactly one of line or offset and a nonzero signed byte count: positive bytes read forward from the anchor; negative bytes read backward and end at the anchor."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> QueryParam "line" Int
        :> QueryParam "offset" Int
        :> QueryParam' '[Required] "bytes" Int
        :> Get '[JSON] FileChunk
type RawStepFile =
    "step-files"
        :> "raw"
        :> Description "Serves the raw bytes of a file from a step's output directory."
        :> ReqId
        :> QueryParam "commit" Text
        :> CaptureAll "segments" String
        :> Raw

type BundleStepFile =
    "step-files"
        :> "bundle"
        :> Description "Serves a raw file within an immutable step-output bundle."
        :> Capture "step-id" Int
        :> Capture "commit" Text
        :> CaptureAll "segments" String
        :> Raw

type StepFileExtras =
    "step-files"
        :> "extras"
        :> Description "Returns a step's JSON extras payload."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam "path" FilePath
        :> Get '[RawJSON] DynamicJson

type GetStepArtifactStatus =
    "step-files"
        :> "artifact-status"
        :> Description "Checks whether a file in a step's output directory at a commit is built, frozen in cold storage, missing from the built output, or unresolvable."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> Get '[JSON] ArtifactStatus

type DownloadSrcFile =
    "src-files"
        :> "download"
        :> Description "Downloads a single source file."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> StreamGet NoFraming OctetStream (Headers '[Header "Content-Disposition" Text, Header "Content-Length" Integer] (SourceT IO BS.ByteString))

type SrcFileSeek =
    "src-files"
        :> "seek"
        :> Description "Returns a bounded source-file chunk. Specify exactly one of line or offset and a nonzero signed byte count: positive bytes read forward from the anchor; negative bytes read backward and end at the anchor."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> QueryParam "line" Int
        :> QueryParam "offset" Int
        :> QueryParam' '[Required] "bytes" Int
        :> Get '[JSON] FileChunk

type RawSrcFile =
    "src-files"
        :> "raw"
        :> Description "Serves the raw bytes of a source file (inline, no download disposition) for preview rendering."
        :> ReqId
        :> QueryParam "commit" Text
        :> QueryParam' '[Required] "path" FilePath
        :> Raw

type GetProjects =
    "projects"
        :> Description "Returns every project keyed by id, including the root project 0, optionally at a specific user-repo commit. Each project lists its steps and subprojects in children; revisions written in the former steps format are converted to this shape."
        :> QueryParam "commit" Text
        :> Get '[RawJSON] DynamicJson

type GetProjectRollup =
    "project-rollup"
        :> Description "Returns, for every direct child project of a project in its effective order, the number of steps reachable below it and the counts of their statuses, recursively and counting each step once per child project, optionally at a specific user-repo commit."
        :> ReqProjectId
        :> QueryParam "commit" Text
        :> Get '[RawJSON] DynamicJson

type CreateProject =
    "projects"
        :> Description "Creates a project from its name and preset or templates, and appends it to the children of the parent project (the root project 0 by default) in one commit. Returns the evaluated project."
        :> QueryParam "parent_id" Int
        :> ReqBody '[JSON] ProjectFields
        :> Post '[RawJSON] DynamicJson

type UpdateProject =
    "projects"
        :> Description "Replaces a project's name and preset or templates; its children are left unchanged."
        :> ReqId
        :> ReqBody '[JSON] ProjectFields
        :> Patch '[JSON] NoContent

type BatchProjectOps =
    "projects"
        :> "batch"
        :> Description "Applies an ordered list of project tree operations (update, link, unlink, order, hide, delete) validated as a whole and written in one commit. Refuses to delete the root project 0, reviewed steps, or steps that remaining steps depend on. Validation failures return 409 with a human message; an empty list returns 400."
        :> ReqBody '[JSON] [TreeOp]
        :> Post '[JSON] NoContent

type Events =
    "events"
        :> Description "Streams the application's live state as server-sent events: a cluster-status and an ingest-jobs event on connect and on every change, step-status events with partial folder snapshots (the 256 most recent replayed on connect), full storage events on connect and on every change (pass storagePatch=1 to receive positional storage-patch events instead of full storage views after connect), and a heartbeat after 30 idle seconds."
        :> QueryParam "storagePatch" Int
        :> SseStream

type ProjectStatus =
    "project-status"
        :> Description "Re-evaluates a project's step statuses and broadcasts them on the step status stream."
        :> ReqProjectId
        :> QueryParam "commit" Text
        :> Post '[PlainText] NoContent

type GetStepConfig =
    "step-config"
        :> Description "Returns the step configuration defined in the user repository."
        :> QueryParam "commit" Text
        :> Get '[RawJSON] DynamicJson

type GetPresets =
    "presets"
        :> Description "Returns the field presets defined in the user repository."
        :> QueryParam "commit" Text
        :> Get '[RawJSON] DynamicJson

type UpdateStep =
    "step"
        :> Description "Updates an existing step record."
        :> ReqId
        :> ReqBody '[RawJSON] DynamicJson
        :> Patch '[JSON] NoContent

type CreateStep =
    "step"
        :> Description "Creates a step, optionally seeded from a source step."
        :> QueryParam "project_id" Int
        :> QueryParam "source_id" Int
        :> ReqBody '[RawJSON] DynamicJson
        :> Post '[RawJSON] DynamicJson

type GetProjectReview =
    "project-review"
        :> Description "Reports how every step in a project at one revision compares with its reviewed revision, together with that reviewed revision."
        :> ReqProjectId
        :> QueryParam "commit" Text
        :> Get '[JSON] (Map String StepReviewReport)

type GetStepComparison =
    "step-comparison"
        :> Description "Compares a step's output at revision with its output at commit, with the outcomes of a review comparison: revision takes the reviewed side and commit the viewed side."
        :> ReqId
        :> QueryParam' '[Required, Strict] "revision" Text
        :> QueryParam' '[Required, Strict] "commit" Text
        :> Get '[JSON] StepComparison

type ReviewStep =
    "step-review"
        :> Description "Records the viewed revision as a step's reviewed revision, together with who reviewed it and their comments, when there is no review or its output is unchanged. Returns whether the viewed output differs from the reviewed one."
        :> ReqId
        :> QueryParam "commit" Text
        :> ReqBody '[JSON] ReviewRequest
        :> Post '[JSON] Bool

type RemoveReview =
    "step-review"
        :> Description "Removes a step's review."
        :> ReqId
        :> Delete '[JSON] NoContent

type ReviewDiff =
    "step-review-diff"
        :> Description "Serves the diffoscope comparison of a step's reviewed output and the viewed revision's output (HEAD by default)."
        :> ReqId
        :> QueryParam "commit" Text
        :> Raw

type GetNotices =
    "notices"
        :> Description "Returns evaluation notices (warnings and errors) for a step."
        :> ReqId
        :> QueryParam "commit" Text
        :> Get '[RawJSON] DynamicJson

type Upload =
    "upload"
        :> Description "Stages files uploaded into a step's source directory and starts an ingest job."
        :> ReqId
        :> MultipartForm Tmp (MultipartData Tmp)
        :> AcceptedText

type GetScratchRoot =
    "scratch"
        :> Description "Returns the configured scratch directory root, or null when scratch is not configured."
        :> Get '[JSON] ScratchRootResponse

type ListScratch =
    "scratch"
        :> "list"
        :> Description "Lists the entries of a directory inside the scratch root, directories first."
        :> QueryParam "path" FilePath
        :> Get '[JSON] ScratchListing

type WrapScratch =
    "scratch"
        :> "wrap"
        :> Description "Starts an ingest job that wraps a directory inside the scratch root into a step."
        :> ReqId
        :> ReqBody '[JSON] ScratchWrapRequest
        :> AcceptedText

type AgentTurnStream =
    "agent"
        :> "turn"
        :> Capture "id" Text
        :> "stream"
        :> Description "Streams output of an agent turn as server-sent events. Each chunk carries the log offset after it as its event id; a Last-Event-ID header, or else an offset query parameter, resumes the log from that offset."
        :> Header "Last-Event-ID" Int
        :> QueryParam "offset" Int
        :> SseStream

type AgentTurnImage =
    "agent"
        :> "turn"
        :> Capture "id" Text
        :> "image"
        :> Capture "index" Int
        :> Description "Serves an image the user sent with an agent turn."
        :> Raw

type AgentTurnShownImage =
    "agent"
        :> "turn"
        :> Capture "id" Text
        :> "shown-image"
        :> Capture "file" Text
        :> Description "Serves an image the agent showed the user during a turn."
        :> Raw

type StepSearchInfoEndpoint =
    "step-search"
        :> "info"
        :> Description "Reports whether semantic step search and the judge are configured."
        :> Get '[JSON] StepSearchInfo

type StepSearchEndpoint =
    "step-search"
        :> Description "Returns steps related to a search query, ranked by embedding similarity and optionally filtered by the judge."
        :> QueryParam "commit" Text
        :> ReqBody '[JSON] StepSearchRequest
        :> Post '[JSON] StepSearchResponse

type StepSearch = StepSearchInfoEndpoint :<|> StepSearchEndpoint

type GetStorage =
    "storage"
        :> Description "Returns the Storage panel's view from the backend's cache: the bytes that step output revisions keep on this server, the bytes they have offloaded to cold storage, the warm capacity that holds the local bytes, the cold tier's optional capacity, and every revision this notebook still keeps with its step, kind, and cold storage state. Released revisions are excluded exactly like locally deleted ones. Asks the backend to re-read the branch, store sizes and cold storage statuses; the refreshed view arrives as a storage event on /events."
        :> Get '[JSON] StorageView

type OffloadStorage =
    "storage"
        :> "offload"
        :> Description "Starts moving every local file of a step revision's output to cold storage and returns before any bytes move. Progress, completion and the provider's failure reason arrive as storage events on /events. Refuses with 409 while a step that directly reads this output is running or queued."
        :> ReqId
        :> QueryParam "commit" Text
        :> Post '[JSON] NoContent

type OffloadStorageStep =
    "storage"
        :> "offload-step"
        :> Description "Starts moving every local or failed revision of a step's outputs to cold storage, one output after another in a single background thread, and returns before any bytes move. Progress, completion and the provider's failure reason arrive as storage events on /events. Refuses with 409 while the step, or a step that directly reads its output, is running or queued."
        :> ReqId
        :> Post '[JSON] NoContent

type OffloadStorageRevisions =
    "storage"
        :> "offload-revisions"
        :> Description "Starts freezing the listed revisions (commit hashes) of a step's outputs, one output after another in a single background thread, and returns which revisions it started and which it refused with the reason, such as a step that directly reads the output running or queued. Progress, completion and the provider's failure reason arrive as storage events on /events. Returns 400 when cold storage is not configured."
        :> ReqId
        :> ReqBody '[JSON] [Text]
        :> Post '[JSON] RevisionBatch

type OnloadStorageStep =
    "storage"
        :> "onload-step"
        :> Description "Starts copying back every offloaded file of every cold or failed revision of a step's outputs and returns before the bytes arrive. Each file already local or already copying is skipped, so repeating it is safe. Progress arrives as storage events on /events. Refuses with 409 while the step, or a step that directly reads its output, is running or queued, or while an output is freezing; 502 when the provider refuses to start a rewarm; 503 when the cold status is unavailable."
        :> ReqId
        :> Post '[JSON] NoContent

type OnloadStorageRevision =
    "storage"
        :> "onload"
        :> Description "Starts copying every offloaded file of one revision's output back to this server and returns before the bytes arrive. Each file already local or already copying is skipped, so repeating it is safe. Progress arrives as storage events on /events. Refuses with 409 while the step, or a step that directly reads its output, is running or queued; 503 when the cold status is unavailable."
        :> ReqId
        :> QueryParam "commit" Text
        :> Post '[JSON] NoContent

type DeleteStorageRevision =
    "storage"
        :> "delete"
        :> Description "Deletes one revision's step output exactly like /storage/delete-revisions with that revision alone and returns 200 with an empty body once its GC roots are removed; the files are deleted in the background. A refused revision returns 409 with the reason. Without commit, deletes the revision at HEAD."
        :> ReqId
        :> QueryParam "commit" Text
        :> Post '[JSON] NoContent

type DeleteStorageRevisions =
    "storage"
        :> "delete-revisions"
        :> Description "Removes the GC roots of the listed revisions (commit hashes) of a step's outputs under one storage lock and returns which revisions it accepted and which it kept with the reason; a refused revision does not stop the others. Each revision's paths come from the storage history scan and the store graph without evaluating Nix: the output, the paths only it keeps, every certificate and extras root recorded for that output, and its uploaded path unless a step at HEAD still references the upload. A revision is refused while its commit is not yet scanned, while a running or queued job reads or builds one of its paths or an offload of it runs, or when another kept GC root still references its output. 503 when the backend cannot tell which steps are running or cannot read store sizes. A background reclaimer then deletes the unrooted paths with one nix store delete --skip-alive per batch: without POINTY_STORE_RELEASE_COMMAND it first asks the cold provider to delete each output's cold copy when cold storage is configured; with it, it records every locally deleted path in a durable released set and runs `<command> release PATH...` with those paths, retrying a failed release from ~/.local/state/pointy/releases/ after startup and every minute. An output Nix keeps alive or whose cold copy cannot be deleted is rooted again and its revision reappears in the Storage view with the reason as its error."
        :> ReqId
        :> ReqBody '[JSON] [Text]
        :> Post '[JSON] RevisionBatch

type ArtifactRdf =
    "rdf"
        :> "artifact"
        :> Description "Describes an artifact at a commit and every artifact upstream of it as Turtle. Segments are the artifact permalink's project path, step id and full 40-digit commit hash; the optional path names one file in the step's output, as the permalink's ?path= does. nginx routes /artifact/ requests accepting text/turtle here."
        :> CaptureAll "segments" Text
        :> QueryParam "path" Text
        :> Get '[Turtle] (Headers '[Header "Cache-Control" Text, Header "Vary" Text] Text)

type TokenAuth =
    "token-auth"
        :> Description "Answers nginx whether the request carries a valid session token for this instance's audience."
        :> Header "Cookie" Text
        :> GetNoContent

type TokenSessionEndpoint =
    "token-session"
        :> Description "Returns the account and user of the session token in this request's cookie. 404 when the instance is not behind token auth."
        :> Header "Cookie" Text
        :> Get '[JSON] TokenSession

type SettingsEndpoint =
    "settings"
        :> ( Description "Returns the editable settings as { form, values, version, providerKeyStatus }: form lists the settings fields, values holds their current values, version identifies the saved settings, and providerKeyStatus reports whether each provider's API key environment variable is set. With POINTY_SETTINGS_COMMAND the command's `get` output decides the values, the version and which form fields are omitted; otherwise the values are the `user-repo`, `providers`, `models` and `search` settings in effect and the version is the SHA-256 of settings.json."
                :> Get '[JSON] SettingsDocument
                :<|> Description "Saves { version, values } under a process-wide lock. A stale version answers 409 and invalid values answer 400, both with the reason. With POINTY_SETTINGS_COMMAND Pointy validates the values first and then runs the command's `put` on stdin with { version, values }; exit 2 means a stale version. Otherwise Pointy writes canonical settings.json beside config.json. Settings are re-read when used, so no restart follows."
                :> ReqBody '[JSON] SettingsDocument
                :> Put '[JSON] NoContent
           )

type TokenLogin =
    "token-login"
        :> Description "Accepts a session token posted by an external login page and stores it in a cookie scoped to this instance's host."
        :> ReqBody '[FormUrlEncoded] TokenLoginForm
        :> Verb 'POST 303 '[PlainText] SessionRedirect

type TokenLogout =
    "token-logout"
        :> Description "Clears the session cookie on this instance's host and redirects to the root, so the next request goes through the login page again."
        :> Verb 'POST 303 '[PlainText] SessionRedirect

type API =
    GetCommitHash
        :<|> GetUserRepoInfo
        :<|> ListStepFiles
        :<|> GetStepColdStatus
        :<|> OnloadStepFile
        :<|> DownloadStepFile
        :<|> StepFileSeek
        :<|> RawStepFile
        :<|> BundleStepFile
        :<|> StepFileExtras
        :<|> GetStepArtifactStatus
        :<|> ListSrcFiles
        :<|> DownloadSrcFile
        :<|> SrcFileSeek
        :<|> RawSrcFile
        :<|> UpdateSrcFile
        :<|> CreateSrcFile
        :<|> DeleteSrcFile
        :<|> GetProjects
        :<|> GetProjectRollup
        :<|> CreateProject
        :<|> UpdateProject
        :<|> BatchProjectOps
        :<|> Events
        :<|> ProjectStatus
        :<|> GetStepConfig
        :<|> GetPresets
        :<|> Autocomplete
        :<|> UpdateStep
        :<|> CreateStep
        :<|> GetProjectReview
        :<|> GetStepComparison
        :<|> ReviewStep
        :<|> RemoveReview
        :<|> ReviewDiff
        :<|> GetNotices
        :<|> RunStep
        :<|> StopStep
        :<|> StepLog
        :<|> StepHistory
        :<|> StepInputsCold
        :<|> OnloadStepInputs
        :<|> Upload
        :<|> GetScratchRoot
        :<|> ListScratch
        :<|> WrapScratch
        :<|> CreateAgentSession
        :<|> ListAgentSessions
        :<|> GetAgentSession
        :<|> AgentTurnEndpoint
        :<|> StopTurn
        :<|> SteerTurn
        :<|> CompactSession
        :<|> AgentTurnStream
        :<|> AgentTurnImage
        :<|> AgentTurnShownImage
        :<|> ApplyChanges
        :<|> SetAutoApply
        :<|> DiscardSession
        :<|> ArchiveSession
        :<|> RenameSession
        :<|> DeleteSession
        :<|> AgentUsageEndpoint
        :<|> ChatSearch
        :<|> TokenAuth
        :<|> TokenSessionEndpoint
        :<|> SettingsEndpoint
        :<|> TokenLogin
        :<|> TokenLogout
        :<|> StepSearch
        :<|> ArtifactRdf
        :<|> GetStorage
        :<|> OffloadStorage
        :<|> OffloadStorageStep
        :<|> OffloadStorageRevisions
        :<|> OnloadStorageStep
        :<|> OnloadStorageRevision
        :<|> DeleteStorageRevision
        :<|> DeleteStorageRevisions
