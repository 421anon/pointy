---
description: "Ingest data, provide scratch space, and offload outputs to cold storage."
---

# Storage

## Data ingest and scratch space

Uploads and scratch wraps run as background ingest jobs. For an upload, the backend stages the files under `uploadDirectory` (or the system temporary directory) and runs `pointy-ingest DIR store-ref` as the `backend` user. For a wrap, it runs the same program on the chosen scratch directory. The resulting NAR hash goes into the step's `args.uploaded.hash`, which is committed like any other record change. A browser tab that started or saw the job shows its progress and can run the step once the job succeeds.

When `services.pointy-backend.storeReleaseCommand` (or `POINTY_STORE_RELEASE_COMMAND`) is set, the backend also registers a GC root for the uploaded store path after a successful ingest commit, using the same root directory as build outputs. It then runs `<command> settle upload <store path>` so the shared store drops the upload claim once this account holds the path. Without the release command, uploads get no GC root.

The default `pointy-ingest` copies the directory into the store with `nix store add --mode nar --hash-algo sha256`, then prints the result from `nix path-info --json`. It prints no progress lines and deletes nothing. The backend deletes the staged upload after a success that reports `references_source: false`, and after an ingest that fails. When a successful ingest reports `references_source: true` but the commit or push that follows fails, it keeps the staging directory, because the store path still reads those bytes.

A host can replace `pointy-ingest` through `ingestPackage`, for example with a program that indexes the bytes where they already are instead of copying them. The program prints JSON lines: optional `{"progress":{"done":N,"total":N}}` lines, then either `{"ok":true,"store_path":…,"nar_hash":…,"nar_size":N,"references_source":B}` or `{"ok":false,"error":…}`. Non-JSON lines are ignored, and the last `ok` line wins. Success needs `ok: true` and exit code 0; only `nar_hash` is used. With `references_source = true`, the store path keeps reading the source bytes, so the backend never deletes them. In that case `uploadDirectory` must be persistent, and a scratch directory that has been wrapped must not be changed or removed.

An upload request may contain at most 1000 file fields; more than 1000 fails request parsing with an internal server error. Any field name is accepted, names are reduced to their base name, and the backend enforces no file-size limit. The supplied nginx vhost, however, inherits nginx's default 10 MiB `client_max_body_size`, so larger request bodies fail at the proxy unless you raise it. An upload never writes `srcFiles/`: only `args.uploaded.hash` changes, and it is committed before the job reports success.

Anything inside the canonical `scratchDirectory` can be wrapped, except the root itself and plain files. Readability is checked when browsing; a wrap of an unreadable directory fails when the job runs. The agent's tool sandbox sees the scratch directory read-only. When `storeUrl = "unix://SOCKET?root=ROOT"`, the backend serves store files from `ROOT/nix/store`, and the tool sandbox gets the socket and `ROOT` bound into it.

Without the release command, ingested store paths get no GC root of their own; only a later successful run of the step roots its output. Until such a run happens, a garbage collection can remove the uploaded data. With the release command, the upload is rooted at ingest and deleted with the step revision while no other revision keeps the same uploaded files.

When the release command is set, every newly rooted path is also claimed in the shared store: it runs `<command> hold <path>...` after registering the GC root for an output, a certificate, an extras output, or an upload; the certificates a run finds already certified are held with one command. It skips the hold when the GC root already existed, no hold or release for the path is pending, and rooting did not clear a released marker, because that path is already held. After a release is delivered, it holds again any of the released paths that was rooted again in the meantime. On startup, before new runs are served, it holds every live GC root target under `~/.local/state/pointy/gc-roots/` — skipping the `derivations/` subdirectory and dangling links, and sending at most 500 paths per command — so paths rooted before this hold existed are claimed too. A failed hold never fails the operation that rooted the path: the backend logs `Could not hold ...`, keeps the path in a durable pending hold journal under `~/.local/state/pointy/holds/`, and retries it after startup and whenever the publisher becomes reachable again.

## Storage capacity

The Storage panel has a warm and a cold tier. The warm tier counts everything this notebook stores: step outputs, uploaded and downloaded files, certificates, and the tools those paths need. Its capacity is the filesystem at `services.pointy-backend.storageDiskPath` by default, or an account quota from `services.pointy-backend.storageCapacityCommand` (`POINTY_STORAGE_CAPACITY_COMMAND`). Pointy runs the command without arguments as its own user and reads one JSON object:

```json
{
  "kind": "quota",
  "label": "account quota",
  "totalBytes": 2199023255552
}
```

`kind` is required and is `filesystem` or `quota`. `totalBytes` is required and must be positive. A quota may also report `usedBytes`; when it does, Pointy uses that value for the warm bar's used bytes and derives the bytes left, so a shared store's held total shows immediately after a release. Without it, Pointy uses the warm kept bytes. A filesystem must report exactly one of `usedBytes` and `availableBytes`; Pointy uses its free bytes. `label` defaults to `disk` for a filesystem and `quota` for a quota. A non-zero exit, output that does not parse, or a non-positive total hides that tier's bar instead of falling back to the filesystem. The backend reuses the command's result for up to 30 seconds, and a Storage request refreshes it immediately.

On a filesystem the bar divides warm kept bytes by those bytes plus the filesystem's actual free bytes. Space used outside the Notebook is not a separate bar segment and is not part of the denominator. On a quota it divides the reported `usedBytes`, or else the warm kept bytes, by the quota total and prints the quota left and total.

The cold tier appears only when cold storage is configured. It has no Notebook-specific quota unless the provider supplies one. When the provider supplies `availableBytes`, measured across all of its cold boxes, the bar divides this Notebook's cold bytes by those bytes plus that actual free space. It also reports `usedBytes` as `capacityBytes` minus `availableBytes` when `capacityBytes` is at least the available bytes, and leaves `usedBytes` absent otherwise. Without `availableBytes` the panel shows cold usage without a bar or an invented amount left. Other users' data, retained cold copies, and compression are not inferred away.

## Cold storage

A deployment can keep large step outputs outside the backend's local Nix store with a cold storage provider: any program that implements the interface below. Set `services.pointy-backend.coldStorage.command` to its executable, which the backend sees as `POINTY_COLD_STORAGE_COMMAND`. Unset, the feature is off. Pointy never moves cold bytes itself; it asks the provider for status, for offloads, and for onloads.

### Provider interface

The backend runs the command as its own user with one of five subcommands. `<output-path>` is a step output's store path; the provider resolves it to whatever it keeps, and reports paths relative to it with `/` separators.

`<command> status <output-path>` prints one JSON object and exits 0:

```json
{
  "capacityBytes": 5497558138880,
  "availableBytes": 3839679791104,
  "files": [
    { "path": "reads_R1.fastq.gz", "size": 52428800, "state": "offloaded" },
    { "path": "reads_R2.fastq.gz", "size": 52428800, "state": "offloading", "done": 10485760, "total": 52428800 },
    { "path": "notes.txt", "size": 4096, "state": "onloading", "done": 1024, "total": 4096 },
    { "path": "aligned.bam", "size": 2097152, "state": "failed", "error": "storage box unreachable" }
  ]
}
```

If several store paths resolve to the same cold dataset, the provider can return the same `dataset` string in each status response. Pointy then counts the dataset's cold files and transfer progress once per revision, even when both the output symlink and its target are rooted.

`files` lists only the files that are not local: `offloaded`, `offloading` or `onloading` with `done` and `total` bytes, or `failed` with the error of the last onload. Every entry carries `size`, the file's bytes; Pointy sums it for the copy-back and cold-storage totals. `capacityBytes` is optional metadata for the cold tier, not a Notebook-specific free-space entitlement. `availableBytes` is optional and, when present, is the real free space across all cold boxes. A provider that cannot measure free space omits it; Pointy retains its last valid measurement rather than erasing it because another path's status failed. An output the provider does not track, or one that is entirely local, gives `{"files": []}`. A non-zero exit, output that does not parse, or no answer within two seconds means the status is unknown.

`<command> offload <output-path>` moves every local file of the output to cold storage and stays attached until it is done. While it moves files it writes one JSON object per line to stdout, `{"done": 10485760, "total": 52428800}`, counting bytes; `total` is what this run moves and stays fixed, and a run with nothing left to move may write no lines. It exits 0 once every file of the output is offloaded, including when it already was, so repeating it is safe. A token-lease yield, such as a higher-priority rewarm taking the upload lease, is not a failure: the provider releases the lease, waits for a new one, and continues from its in-memory frame position and hashers in the same `offload` request. On a genuine failure it exits non-zero with the dataset's real error as the first line of stderr, never a generic "offload failed"; the store clears the dataset's evict intent so the dataset stays local, and any partial upload stays on the box so the next offload resumes it. If Pointy stops waiting, for example because the backend restarts, the offload continues in the provider, and watch statuses report each file as `offloading` with its progress while it moves and then as `offloaded`. An `offloading` file is still local. A provider must keep an offloaded file's bytes out of the backend's local store, so `status` returning `offloaded` means the bytes are really gone.

`<command> onload <output-path> <relative-path>` starts onloading one file and exits without waiting for it; exit 0 means the onload started, is already running, or the file is already local. Pointy does not deduplicate concurrent requests for the same file, so a second `onload` while one runs must also exit 0 and must not copy the file twice. On a non-zero exit, the first line of stderr is shown to the user. The onload continues without Pointy, and later watch statuses report its progress, its failure, or the file's absence once it is local.

`<command> delete <output-path>` permanently deletes every cold copy and provider-side state of that output and exits 0. It must be idempotent for an output the provider no longer tracks, refuse an active offload or onload with a non-zero exit, and leave unrelated outputs alone; it may also invalidate the named output's provider-managed store registration so no valid path is left pointing at deleted bytes. Pointy invokes it from its background reclaimer after it has removed the revision's GC roots and checked running and queued readers, and it refuses to freeze or rewarm a path while that path waits to be reclaimed; the provider serializes deletion with its transfers. On a non-zero exit, Pointy leaves the local output alone, roots it again, and shows the first line of stderr on the revision's row. When `POINTY_STORE_RELEASE_COMMAND` is set, Pointy does not call this subcommand; the shared store frees cold copies itself.

`<command> watch` runs as one long-lived process, without further arguments. Its stdin receives one subscription per line, either `<output-path>` or `<output-path> <dataset-path>`, separated by a single space; both are absolute `/nix/store` paths. It subscribes the output path and reads status for the dataset path, which defaults to the output path. A line may arrive at any time, and re-subscribing is harmless; there is no unsubscribe.

Its stdout carries one JSON object per line. Immediately after each subscription it writes the current status of that path; afterwards it writes a new line whenever the cold status of that dataset changes: its phase, whether its files are local, an eviction, a transfer starting or ending, upload or onload progress at the same cadence as `status`, or a failure. The object is exactly what `<command> status <dataset-path>` prints, plus `"path"` naming the subscribed output path and, only when the change altered which files are local (an eviction finished or a file finished onloading), `"localChanged": true`. Every line is flushed immediately.

It exits non-zero with a message on stderr when the store or its cold socket is unavailable or the event stream is lost. Pointy restarts it with capped exponential backoff from 1 second to 60 seconds, resetting the delay after a healthy run, and re-sends every subscription so each connection starts with a fresh snapshot. On a lag or resync inside the store, the watch re-emits the current status of every subscribed path.

In a multi-account deployment the publisher passes stdin straight to the store's watch command, which filters the subscribed paths itself and batches its status lookups. The tenant-side wrapper resolves each output path from the account root and sends `<output-path> <resolved-dataset-path>` to the publisher unchanged.

The interface says nothing about what reading an offloaded file through the store does; Pointy never reads a file the provider reports as not local.

### What Pointy does with it

Listings mark files that are not local and do not read them; when the status is unknown, a listing reads no file of that output. A download, seek, raw, or bundle request for a frozen file returns `409` (`This file is frozen in cold storage. Rewarm it, then try again.`), and `503` when the status is unknown. Pointy asks for an onload only when explicitly requested — through the file browser's snowflake (**Rewarm file**), **Rewarm** in the [Storage panel](storage-panel.md), **Rewarm** in the step's status popover, `POST /step-files/onload`, `POST /step-inputs/onload`, `POST /storage/onload`, or `POST /storage/onload-step`, which rewarms every cold or failed revision of a step. The watch reports every onload started this way into the Storage panel and clears stale `inputs-cold` refusals once the path is local.

#### Storage panel and deletion lifecycle

The status bar's [Storage panel](storage-panel.md) lists every step output revision still present in the store, grouped by step and ordered by the larger of each step's warm and cold bytes. See [Storage endpoints](api-guide.md#storage-endpoints) for the `/storage*` routes, response fields, and HTTP error codes.

- **Freeze** (`POST /storage/offload`, `POST /storage/offload-step`, or `POST /storage/offload-revisions` for a list of revisions) moves local output files to cold storage; step-level and multi-revision freezes run one revision at a time in a single background thread so they do not hammer the provider in parallel.
- **Rewarm** (`POST /storage/onload` for one revision, `POST /storage/onload-step` for every cold or failed revision of a step) starts copying every frozen file back; the provider's watch reports progress and completion, pushing updated local and cold byte totals to the panel.
- **Delete** (`POST /storage/delete`, or `POST /storage/delete-revisions` for a list of revisions of one step) answers as soon as the revisions' GC roots are removed; a background reclaimer deletes the files afterwards. The request evaluates no Nix: it takes each revision's paths from the history scan and the store graph (the output, the paths only it keeps, and every certificate and extras recorded for that output) and checks the whole list at once. It refuses a revision while a job reads or builds one of its paths or a freeze is running, when another kept GC root still references its output, or when its uploaded `store-ref` payload is still needed by a step at the branch head; a payload whose users Pointy cannot establish is kept, and a secondary path another root still reaches keeps its root. Accepted paths are written to `~/.local/state/pointy/storage/reclaims/` before their roots are removed, so a restart resumes the reclaim. A reclaim that stays pending because the store cannot be read or a delete fails is retried when a Slurm job ends, a freeze or rewarm ends, or another deletion schedules work. When cold storage is configured, the reclaimer first asks the provider to delete the output's cold copy and then each secondary path's; a refused output keeps its whole revision. It then runs `nix store delete --skip-alive` on every remaining path together with every store path that refers to them (`nix-store --query --referrers-closure`), referrers first, so unrooted leftovers such as stale certificates or other steps' old build products are deleted with the output instead of pinning it; a referrer that is still rooted or in use keeps the output. An output that stays alive, because of a root outside Pointy, a running build, evaluation, or process, or whose cold copy cannot be deleted, is rooted again and the reason appears as the revision row's error; a kept secondary path is rooted again silently. A path that something roots again before the reclaimer reaches it, such as a new Run, is left alone.
- **Delete with a shared store** (`POINTY_STORE_RELEASE_COMMAND` set) never calls the cold provider. After the local delete, Pointy records the deleted paths under `~/.local/state/pointy/released/` and asks the shared store to release only those paths. The shared store frees their warm and cold data once no other holder needs them. A failed release delivery goes into `~/.local/state/pointy/releases/` for retry after startup and whenever the publisher becomes reachable again: after the next successful hold, release, or settle command, or when the cold storage watch reconnects and reports its first status. A later Run clears the release mark and any pending release and holds the output again when it roots it. See [Storage endpoints](api-guide.md#storage-endpoints).
- **Concurrency guards**: freeze, rewarm, and delete check every active step and extras build, including simultaneous builds of different revisions of the same step. Pointy refuses an operation while a job reads or builds the path or its inputs cannot be checked.

#### Live updates and caching

The panel never polls. The backend keeps the storage view in memory and pushes it as a `storage` event on the [live event stream](streams.md#live-event-stream) whenever the branch moves, a build finishes, the Slurm watcher reports a step starting or stopping, an offload started by Pointy reports progress, or the provider's watch reports a cold status change.

Opening the panel triggers a refresh and pushes a `storage` event even when nothing changed, advancing `updatedAt` (**Checked**). New paths are measured once and subscribed to the watch when cold storage is configured; builds and deletions invalidate sizes, while freezes, rewarms, and deletions refresh cold status through the watch. A rewarm started from the file browser or a cold-inputs popover appears here as the provider reports progress, and a transfer started outside Pointy appears when the watch reports its next change. Reopening the panel does not re-query cold status; the watch keeps it current.

#### History scan

The backend scans every commit reachable from the current branch and appends each step's output, certificate, and extras paths to `~/.local/state/pointy/storage/evaluations.bin`. This is a rebuildable index, not a copy of the outputs or a GC root. Keeping it across restarts lets the backend scan only missing commits. Deleting a revision uses the indexed paths instead of evaluating the historical commit again.

- Up to twelve dedicated Nix evaluators scan in parallel, separate from request handling. For repositories with `pointy.schemaVersion = 1`, the scanner checks each revision's published step keys. If the step ID and input key match a cached evaluation with known output and certificate paths, it reuses that step's record. Older revisions and steps without usable keys are evaluated directly.
- The first scan runs in the background, newest commit first, and streams progress to the panel; until it finishes, totals and revisions reflect the commits evaluated so far. Scanning every reachable commit can take a while on a large repository.
- If one step breaks a batch, the scanner splits the batch to recover the other steps. A commit whose flake does not evaluate is cached as having no outputs. Transient failures (such as a failed download or crashed evaluator) are not cached; the panel shows the reason and the scan retries when the branch moves again, such as after a fetch or a push.
- Sizes are the NAR sizes Nix records for the output paths, read once and refreshed after builds finish.

#### Cold-input guards before runs

Before submitting a step's build, Pointy checks the cold status of the files the build reads. A step whose output is not built reads each direct input step that is already built (not steps further upstream, whose files the build never reads). A step whose output is built but not certified builds only its certificate, which reads every file of that output and none of its inputs.

- If any of those files is not local, the build is refused before submission: the step — and any dependent steps waiting on it — get status `inputs-cold` naming the frozen files and the steps holding them. This holds even when the status of some other input is unknown. If no input is known to be frozen but the status of one is unknown, submission is refused as a platform problem whose failure log carries the cold store's reason.
- Comparing a step against a reviewed output fails with a message naming any frozen files, unless the comparison is already cached. When cold storage status is unavailable and no file is known to be frozen, the comparison fails closed with the cold store's reason.
- `GET /step-inputs/cold` and `POST /step-inputs/onload` drive the **Rewarm** card in the step's status popover, which lists the frozen files and the steps holding them, refreshes when the live event stream reports a storage or step status change, and offers **Run step** once every file is local; see [API](api-guide.md#running-work).
