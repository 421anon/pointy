---
description: "How the backend submits builds and which store paths it keeps as GC roots."
---

# Builds

## Build execution and GC roots

Each build target is a derivation the backend already evaluated. A Slurm batch job runs `<realiseCommand> <derivation>`. The NixOS module defaults `realiseCommand` to the generated `pointy-realise`, which runs `nix build --no-link -- "$1^*"` and adds `--store <storeUrl>` when configured; without the module, the backend looks for `pointy-realise` on its `PATH`. Exit code 0 means every output of that derivation is valid in the backend's store and its build log is readable there; any other exit is a failed build. The command must exist at the configured path on every compute node, so a store path from the module only works there when the nodes share a store; use [the hub/node pair](clusters.md#multi-node-clusters) when they do not.

The job name is `pointy-nix-build-` plus the sanitized build-target store path plus a 16-character FNV-1a hash, at most 128 characters in total. The job comment is a JSON restore record, `{"kind":"step"|"extras","step":<id>,"commit":"<c>","outPath":"<target>"}`, and every job exports `POINTY_REQ_CPU`, `POINTY_REQ_RAM`, `POINTY_REQ_IOR`, and `POINTY_REQ_IOW`. Job stdout and stderr go to `/dev/null`.

### Slurm event watcher and job recovery

`single-node-slurm` configures a single-node runtime. A multi-node deployment needs matching scheduler configuration and access to the required repository and store paths.

The backend runs `pointy-slurm-watch` for the whole process lifetime and consumes newline-delimited snapshot and heartbeat frames. Slurm lifecycle hooks notify the host event broker, which takes an event-triggered `squeue` and `sinfo` snapshot and pushes it to the watcher; the broker also supplies heartbeats without running Slurm commands.

Snapshots are authoritative:

- A tracked job missing from a snapshot is rechecked with one targeted `squeue` query before its completion waiters are woken, so a job ending around waiter registration cannot be missed and a stale snapshot cannot complete a just-submitted job.
- Brokers may include bounded `terminalJobs` hints (`{"id","name","state","exitCode"}`) for jobs whose terminal event arrived while `squeue` still reports `COMPLETING`. A hint ends only a waiter registered against that exact accepted Slurm job id, never a newer retry with the same name; recent hints are cached so late waiters still observe them.
- On startup, one query adopts listed `kind: step` jobs whose JSON comment, name, and commit match, plus `kind: extras` jobs with a valid comment, so their completion is settled as if this process had submitted them. Jobs without a usable comment or with another kind are skipped and their derivation roots swept. Runs still in progress at shutdown are listed in `~/.local/state/pointy/scheduled-runs.json` and start again, so their unsubmitted steps are still built.
- Nothing polls Slurm on a timer. If the watcher exits or stops sending heartbeats, the cluster is marked unavailable and the watcher reconnects with bounded backoff; the fresh snapshot on every connection resynchronizes job progress and completions.

### Termination reasons

A realise command reports success, failure, or (exit 75) a failure of the build environment rather than the build; Slurm reports why a job ended. A hint's `state` is Slurm's base terminal state from the job-completion hook, such as `COMPLETED`, `FAILED`, `OUT_OF_MEMORY`, `TIMEOUT`, or `NODE_FAIL`, and is null when the hook supplied none; `exitCode` is the job's exit status, likewise null when the hook supplied none. When the latest job submitted for a step ends `OUT_OF_MEMORY`, `TIMEOUT`, or `NODE_FAIL`, the step fails with that reason in place of the build log's last line, and the step log carries it as `reason` above the log text. When it ends `FAILED` with exit code 75, the step fails as a platform failure even when a build log exists, because the build itself may have succeeded before the environment failed. The backend keeps these states in memory and the broker repeats a hint for an hour, so a backend restarted more than an hour after a job ended shows only the build log.

On a cluster the build runs on a compute node, so the log is not in the backend's store; the runner publishes it to the configured substituters. When a job ends without a valid certificate, the backend fetches the failing derivation's log from a substituter and keeps it in `services.pointy-backend.buildLogMirror` (`POINTY_BUILD_LOG_MIRROR`). Status probes read that mirror like a local log, so a remotely failed step stays failed with its last log line across status refreshes, and the step log opens without contacting the cache. Without the option, only the case where the substituter itself publishes the log to the backend's store works.

The activity bar shows **Starting**, **Queued**, **Running**, and **Saving results**. **Saving results** means the calculation has finished and its outputs and logs are being made available to the notebook; it is not additional calculation time.

### Dependencies and certificates

Running a step expands its complete transitive step-reference graph and hands it to one scheduler loop shared by every run. Each pass reads which certificates and outputs are valid and which build jobs this process has in flight, then submits a Slurm job for every unbuilt step whose dependencies are all certified. Jobs carry no Slurm dependencies; a dependent is submitted only after its dependencies' certificates exist, so no job can start while a build it reads is still running. A pass runs when a run is requested, when a tracked job ends, when an extras build is requested, and when a submission retry is due. Two runs that share a step share its job. At most `[slurm] max-running-builds` jobs (default 64) are in flight at once; ready steps beyond that wait for a running job to end. With `POINTY_STORE_RELEASE_COMMAND`, a pass first runs `<command> publish <derivation>...` once for every build recipe it is about to submit and then submits those jobs with `POINTY_DERIVATION_PUBLISHED=1` in the `sbatch` environment, so a wrapper that publishes recipes per job can skip that step; a failed publish is logged and the jobs are submitted without the variable. A rejected `sbatch` is retried 5 seconds later, up to 3 attempts, before the step fails with the `sbatch` error. Ended jobs are settled at most 4 at a time. A step is not submitted when one of its dependencies failed to evaluate, submit, or build, and the stream reports `dependency step(s) [<ids>] did not build`.

On a revision whose stdlib publishes `pointy.schemaVersion`, the build target is the step's certificate (`#pointy.steps.<id>.certificate`) rather than its output. A step whose output is already valid but whose certificate is not is reported as `built-not-certified` and still gets a certificate build; a certificate whose log shows a failure is reported as `certification-failed`.

### GC roots

Before submitting a build, the backend creates a temporary GC root for its derivation under `/home/backend/.local/state/pointy/gc-roots/derivations/<job-name>/`, so a garbage collection cannot remove the derivation while the job waits. It removes that root when the job ends, and sweeps leftovers at startup.

When a watched run ends successfully, the backend registers output roots with `nix-store --add-root /home/backend/.local/state/pointy/gc-roots/<store-basename> --realise <path>`:

- a run that finds a valid certificate roots the certificate;
- an enqueued or re-attached job that ends with a valid certificate roots the certificate and the step output;
- extras outputs are rooted;
- with `POINTY_STORE_RELEASE_COMMAND`, an ingested upload is rooted after its commit and settled with `<command> settle upload <store path>`, and startup backfills roots for uploads a step at HEAD references when their store paths are present for this account.

Finished Slurm jobs are settled too. With `POINTY_STORE_RELEASE_COMMAND`, every newly rooted path is held in the shared store with `<command> hold <path>...`; the certificates a run finds already certified are held with one command. A path whose GC root already existed is not held again unless a hold or release for it is still pending or it was released, so a rerun of certified steps sends no holds. After a release is delivered, any of its paths rooted again in the meantime is held again. Startup still holds every current GC root target (in batches of at most 500 paths) so roots created before this claim are included. After a job's outputs are rooted, or it failed or was abandoned and nothing will be rooted, the backend runs `<command> settle job <slurm job id>...` for every job in the run, including extras jobs. Settle failures never fail the run: the backend logs them, keeps the job in a durable pending queue under `~/.local/state/pointy/settles/`, and re-sends pending settles after startup and whenever the publisher becomes reachable again. Hold failures are logged as `Could not hold ...` and retried from `~/.local/state/pointy/holds/` the same way.

Output roots are created only on run paths, plus uploads as described above. A build that finished while nothing watched it, a status probe, and a review create no output root. Output roots remain until an explicit revision delete (`POST /storage/delete` or **Delete** in the [Storage panel](storage-panel.md)) removes the output root, every certificate and extras root recorded for that output, and the upload root when no other step at HEAD references that upload. A background reclaimer then deletes those paths with one `nix store delete --skip-alive` per batch. With `POINTY_STORE_RELEASE_COMMAND`, it records every deleted path in a durable released set under `~/.local/state/pointy/released/` and releases them with `<command> release PATH...`. A released path counts as absent for this account until a later Run roots its output again, which removes it from the released set first; a failing release command is logged and its paths wait in a pending release journal under `~/.local/state/pointy/releases/`, retried after startup and whenever the publisher becomes reachable again, while successful releases are never replayed. A path Nix refuses to delete is rooted again and not released, and the rest of the batch still completes. A GC root is a reference, not a backup: removing one permits collection and can make old share links or reviewed outputs unavailable.

The agent's step shell needs the user-repo flake's inputs in the store, because its sandbox has no network or Git credentials. When the target branch's `flake.lock` changes, the backend runs `nix flake archive` against the new head and registers a root for every input under `/home/backend/.local/state/pointy/flake-inputs/<flake-lock-blob>/`. It keeps the current and previous lock's roots and removes older ones. The archive runs before a turn, outside the sandbox.
