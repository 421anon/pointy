---
description: "Where the logs are and what common failures mean."
---

# Troubleshooting

## Logs and troubleshooting

On the host:

```sh
systemctl status backend nginx slurmctld slurmd munged
journalctl -u backend -f
journalctl -u slurmctld -u slurmd -f
sinfo
squeue
scontrol show job <job-id>
```

Use the step's log popover or `nix log <output-or-derivation-path>` for Nix build output. On certificate revisions the logged target is the certificate derivation. Slurm submissions send their own stdout/stderr to `/dev/null`; do not expect `slurm-<job-id>.out` to contain the build log. Agent turn logs are at `/home/backend/agent-sessions/<session-id>/turns/<turn-id>.log`.

| Symptom | Where to look |
| --- | --- |
| Folders or templates do not load | Evaluate `pointy.projects` and `pointy.stepConfig` from the same pinned repository revision. Partial failures do not block loading: look for placeholder folders named `Project <id>` with `This project does not evaluate: …`, and for `Projects at <sha8> are served with evaluation failures: …` in the journal. A 500 containing `projects/<id>.nix cannot be read: …` means a folder file does not import, and `… uses the legacy steps format. Run pointy-migrate-project-tree to convert it.` or `Project 0 does not exist.` means the repository was never migrated. |
| Saving fails | Check deploy-key permissions, branch protection, and push/rebase errors in the backend journal (`Concurrent modification detected…`, `git push failed with exit code <n>: …`, `git pull --rebase failed: …`). |
| A step stays queued | Step status has no queued value; a PENDING Slurm job appears as `running` there, while the cluster stream shows its phase as `queued`. Inspect `squeue` and `scontrol show job`; CPU/memory requests may exceed advertised resources, or a dependency may not have completed. An `sbatch` rejection appears as `failure` with `sbatch failed (exit …): …`, and invalid requirements as `Invalid #pointy.steps.<id>.requirements: …`. |
| Cluster unavailable or degraded | Check the backend journal for `slurm watch:` disconnects or heartbeat timeouts and that `pointy-slurm-watch` is on `PATH`, then check `sinfo`, `munged`, controller/worker journals, and node memory configuration. The status bar shows the `detail` text behind degraded or unavailable states. |
| Status updates arrive in bursts or stop | Statuses other than `running` and `success` are suppressed while a build is tracked; steps not linked from any folder never stream, and per-step snapshots arrive after log probes. Check proxy buffering, read timeouts, and browser origin. [API](api-guide.md#cross-origin-clients) describes the stream's restricted CORS policy. |
| Agent fails before replying | Check that `models.coder` (and `models.answerer`, if set) names a configured provider, that provider's key is in the environment file, the sandboxes start, and the provider is reachable. A turn whose routing failed goes to the coder and logs `Routing failed, so the coder takes this turn: …`. |
| Related search is empty | `GET /backend/step-search/info` reports whether semantic search and the judge are configured; step and chat search share that configuration. Check `search.embedding`, its provider entry and key, and the journal warnings about failed embeddings or judging. |
| A frozen file never becomes local | Check that `coldStorage.command` is set and that running `<command> status <output-path>` as the backend user prints the provider's status. Pointy starts a rewarm only from the snowflake's **Rewarm file**, **Rewarm** in the Storage panel, or `POST /step-files/onload`, `POST /step-inputs/onload`, `POST /storage/onload`, and `POST /storage/onload-step`, never because a file is read. |
| A revision delete returns 409 `Another output that is kept still references this one…` | A kept revision, usually a later revision of a downstream step, was built from this output and keeps it alive. Delete that revision first, then this one. |
| A deleted revision comes back with `This revision's files are still in use…` on its row | The background reclaimer could not delete the output: a GC root outside Pointy (for example a `result` link from an agent session) or a running build, evaluation, or process still holds the output or a store path that refers to it. Pointy rooted the output again. Run `nix-store --query --roots` on the output as the backend user, stop or remove what holds it, and delete the revision again. |
| The backend logs `Could not release the output from the shared store:` after a delete | The local delete succeeded, so the revision is already gone for this notebook and the backend kept its paths in the durable released set. Check that `POINTY_STORE_RELEASE_COMMAND` reaches the shared store's release queue. The backend keeps those paths in a pending release journal under `~/.local/state/pointy/releases/` and retries it after startup and whenever the shared store becomes reachable again: after a successful shared-store command or the cold watch's first status after reconnecting; the permanent released set is not replayed. |
| Settles are logged as failed | The job's outputs are already rooted, so the run is unaffected; the backend keeps the job in `~/.local/state/pointy/settles/` and retries after startup and whenever the shared store becomes reachable again. Check that `POINTY_STORE_RELEASE_COMMAND` accepts `settle job` and `settle upload` and that the shared store is reachable. |
| Storage panel stays empty or scans slowly | The backend scans the user repository's history and appends each commit to `~/.local/state/pointy/storage/evaluations.bin`; the first scan of a large repository can take a while, and the panel shows its progress as it goes. Check the backend journal for `Storage history scan paused:` or `Storage refresh failed:` messages, and make sure `git` and the Nix evaluators can read the user repository as the backend user. A paused scan retries when the branch moves again, such as after a fetch or a push. |
| Freeze is disabled | The row shows the running or queued step inline below it; the button enables itself when the Slurm watcher reports that step finished. The backend answers 409 with the same reason if a build starts between the view and the click. |
| A freeze shows no progress or a stale state | The panel follows every freeze or rewarm the provider's watch reports. A transfer started outside Pointy shows up when the watch reports its next change. A row showing `Freezing failed:` carries the provider's reason; choose **Freeze** again once it is fixed. |
| A run or review comparison names frozen files | The step's inputs, or the outputs being compared, include files frozen in cold storage. A refused run with status `inputs-cold` opens a card in its popover with a **Rewarm** button; the popover refreshes from the live event stream while open, then offers **Run step** once the files are local. For a review comparison, rewarm the files in the file browser or Storage panel. |
| Login redirects repeatedly or returns 401 | Check `tokenAuth.loginUrl`, `audience`, and that `publicKeyFile` is the Ed25519 public key matching the issuer's private key. Restart the backend after changing the key or audience, and remember that the session cookie requires HTTPS. |
| Reviewed output is missing | Check the store and GC roots; recording a review creates no GC root, so the reviewed output is kept only by roots from the run that built it. Rebuild the reviewed revision with `POST /run-step?id=<id>&commit=<reviewedRevision>`, or remove the review. |

The backend loads the config, warns about missing provider keys, prepares the agent memory cgroup, ensures or clones the repository, resets stale agent sessions, and fetches before it listens. After it listens, it starts the Slurm event watcher and restores Slurm jobs and running statuses with one-shot queries. There is no periodic cluster probe or job reconciler, no folder warm-up, and no dedicated readiness endpoint that certifies all of these operations. Monitor service health, watcher heartbeats and journal disconnects, Git access, disk/store capacity, cold storage if used, and Slurm separately.
