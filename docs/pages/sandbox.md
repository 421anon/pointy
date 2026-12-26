---
description: "How the agent runner isolates its working copies, tools, and credentials."
---

# Sandbox

## Agent runner configuration

The embedded agent runner is configured through the `agent` object in `config.json`; its models come from `providers`, `models.coder`, and `models.answerer` (see [Providers](providers.md)). Every field is optional; the backend falls back to the defaults shown in the [configuration reference](config.md#backend-configuration).

### Working copies and permitted files

Each chat has a separate Git working copy, or *worktree*. The backend commits the agent's edits there after each request; they reach the shared branch only when a user applies them.

Before a request, Pointy fetches the configured target branch; the first request of a session created within the last 5 seconds skips that fetch and reuses the fetch from session creation. A failed fetch does not stop the turn; it is logged as `Warning: could not fetch latest repo state: …`. If the chat has no local commits, its working copy is cleaned and reset to the current branch. Otherwise Pointy attempts to merge the branch into it with the commit message `Merge latest <branch> into agent session`. A merge conflict is aborted and logged as a `[system]` line, which the chat does not display; the agent continues from its previous base. Conflicts are resolved later, during apply preparation.

Only changes to these paths can be committed and applied:

- `projects/<numeric-id>.nix`
- `steps/<numeric-id>.nix`
- `srcFiles/<numeric-step-id>/<relative-path>`

Other changed paths are reported in the log and excluded. In particular, the embedded agent cannot update `flake.nix` or templates; administrators make those changes with their repository tools. Applied changes are ordinary Git commits, available to other instances using that repository after their next fetch.

Applying a changeset uses a temporary worktree at the current target-branch commit. Pointy combines the agent's edits into one commit, removes changes to reviewed steps (recording the proposed changeset as discarded if nothing else remains), evaluates the result, and refuses it if it introduces evaluation failures that are not already on the shared branch. It checks that neither side has changed during preparation, then pushes it. When preparation finds conflicts, the agent resolves them in that worktree and you prepare again. [Agent API](agent-api.md#applying-changes-safely) describes the preparation and confirmation requests.

### Sandbox and credential boundaries

Each turn runs two `sbox` sandboxes. The **tool sandbox** runs `pi-glovebox-server` from the per-session tool home. It binds the session worktree read-write (the tools' working directory), the user-repository Git directory read-only, reviewed steps read-only, conflict worktrees read-write while resolving an apply conflict, and a socket directory read-write. `sbox-command` starts both sandboxes; `sbox-args` configure this tool sandbox, which defaults to `--network blocked` and a `{home}` bind. The tool sandbox also gets the Nix daemon compatibility socket when present and, with `storeUrl`, the store socket read-write, `ROOT` read-only, and either `POINTY_AGENT_SANDBOX_STORE` (when set) or `ROOT/nix/store` read-only in place of `/nix/store`, so store paths the agent is given resolve as written. When `POINTY_AGENT_SANDBOX_STORE` is unset, `ROOT/nix/store` must hold the closure of everything the tool sandbox runs, since the host's `/nix/store` is hidden; setting `services.pointy-backend.agentSandboxStore` to a read-only union of the store at `ROOT/nix/store` and the host `/nix/store` keeps host agent tools reachable without exposing them to the backend's Nix daemon.

The **runner sandbox** runs Pi in RPC mode with its own `{sessionRoot}/pi` home, Pi config, and session history. It sees an empty directory in place of the worktree, reaches the tools through the glovebox socket, and mounts the extensions directory read-only. Its binds are fixed; `runner-args` only changes Pi's arguments. Pi starts with `--no-context-files`, `--no-skills`, `--no-extensions`, `--no-prompt-templates`, `--no-themes`, `--no-mcp`, and `--no-approve`; the backend then adds the configured extensions, the `.pi/skills` and `AGENTS.md` from the session's base commit, and a system prompt containing its built-in rules. The backend's own `HOME`, SSH keys, and Git credentials are not passed to either sandbox.

Each sandbox receives only these environment variables:

| Variable | Runner sandbox | Tool sandbox |
| --- | --- | --- |
| `PATH` | explicit allowlist | explicit allowlist |
| `USER`, `LANG`, `LOCALE_ARCHIVE` | yes | yes |
| `HOME`, `TMPDIR`, `POINTY_AGENT_WORKTREE`, `POINTY_AGENT_SESSION_ID` | yes | yes |
| `POINTY_TOOL_HOME`, `POINTY_INSTRUCTIONS_DIR`, `POINTY_AGENT_OUTPUT_MARKER`, `PI_GLOVEBOX_SOCKET` | yes | no |
| `NIX_CONFIG` | no | yes |
| Keys named by the `api-key-env` of the coder's and answerer's providers (default `POINTY_PROVIDER_<NAME>_API_KEY`) | yes | no |
| `NIX_REMOTE` | when `storeUrl` is set | when `storeUrl` is set |

Other backend environment variables are not passed through. The sandboxes do not see the host's system profile, so `LANG` resolves only through `LOCALE_ARCHIVE`; without it, programs fall back to the C locale, and some, such as gnuplot, crash. Supply provider secrets through `services.pointy-backend.agentEnvFile`, not `config.json`.

Both sandboxes get `PATH` from `POINTY_AGENT_SANDBOX_PATH`. The module sets it to the `bin` directories of the backend service's tools except the Slurm client, so the agent cannot reach the scheduler by name. Each entry is a package's own store path rather than one joined directory, because a sandbox whose `/nix/store` is a separate rooted store (see `POINTY_AGENT_SANDBOX_STORE`) only sees paths that store holds. A deployment that starts the backend without this module must set `POINTY_AGENT_SANDBOX_PATH`; the backend refuses to start an agent sandbox without it.

The module puts an `sbox` on the backend's `PATH` that always runs with `--network isolated --history off`; it does not install `sbox` system-wide. The runner sandbox needs that network to call the model provider; the default `sbox-args` add `--network blocked` for the tool sandbox, which overrides the wrapper's network mode. An explicit `sbox-args` replaces the default, so include `--network blocked` to keep the tool sandbox off the network. Check the sandbox's connectivity and any extra binds as part of your deployment policy.

`services.pointy-backend.agentMemoryMax` (default `24G`) limits the memory shared by every agent sandbox and the processes it starts, including files in the sandbox `/tmp`. On exceeding the limit the kernel kills the largest process and the backend keeps running; agents are told the limit. `null` leaves the sandboxes unlimited. When a limit is set, the module delegates the memory controller to the backend service and sets `OOMPolicy = continue`; the backend requires a cgroup v2 hierarchy and fails to start otherwise.

The module grants the `backend` user a narrow polkit rule for managing systemd units whose names start with `nix-build-`, and declares the `pointy-builds` slice. That is separate from ordinary step scheduling through Slurm. Treat custom sandbox binds and privilege overrides as security-sensitive configuration.

### Step shell

The bundled `pointy-step-shell` extension gives agents a `step_shell` tool that runs a command in a step's build environment through the tool sandbox's `bash`, under the same limits. It evaluates the step from the session worktree, including unapplied edits, and refuses to run when an upstream step has no output, so it never builds one. Otherwise it collects the step's runtime packages from `devPackages` and build inputs, uses cached store paths or binary-cache substitutes (building locally only `preferLocalBuild` packages, such as wrapped interpreters, whose every unbuilt derivation also sets `preferLocalBuild`), and prepends their `bin` directories to `PATH`. Templates whose tools are not build inputs, such as a script template that wraps its interpreters in its install phase, list them in `devPackages`; the passthru does not change the derivation's hash. The command runs in `$HOME/steps/<id>/`, which holds the step's `srcFiles` linked from the worktree, each upstream output linked as `<id>/`, `out/`, and any files the agent left there earlier.

Pass `step` and `command` as separate top-level JSON properties, for example `{"step":4242,"command":"pwd"}`. Keep inputs small: do not run the full step body or multi-million-record samples.

The bundled `pointy-step-info` extension gives agents a `step_info` tool to query step metadata, upstream and downstream step references, listing projects, `srcFiles`, output paths, build status, step search (excluding multi-kilobyte notes by default), and next unused step and project IDs as compact JSON. The `pointy-home-paths` extension expands `~/`, `$HOME/`, and `${HOME}/` to the tool sandbox's `$HOME` on `read`, `write`, `edit`, and `show_image`. The `pointy-tool-guards` extension automatically runs `nix-instantiate --parse` after `write` or `edit` calls on `steps/<id>.nix` and `projects/<id>.nix`, rewrites `skill://<name>` read paths to the session's snapshotted skills, and appends a hint when a command fails against the read-only Git metadata.

The tool sandbox has no network and no Git credentials, so it resolves the user-repo flake's inputs from the Nix store. Before a turn, the backend archives the target branch's locked inputs with `nix flake archive` when `flake.lock` changes, and registers a GC root for every input under `/home/backend/.local/state/pointy/flake-inputs/<flake-lock-blob>/`. It keeps the current and previous lock's roots; older ones are removed.

### Placeholder expansion

For a normal turn, placeholders in `sbox-args` (tool sandbox) and `runner-args` (runner sandbox) are expanded before the process starts:

- `{worktree}`: absolute path to the session worktree (the tools' working directory)
- `{home}`: per-session tool HOME (`{worktree}/../home`), created before the runner starts
- `{sessionRoot}`: `{worktree}/..`, the session root directory
- `{sessionId}`: short opaque session identifier

Title generation expands `runner-args` only; it does not use `sbox-args`.

The backend manages RPC mode and session continuation itself. Do not put `--mode`, `--session`, `--fork`, `--model`, `--thinking`, `--provider`, `-c`/`--continue`, `--no-session`, or `-p`/`--print` in `runner-args`. There is no `{prompt}` substitution; that legacy token is stripped, and prompts go over the runner's RPC input.

### Time, output, and session storage

- `timeout-seconds` (default `1800`): active-time budget for a single agent turn, sampled every second and paused while a question waits for an answer. On expiry the backend logs `Runner timed out; aborting the turn`, sends pi an abort request, waits 10 seconds, then terminates the process.
- `output-limit-bytes` (default `1048576`, 1 MiB): per-turn log size cap. Once the log reaches this limit, further output lines are discarded.
- `session-retention-days` (default `7`): accepted by the current configuration schema but not yet used for automatic pruning. Users remove stored sessions with **Delete permanently** after archiving them.

The `agent` settings are re-read when a turn starts, when a session is created, and when a changeset is applied, so edits apply to the next turn without a restart.
