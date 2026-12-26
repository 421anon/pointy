---
description: "The backend's config.json and environment variables."
---

# Config

## Backend configuration

The backend reads `/home/backend/config.json` by default; set `POINTY_CONFIG_PATH` when the deployment keeps this instance-specific configuration elsewhere. A config file that does not parse crashes startup with `Failed to parse config: …`, and runtime requests that re-read it fail until it is fixed. Unknown keys are ignored, and problem messages name JSON paths, such as `models.coder names provider "example", which is not in providers`.

The current configuration format is:

```json
{
  "user-repo": {
    "url": "git@example.com:your-org/user-repo.git",
    "keyfile": "/home/backend/.ssh/id_ed25519_deploy",
    "branch": "main"
  },
  "slurm": {
    "partition": "",
    "account": "",
    "time-limit": "",
    "extra": [],
    "enforcement": "scheduler",
    "max-running-builds": 64
  },
  "agent": {
    "sbox-command": "sbox",
    "sbox-args": ["--network", "blocked", "--bind", "{home}", "{home}"],
    "runner-command": "pi",
    "runner-args": [],
    "timeout-seconds": 1800,
    "output-limit-bytes": 1048576,
    "session-retention-days": 7,
    "title-prompt": "Name the chat that opens with the request in this message. Reply with the title only: five words at most, no quotes, no punctuation, no explanation."
  },
  "providers": [
    {
      "name": "neuralwatt",
      "base-url": "https://api.neuralwatt.com/v1",
      "api-key-env": "NEURALWATT_API_KEY",
      "timeout-seconds": 60
    }
  ],
  "models": {
    "coder": {
      "provider": "neuralwatt",
      "protocol": "openai-completions",
      "model": "deepseek-v4.1-flash",
      "thinking": "high",
      "hosted-tools": ["nw_web_search"],
      "pi": {
        "name": "DeepSeek V4.1 Flash",
        "contextWindow": 1000000,
        "maxTokens": 384000,
        "input": ["text", "image"],
        "reasoning": true,
        "thinkingLevelMap": { "minimal": "low", "low": "low", "medium": "high", "high": "high", "xhigh": "xhigh", "max": "max" },
        "disabledThinkingLevels": ["off"],
        "cost": { "input": 0.14, "output": 0.28, "cacheRead": 0.028, "cacheWrite": 0 },
        "compat": { "supportsStore": false, "supportsDeveloperRole": false, "supportsReasoningEffort": true, "requiresReasoningContentOnAssistantMessages": true },
        "headers": { "X-NW-Conversation-ID": "$POINTY_AGENT_SESSION_ID" }
      }
    }
  },
  "search": {
    "limit": 10,
    "judge-candidates": 24,
    "embedding": {
      "provider": "neuralwatt",
      "protocol": "openai-embeddings",
      "model": "qwen3-embedding-8b",
      "query-template": "Instruct: Given a search typed into a research notebook, retrieve the analysis steps it refers to\nQuery: {query}",
      "chat-query-template": "Instruct: Given a search typed into a research notebook's chat history, retrieve the conversations it refers to\nQuery: {query}",
      "document-template": "{document}",
      "batch-size": 128,
      "min-similarity": 0.4
    },
    "judge": {
      "provider": "neuralwatt",
      "protocol": "systemone",
      "model": "clef-flash",
      "instructions": "Is step {id} something the person searching for \"{query}\" wants to find?",
      "chat-instructions": "Is chat {id} something the person searching for \"{query}\" wants to find?",
      "min-relevance": 0.5
    }
  }
}
```

Only `user-repo` is required. The `slurm`, `agent`, `search`, and `models.*` objects are optional and fall back to the defaults shown above; without `providers` and `models.coder` the agent has no chat model, and without `search.embedding` step and chat search stay lexical. Integers accept integral JSON numbers; `cost` prices and the search thresholds `min-similarity` and `min-relevance` accept both integers and floats, so `0` is valid.

The `user-repo` object tells the backend:

- which Git remote to use for the user repository (`url`, required)
- which SSH key to use for Git operations (`keyfile`, required)
- which branch contains the live Pointy state (`branch`, default `"main"`)

The backend re-reads the configuration for every repository transaction, Slurm submission, and `/user-repo-info` request. The `agent`, `providers`, `models`, and `search` settings are also re-read when used; changes apply to the next turn or request without restarting the backend. A changed repository `url` takes effect on the next repository access: the backend moves `/home/backend/user-repo.git` to `/home/backend/user-repo.git-replaced`, replacing any previous backup there, and clones the new remote with the configured deploy key. Saving the URL does not test access to the remote.

The optional `slurm` object controls how the backend submits build jobs:

- `partition`: passed as `--partition` when non-empty; empty uses Slurm's default partition.
- `account`: passed as `--account` when non-empty; empty uses Slurm's default account.
- `time-limit`: passed as `--time` when non-empty; empty uses Slurm's default time policy.
- `extra`: appends raw `sbatch` flags after the computed flags; a later duplicate flag wins.
- `enforcement`: sets the Slurm resource-enforcement mode. `"scheduler"` (the default) passes `--mem` and `--cpus-per-task` to `sbatch`. `"metadata-only"` omits those two flags but still exports the requirements as `POINTY_REQ_CPU`, `POINTY_REQ_RAM`, `POINTY_REQ_IOR`, and `POINTY_REQ_IOW` in the job environment, like `"scheduler"` does. I/O requirements are never enforced, and any other value behaves as `"scheduler"`.
- `max-running-builds`: the most build jobs the backend keeps submitted at once, default 64; values below 1 count as 1. See [Dependencies and certificates](builds.md#dependencies-and-certificates).

Evaluation memory is not configurable: the main `nix repl` session is replaced once it outgrows twice the RSS it had when it became warm, and it keeps serving until its replacement is warm. When no replacement threshold is in effect—before the session is warm or while its 8-request window is incomplete after a failed replacement—a request that leaves it above 2 GiB RSS closes it instead. See [Nix evaluation](sync.md#nix-evaluation).

The `agent` object configures the embedded agent runner. When it is absent, the backend uses the defaults shown above. A turn runs two sandboxes started through `sbox-command`: the tool sandbox runs the agent's bash, read, write, and edit calls, and `runner-command` runs Pi in a separate runner sandbox that holds Pi's configuration and session history. `sbox-args` configure the tool sandbox, and their templates expand `{worktree}` (the session worktree and the tools' working directory), `{home}` (the per-session tool home, pre-created and bind-mounted into the sandbox), `{sessionRoot}` (`{worktree}/..`), and `{sessionId}`. The default `sbox-args` are `--network blocked --bind {home} {home}`; an explicit `sbox-args` replaces them, so include `--network blocked` to keep the tool sandbox off the network (the runner sandbox keeps its network for the model provider). The backend passes the chat model of the agent that takes each turn to the runner itself; a `--model`, `--thinking`, or `--provider` in `runner-args` is discarded. `session-retention-days` is parsed for configuration compatibility; automatic age-based pruning is not currently implemented. A blank `title-prompt` disables automatic chat titles. Runner secrets are provisioned through the NixOS module, not through `config.json`; see [NixOS module options](nixos.md#nixos-module-options). For the user-facing agent workflow, see [Agent](agent.md).

Each `providers` entry defines a named API endpoint, and `api-key-env` names the environment variable that holds its API key, so keys never live in this file. When `api-key-env` is absent it defaults to `POINTY_PROVIDER_<NAME>_API_KEY`, with the provider name uppercased and `-` replaced by `_`: a provider named `my-llm` reads `POINTY_PROVIDER_MY_LLM_API_KEY`. `timeout-seconds` defaults to `10`, and duplicate provider names are an error. With no providers there is no model access.

`models.coder` selects the model the agent panel runs on. The optional `models.answerer` and `models.router` add a second model and a decision model; see [Providers](providers.md#ai-providers-and-the-chat-models) for their keys, the Pi metadata under `models.<role>.pi`, and the routing rules. The backend writes both models into Pi's `models.json` and `settings.json` before a turn and passes `--model` explicitly. Pi metadata includes `cost` prices per million tokens (all four required), `compat` flags, `thinkingLevelMap`, `disabledThinkingLevels`, and `headers`; Pi expands `$NAME` in header values from the runner's environment, which holds the chat's id in `POINTY_AGENT_SESSION_ID`.

The optional `search` object adds semantic step and chat search; see [Semantic search](providers.md#semantic-search). Without `search.embedding` the search boxes stay lexical; with `search.judge` the judge filters the embedding candidates.

### Settings file

By default, the [settings panel](settings.md) shows the effective configuration. Saving checks the submitted values and writes `settings.json` beside the active config file, or to `POINTY_SETTINGS_PATH` if set. The backend writes a temporary file in the same directory and renames it into place, so the backend account needs write access to that directory. It does not modify `config.json`.

While the settings file exists, its `providers`, `models`, and `search` replace those groups in `config.json` **as a whole**. Omitting a provider or model does not restore its definition from the base file. The repository has different rules: `user-repo.url` and `user-repo.branch` each fall back to `config.json` if absent or null in the file; `user-repo.keyfile`, `slurm`, and `agent` always come from `config.json`. A panel save records the effective URL and branch. Removing the settings file restores the base configuration on the next read. An invalid settings file causes a configuration error rather than a fallback.

### Settings command

Set `POINTY_SETTINGS_COMMAND` to delegate the panel's reads and saves to an executable. This does not change how the backend loads `config.json` and `settings.json` at runtime. The command must arrange for accepted changes to reach the running instance.

- `<command> get` prints a JSON object with `version` (a string), `values` (the settings object), and optionally `omitPaths` (an array of strings). Pointy supplies the form itself. Use dot-separated field names: `providers.timeout-seconds` hides that field in every provider row, and `models` hides the entire section. These paths affect only the form: Pointy still returns the command's `values` to the client and does not enforce the omissions on save. Do not return secrets; enforce deployment-specific restrictions in `put`.
- `<command> put` reads `{ "version": "...", "values": {...} }` from stdin. Pointy checks the submitted settings against the base configuration before it calls the command and passes the original values, not a filtered or normalized copy. The command must check the version against the configuration it is about to update. Exit 0 to accept the save (stdout is ignored), 2 for a stale version (**409**), or another nonzero code to refuse it (**400**).

A failed `get`, invalid JSON or a non-object from `get`, or a command that cannot be run returns **500**. On a nonzero exit, Pointy returns stdout as the reason, then stderr if stdout is blank, then a message with the exit code if both are blank. Keep diagnostics safe to show to the client.

### Environment variables

| Variable | Set by | Effect |
| --- | --- | --- |
| `POINTY_CONFIG_PATH` | admin (optional) | Config file path instead of `/home/backend/config.json`. |
| `POINTY_SETTINGS_PATH` | admin (optional) | Settings file path instead of `settings.json` beside the config file. |
| `POINTY_EVENT_LOG` | admin (optional) | JSON-lines HTTP request and Nix evaluation event log path instead of `/home/backend/.local/state/pointy/logs/events.jsonl`; rotated at 20 MiB, keeping 20 backups as `<path>.1`…`<path>.20`. Set to an empty string to disable. |
| `POINTY_LISTEN_HOST` | `services.pointy-backend.listenHost` | Address the backend HTTP listener binds; default `127.0.0.1`. |
| `POINTY_LISTEN_PORT` | `services.pointy-backend.listenPort` | Backend listener port; default `8081`, also used by the supplied vhost. |
| `NIX_REMOTE` | `services.pointy-backend.storeUrl` | Store used by every backend `nix` call; read once at startup. |
| `POINTY_REALISE_COMMAND` | `services.pointy-backend.slurm.realiseCommand` | Executable each Slurm build job runs as `<command> <derivation>`. |
| `POINTY_SLURM_WATCH_COMMAND` | `services.pointy-backend.slurm.watchCommand` | Executable that streams Slurm snapshots and heartbeats as newline-delimited JSON; default `pointy-slurm-watch`. It is invoked without arguments. |
| `POINTY_SCRATCH_DIR` | `services.pointy-backend.scratchDirectory` | Enables `/scratch*` and gives the agent tool sandbox a read-only bind. |
| `POINTY_UPLOAD_DIR` | `services.pointy-backend.uploadDirectory` | Roots upload staging; when unset, the canonical system temporary directory. |
| `POINTY_COLD_STORAGE_COMMAND` | `services.pointy-backend.coldStorage.command` | Cold storage provider executable; see [Storage](storage.md#provider-interface). |
| `POINTY_STORE_RELEASE_COMMAND` | `services.pointy-backend.storeReleaseCommand` | Shared-store claim executable, run as `<command> hold <path>...` for the paths a run newly roots (an existing GC root is skipped unless its hold or release is pending or it was released) and once at startup for every current GC root target (in batches of at most 500 paths), `<command> release <path>...` for the durable released set, `<command> settle job <id>...` after a Slurm job finishes, `<command> settle upload <store path>` after an ingest roots an upload, and `<command> publish <derivation>...` once per scheduler pass for the build recipes it is about to submit. Set it for a shared store; when set, revision delete skips the cold provider, a failing release is logged instead of failing the delete, and ingest roots uploads. See [Delete with a shared store](storage.md#storage-panel-and-deletion-lifecycle). |
| `POINTY_SETTINGS_COMMAND` | `services.pointy-backend.settingsCommand` | Executable that supplies the settings values and version and handles saves. See [Settings command](#settings-command). |
| `POINTY_STORAGE_DISK_PATH` | `services.pointy-backend.storageDiskPath` | Path whose filesystem the Storage panel measures when `POINTY_STORAGE_CAPACITY_COMMAND` is unset; when this path is unset, the store directory. |
| `POINTY_STORAGE_CAPACITY_COMMAND` | `services.pointy-backend.storageCapacityCommand` | Executable that reports the warm tier's capacity as one JSON object with a required `kind` and `totalBytes`, cached for up to 30 seconds; a quota may report `usedBytes` and otherwise uses the warm kept bytes, while a filesystem reports exactly one of `usedBytes` or `availableBytes`; when unset the panel measures the filesystem at `POINTY_STORAGE_DISK_PATH`. |
| `POINTY_AGENT_MEMORY_MAX` | `services.pointy-backend.agentMemoryMax` | Memory limit shared by the agent sandboxes; default `24G`. |
| `POINTY_AGENT_SANDBOX_STORE` | `services.pointy-backend.agentSandboxStore` | Directory bound read-only at `/nix/store` inside the agent tool sandbox when `NIX_REMOTE` uses a rooted store; defaults to `ROOT/nix/store`. |
| `POINTY_AGENT_SANDBOX_PATH` | the module | Search path inside both agent sandboxes: the `bin` directories of the backend's tools except the Slurm client. Required; the backend refuses to start an agent sandbox without it. |
| `POINTY_TOKEN_AUDIENCE` | `services.pointy-host.tokenAuth.audience` | Required `aud` claim of session tokens. |
| `POINTY_TOKEN_PUBLIC_KEY` | `services.pointy-host.tokenAuth.publicKeyFile` | Ed25519 public key used to verify session tokens. |
| `POINTY_LINKED_DATA_BASE` | `services.pointy-host.linkedDataBase` | Origin used for `@base` in artifact Turtle. |
| `SLURM_CONF` | `services.pointy-backend.slurm.confFile` | Slurm client configuration. |
| `HOME` | the `backend` account | Root of every state path under `/home/backend`. |
