---
description: "The backend's config.toml and environment variables."
---

# Config

## Backend configuration

The backend reads `/home/backend/config.toml` by default; set `POINTY_CONFIG_PATH` when the deployment keeps this instance-specific configuration elsewhere. A config file that does not parse crashes startup with `Failed to parse config: …`, and runtime requests that re-read it fail until it is fixed. The settings panel writes `[[providers]]`, `[models.*]`, and `[search]` to `settings.toml` beside it (or `POINTY_SETTINGS_PATH`); when that file exists, its sections replace those in `config.toml`. See [Editing settings in Pointy](providers.md#editing-settings-in-pointy).

The current configuration format is:

```toml
[user-repo]
url = "git@example.com:org/user-repo.git"
keyfile = "/path/to/deploy-key"
branch = "main"

[slurm]
# Optional. partition defaults to ""; omit account and time-limit, or leave them empty, to use Slurm defaults.
partition = ""
account = ""
time-limit = ""
extra = []
# "scheduler" passes --mem and --cpus-per-task; "metadata-only" records the requirements in the job environment only.
enforcement = "scheduler"

[agent]
# A turn uses two sandboxes. sbox-command starts both; sbox-args configure the
# tool sandbox. runner-command runs Pi in the separate runner sandbox.
sbox-command = "sbox"
sbox-args = ["--bind", "{home}", "{home}"]
runner-command = "pi"
runner-args = []
timeout-seconds = 1800
output-limit-bytes = 1048576
# Parsed for configuration compatibility; automatic age-based pruning is not currently implemented.
session-retention-days = 7
title-prompt = "Name the chat that opens with the request in this message. Reply with the title only: five words at most, no quotes, no punctuation, no explanation."

# AI providers. Each entry names the environment variable that holds its API key,
# so keys never live in this file. With no provider tables there is no model access.
[[providers]]
name = "neuralwatt"
base-url = "https://api.neuralwatt.com/v1"
api-key-env = "NEURALWATT_API_KEY"
timeout-seconds = 60

# The coder takes every agent turn unless [models.answerer] and [models.router] are both
# set; then the router reads each message the user writes and hands questions to the
# answerer. The backend writes both models into Pi's models.json and settings.json before
# a turn and passes --model explicitly.
[models.coder]
provider = "neuralwatt"
protocol = "openai-completions"
model = "deepseek-v4.1-flash"
thinking = "high"
# hosted-tools = ["nw_web_search"]

[models.coder.pi]
name = "DeepSeek V4.1 Flash"
contextWindow = 1000000
maxTokens = 384000
input = ["text", "image"]
reasoning = true
thinkingLevelMap = { minimal = "low", low = "low", medium = "high", high = "high", xhigh = "xhigh", max = "max" }
disabledThinkingLevels = ["off"]
# Prices per million tokens; all four are required and must be written as decimals.
cost = { input = 0.14, output = 0.28, cacheRead = 0.028, cacheWrite = 0.0 }
compat = { supportsStore = false, supportsDeveloperRole = false, supportsReasoningEffort = true, requiresReasoningContentOnAssistantMessages = true }
# headers = { X-NW-Conversation-ID = "$POINTY_AGENT_SESSION_ID" }

# [models.answerer]
# provider = "neuralwatt"
# protocol = "openai-completions"
# model = "kimi-k3"
# thinking = "high"
#
# [models.answerer.pi]
# name = "Kimi K3"
# contextWindow = 1000000
# maxTokens = 131072
# input = ["text", "image"]
# reasoning = true
#
# [models.router]
# provider = "neuralwatt"
# protocol = "systemone"
# model = "clef-flash"

# Optional semantic step and chat search. Without [search.embedding] the search
# boxes stay lexical; with [search.judge] the judge filters the embedding candidates.
# [search]
# limit = 10
# judge-candidates = 24
#
# [search.embedding]
# provider = "neuralwatt"
# protocol = "openai-embeddings"
# model = "qwen3-embedding-8b"
# query-template = "Instruct: Given a search typed into a research notebook, retrieve the analysis steps it refers to\nQuery: {query}"
# chat-query-template = "Instruct: Given a search typed into a research notebook's chat history, retrieve the conversations it refers to\nQuery: {query}"
# document-template = "{document}"
# batch-size = 128
# min-similarity = 0.4
#
# [search.judge]
# provider = "neuralwatt"
# protocol = "systemone"
# model = "clef-flash"
# instructions = "Is step {id} something the person searching for \"{query}\" wants to find?"
# chat-instructions = "Is chat {id} something the person searching for \"{query}\" wants to find?"
# min-relevance = 0.5
```

The `[user-repo]` section tells the backend:

- which Git remote to use for the user repository
- which SSH key to use for Git operations
- which branch contains the live Pointy state

The backend re-reads `config.toml` for every repository transaction, Slurm submission, and `/user-repo-info` request, so changes to the branch, keyfile, and `[slurm]` settings apply without a restart. The `[agent]`, `[[providers]]`, `[models.coder]`, `[models.answerer]`, `[models.router]`, and `[search]` sections are re-read when they are used, so changes apply to the next turn or request. A changed repository `url` applies only at startup: the backend moves `/home/backend/user-repo.git` to `/home/backend/user-repo.git-replaced` and clones the new remote fresh.

The optional `[slurm]` section controls how the backend submits build jobs:

- `partition`: passed as `--partition` when non-empty.
- `account`: passed as `--account` when non-empty.
- `time-limit`: passed as `--time` when non-empty.
- `extra`: appends raw `sbatch` flags after the computed flags; a later duplicate flag wins.
- `enforcement`: sets the Slurm resource-enforcement mode. `"scheduler"` (the default) passes `--mem` and `--cpus-per-task` to `sbatch`. `"metadata-only"` omits those two flags but still exports the requirements as `POINTY_REQ_CPU`, `POINTY_REQ_RAM`, `POINTY_REQ_IOR`, and `POINTY_REQ_IOW` in the job environment, like `"scheduler"` does. I/O requirements are never enforced, and any other value behaves as `"scheduler"`.

Evaluation memory is not configurable: each `nix repl` session is released when it has been idle above a fixed 2 GiB RSS threshold, and the next request starts a fresh session.

The `[agent]` section configures the embedded agent runner. When this section is absent, the backend uses the defaults shown above. Runner secrets are provisioned through the NixOS module, not through `config.toml`; see [NixOS module options](nixos.md#nixos-module-options). For the user-facing agent workflow, see [Agent](agent.md).

### Environment variables

| Variable | Set by | Effect |
| --- | --- | --- |
| `POINTY_CONFIG_PATH` | admin (optional) | Config file path instead of `/home/backend/config.toml`. |
| `POINTY_SETTINGS_PATH` | admin (optional) | Settings file path instead of `settings.toml` beside the config file. |
| `POINTY_LISTEN_HOST` | `services.pointy-backend.listenHost` | Address the backend HTTP listener binds; default `127.0.0.1`. |
| `POINTY_LISTEN_PORT` | `services.pointy-backend.listenPort` | Backend listener port; default `8081`, also used by the supplied vhost. |
| `NIX_REMOTE` | `services.pointy-backend.storeUrl` | Store used by every backend `nix` call; read once at startup. |
| `POINTY_REALISE_COMMAND` | `services.pointy-backend.slurm.realiseCommand` | Executable each Slurm build job runs as `<command> <derivation>`. |
| `POINTY_SLURM_WATCH_COMMAND` | `services.pointy-backend.slurm.watchCommand` | Executable that streams Slurm snapshots and heartbeats as newline-delimited JSON; default `pointy-slurm-watch`. It is invoked without arguments. |
| `POINTY_SCRATCH_DIR` | `services.pointy-backend.scratchDirectory` | Enables `/scratch*` and gives the agent tool sandbox a read-only bind. |
| `POINTY_UPLOAD_DIR` | `services.pointy-backend.uploadDirectory` | Roots upload staging; when unset, the canonical system temporary directory. |
| `POINTY_COLD_STORAGE_COMMAND` | `services.pointy-backend.coldStorage.command` | Cold storage provider executable; see [Storage](storage.md#provider-interface). |
| `POINTY_STORE_RELEASE_COMMAND` | `services.pointy-backend.storeReleaseCommand` | Shared-store claim executable, run as `<command> hold <path>...` for the paths a run newly roots (an existing GC root is skipped unless its hold or release is pending or it was released) and once at startup for every current GC root target (in batches of at most 500 paths), `<command> release <path>...` for the durable released set, `<command> settle job <id>...` after a Slurm job finishes, and `<command> settle upload <store path>` after an ingest roots an upload. Set it for a shared lower store; when set, revision delete skips the cold provider, a failing release is logged instead of failing the delete, and ingest roots uploads. See [Delete with a shared store](storage.md#storage-panel-and-deletion-lifecycle). |
| `POINTY_SETTINGS_COMMAND` | `services.pointy-backend.settingsCommand` | Executable that owns the settings panel's settings: `<command> get` prints `{ form, values, version }`, and `<command> put` reads `{ version, values }` on stdin and saves them. A non-zero exit refuses the save with stdout, or stderr when stdout is empty, as the reason. |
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
