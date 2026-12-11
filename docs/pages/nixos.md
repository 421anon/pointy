---
description: "Options of the Pointy NixOS modules."
---

# NixOS

## NixOS module options

Import `pointy.nixosModules.pointy-host` to install the backend service, nginx virtual host, and agent runtime, and `pointy.nixosModules.single-node-slurm` for a local Slurm runtime. The modules provide these options:

| Option | Default | Purpose |
| --- | --- | --- |
| `services.pointy-host.hostname` | _(required)_ | nginx virtual host name, and the ACME certificate name when `tls` is on. |
| `services.pointy-host.tls` | `true` | Terminate HTTPS in the virtual host with an ACME certificate and redirect HTTP. Turn it off behind a proxy that terminates TLS, or for plain-HTTP local use. |
| `services.pointy-host.frontendPackage` | `null` | Built frontend package served at `/`. When `null`, the virtual host serves no frontend, as in the development VM. |
| `services.pointy-host.basicAuthFile` | `null` | Optional htpasswd file protecting the application virtual host. |
| `services.pointy-host.tokenAuth` | `null` | Optional session-token login gate. Its sub-options are `loginUrl` (required), `audience` (required), and `publicKeyFile` (required, an Ed25519 public key in PEM). See [Login gate](login.md#login-gate). |
| `services.pointy-host.linkedDataBase` | `null` | Origin written as the `@base` of artifact Turtle. `null` leaves IRIs relative to the requesting URL. |
| `services.pointy-host.docsPackage` | `null` | Optional documentation package served at `/docs/`, where the status bar's **Docs** link points; this location disables both the basic-auth and token-auth gates. Build it with `lib.<system>.mkDocs`. |
| `services.pointy-backend.user`, `.group`, `.home` | `backend`, `backend`, `/home/backend` _(read-only)_ | The account the backend, agents and builds run as, and its home. Refer to these when granting the backend host resources or placing secrets such as `config.json`. |
| `services.pointy-backend.listenHost` | `127.0.0.1` | Address the backend HTTP listener binds. The supplied vhost still uses `127.0.0.1:<listenPort>`. |
| `services.pointy-backend.listenPort` | `8081` | Backend HTTP listener port, also used by the supplied vhost. |
| `services.pointy-backend.agentEnvFile` | `null` | Runtime `KEY=VALUE` secret file sourced by systemd, suitable for a sops-nix or agenix path. The runner receives only the coder's and answerer's provider keys. |
| `services.pointy-backend.piConfigDir` | Pointy's `backend/pi` | Pi configuration copied to `/home/backend/.pi` before the backend starts. Pi's model and settings files are regenerated from the effective provider and model settings. |
| `services.pointy-backend.ingestPackage` | built-in `pointy-ingest` (`nix store add` + jq) | Package providing `bin/pointy-ingest DIR NAME`, which turns a directory into a content-addressed store path. See [Data ingest and scratch space](storage.md#data-ingest-and-scratch-space). |
| `services.pointy-backend.storeUrl` | `null` | Nix store for the backend, its evaluators, the agent sandboxes and Slurm builds, exported as `NIX_REMOTE`. `null` uses the host store. |
| `services.pointy-backend.agentSandboxStore` | `null` | Directory bound read-only at `/nix/store` inside the agent tool sandbox when `storeUrl` uses a rooted store, exported as `POINTY_AGENT_SANDBOX_STORE`. `null` binds `ROOT/nix/store`. |
| `services.pointy-backend.storageDiskPath` | `null` | Path whose filesystem the Storage panel measures when `storageCapacityCommand` is null, exported as `POINTY_STORAGE_DISK_PATH`. Set it to the writable directory when the store is a union of directories on one disk, which reports their sizes summed. `null` measures the store. |
| `services.pointy-backend.storageCapacityCommand` | `null` | Executable that reports the warm tier's capacity, exported as `POINTY_STORAGE_CAPACITY_COMMAND`. The backend runs it without arguments and reads one JSON object with a required `kind` and `totalBytes`, optional `label`, optional `usedBytes` for a quota, and exactly one of `usedBytes` and `availableBytes` for a filesystem; a quota without `usedBytes` uses the warm kept bytes. Results are cached for up to 30 seconds. `null` measures the filesystem at `storageDiskPath`. See [Storage capacity](storage.md#storage-capacity). |
| `services.pointy-backend.coldStorage.command` | `null` | Executable of a cold storage provider implementing the [provider interface](storage.md#provider-interface), exported as `POINTY_COLD_STORAGE_COMMAND`. `null` disables cold storage. |
| `services.pointy-backend.storeReleaseCommand` | `null` | Executable that asks a shared store to hold rooted paths, release deleted revision paths, and settle finished jobs, exported as `POINTY_STORE_RELEASE_COMMAND`. The backend runs `<command> hold <path>...` for the paths a run newly roots (an existing GC root is skipped unless its hold or release is pending or it was released), and once at startup for every current GC root target (in batches of at most 500 paths), `<command> release <path>...` for the durable released set, `<command> settle job <id>...` after a Slurm job finishes, and `<command> settle upload <store path>` after an ingest roots an upload. When set, revision delete skips the cold provider, a failing release no longer fails the delete, and uploads are rooted at ingest; `null` keeps standalone behavior. See [Delete with a shared store](storage.md#storage-panel-and-deletion-lifecycle). |
| `services.pointy-backend.settingsCommand` | `null` | Executable that supplies the settings values and version and handles saves, exported as `POINTY_SETTINGS_COMMAND`. With `null`, the panel uses the [local settings file](config.md#settings-file). See [Settings command](config.md#settings-command) for the `get` and `put` interface. |
| `services.pointy-backend.scratchDirectory` | `null` | Directory users browse to wrap a whole subdirectory into a file-upload step. `null` hides the feature. |
| `services.pointy-backend.uploadDirectory` | `null` | Where uploads are staged before ingest. `null` uses the system temporary directory. |
| `services.pointy-backend.buildLogMirror` | `null` | Directory holding the build logs fetched from the configured substituters after a remotely failed build, exported as `POINTY_BUILD_LOG_MIRROR`. Status probes read it like a local log, so a cluster build's failure stays visible after the job ends. `null` disables fetching. See [Termination reasons](builds.md#termination-reasons). |
| `services.pointy-backend.agentMemoryMax` | `24G` | Memory limit shared by every agent sandbox, including sandbox `/tmp`. `null` leaves them unlimited. See [Sandbox and credential boundaries](sandbox.md#sandbox-and-credential-boundaries). |
| `services.pointy-backend.slurm.package` | `config.services.slurm.package` | Slurm package whose client commands the backend runs. |
| `services.pointy-backend.slurm.confFile` | the host's `services.slurm` `slurm.conf` | Cluster configuration the backend submits to, exported as `SLURM_CONF`. |
| `services.pointy-backend.slurm.realiseCommand` | generated `pointy-realise` | Executable on every compute node, run as `<command> <derivation>`. The default runs `nix build --no-link`, passing `--store` when `storeUrl` is set. See [Build execution and GC roots](builds.md#build-execution-and-gc-roots). |
| `services.pointy-backend.slurm.watchCommand` | `pointy-slurm-watch` | Executable the backend runs, without arguments, to receive native Slurm snapshots and transport heartbeats as newline-delimited JSON. It must emit a fresh snapshot on every connection. `services.pointy-slurm-events.scopePrefix` enables account-filtered watches for gateways. |

For a plain multi-node cluster:

| Option | Default | Purpose |
| --- | --- | --- |
| `services.pointy-hub.enable` | `false` | Enable the hub Nix store and build-log receiver. |
| `services.pointy-hub.nodeKeys` | `[]` | Compute nodes' SSH public keys, used for both the store and the log receiver. |
| `services.pointy-hub.nodePublicKeys` | `[]` | Compute nodes' Nix signing public keys; the untrusted store user may only add paths signed by one of these. |
| `services.pointy-hub.logUser` | `pointy-log` | System user that receives build logs. |
| `services.pointy-hub.realiseCommand` | `/run/current-system/sw/bin/pointy-realise-hub` _(read-only)_ | Command installed by `pointy-node`; set the backend's `slurm.realiseCommand` to it when the backend runs on the hub. |
| `services.pointy-node.enable` | `false` | Enable the compute-node integration. |
| `services.pointy-node.signingKeyFile` | _(required)_ | Secret Nix signing key for this node's outputs; the Slurm build user must be able to read it. |
| `services.pointy-node.nodePublicKeys` | `[]` | Nix public signing keys of all compute nodes, used to verify hub-substituted paths. |
| `services.pointy-node.hub.host` | _(required)_ | Hub hostname or address. |
| `services.pointy-node.hub.user` | `nix-ssh` | SSH user of the hub's Nix store. |
| `services.pointy-node.hub.logUser` | `pointy-log` | SSH user of the hub's build-log receiver. |
| `services.pointy-node.hub.port` | `null` | Hub SSH port; `null` uses the OpenSSH default. |
| `services.pointy-node.hub.sshKeyFile` | _(required)_ | Private SSH key this node presents to the hub; the Slurm build user must be able to read it. |
| `services.pointy-node.hub.hostPublicKey` | `null` | Base64 SSH host public key used to pin the hub. `null` uses the node's known hosts. |

For the local Slurm event broker (`pointy.nixosModules.slurm-events`, imported automatically by `single-node-slurm`):

| Option | Default | Purpose |
| --- | --- | --- |
| `services.pointy-slurm-events.enable` | `false` | Enable the local Slurm event broker and lifecycle hooks. |
| `services.pointy-slurm-events.socketPath` | `/run/pointy-slurm-events/broker.sock` | Local UNIX socket for broker, watcher, and notifier communication. |
| `services.pointy-slurm-events.group` | `pointy-slurm-events` _(read-only)_ | Group allowed to connect to the broker socket. |
| `services.pointy-slurm-events.extraUsers` | `[]` | Users added to `group` so the backend or runner can watch and notify. |
| `services.pointy-slurm-events.heartbeatIntervalSeconds` | `10` | Seconds between broker heartbeat frames; heartbeats never run Slurm commands. |
| `services.pointy-slurm-events.accountWatchUsers` | `[]` | Users permitted to open account-filtered watches (such as a cluster gateway). |
| `services.pointy-slurm-events.scopePrefix` | `null` | Job-name prefix placed before a Slurm account name for account-filtered watches; `null` refuses account watches. |
| `services.pointy-slurm-events.stateFile` | `/var/lib/pointy-slurm-events/terminal-state.json` | Persisted bounded terminal-job hints across broker and controller restarts. |
| `services.pointy-slurm-events.trustedUsers` | `[ "root" "slurm" ]` | Producer users allowed to submit terminal, start, node, and reset events. |
| `services.pointy-slurm-events.configureSlurm` | `true` | Wire `JobComp`, `Prolog`, `strigger` node hooks, and `slurmd` lifecycle notifications into `services.slurm`. |
| `services.pointy-slurm-events.jobCompletionFile` | `null` | Optional `jobcomp/filetxt` log appended alongside the completion hook to preserve `sacct -f` accounting. |
| `services.pointy-slurm-events.slurmPackage` | `config.services.slurm.package` | Slurm package providing `squeue`, `sinfo`, `scontrol`, and `strigger`. |
| `services.pointy-slurm-events.watchCommand`, `.notifyCommand`, `.brokerCommand`, `.jobCompletionHook`, `.prologHook`, `.nodeTriggerHook`, `.package` | generated paths _(read-only)_ | Store paths of the watcher, notifier, broker, and hook scripts for custom Slurm or gateway wiring. |

The nginx configuration keeps `/backend/` SSE responses unbuffered and allows hour-long reads. If you replace the supplied reverse proxy, preserve those settings for the `/events` stream and the agent-turn streams.

## NixOS integration

Use `services.pointy-backend.agentEnvFile` for provider API keys and `services.pointy-backend.piConfigDir` for extensions and static Pi configuration; both options are described under [NixOS module options](#nixos-module-options). After changing the contents of the environment file, restart `backend.service` so it receives the new credentials. Saving [settings](settings.md) does not reload the service environment.

The service copies `piConfigDir` to `/home/backend/.pi` before each start, makes it readable only by the `backend` account, and adds the bundled question and glovebox extensions. Entries under `agent/extensions/` reach chat sessions; add a custom extension there. The backend regenerates `.pi/agent/models.json` and `.pi/agent/settings.json` from `providers`, `models.coder`, and `models.answerer`, so edits to those two files in `piConfigDir` do not survive. Make durable configuration changes in the source directory, not in the generated copy. A missing optional environment file does not prevent service startup, so a running service does not prove the chat provider key was loaded.
