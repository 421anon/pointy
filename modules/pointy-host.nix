{
  config,
  pkgs,
  lib,
  ...
}:
let
  pointy = config.services.pointy.internal;
  cfg = config.services.pointy-backend;
  hostCfg = config.services.pointy-host;
  backendUrl = "http://127.0.0.1:${toString cfg.listenPort}";

  agentSandbox = pkgs.symlinkJoin {
    name = "sbox";
    paths = [ pointy.packages.sbox ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      wrapProgram $out/bin/sbox --add-flags "--network isolated --history off"
    '';
  };

  agentToolPackages =
    (with pkgs; [
      bashInteractive
      coreutils
      diffutils
      findutils
      gawk
      gnugrep
      gnused
      gzip
      jq
      ripgrep
      which
      file
      (diffoscope.override { enableBloat = false; })
      gitMinimal
      gnutar
      openssh
      systemd
    ])
    ++ [
      config.nix.package
      agentSandbox
      pointy.packages.pi
      pointy.packages.pi-glovebox
      cfg.ingestPackage
    ];

  agentEnvLink = lib.optionalString (cfg.agentEnvFile != null) ''
    ln -sfn ${lib.escapeShellArg (toString cfg.agentEnvFile)} ${cfg.home}/agent-env
  '';

  rpivExtension = pkgs.callPackage ./rpiv-ask-user-question.nix { };

  piConfigLink = ''
    rm -rf ${cfg.home}/.pi
    cp -r ${lib.escapeShellArg (toString cfg.piConfigDir)} ${cfg.home}/.pi
    chown -R ${cfg.user}:${cfg.group} ${cfg.home}/.pi
    chmod -R u=rwX,go= ${cfg.home}/.pi
    mkdir -p -m u=rwx,go= ${cfg.home}/.pi/agent/extensions
    ln -sfn ${rpivExtension} ${cfg.home}/.pi/agent/extensions/rpiv-ask-user-question
    ln -sfn ${pointy.packages.pi-glovebox}/share/pi-glovebox ${cfg.home}/.pi/agent/extensions/pi-glovebox
  '';


  pointyRealise = pkgs.writeShellApplication {
    name = "pointy-realise";
    runtimeInputs = [ config.nix.package ];
    text = ''
      nix build --no-link ${lib.optionalString (cfg.storeUrl != null) "--store ${lib.escapeShellArg cfg.storeUrl} "}-- "$1^*"
    '';
  };

  nixCopyIngest = pkgs.writeShellApplication {
    name = "pointy-ingest";
    runtimeInputs = [
      config.nix.package
      pkgs.jq
    ];
    text = ''
      store_path=$(nix --extra-experimental-features nix-command store add --mode nar --hash-algo sha256 --name "$2" "$1")
      nix --extra-experimental-features nix-command path-info --json "$store_path" \
        | jq -c --arg path "$store_path" \
          '[.[]][0] | {ok: true, store_path: $path, nar_hash: .narHash, nar_size: .narSize, references_source: false}'
    '';
  };

  backendEnvironment = {
    POINTY_LISTEN_HOST = cfg.listenHost;
    POINTY_LISTEN_PORT = toString cfg.listenPort;
    POINTY_REALISE_COMMAND = cfg.slurm.realiseCommand;
    POINTY_SLURM_WATCH_COMMAND = cfg.slurm.watchCommand;
  }
  // lib.optionalAttrs (cfg.storeUrl != null) { NIX_REMOTE = cfg.storeUrl; }
  // lib.optionalAttrs (cfg.scratchDirectory != null) { POINTY_SCRATCH_DIR = cfg.scratchDirectory; }
  // lib.optionalAttrs (cfg.buildLogMirror != null) { POINTY_BUILD_LOG_MIRROR = cfg.buildLogMirror; }
  // lib.optionalAttrs (cfg.uploadDirectory != null) { POINTY_UPLOAD_DIR = cfg.uploadDirectory; }
  // lib.optionalAttrs (cfg.coldStorage.command != null) { POINTY_COLD_STORAGE_COMMAND = cfg.coldStorage.command; }
  // lib.optionalAttrs (cfg.storeReleaseCommand != null) { POINTY_STORE_RELEASE_COMMAND = cfg.storeReleaseCommand; }
  // lib.optionalAttrs (cfg.settingsCommand != null) { POINTY_SETTINGS_COMMAND = cfg.settingsCommand; }
  // lib.optionalAttrs (cfg.storageDiskPath != null) { POINTY_STORAGE_DISK_PATH = cfg.storageDiskPath; }
  // lib.optionalAttrs (cfg.storageCapacityCommand != null) { POINTY_STORAGE_CAPACITY_COMMAND = cfg.storageCapacityCommand; }
  // lib.optionalAttrs (cfg.agentMemoryMax != null) { POINTY_AGENT_MEMORY_MAX = cfg.agentMemoryMax; }
  // lib.optionalAttrs (cfg.agentSandboxStore != null) { POINTY_AGENT_SANDBOX_STORE = cfg.agentSandboxStore; }
  // { POINTY_AGENT_SANDBOX_PATH = lib.makeBinPath agentToolPackages; }
  // lib.optionalAttrs (hostCfg.tokenAuth != null) {
    POINTY_TOKEN_AUDIENCE = hostCfg.tokenAuth.audience;
    POINTY_TOKEN_PUBLIC_KEY = "${hostCfg.tokenAuth.publicKeyFile}";
  }
  // lib.optionalAttrs (hostCfg.linkedDataBase != null) { POINTY_LINKED_DATA_BASE = hostCfg.linkedDataBase; };

  agentMemoryServiceConfig = lib.optionalAttrs (cfg.agentMemoryMax != null) {
    Delegate = "memory";
    DelegateSubgroup = "main";
    OOMPolicy = "continue";
  };
in
{
  options.services.pointy-backend = {
    user = lib.mkOption {
      type = lib.types.str;
      default = "backend";
      readOnly = true;
      description = "Account the backend, its agents and its Slurm build jobs run as. Grant access to host resources through this name.";
    };

    group = lib.mkOption {
      type = lib.types.str;
      default = "backend";
      readOnly = true;
      description = "Primary group of the backend account.";
    };

    home = lib.mkOption {
      type = lib.types.str;
      default = "/home/backend";
      readOnly = true;
      description = ''
        Home directory of the backend account. It holds the backend's state, `config.json`
        (unless `POINTY_CONFIG_PATH` points elsewhere), the SSH keys `config.json` names,
        and the `agent-env` link.
      '';
    };

    listenHost = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = ''
        Address Warp binds the backend HTTP listener to. The default keeps the
        backend on loopback behind nginx. Set to `0.0.0.0` only when the
        backend must be reachable directly.
      '';
      example = "0.0.0.0";
    };

    listenPort = lib.mkOption {
      type = lib.types.port;
      default = 8081;
      description = ''
        TCP port Warp binds the backend HTTP listener to. The bundled nginx
        vhosts use the same value.
      '';
      example = 8081;
    };

    agentEnvFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = ''
        Path on the host to a `KEY=VALUE` env file containing runtime secrets for the
        backend and agent runner (e.g. NEURALWATT_API_KEY). Sourced by systemd via EnvironmentFile.
        When set, `agent-env` in the backend's home is symlinked to this path before the backend
        service starts. Use this with sops-nix / agenix by pointing at the decrypted
        runtime path (typically /run/secrets/...).
      '';
      example = "/run/secrets/pointy-agent-env";
    };

    piConfigDir = lib.mkOption {
      type = lib.types.path;
      default = pointy.piConfigDir;
      defaultText = lib.literalExpression "config.services.pointy.internal.piConfigDir";
      description = ''
        Directory copied to /home/backend/.pi before the backend starts.
        Defaults to backend/pi from this flake.
      '';
      example = lib.literalExpression "./pi-config";
    };

    ingestPackage = lib.mkOption {
      type = lib.types.package;
      default = nixCopyIngest;
      defaultText = lib.literalMD "a `pointy-ingest` that copies the directory into the store with `nix store add`";
      description = ''
        Package providing `bin/pointy-ingest DIR NAME`, which turns a directory into a
        content-addressed store path in the store the backend builds with. It runs as the
        backend user and prints JSON lines: optional `{"progress":{"done":N,"total":N}}`,
        then `{"ok":true,"store_path":…,"nar_hash":…,"nar_size":N,"references_source":B}`
        or `{"ok":false,"error":…}`. With `references_source = true` the store path keeps
        reading the source bytes, so the backend never deletes the source.
      '';
    };

    storeUrl = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Nix store the backend, its evaluators, its agents and its Slurm build jobs use,
        exported to the backend as NIX_REMOTE. For `unix://SOCKET?root=ROOT` the backend
        reads store contents from ROOT/nix/store. Slurm jobs reach it through the default
        `slurm.realiseCommand`, which passes this URL as `nix build --store`. Null uses
        the host store.
      '';
      example = "unix:///nix/var/nix/daemon-socket/socket?root=/var/lib/pointy-store/root";
    };

    agentSandboxStore = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Directory bound read-only at `/nix/store` inside the agent tool sandbox when
        `storeUrl` uses a rooted store, exported as `POINTY_AGENT_SANDBOX_STORE`.
        Use a read-only union of the rooted store and the host `/nix/store` so both
        build outputs and the host's agent tool closures resolve at `/nix/store`.
        Null binds `ROOT/nix/store`.
      '';
      example = "/var/lib/pointy-store/sandbox-store";
    };

    storageDiskPath = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Path whose filesystem the Storage panel reports as its capacity when
        storageCapacityCommand is null, exported as POINTY_STORAGE_DISK_PATH.
        Set it to the directory new store paths are written to when the store is a
        union of several directories on one disk, because the union reports their
        sizes summed. Null measures the store itself.
      '';
      example = "/var/lib/pointy-store/upper";
    };

    storageCapacityCommand = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Executable of a storage capacity provider, exported as
        POINTY_STORAGE_CAPACITY_COMMAND. The backend runs it without arguments and
        reads one JSON object with kind ("filesystem" or "quota"), totalBytes,
        exactly one of usedBytes or availableBytes, and an optional label
        (default "disk" for filesystem, "quota" for quota). The result is
        reused for up to 30 seconds, and a Storage request refreshes it.
        Null measures the filesystem at storageDiskPath instead.
      '';
      example = "/usr/local/bin/storage-capacity";
    };

    coldStorage.command = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Executable of a cold storage provider, exported as POINTY_COLD_STORAGE_COMMAND.
        The backend runs `<command> status <output-path>`,
        `<command> offload <output-path>`,
        `<command> onload <output-path> <relative-path>`,
        `<command> delete <output-path>` and one long-lived `<command> watch` as described in the
        storage documentation, so the provider must reach its own service from the
        backend's user. Null disables cold storage.
      '';
      example = "/run/current-system/sw/bin/pointy-cold-storage";
    };

    storeReleaseCommand = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Executable that asks a shared store to free deleted paths, exported as
        POINTY_STORE_RELEASE_COMMAND. After a revision delete removes its GC roots,
        the backend's reclaimer deletes the paths locally with one
        `nix store delete --skip-alive` and runs `<command> release <path>...` with
        every path it deleted. When set, revision delete does not call the cold
        storage provider, and uploads are rooted at ingest. Null keeps standalone
        behavior: the reclaimer asks the cold provider to delete cold copies before
        the local delete.
      '';
      example = "/run/current-system/sw/bin/pointy-store-release";
    };

    settingsCommand = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Executable that owns the settings panel's settings, exported as
        POINTY_SETTINGS_COMMAND. The backend runs `<command> get`, which prints
        `{ "version": "...", "values": {...}, "omitPaths": [...] }`; `omitPaths` is
        optional and hides the named form fields. A save runs `<command> put` with
        `{ "version": "...", "values": {...} }` on stdin. Exit 0 accepts the save and
        exit 2 rejects it as a conflict, answering 409 with the command's stdout, or
        stderr when stdout is empty; any other non-zero exit refuses the save with
        that message. Null keeps the settings in `settings.json` next to `config.json`.
      '';
      example = "/run/current-system/sw/bin/pointy-settings";
    };

    scratchDirectory = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Directory users browse to wrap a whole subdirectory into a file-upload step.
        Anything the backend user can read inside it can be wrapped. Null disables wrapping.
      '';
      example = "/data";
    };

    buildLogMirror = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Directory that keeps build logs fetched from the configured substituters, so
        status resolution finds the log of a remotely failed build locally. The backend
        user must own it. Exported as POINTY_BUILD_LOG_MIRROR. Null keeps logs only in
        the Nix store's log directory.
      '';
      example = "/var/lib/pointy/build-logs";
    };

    uploadDirectory = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Directory that receives uploaded files before ingest. Uploads stay here when the
        ingest program references its source, so it must be persistent in that case.
        Null stages uploads in the system temporary directory.
      '';
      example = "/data/pointy-uploads";
    };

    agentMemoryMax = lib.mkOption {
      type = lib.types.nullOr (lib.types.strMatching "[0-9]+[KMGT]?");
      default = "24G";
      description = ''
        Memory limit shared by every agent sandbox and the processes it starts, including
        files in the sandbox /tmp. When it is exceeded the kernel kills the largest process
        in the sandboxes and the backend keeps running. The agents are told the limit and
        pointed at step runs for full-size work. Null leaves the sandboxes unlimited.
      '';
      example = "16G";
    };

    slurm = {
      package = lib.mkOption {
        type = lib.types.package;
        default = config.services.slurm.package;
        defaultText = lib.literalExpression "config.services.slurm.package";
        description = "Slurm package whose client commands the backend runs to submit and track build jobs.";
      };

      confFile = lib.mkOption {
        type = lib.types.str;
        default = "${config.services.slurm.etcSlurm}/slurm.conf";
        defaultText = lib.literalExpression ''"''${config.services.slurm.etcSlurm}/slurm.conf"'';
        description = "slurm.conf of the cluster the backend submits build jobs to, exported as SLURM_CONF.";
      };

      realiseCommand = lib.mkOption {
        type = lib.types.str;
        default = "${pointyRealise}/bin/pointy-realise";
        defaultText = lib.literalMD ''
          a `pointy-realise` script that runs `nix build --no-link -- "$1^*"`, passing
          `--store` when `services.pointy-backend.storeUrl` is set
        '';
        description = ''
          Executable on every compute node. Each Slurm build job runs exactly
          `<command> <drv>`, where `<drv>` is the absolute store path of a derivation the
          backend already evaluated.

          Exit 0 means every output of that derivation is valid in the backend's store
          and the build log is readable there. Exit 75 means the build environment
          failed rather than the build: the backend reports a platform failure and
          never blames the step, whatever build log exists. Any other exit leaves the
          build failed.
        '';
        example = "/run/current-system/sw/bin/pointy-realise";
      };

      watchCommand = lib.mkOption {
        type = lib.types.str;
        default = "pointy-slurm-watch";
        description = ''
          Executable that streams Slurm snapshots and transport heartbeats
          as newline-delimited JSON. It must supply a fresh snapshot on every connection.
        '';
      };
    };
  };

  options.services.pointy-host = {
    hostname = lib.mkOption {
      type = lib.types.str;
      description = "Hostname of the Pointy Notebook nginx vhost, used as the virtualHost name and, with `tls`, for ACME.";
      example = "pointy.example.com";
    };

    tls = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Terminate TLS in the vhost with an ACME certificate and redirect HTTP to HTTPS.
        Disable when a reverse proxy in front of this host terminates TLS, or for
        plain-HTTP local use.
      '';
    };

    basicAuthFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = "Path to an htpasswd file gating the nginx vhost. When null, no basic auth is applied.";
    };

    tokenAuth = lib.mkOption {
      type = lib.types.nullOr (lib.types.submodule {
        options = {
          loginUrl = lib.mkOption {
            type = lib.types.str;
            description = "Login page unauthenticated visitors are redirected to, with the original request URI appended as a `redirect` query parameter. After login it must POST a form with `token` and `redirect` fields to /token-login on this host.";
            example = "https://login.example.com/";
          };
          audience = lib.mkOption {
            type = lib.types.str;
            description = "Required `aud` claim of the session token, naming this instance. The UI shows the token's `name` claim, or `sub` without one, as the signed-in user.";
            example = "lab";
          };
          publicKeyFile = lib.mkOption {
            type = lib.types.path;
            description = "Ed25519 public key in PEM format that verifies the session token signatures.";
            example = lib.literalExpression "./session.pub";
          };
        };
      });
      default = null;
      description = "Admit only requests carrying an unexpired EdDSA-signed JWT session token for the audience. The backend verifies the token on every request; nginx redirects unauthenticated navigations to the login page and answers unauthenticated background requests with 401. The status bar shows the signed-in user with a log out action, which clears the session cookie and returns to the login page. When null, the instance is open.";
    };

    linkedDataBase = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "Origin that names this instance's linked data. Artifact Turtle starts with `@base <origin/>`, so its permalink IRIs resolve to this origin whichever host served them. When null, IRIs stay relative to the requesting URL.";
      example = "https://pointy.example.com";
    };

    frontendPackage = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = null;
      description = "Built frontend package served as the site root. When null, the vhost serves no frontend, as in the development VM where it runs separately.";
    };

    docsPackage = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = null;
      description = "Built docs package served under /docs/. If null, /docs/ is not served.";
    };
  };

  config = {
    nix.settings.experimental-features = [
      "nix-command"
      "flakes"
      "pipe-operators"
    ];

    security.polkit = {
      enable = true;
      extraConfig = ''
        polkit.addRule(function(action, subject) {
          if (subject.user === "${cfg.user}" &&
              action.id === "org.freedesktop.systemd1.manage-units") {
            var unit = action.lookup("unit");
            if (unit && unit.indexOf("nix-build-") === 0) {
              return polkit.Result.YES;
            }
          }
        });
      '';
    };

    users.users.${cfg.user} = {
      isNormalUser = true;
      group = cfg.group;
      home = cfg.home;
      linger = true;
    };
    users.groups.${cfg.group} = { };

    systemd.tmpfiles.rules =
      lib.optional (cfg.uploadDirectory != null) "d ${cfg.uploadDirectory} 0750 ${cfg.user} ${cfg.group} -"
      ++ lib.optional (cfg.buildLogMirror != null) "d ${cfg.buildLogMirror} 0700 ${cfg.user} ${cfg.group} -";

    systemd.slices."pointy-builds" = {
      description = "Slice for background nix builds";
    };

    systemd.services.backend = {
      description = "Pointy Notebook Backend Service";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      path = agentToolPackages ++ [ cfg.slurm.package ];
      environment = {
        SLURM_CONF = cfg.slurm.confFile;
      }
      // backendEnvironment;
      preStart = lib.mkBefore ''
        ${agentEnvLink}
        ${piConfigLink}
      '';
      serviceConfig = {
        Type = "simple";
        ExecStart = "${pointy.packages.backend}/bin/backend";
        Restart = "always";
        RestartSec = 5;
        KillMode = "mixed";
        TimeoutStopSec = "5min";
        User = cfg.user;
        Group = cfg.group;
        EnvironmentFile = "-${cfg.home}/agent-env";
        LimitNOFILE = 65536;
      }
      // agentMemoryServiceConfig;
    };

    services.nginx = {
      enable = true;
      recommendedTlsSettings = true;
      recommendedOptimisation = true;
      recommendedGzipSettings = true;
      recommendedProxySettings = true;
      virtualHosts.${hostCfg.hostname} = lib.mkMerge [
        (lib.mkIf (hostCfg.tokenAuth != null) (import ./token-auth-vhost.nix {
          inherit backendUrl lib;
          inherit (hostCfg.tokenAuth) loginUrl;
        }))
        {
          forceSSL = hostCfg.tls;
          enableACME = hostCfg.tls;
          basicAuthFile = lib.mkIf (hostCfg.basicAuthFile != null) hostCfg.basicAuthFile;
          locations."/backend/" = {
            proxyPass = "${backendUrl}/";
            extraConfig = ''
              # SSE safety: prevent proxy buffering so events are flushed immediately.
              proxy_buffering off;
              proxy_cache off;
              proxy_http_version 1.1;
              proxy_set_header Connection "";
              proxy_read_timeout 1h;
              add_header X-Accel-Buffering "no" always;
            '';
          };
          locations."/" = lib.mkIf (hostCfg.frontendPackage != null) {
            root = "${hostCfg.frontendPackage}";
            tryFiles = "$uri $uri/ /index.html";
          };
          locations."/artifact/" = {
            extraConfig = ''
              add_header Vary Accept;
              if ($http_accept ~* "text/turtle") {
                rewrite ^/artifact/(.*)$ /backend/rdf/artifact/$1 last;
              }
            '';
          }
          // lib.optionalAttrs (hostCfg.frontendPackage != null) {
            root = "${hostCfg.frontendPackage}";
            tryFiles = "/index.html =404";
          };
          locations."/docs/" = lib.mkIf (hostCfg.docsPackage != null) {
            alias = "${hostCfg.docsPackage}/";
            extraConfig = ''
              auth_basic off;
              auth_request off;
              if ($uri ~* \.html$) {
                add_header Cache-Control "public, must-revalidate" always;
              }
              if ($uri ~* \.(css|js|woff2|png)$) {
                add_header Cache-Control "public, max-age=31536000, immutable" always;
              }
            '';
          };
        }
      ];
    };
  };
}
