{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    dream2nix = {
      url = "github:nix-community/dream2nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    globset = {
      url = "github:pdtpartners/globset";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    nixos-shell = {
      url = "github:Mic92/nixos-shell";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    sbox.url = "github:DavHau/sbox";
    llm-agents.url = "github:numtide/llm-agents.nix";
    pi-glovebox = {
      url = "github:421anon/pi-glovebox/v0.3.0";
      flake = false;
    };
  };

  outputs =
    { self, nixpkgs, flake-utils, dream2nix, nixos-shell, sbox, llm-agents, pi-glovebox, ... }:
    let
      pointyBootstrap =
        { lib, pkgs, ... }:
        let
          targetSystem = pkgs.stdenv.hostPlatform.system;
          internalOption =
            type:
            lib.mkOption {
              inherit type;
              internal = true;
              readOnly = true;
            };
        in
        {
          options.services.pointy.internal = {
            source = internalOption lib.types.str;
            piConfigDir = internalOption lib.types.path;
            packages = {
              backend = internalOption lib.types.package;
              frontend = internalOption lib.types.package;
              pi = internalOption lib.types.package;
              sbox = internalOption lib.types.package;
              pi-glovebox = internalOption lib.types.package;
            };
          };

          config.services.pointy.internal = {
            source = toString self;
            piConfigDir = "${self}/backend/pi";
            packages = {
              backend = self.packages.${targetSystem}.backend;
              frontend = self.packages.${targetSystem}.frontend;
              pi = llm-agents.packages.${targetSystem}.pi;
              sbox = sbox.packages.${targetSystem}.sbox;
              pi-glovebox = pkgs.callPackage pi-glovebox { };
            };
          };
        };
    in
    flake-utils.lib.eachDefaultSystem
      (system:
        let
          pkgs = import nixpkgs { inherit system; };
          mkApp = name: script: {
            type = "app";
            program = toString (pkgs.writeShellScript name script);
          };
        in
        {
          lib.tokenAuthVhost = import ./modules/token-auth-vhost.nix;

          lib.mkFixtureServer =
            { fixture
            , state
            , frontend
            , port ? 8080
            }:
            pkgs.writeShellScript "pointy-fixture-server" ''
              work="''${TMPDIR:-/tmp}/pointy-fixture"
              mkdir -p "$work"
              export HOME="$work/home"
              export POINTY_AGENT_SANDBOX_PATH="''${POINTY_AGENT_SANDBOX_PATH:-$PATH}"
              exec ${self.packages.${system}.backend}/bin/pointy-fixture-server \
                --repo-source ${fixture} \
                --state ${state} \
                --frontend ${frontend} \
                --work-dir "$work" \
                --port ${toString port} \
                "$@"
            '';

          lib.mkDocs =
            { screenshots }:
            pkgs.callPackage ./docs {
              inherit screenshots;
              inherit (self.packages.${system}) sourcey openapi-json;
            };

          apps = {
            update-elm = mkApp "update-elm" ''
              cd frontend
              ${pkgs.elm2nix}/bin/elm2nix convert > elm-srcs.nix
              ${pkgs.elm2nix}/bin/elm2nix snapshot
            '';
            generate-openapi = mkApp "generate-openapi" ''
              exec ${self.packages.${system}.backend}/bin/generate-openapi "''${1:-openapi.json}"
            '';
            install-elm-pkg = mkApp "install-elm-pkg" ''
              ${pkgs.elmPackages.elm}/bin/elm install "$@"
            '';
            uninstall-elm-pkg = mkApp "uninstall-elm-pkg" ''
              ${pkgs.elmPackages.elm-json}/bin/elm-json uninstall "$@"
            '';
            dev-vm = {
              type = "app";
              program = toString (pkgs.writeScript "dev-vm" ''
                #!${pkgs.bash}/bin/bash
                if [ ! -f backend/dev-config.json ]; then
                  echo "error: backend/dev-config.json is missing. Copy backend/example-config.json to backend/dev-config.json and fill in your settings." >&2
                  exit 1
                fi
                export POINTY_DEV_CONFIG_DIR="$(realpath backend)"
                exec ${nixos-shell.packages.${system}.nixos-shell}/bin/nixos-shell --flake .#dev-vm
              '');
            };
          };
          packages = {
            backend = pkgs.haskell.lib.dontHaddock (
              pkgs.haskell.lib.disableLibraryProfiling (
                pkgs.haskell.lib.addTestToolDepends
                  (pkgs.haskellPackages.callCabal2nix "backend" ./backend { })
                  [ pkgs.git pkgs.nix ]
              )
            );
            frontend = dream2nix.lib.evalModules {
              packageSets.nixpkgs = nixpkgs.legacyPackages.${system};
              modules = [ ./frontend/module.nix ];
              specialArgs = { inherit self; };
            };
            openapi-json = pkgs.runCommand "openapi.json" { } ''
              ${self.packages.${system}.backend}/bin/generate-openapi $out
            '';
            sourcey = pkgs.callPackage ./docs/sourcey { };
          };
          devShells = {
            backend = self.packages.${system}.backend.env.overrideAttrs (oldAttrs: {
              buildInputs = oldAttrs.buildInputs ++ (with pkgs; [ haskell-language-server cabal-install fourmolu ]);
            });
          };
          checks = {
            docs-links = pkgs.runCommand "pointy-docs-links" {
              nativeBuildInputs = [ pkgs.nodejs ];
            } ''
              node ${./docs/check-docs.mjs} ${./docs/pages}
              touch $out
            '';
          } // nixpkgs.lib.optionalAttrs (system == "x86_64-linux") {
            hub-realise = import ./tests/hub-realise.nix { inherit pkgs; };
          };
        })
    // {
      nixosModules = rec {
        slurm-events = {
          imports = [ ./slurm-events/nixos-module.nix ];
        };
        bootstrap = {
          key = "github:421anon/pointy#nixosModules.bootstrap";
          imports = [ pointyBootstrap ];
        };
        pointy-host = {
          imports = [
            bootstrap
            ./modules/pointy-host.nix
          ];
        };
        pointy-node = {
          imports = [ ./modules/pointy-node.nix ];
        };
        pointy-hub = {
          imports = [ ./modules/pointy-hub.nix ];
        };
        single-node-slurm = {
          imports = [
            bootstrap
            ./modules/single-node-slurm.nix
          ];
        };
        dev-vm = {
          imports = [
            bootstrap
            ./modules/dev-vm.nix
          ];
        };
      };

      nixosConfigurations = {
        dev-vm = nixpkgs.lib.nixosSystem {
          system = "x86_64-linux";
          modules = [ self.nixosModules.dev-vm ];
        };
      };
    };
}
