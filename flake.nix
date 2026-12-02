{
  description = "Elara Programming Language";
  inputs = {
    haskellNix.url = "github:ican-group/haskell.nix";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    git-hooks-nix = {
      url = "github:cachix/pre-commit-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    flake-parts.url = "github:hercules-ci/flake-parts";
    systems.url = "github:nix-systems/default";
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  nixConfig = {
    # haskell.nix computes the cabal plan during evaluation
    allow-import-from-derivation = true;
    extra-substituters = [
      "https://cache.bristermitten.me/elara"
      "https://cache.zw3rk.com"
    ];
    extra-trusted-public-keys = [
      "elara:6GWLPsvcEXZFVCx4J8I8sB4jjppOB2/ISjt5oGXXkLo="
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
    ];
  };

  outputs =
    { flake-parts, ... }@inputs:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = import inputs.systems;
      # the newest Hackage snapshot the locked haskell.nix can solve against, e.g. "2026-11-24T04:43:20"
      # `just bump-index-state` reads this to bump the `index-state` in `cabal.project
      flake.lib.latestIndexState = inputs.nixpkgs.lib.last (
        builtins.attrNames (import "${inputs.haskellNix.inputs.hackage}/index-state.nix")
      );
      imports = [ ./nix/formatting.nix ];
      perSystem =
        {
          config,
          system,
          lib,
          ...
        }:
        let
          pkgs = import inputs.nixpkgs {
            inherit system;
            config = inputs.haskellNix.config // {
              # sydtest has a custom license which nixpkgs counts as unfree
              allowUnfreePredicate = pkg: lib.hasPrefix "sydtest" (lib.getName pkg);
            };
            overlays = [ inputs.haskellNix.overlay ];
          };
          project = import ./nix/project.nix { inherit pkgs; };
          flake = project.flake { crossPlatforms = p: [ p.wasi32 ]; };
          profiled = project.appendModule {
            modules = [
              {
                enableLibraryProfiling = true;
                packages.effectful-core.components.library.profilingDetail = "none";
              }
            ];
          };
          exes = p: p.hsPkgs.elara.components.exes;
          inherit (exes project) elara;
          elara-wasm = import ./nix/wasm.nix {
            inherit pkgs;
            inherit (exes project.projectCross.wasi32) elara;
          };
          elara-haddock = import ./nix/haddock.nix {
            inherit pkgs;
            elara = project.hsPkgs.elara.components.library;
          };
          # the musl cross target for this machine's architecture
          muslCross = if pkgs.stdenv.hostPlatform.isAarch64 then "aarch64-multiplatform-musl" else "musl64";
        in
        {
          _module.args.pkgs = pkgs;
          devShells = {
            default = flake.devShells.default.overrideAttrs (old: {
              # (re)install the pre-commit hook
              shellHook = (old.shellHook or "") + config.pre-commit.installationScript;
            });
            # profiling devshell
            profiling = (profiled.flake { }).devShells.default;
            wasm = project.projectCross.wasi32.shellFor {
              withHoogle = false;
              # cabal builds build-tool-depends (i.e. alex) with the native ghc on PATH
              nativeBuildInputs = [ pkgs.haskell-nix.compiler.${project.args.compiler-nix-name} ];
            };
          };
          checks = flake.checks // {
            # add wasm and haddock to checks so they're always built
            # and other jobs can just fetch them
            inherit elara-wasm elara-haddock;
            editors-typecheck = (import ./nix/editors.nix { inherit pkgs; }).typecheck;
          };
          packages = {
            default = elara;
            inherit elara elara-wasm elara-haddock;
            weeder-report = import ./nix/weeder.nix { inherit pkgs project; };
          }
          // lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
            elara-static = (exes project.projectCross.${muslCross}).elara;
          }
          // lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
            elara-portable = import ./nix/portable-darwin.nix { inherit project; };
          };
        };
    };
}
