ghc_flags := '--ghc-options=-O1' # todo create separate dev and release options?

[private]
default:
    @just --list

clean:
    rm -rf build/

# Build everything
build:
    cabal build {{ ghc_flags }} all

# Format the project
fmt:
    nix fmt

# Start a REPL for the elara library
repl:
    cabal repl {{ ghc_flags }} elara

# Run the project tests, optionally filtering with args (e.g. `just test -p Parse`)
test *args:
    cabal test {{ ghc_flags }} elara-test --test-options='{{ args }}'

# Run an Elara file, e.g. `just run examples/json_parser.elr --target jvm`
[arg('target', long='target', pattern='interp|jvm')]
run file target='interp':
    cabal run {{ ghc_flags }} elara -- run {{ file }} --target {{ target }}

# Run a profiled interpreter run of a given Elara file, writing to `elara.prof`
# Must be run inside `nix develop .#profiling`
profile file *args:
    cabal run --builddir=dist-profile --enable-profiling --profiling-detail=late {{ ghc_flags }} elara -- run {{ file }} {{ args }} +RTS -P -RTS

# Compile an optimised binary and save it as a baseline binary with the given name
bench-save name:
    cabal build {{ ghc_flags }} exe:elara
    mkdir -p dist-bench
    cp "$(cabal list-bin {{ ghc_flags }} exe:elara)" dist-bench/{{ name }}

# Time the current build against every saved baseline binary with hyperfine
bench file *args:
    #!/usr/bin/env bash
    set -euo pipefail
    cabal build {{ ghc_flags }} exe:elara
    cmds=(-n current "$(cabal list-bin {{ ghc_flags }} exe:elara) run {{ file }}")
    for bin in dist-bench/*; do
        if [[ -x $bin ]]; then cmds+=(-n "${bin##*/}" "$bin run {{ file }}"); fi
    done
    hyperfine {{ args }} "${cmds[@]}"

# Move to the newest haskell.nix and the newest Hackage snapshot it knows about
bump-index-state:
    #!/usr/bin/env bash
    set -euo pipefail
    nix flake update haskellNix
    state=$(nix eval --raw .#lib.latestIndexState)
    sed -i.bak "s/^index-state: .*/index-state: $state/" cabal.project
    rm cabal.project.bak

# Install the `elara` binary locally for testing, e.g. for the LSP server.
install:
    cabal install {{ ghc_flags }} --overwrite-policy=always

# Test the TextMate grammar against the real lexer
test-grammar:
    npm ci --prefix editors/textmate
    cabal test {{ ghc_flags }} --test-show-details=streaming elara-grammar

# Build the compiler's Haddock into haddocks/ (the docs site checks its links against it)
haddock:
    nix build .#elara-haddock -o haddocks --print-build-logs

# Install the docs dependencies
docs-install:
    npm ci --prefix docs

# Run the docs site locally.
docs-dev: docs-install
    npm --prefix docs run dev

# Build the docs site into docs/dist.
docs-build: docs-install
    npm --prefix docs run check
    npm --prefix docs run build
    cp -R haddocks/. docs/dist/haddock
    # files from nix store are read-only
    chmod -R u+w docs/dist/haddock
