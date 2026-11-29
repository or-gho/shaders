# Default recipe: list available commands
default:
    @just --list

# Fast type-check across native and Melange targets
check:
    dune build @check

# Full build (OCaml, Melange JS output, and PPXs)
build:
    dune build

# Run all Alcotest, QCheck property, and Cram (.t) tests
test:
    dune runtest

# Format all .ml, .mli, and .mlx files with ocamlformat
fmt:
    dune fmt

# Build local and dependency odoc documentation
doc:
    dune build @doc

# Inspect all public types, values, and modules in local .mli files
api:
    @rg -n "^(type|val|module|exception) " lib/ || grep -rnE "^(type|val|module|exception) " lib/

# Inspect an installed opam package's .mli interface (e.g., `just pkg-api shaders_of_ocaml`)
pkg-api pkg:
    @dir="$(opam var lib)/{{pkg}}" && ls -1 "$dir"/*.mli && cat "$dir"/*.mli

# Clean build artifacts
clean:
    dune clean

# Build Melange + MLX Shader Studio web bundle
web:
    dune build @/home/m/ocaml-projects/shaders/web

# Start Vite dev server for the Shader Studio UI (http://localhost:8000)
web-dev:
    dune build @/home/m/ocaml-projects/shaders/web && npm run web:dev

# Build web bundle and run headless Chromium WebGL2 + WebGPU Playwright tests
web-test:
    npm run web:test

# Run full verification across native tests, Melange build, and browser GPU tests
verify-all: test web web-test

