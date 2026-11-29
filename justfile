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

# Build Melange + MLX browser testbed
web:
    dune build @web

# Clean build artifacts
clean:
    dune clean

