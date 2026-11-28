# Shader Test Suite Specification

## Strict Constraints for Agent

- **Do NOT install or add new opam dependencies** (use ONLY `Alcotest` and OCaml standard library modules like `Random`, `Printf`, `Filename`, `Sys`).
- **Edit ONLY `test/test_shaders.ml`** unless a bug in `lib/` or `ppx/` is exposed.
- **Pre-verified tools on WSL PATH:** `naga` and `glslangValidator`.
- **Verification command:** Run `dune runtest` once after editing and report exact pass/fail counts.

## 1. Compiler Oracle Helpers (Required)

Replace silent skips with strict helpers that run external compilers (`naga` and `glslangValidator`) and report stdout/stderr on failure for `validate_wgsl`, `validate_glsl`, and `validate_both`.

## 2. Unit & Weak-Property Test Cases to Add (`test/test_shaders.ml`)

Retain existing tests and add these test groups:

- **Group A (`ppx-parity`)**: Verify `ppx_vertex` and `ppx_fragment` (`~backend:WGSL`) match hand-written reference strings.
- **Group B (`feature-coverage`)**: Run `validate_both` across comprehensive math, swizzles, intrinsics (`sin`, `cos`, `clamp`, `mix`), texture sampling (`sampler2d`, `sampler_cube`), control flow (`let_`, `if_`, `for_`, `break_`, `continue_`, `discard`), and multiple render targets.
- **Group C (`interface-validation`)**: Test uniform type mismatches (`Compile.pair` returning `Error (Interface_mismatch _)`), matching uniform types, and WGSL reserved keywords.
- **Group D (`property-fuzz`)**: Run 100 deterministic iterations (`Random.init 42`) generating random AST expressions and statements up to depth 4, executing `validate_both` on each.
