# Skill: Dune Build, Melange Compilation & Testing Ladder

## 1. Essential Dune & `just` Commands
- **Fast type-check (native + Melange):**
  ```bash
  just check   # or: dune build @check
  ```
- **Full build (generates JS output and checks warnings):**
  ```bash
  just build   # or: dune build
  ```
- **Run all tests (`ppx_expect`, `QCheck`, `QCheck-STM`, and Cram `.t`):**
  ```bash
  just test    # or: dune runtest
  ```
  The suite includes Alcotest parity cases, QCheck generated-shader fuzzing, and `test/ppx_errors.t` cram snapshots of PPX diagnostics.
- **Browser end-to-end (Playwright, WebGL2 + WebGPU):**
  ```bash
  npm run web:test
  ```
- **Production bundle size check:**
  ```bash
  npm run web:bundle
  ```
- **Promote updated `[%expect]` or Cram `.t` snapshots (HUMAN APPROVAL ONLY):**
  ```bash
  dune promote
  ```
  *(Implementation agents must NEVER run `dune promote` or edit `[%expect {| ... |}]` blocks without explicit human sign-off.)*

## 2. External Shader Validators (test oracles)
`test/test_shaders.ml` validates emitted sources with:
- `naga` — WGSL validation (and GLSL via `naga-glsl-out` where supported).
- `glslangValidator` — desktop GLSL and `#version 300 es` GLSL ES.
Missing validator binaries **fail loudly** — never silently skip shader validation.

## 3. Dune Stanza Rules (Melange, MLX & `ppx_expect`)
- **Melange & shared native libraries:**
  - Pure-OCaml domain/IR libraries (e.g., `shaders_utils`, `shaders_of_ocaml` core) declare `(modes native melange)` so native `ppx_expect`, `QCheck`, and `QCheck-STM` tests run instantaneously without a browser.
  - Browser-only UI/renderer libraries declare `(modes melange)`.
- **MLX dialect support:** Ensure `(using melange 0.1)` and the `mlx` dialect stanza are configured in `dune-project` when compiling `.mlx` files.
- **Inline Expect Tests (`ppx_expect`):**
  - Use `(inline_tests)` with `(preprocess (pps ppx_expect))` in test/library stanzas that contain `let%expect_test`.

## 4. Verification Ladder Conventions

### A. Expect / Snapshot Tests (`ppx_expect`)
- **Use for:** Readable golden outputs of formatted IR, serialized data, error messages, and generated `GLSL_ES` / `WGSL` shaders.
- **Write composable helpers:** Pass inputs and expected snapshots into helper functions rather than duplicating setup boilerplate across tests.
- **Keep snapshots deterministic:** `S` mints provisional `_lN` names from a monotonic counter (never reset — prebuilt blocks and concurrent builds must not collide), and `Transpile.local_renames` renumbers `Stmt.Let` binders sequentially per shader at emission, so emitted sources are reproducible regardless of build order.

### B. Property-Based & Refinement Tests (`QCheck`)
- **Use for:** Stateless math, AST transformations, and compiler parity (`PPX = eDSL`, `Observe(Impl(x)) = Spec(x)`).
- **Generators:** Always pair `QCheck.Gen` random generators with explicit boundary values (`0.0`, negative numbers, empty lists, identity transforms).
- **Float comparisons:** Compare floats with an explicit epsilon (`Float.abs (a -. b) < 1e-5`), never exact `=`.
- **Shader fuzzing:** `test_shaders.ml` generates random vertex/fragment pairs and asserts they compile on all backends; a deterministic subset (`seed land 3 = 0`) also runs external validators.

### C. State-Machine Model Checking (`QCheck-STM`)
- **Use for:** Stateful lifecycles (timeline editing, undo/redo history, WebGL2/WebGPU buffer and shader caches).
- **Structure:** Compare random sequences of commands against a minimal pure-OCaml reference state model, verifying preconditions, postconditions, and state invariants after every step.

### D. Cram Tests (`.t`) & External Oracles
- **Use for:** End-to-end CLI workflows, PPX error spans (`test/ppx_errors.t` runs `ocamlc -ppx ./ppx_cli.exe` per case and snapshots located `shader:` diagnostics — including reserved-name rejections for GLSL/WGSL keywords and `_lN`/`_pN`/`_fN` generated prefixes), and external validator checks (`naga`, `glslangValidator`).
- **Strict validation mode:** When running external shader compilers in validation tests, missing required validator binaries must fail loudly rather than silently skipping checks.

## 5. Two-Party Contract "Airlocks"
Producer/consumer boundaries carry **paired assertions**: smart constructors validate at build time (`Shader.with_*` name/array checks, `Ty.array`/`E.array` arity, PPX located errors) *and* consumers re-assert at IR boundaries (`Transpile` validates `Shader.t` invariants — decl hygiene, `Fn_def` placement, `Return`/`Break`/`Continue`/`Discard` scoping, `Call`/`Fn_apply` resolution — before emitting). When adding a boundary, document Precondition/Postcondition/Invariant in the `.mli` and add the consumer-side check.
