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
- **Promote updated `[%expect]` or Cram `.t` snapshots (HUMAN APPROVAL ONLY):**
  ```bash
  dune promote
  ```
  *(Implementation agents must NEVER run `dune promote` or edit `[%expect {| ... |}]` blocks without explicit human sign-off.)*

## 2. Dune Stanza Rules (Melange, MLX & `ppx_expect`)
- **Melange & shared native libraries:**
  - Pure-OCaml domain/IR libraries (e.g., `Film_ir`, `CameraMove`) should declare `(modes native melange)` so native `ppx_expect`, `QCheck`, and `QCheck-STM` tests run instantaneously without a browser.
  - Browser-only UI/renderer libraries declare `(modes melange)`.
- **MLX dialect support:** Ensure `(using melange 0.1)` and the `mlx` dialect stanza are configured in `dune-project` when compiling `.mlx` files.
- **Inline Expect Tests (`ppx_expect`):**
  - Use `(inline_tests)` with `(preprocess (pps ppx_expect))` in test/library stanzas that contain `let%expect_test`.

## 3. Verification Ladder Conventions

### A. Expect / Snapshot Tests (`ppx_expect`)
- **Use for:** Readable golden outputs of formatted IR, serialized data, error messages, and generated `GLSL_ES` / `WGSL` shaders.
- **Write composable helpers:** Pass inputs and expected snapshots into helper functions rather than duplicating setup boilerplate across tests.
- **Keep snapshots deterministic:** Scope or reset temporary variable counters per run, or normalize volatile fields before printing, so snapshots never drift due to test execution order.

### B. Property-Based & Refinement Tests (`QCheck`)
- **Use for:** Stateless math, AST transformations, and compiler parity (`PPX = eDSL`, `Observe(Impl(x)) = Spec(x)`).
- **Generators:** Always pair `QCheck.Gen` random generators with explicit boundary values (`0.0`, negative numbers, empty lists, identity transforms).
- **Float comparisons:** Compare floats with an explicit epsilon (`Float.abs (a -. b) < 1e-5`), never exact `=`.

### C. State-Machine Model Checking (`QCheck-STM`)
- **Use for:** Stateful lifecycles (timeline editing, undo/redo history, WebGL2/WebGPU buffer and shader caches).
- **Structure:** Compare random sequences of commands against a minimal pure-OCaml reference state model, verifying preconditions, postconditions, and state invariants after every step.

### D. Cram Tests (`.t`) & External Oracles
- **Use for:** End-to-end CLI workflows, `dune build` / PPX error spans, and external validator checks (`naga`, `glslangValidator`).
- **Strict validation mode:** When running external shader compilers in validation tests, missing required validator binaries must fail loudly rather than silently skipping checks.
