# Agent Engineering Contract & Refinement Protocol

This repository follows a **Specification-First, Test-Guided Agentic Development** workflow. All AI agents working on this codebase must obey the architectural boundaries, verification ladder, and prohibitions defined below.

---

## 1. Core Architectural Principles
1. **Model Domain Intent, Not Mechanics:** Public interfaces (`.mli`) must express domain concepts (`Shot`, `CameraMove`, `Material`, `Shader`) rather than leaking backend implementation details.
2. **Enforce Invariants via Types & Two-Sided Contracts:** Make illegal states unrepresentable using OCaml abstract types, smart constructors, phantom types, or GADTs. Every `.mli` boundary must explicitly document **Preconditions** (caller obligations), **Postconditions** (callee guarantees), and **Invariants** (always-true state properties).
3. **Deterministic, Human-Readable Domain Printers:** Every core domain type must provide a clean textual representation (`pp` / `to_string` / S-expression) for debugging and snapshot testing. Volatile counters or temporary IDs must be scoped per operation or normalized so outputs are deterministic.
4. **Preserve Capabilities Without Relocation:** Hide irrelevant boilerplate without removing essential backend power or relocating complexity into stringly-typed lookups or hidden global state.
5. **Design for Substitutability:** Consumer code must compile and behave identically whether backed by a pure-OCaml reference model, WebGL2 (`GLSL_ES`), or WebGPU (`WGSL`).

---

## 2. Mandatory Development Order (Top-Down)
Do **not** jump straight into implementation. Every new module or feature proceeds strictly in this order:

1. **Consumer Call Site First:** Write or inspect the intended client usage before designing internals.
2. **Architectural Protocol (TLA+, if async/concurrent):** For multi-component async workflows (UI + GPU worker + AI orchestration), specify state transitions and safety/liveness invariants before writing code.
3. **Interface & Behavioral Contract (`.mli`):** Define abstract types, readable printers, signatures, preconditions, postconditions, invariants, and error semantics.
4. **Executable Specification (`test/`):**
   * **Expect / Snapshot Tests (`ppx_expect`):** Pin down readable, concrete examples of formatted IR, serialized outputs, and generated `GLSL_ES` / `WGSL` code.
   * **Minimum Contract Properties (`QCheck`):** Verify algebraic laws and edge-case boundary generators across randomized inputs.
   * **Reference Model (`Spec`) & Refinement Tests:** Define a small, transparent pure-OCaml reference implementation and verify $\text{Observe}(I(x)) = \text{Spec}(x)$ within floating-point tolerance.
   * **State-Machine Model Checking (`QCheck-STM`):** For stateful managers (timeline history, undo/redo, GPU resource caches), test random action sequences against a minimal state model.
   * **Oracles & Cram Tests (`.t`):** Validate generated artifacts against external compilers/validators (`naga`, `glslangValidator`) and lock down CLI/PPX diagnostic spans.
5. **Concrete Implementation (`.ml`):** Implement the module to satisfy the locked `.mli` and pass `dune runtest`.

---

## 3. Strict Prohibitions (What Agents Must NOT Do)
When acting as an **Implementation Agent**:
* **DO NOT modify `.mli` signatures** or weaken documented preconditions/postconditions to make an implementation easier to write or compile.
* **DO NOT run `dune promote`** or edit `[%expect {| ... |}]` blocks or `.t` Cram snapshots to silence a failing diff.
* **DO NOT delete, skip, or weaken** existing `ppx_expect`, `QCheck`, `QCheck-STM`, or Cram tests to achieve a green build.
* **DO NOT introduce non-deterministic global state** (such as unreset global counters) that breaks deterministic printer snapshots.
* **DO NOT hardcode test inputs** or bypass invariants with `Obj.magic` or unsafe casts.
* **DO NOT invent unrequested abstractions** or kitchen-sink configuration flags for hypothetical future requirements.

---

## 4. Failure Classification Protocol
If `dune build` or `dune runtest` fails during implementation, you must stop and classify the failure into one of four categories with concrete evidence before changing any contract or test file:

1. **Implementation Defect:** The `.ml` implementation violates the `.mli` contract, expect snapshot, or property/STM specification. *(Action: Fix `.ml` only.)*
2. **Test / Generator Defect:** A `QCheck` / `QCheck-STM` generator produces inputs that violate documented preconditions, or an assertion misreads the spec. *(Action: Report the exact counterexample and request approval to fix the test.)*
3. **Incomplete / Ambiguous Contract:** Two valid interpretations exist, or an edge case was omitted from `.mli` documentation. *(Action: Propose a specific `.mli` clarification and wait for human sign-off.)*
4. **Abstraction Flaw:** The interface prevents expressing a required operation cleanly. *(Action: Propose a revised `.mli` design explaining the trade-off and wait for human sign-off.)*

---

## 5. Verification Checklist Before Completing a Task
- [ ] `dune build` succeeds with zero warnings.
- [ ] `dune runtest` passes completely (`ppx_expect`, `QCheck`, `QCheck-STM`, refinement, and Cram tests).
- [ ] Zero unauthorized changes were made to `.mli` files, `[%expect]` blocks, or `test/` suites.
- [ ] Core domain types expose clean, deterministic textual printers.
- [ ] Any contract ambiguities or DSL limitations discovered during implementation are documented explicitly in the final summary.

