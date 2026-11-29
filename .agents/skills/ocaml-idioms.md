# Skill: Modern OCaml 5 Idioms & API Inspection

## 1. How to Inspect APIs Without Guessing (Agent Equivalent of Go-to-Definition)
Never hallucinate library functions or record fields. Before using any internal module or external opam library, inspect its `.mli` signature directly:

- **Search local `.mli` files for types or functions:**
  ```bash
  rg -n "type |val |module " lib/
  ```
- **Inspect installed opam library interfaces (e.g., `melange`, `reason-react`, `qcheck-core`):**
  ```bash
  opam var lib
  # Read the .mli directly from $(opam var lib)/<package>/<module>.mli
  ```
- **Query types/docs via `odoc` or `merlin` (if available) or run `dune build @check`:**
  ```bash
  dune build @check
  ```
  *(Compiler type errors in OCaml print the exact expected and actual module signatures—use `dune build @check` as a fast feedback loop.)*

## 2. Type-Driven Design & Invariants
- **Abstract Types in `.mli`:** Expose `type t` in `.mli` and keep constructors private inside `.ml`. Enforce preconditions through smart constructors returning `(t, error) result` or `t option`.
- **Make Illegal States Unrepresentable:** Use algebraic data types (variants) and phantom types instead of boolean flags or string tags (`type mode = Edit | Preview`, never `is_edit : bool`). The shader IR uses phantom-typed GADTs (`'a Types.t`, `'stage Stmt.stmt`) so stage/type errors are compile-time.
- **Explicit Error Handling:** Never raise exceptions (`failwith`, `Invalid_argument`) for recoverable domain errors; return `('a, error) result` and compose with `Result.bind` or `let*`. (The shader façade uses `invalid_arg` for contract violations and `(program, error) result` for interface mismatches — follow the local convention.)

## 3. Two-Sided Contracts ("Airlocks")
Following TigerBeetle's "It Takes Two to Contract": every `.mli` boundary documents **Preconditions** (caller obligations), **Postconditions** (callee guarantees), and **Invariants** (always-true properties), and *both sides assert*:
- **Producer side:** smart constructors / PPX checker reject bad input with located or `invalid_arg` errors (`Shader.check_name`, `check_not_array`, `Ty.array`, `E.array` arity, PPX `raise_err`).
- **Consumer side:** IR consumers re-validate before use (`Transpile` checks `Shader.t` decl hygiene, `Fn_def` placement, control-flow scoping, and `Call`/`Fn_apply` resolution; `Compile.pair` re-checks the varying interface).
- Internal `assert false` is acceptable only for GADT-impossible cases (e.g., `Types.array_elem` on a non-`Array` phantom); prefer named helpers over repeated matches.
- **Mirrored validation tables:** when a producer and consumer live in different libraries that cannot depend on each other (the standalone `ppxlib` PPX vs `shaders_utils`), duplicate the rule tables (`glsl_keywords`/`wgsl_keywords`/`is_generated_prefix` in `shaders_ppx_ast.ml` mirror `shader.ml`) with a keep-in-sync comment, and unify call sites behind one helper (`check_decl_name`/`check_local_name`).
- **Bundling threaded state:** when a recursive emitter threads many parameters, group fixed context into one record (`emit_ctx`) and scope-varying state into another (`emit_scope`), destructure at function entry, and recurse with `{ scope with field = ... }` record updates — keeps call sites one-line and bodies untouched.

## 4. Coding Style & Anti-Patterns to Avoid
- **No Python/TypeScript Patterns:**
  - Do not mutate variables (`ref`) unless wrapping an imperative GPU/DOM handle; prefer immutable records (`{ state with field = new_val }`) and folds. (Exception: the `S` local-name counter is a monotonic `Atomic` — never reset it, or prebuilt `S.*` blocks and concurrent builds can mint colliding `_lN` names. Provisional names are renumbered per shader at emission by `Transpile.local_renames`, keeping sources deterministic.)
  - Do not use `Obj.magic` or `assert false` as placeholders in production `.ml` files.
- **Keep Modules Small and Cohesive:** Prefer module functors (`module Make (Backend : BACKEND) = ...`) when sharing logic between a pure-OCaml reference model and a Melange GPU backend.
- **Formatting:** Run `dune fmt` before finishing so `ocamlformat` formats all `.ml`, `.mli`, and `.mlx` files consistently.
