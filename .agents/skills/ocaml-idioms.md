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
  # Read the .mli directly from \$(opam var lib)/<package>/<module>.mli
  ```
- **Query types/docs via `odoc` or `merlin` (if available) or run `dune build @check`:**
  ```bash
  dune build @check
  ```
  *(Compiler type errors in OCaml print the exact expected and actual module signatures—use `dune build @check` as a fast feedback loop.)*

## 2. Type-Driven Design & Invariants
- **Abstract Types in `.mli`:** Expose `type t` in `.mli` and keep constructors private inside `.ml`. Enforce preconditions through smart constructors returning `(t, error) result` or `t option`.
- **Make Illegal States Unrepresentable:** Use algebraic data types (variants) and phantom types instead of boolean flags or string tags (`type mode = Edit | Preview`, never `is_edit : bool`).
- **Explicit Error Handling:** Never raise exceptions (`failwith`, `Invalid_argument`) for recoverable domain errors; return `('a, error) result` and compose with `Result.bind` or `let*`.

## 3. Coding Style & Anti-Patterns to Avoid
- **No Python/TypeScript Patterns:**
  - Do not mutate variables (`ref`) unless wrapping an imperative GPU/DOM handle; prefer immutable records (`{ state with field = new_val }`) and folds.
  - Do not use `Obj.magic` or `assert false` as placeholders in production `.ml` files.
- **Keep Modules Small and Cohesive:** Prefer module functors (`module Make (Backend : BACKEND) = ...`) when sharing logic between a pure-OCaml reference model and a Melange GPU backend.
- **Formatting:** Run `dune fmt` before finishing so `ocamlformat` formats all `.ml`, `.mli`, and `.mlx` files consistently.

