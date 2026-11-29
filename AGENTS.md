# Repository Agent Instructions

This is an **OCaml 5 + Melange + ReasonReact (`.mlx`)** project built with **Dune**.
**IMPORTANT:** Do not apply Python, TypeScript, or legacy BuckleScript (`bs.*`) idioms here.

## Standard Commands (`justfile`)
- `just check` — Fast type-check (`dune build @check`)
- `just test` — Run all unit, `QCheck`, and Cram tests (`dune runtest`)
- `just fmt` — Format code (`dune fmt`)
- `just api` — List all public signatures in `lib/*.mli`
- `just pkg-api <package>` — Print installed `.mli` signatures for an opam dependency (e.g., `just pkg-api shaders_of_ocaml`)

Before writing or modifying any code:
1. Read `AGENT_CONTRACT.md` and follow its top-down contract and failure-classification rules.
2. Read the relevant skill guide(s) in `.agents/skills/` for the files you are touching:
   - Editing `.ml` / `.mli` core logic -> read `.agents/skills/ocaml-idioms.md`
   - Editing Melange JS FFI or `.mlx` UI components -> read `.agents/skills/melange-mlx.md`
   - Editing `dune` files or `test/` suites -> read `.agents/skills/dune-testing.md`
   - Writing GPU shaders -> read `.agents/skills/shaders-dsl.md`

