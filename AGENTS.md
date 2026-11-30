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
   - Cross-cutting architectural audits and compiler/GPU boundary reviews -> read `.agents/skills/code-audit.md`
   - Editing `.ml` / `.mli` core logic -> read `.agents/skills/ocaml-idioms.md`
   - Editing Melange JS FFI or `.mlx` UI components -> read `.agents/skills/melange-mlx.md`
   - Editing `dune` files or `test/` suites -> read `.agents/skills/dune-testing.md`
   - Writing GPU shaders -> read `.agents/skills/shaders-dsl.md`

## Design Principles

1. **Surface-First Design:** Propose `.mli` changes and a ~10-line usage snippet before modifying `.ml` files.
2. **Curated Public `.mli`:** Keep internal AST nodes and PPX expansion helpers (`pack`, `call`, `param`, `fn_def`, `fcall`) out of the top-level public API; expose them via a `Private` submodule when the PPX needs access.
3. **Single Source of Truth:** Compute layout/binding metadata once on the IR and drive both shader emission and runtime reflection from it. Never duplicate ~90-arm AST matches across backends when a shared traversal or target record suffices.
4. **No Stringly-Typed Magic:** Model stage semantics (`gl_Position`, `frag_coord`, `frag_color`) explicitly in types/records rather than filtering magic strings.
5. **Dogfood Gate:** Every ergonomic batch must refactor at least one real shader in `web/scene.ml` or `web/` renderer code and pass `just check`, `just test` (with `naga` + `glslangValidator`), and `npm run web:test`.

