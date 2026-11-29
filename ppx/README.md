# Shaders of OCaml PPX (`shaders_of_ocaml.ppx`)

## Overview
The `shaders_of_ocaml.ppx` package implements a PPX rewriter that allows developers to write GLSL-like shader specifications inside OCaml string literals. It parses the syntax at build time, checks declarations, types, and identifier constraints, and expands the code into type-safe `Shaders_of_ocaml` builder expressions.

Shader bodies support C-style type-first local declarations (`vec3 N = normalize(v);`), reassignment of locals, compound assigns (`+=`, `-=`, `*=`, `/=`), `++`/`--` on int/float variables, `for`/`while` loops with `break`/`continue` (rejected outside loops and inside helpers), unary `-`/`!`, component-wise `vec * vec` / `vec / vec`, `vec / scalar` and `scalar / vec`, vector splats (`vec3(s)`, `vec3(v2, f)`), the full comparison set (`<`, `<=`, `>`, `>=`, `==`, `!=`), and boolean combinators (`&&`, `||`, `!`). Duplicate local names in the same scope are rejected at compile time. Canonical `for (int i = a; i < b; i++)` loops (also `<=`, `>`, `>=`, and `i += 1` steps) emit native counted loops; all other forms lower to a `while` loop.

Top-level helper functions may be defined before the `void { ... }` body: `retType name(params) { ... }` for value-returning helpers and `void name(...) { ... }` for statement-only helpers. Helpers support `return expr;` and early `return;`, may call each other (including forward references) and read uniforms, but cannot read varyings, attributes, fragment outputs, `frag_coord()`, or `gl_Position` — pass those as parameters instead. Params are scoped to the helper body and shadowed locals are scoped to nested blocks.

## Interface
- `[%shader.vertex {| ... |}]`: Syntactic extension point that parses vertex shader declarations (attributes, uniforms, varyings) and body statements, emitting code that constructs a `vertex_stage shader`.
- `[%shader.fragment {| ... |}]`: Syntactic extension point that parses fragment shader declarations (uniforms, varyings, outputs) and body statements, emitting code that constructs a `fragment_stage shader`.
- `Shaders_ppx.expand`: Internal entrypoint expanding payload strings to OCaml AST.

## Invariants
- Shader declarations (`attribute`, `uniform`, `varying`, `output`) must precede the executable `void { ... }` block.
- Identifiers must adhere to naming rules and must not collide with GLSL reserved keywords; collisions raise compile-time PPX errors.
- Read-only bindings cannot be mutated: assignments to uniforms, vertex attributes, or fragment varyings trigger compile errors.
- Vertex shaders are required to assign a value to `gl_Position`.
- `for` headers must declare the loop variable (`for (int i = 0; ...)`); assign-form headers, `do-while`, and `switch` are not supported.
- Compound assigns reuse the typed `EBinop` table and stay strict: `x += 1` fails on a `float` (write `1.0`), and matrix compound ops are unsupported.
- `break`/`continue` are only valid directly inside `for`/`while` bodies — not inside helper functions.

## Side Effects
- None at runtime. During the build phase, macro expansion generates OCaml AST expressions or raises `Location.raise_errorf` compile-time exceptions on syntax or semantic errors.

## Verification
- Run: `dune runtest`
