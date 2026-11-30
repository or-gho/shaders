# Shaders of OCaml PPX (`shaders_of_ocaml.ppx`)

## Overview
The `shaders_of_ocaml.ppx` package implements a PPX rewriter that allows developers to write GLSL-like shader specifications inside OCaml string literals. It parses the syntax at build time, checks declarations, types, and identifier constraints, and expands the code into type-safe `Shaders_of_ocaml` builder expressions.

Shader bodies support C-style type-first local declarations (`vec3 N = normalize(v);`), fixed-size local arrays (`float w[4] = float[4](1.0, 2.0, 3.0, 4.0);` with `w[i]` reads, `w[i] = e`, `w[i] op= e`, and `w[i]++`/`--`), reassignment of locals, compound assigns (`+=`, `-=`, `*=`, `/=`), `++`/`--` on int/float variables, swizzle writes (`v.xy = e`, `v.rgb *= 0.5`, `v.x++`), `for`/`while` loops with `break`/`continue` (rejected outside loops and inside helpers), unary `-`/`!`, component-wise `vec * vec` / `vec / vec`, `vec / scalar` and `scalar / vec`, vector splats (`vec3(s)`, `vec3(v2, f)`), the full comparison set (`<`, `<=`, `>`, `>=`, `==`, `!=`), and boolean combinators (`&&`, `||`, `!`). Duplicate local names in the same scope are rejected at compile time. Canonical `for (int i = a; i < b; i++)` loops (also `<=`, `>`, `>=`, and `i += 1` steps) emit native counted loops; all other forms lower to a `while` loop.

Swizzle writes target float `vec2`/`vec3`/`vec4` locals, vertex varyings, fragment outputs, and `gl_Position`; the mask components must be unique (`v.xx`, `v.xr` rejected) and in range (`v.w` on a `vec3` fails). Because WGSL forbids swizzle assignment entirely, every write lowers to a temporary snapshot plus whole-vector reconstruction (`vecK _t = e; v = vecN(...)`), which is also correct under aliasing (`v.yx = v.xy` swaps properly).

Fixed-size arrays are function-local only: declare with `T name[N] = T[N](e0, ..., eN-1)` where the constructor arity must equal `N`, index with an `int` expression (`w[i]`, `w[i + 1]`), and assign elements with `w[i] = e`, `w[i] op= e`, or `w[i]++`/`--`. Element types may be scalars, vectors, or matrices; nested arrays, uniform/attribute/varying/output arrays, and array helper parameters/returns are rejected. Bounds are not checked — out-of-range indexing is GPU-defined behavior.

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
- Swizzle-write masks must name each component at most once and stay within the vector's width; only float vectors are supported, and writes inside helper functions to stage globals are rejected.
- Array declarations appear only inside `void { ... }` bodies (never in `attribute`/`uniform`/`varying`/`output` or helper signatures), sizes must be positive, element types must be non-array, and indices must have type `int`.

## Side Effects
- None at runtime. During the build phase, macro expansion generates OCaml AST expressions or raises `Location.raise_errorf` compile-time exceptions on syntax or semantic errors.

## Verification
- Run: `dune runtest`
