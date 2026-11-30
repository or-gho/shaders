# Shaders of OCaml

A statically typed eDSL and PPX for writing **OpenGL 3.3 (`GLSL`)**, **WebGL2 (`GLSL_ES`)**, and **WebGPU (`WGSL`)** shaders in OCaml.

Instead of maintaining raw GLSL or WGSL strings that only fail at runtime, you describe shaders as typed OCaml values or embedded `[%shader.*]` blocks. The OCaml compiler and PPX verify types, stage boundaries, and varying interfaces at build time, and `Compile.pair` emits validated source code for all three targets.

You can author shaders in two ways:

1. **Typed Builder eDSL:** Call functions such as `Vertex.Build.body`, `E.mat4_mul_vec4`, and `S.assign`. Inputs (`attribute`, `uniform`, fragment `varying`) are read-only `'a expr` handles, while outputs and locals are writable `'a var` handles. The `Vertex.Build` / `Fragment.Build` state monads add `let*`/`let+`/`return` sequencing, `S.Syntax` `let*`/`<--` statement syntax, scoped math modules (`E.F`, `E.V2`, `E.V3`, `E.V4`), and type-linked `'a varying` handles that carry a varying's name *and* type from the vertex stage to the fragment stage so they cannot drift, and fixed-size local arrays via `Ty.array` / `E.array` / `E.index` / `S.assign_index`.
2. **PPX Syntax (`[%shader.vertex]` / `[%shader.fragment]`):** Write clean C-like shader syntax inside `{| ... |}` — local declarations including fixed-size arrays (`float w[4] = float[4](...)`), `for`/`while` loops with `break`/`continue`, compound assigns (`+=`, `-=`, `*=`, `/=`) on variables, swizzles, and swizzle writes (`v.xy = ...`, `v.rgb *= 0.5`, `v.x++`), `++`/`--`, helper functions, splats, and the full operator set. The PPX parses and type-checks it at compile time with exact payload-relative line/column diagnostics.

Both forms lower to the exact same internal AST and emit identical `GLSL`, `GLSL_ES`, and `WGSL` code.

---

## Subdirectories & System Boundaries

- **[`lib`](./lib/README.md)**: Public façade (`Shaders_of_ocaml`) defining type descriptors (`Ty`), expression constructors (`E`), stage-indexed statements (`S`), stage builders (`Vertex`, `Fragment`), and compilation (`Compile.pair`).
- **[`lib/utils`](./lib/utils/README.md)**: Internal GADTs, typed AST representations, identifier validation (GLSL & WGSL reserved keywords), and transpilers (`Transpile.Glsl`, `Transpile.Wgsl`).
- **[`ppx`](./ppx/README.md)**: `ppxlib` rewriter providing `[%shader.vertex]` and `[%shader.fragment]` with payload-relative error spans.
- **[`bin`](./bin/README.md)**: Interactive OpenGL 3.3 demo executable using SDL2 (`tsdl`) and OpenGL (`tgls`).
- **[`test`](./test/README.md)**: Weak-property + QCheck fuzz suite (`Alcotest`, `naga`, `glslangValidator`) and Dune cram tests (`ppx_errors.t`).

---

## Global Invariants

- **Static Type & Stage Safety:** Expressions (`'a expr`) and statements (`'stage stmt`) are phantom-typed—for example, `S.discard` is statically restricted to `fragment_stage`, and read-only inputs cannot be assigned.
- **Stage Interface Consistency:** Varying types are unified at OCaml compile time via phantom types, while `Compile.pair` validates matching varying names and cross-stage uniform types (returning `Error (Interface_mismatch _)` on disagreement).
- **Cross-Backend Identifier & Layout Safety:** Identifiers are validated against both GLSL and WGSL reserved keywords, and WebGPU resources are partitioned into `@group(0)` (vertex) and `@group(1)` (fragment) to prevent binding collisions.

---

## Example

### 1. Builder eDSL (`Vertex.Build` / `Fragment.Build`)

The monadic builders hide builder threading behind `let*`/`return`, and the
vertex's `'a varying` handle is consumed directly by the fragment — the
varying name and type cannot drift between stages.

```ocaml
open Shaders_of_ocaml

type vertex_env =
  { v_pos : vec3 expr
  ; v_color : vec3 expr
  ; v_mvp : mat4 expr
  ; v_v_color : vec3 varying
  }

type fragment_env =
  { f_color : vec3 expr
  ; f_out : vec4 var
  }

let vertex_env, vertex_shader =
  Vertex.Build.body
    Vertex.Build.(
      let* pos = attribute "position" Ty.vec3 in
      let* color = attribute "color" Ty.vec3 in
      let* mvp = uniform "mvp" Ty.mat4 in
      let* v_color = varying "v_color" Ty.vec3 in
      return
        { v_pos = pos; v_color = color; v_mvp = mvp; v_v_color = v_color })
    (fun env glpos ->
       let open Vertex.Build in
       [ env.v_v_color <-- env.v_color
       ; S.assign glpos
           (E.mat4_mul_vec4 env.v_mvp
              (E.vec4_of_vec3 env.v_pos (E.float 1.0))) ])

let _, fragment_shader =
  Fragment.Build.body
    Fragment.Build.(
      let* v_color = varying vertex_env.v_v_color in
      let* out = output "frag_color" Ty.vec4 in
      return { f_color = v_color; f_out = out })
    (fun { f_color; f_out } ->
       let open S.Syntax in
       let open E.V3 in
       let* shade = mix f_color (splat (E.float 0.0)) (E.float 0.5) in
       [ f_out <-- E.vec4_of_vec3 shade (E.float 1.0) ])

let compiled =
  match Compile.pair ~backend:WGSL vertex_shader fragment_shader with
  | Ok program -> program
  | Error err -> failwith (string_of_error err)
```

`Vertex.Build.body` / `Fragment.Build.body` return `env * shader`, so the
fragment reuses the vertex's exact varying handle. The tuple-threading API
(`Vertex.create` / `Vertex.attribute` / `S.assign`) remains available and is
what the PPX lowers to; note that `Build` shaders pair with each other but
not with tuple-API shaders (a compile-time phantom-type distinction).

### 2. PPX Form

```ocaml
let vertex_shader =
  [%shader.vertex
    {| attribute position : vec3;
       attribute color    : vec3;
       uniform   mvp      : mat4;
       varying   v_color  : vec3;
       void {
         v_color = color;
         gl_Position = mvp * vec4(position, 1.0);
       } |}]

let fragment_shader =
  [%shader.fragment
    {| varying v_color    : vec3;
       uniform u_time      : float;
       float pulse(float t) { return 0.8 + 0.2 * sin(t); }
       void {
         float wts[2] = float[2](1.0, 0.5);
         vec3 tint = vec3(1.0) * pulse(u_time);
         for (int i = 0; i < 2; i++) {
           tint += v_color * wts[i] * 0.05;
         }
         tint.rgb *= 0.9;
         frag_color = vec4(tint, 1.0);
       } |}]
```

The PPX supports C-like bodies: type-first locals (`vec3 tint = ...`),
fixed-size local arrays (`float wts[2] = float[2](1.0, 0.5)` with `w[i]`
reads, `w[i] = e`, `w[i] op= e`, and `w[i]++`/`--`; locals only, `int`
indices, no nested arrays), reassignment, compound assigns (`+=`, `-=`,
`*=`, `/=`), `++`/`--`, swizzle writes (`v.xy = ...`, `v.rgb *= 0.5`,
`v.x++` — lowered via a temporary snapshot plus whole-vector rebuild
because WGSL forbids swizzle assignment),
`for`/`while` loops with `break`/`continue`, `if`/`else`, `discard`,
top-level helper functions with `return`, vector splats (`vec3(s)`),
swizzles, and the full arithmetic/comparison/logical operator set.
Canonical counted loops (`for (int i = a; i < b; i++)`, also `<=`/`>`/`>=`
and `i += 1`) emit native `for` statements; all other forms lower to
`while` with correct `continue` semantics.

Switch targets simply by changing `~backend`:
- `~backend:GLSL` — Desktop OpenGL 3.30 (`#version 330 core`)
- `~backend:GLSL_ES` — WebGL2 / OpenGL ES 3.00 (`#version 300 es` + precision qualifiers)
- `~backend:WGSL` — WebGPU (`@vertex` / `@fragment` WGSL with `@group`/`@binding` layouts)

`Compile.pair` returns a `program` record with the emitted sources plus typed
host reflection: `program.vertex` / `program.fragment` (GLSL or WGSL text),
`program.attributes` (vertex attribute locations), `program.uniforms`
(per-uniform name, type, and stages), and `program.bindings` — the single
source of truth for each uniform's WGSL `@group`/`@binding` layout
(`resource_group`, `resource_binding`, and `resource_sampler_binding` for
sampler/texture pairs) that host bind-group setup consumes directly.

---

## What Is Checked, and When

| Error | Where It Is Caught |
| :--- | :--- |
| Expression type mismatch or unknown OCaml identifier | OCaml compile time |
| Using `S.discard` inside a vertex shader | OCaml compile time (`fragment_stage stmt`) |
| Assigning to an `attribute`, `uniform`, or fragment `varying` | OCaml compile time (`'a expr` vs `'a var`) & PPX build time |
| Varying count or type mismatch between vertex and fragment stages | OCaml compile time (`'v` phantom parameter) |
| Syntax or type error inside `[%shader.* {| ... |}]` | Build time by PPX (with payload-relative line/column spans) |
| Varying name mismatch or cross-stage uniform type mismatch | `Compile.pair` (`Error (Interface_mismatch _)`) |
| Invalid identifier or GLSL/WGSL reserved keyword | Stage declaration (`Invalid_argument`) |

---

## Requirements & Building

### Dependencies
- **OCaml** 5.x (4.14+ compatible)
- **opam packages:** `dune`, `ppxlib`, `alcotest`, `qcheck`, `tsdl`, `tgls`
- **External Shader Oracles (for `dune runtest`):**
  - [`naga`](https://github.com/gfx-rs/wgpu) (`cargo install naga-cli`) — validates generated WGSL
  - `glslangValidator` (`sudo apt install glslang-tools`) — validates generated GLSL 330 & GLSL ES 300

### Commands

```sh
dune build                  # Build library, PPX, tests, and example binary
dune runtest                # Run Alcotest, QCheck fuzzing (naga + glslang), and PPX cram tests
dune exec shaders_of_ocaml  # Run the interactive OpenGL 3.3 demo
```

### Browser WebGL2 / WebGPU Testbed

The Melange app in `web/` provides selectable color-cube, Blinn-Phong, derivative-grid, Fresnel, and textured scenes. Most shaders use `[%shader.vertex]` / `[%shader.fragment]` (including PPX helpers, loops, and compound assigns), while the textured scene dogfoods the pure-OCaml `Vertex.Build` / `Fragment.Build` API with type-linked varyings and `S.Syntax`. The Playwright check exercises both the GLSL ES WebGL2 path and the WGSL WebGPU path:

```sh
npm install
npx playwright install chromium
npm run web:test
```

On Linux, install Chromium's system libraries with `npx playwright install-deps chromium` when needed. `npm run web:dev` serves the testbed at `http://localhost:8000`. Playwright enables WebGPU and uses software GPU backends, requiring no physical GPU; it asserts successful shader compilation, no browser errors, and angle-dependent center pixels for all scenes in both backends.

To use the PPX in your own Dune project:

```dune
(executable
 (name main)
 (libraries shaders_of_ocaml)
 (preprocess (pps shaders_of_ocaml.ppx)))
```

*(Note: On Linux, link OpenGL in your executable stanza with `(link_flags (-cclib -Wl,--no-as-needed -cclib -lGL))`; on macOS use `-framework OpenGL`.)*

---

## Known DSL / PPX Limitations

Remaining gaps discovered while authoring the web scenes:

- **Helper functions cannot read stage inputs:** Varyings, attributes, fragment outputs, `frag_coord()`, and `gl_Position` are `main`-scope only; helpers must receive them as parameters. Uniforms, parameters, locals, and builtins are allowed inside helpers. `break`/`continue` are likewise rejected inside helpers (GLSL forbids them in functions).
- **Fixed-size arrays are locals-only:** `Ty.array`/`float w[N]` work for function-local variables (scalar, vector, and matrix elements; `int` indices); uniforms, attributes, varyings, outputs, and helper parameters/returns reject array types. Multi-light lists and skeletal palettes still cannot live in uniform/storage buffers.
- **No user-defined structs:** Records must be flattened into separate varyings/uniforms or wide vectors; `T[N]` arrays exist but only as locals.
- **`for` headers require a declaration:** `for (i = 0; ...)` on an existing variable is rejected — write `for (int i = 0; ...)`.
- **Sampler types:** The PPX recognizes only `sampler2D`; `samplerCube`, `sampler3D`, and shadow samplers require the builder API.
- **Matrix vertex attributes are GLSL-only:** WGSL entry points accept only scalar/vector inputs, so `mat2`/`mat3`/`mat4` attributes cannot be used with the WGSL backend (they would need column-vector decomposition). Locations are still assigned consistently for GLSL and reflection.
- **WGSL uniform packing:** `struct Uniforms` relies on natural WGSL member alignment (vec3 → 16-byte align/12-byte size, f32 → 4/4, mat4x4 → 16/64). Host code packing uniform buffers must replicate these offsets exactly — see `wgsl_member_layout` in `web/webgpu.ml`.

---

## Roadmap

### Completed (`v0.1` Foundation)
- [x] **Typed eDSL Core (`Ty`, `E`, `S`, `Vertex`, `Fragment`):** Phantom-typed expressions, read-only inputs (`'a expr`) vs. writable variables (`'a var`), and stage-safe `S.discard` (`'stage stmt`).
- [x] **Triple-Target Transpilation:** Emit desktop `GLSL` (`#version 330 core`), WebGL2 `GLSL_ES` (`#version 300 es`), and WebGPU `WGSL` from one AST.
- [x] **WebGPU Resource & Type Safety:** Automatic `@group(0)` / `@group(1)` binding separation, `bool` uniform `u32 != 0u` lowering, concrete `f`-suffixed literals, and WGSL/GLSL keyword guards.
- [x] **Fragment Coordinates & Derivatives:** Typed `E.frag_coord`, `E.dpdx_f`, `E.dpdy_f`, and `E.fwidth_f` expressions with GLSL, GLSL ES, and WGSL lowering.
- [x] **PPX Extension (`[%shader.vertex]` & `[%shader.fragment]`):** Compile-time parsing, type checking, builder parity, payload-relative diagnostics, scalar-vector multiplication, swizzles, implicit `frag_color`, conditionals, and fragment discard.
- [x] **Compiler Verification Suite:** `Alcotest` unit tests, 120-seed `QCheck` property fuzzing verified by both `naga` and `glslangValidator`, and `ppx_errors.t` cram snapshots.
- [x] **Headless WebGL2 + WebGPU Testbed:** Playwright verifies cube, lighting, and derivative scenes compile and produce angle-dependent pixels in both GLSL ES and WGSL.

### Phase 1: Complete Language Expressiveness
- [x] **User-Defined Helper Functions (`Fn`):** Top-level `retType name(params) { ... }` / `void name(...) { ... }` definitions in `[%shader.*]` bodies with `return expr;`/`return;`, plus typed `Fn.def0`–`Fn.def4` (`_block`/`_void`) builders in the eDSL. Helpers are emitted before `main` (GLSL prototypes, WGSL/GLSL definitions) and may call each other and read uniforms.
- [x] **PPX Ergonomics:** Local bindings (`vec3 N = ...;`), reassignment, scoped shadowing, unary `-`/`!`, component-wise `vec * vec`/`vec / vec`, `vec / scalar` and `scalar / vec`, vector splats (`vec3(s)`, `vec3(v2, f)`), and the full comparison (`<`, `<=`, `>`, `>=`, `==`, `!=`) and logical (`&&`, `||`, `!`) operator set inside `[%shader.*]` bodies.
- [x] **PPX Loops & Compound Assigns:** `for`/`while` loops with `break`/`continue` (canonical counted `for` lowers to native `Stmt.For`, general forms to `while` with step-preserving `continue` rewrite), `++`/`--` on int/float, and `+=`/`-=`/`*=`/`/=` desugared through the typed `EBinop` table.
- [x] **Scoped Math Modules (`E.F`, `E.V2`, `E.V3`, `E.V4`):** GLSL-like `+ - * / ~-` operators (plus vec `*.`/`/.` scalar scaling) and per-domain `min`/`max`/`clamp`/`mix`/`splat`/`dot`/`normalize`/`length` — `cross` for `V3`, `abs`/`floor`/`fract`/`smoothstep` for `F` — including component-wise vector `min`/`max`/`clamp`/`mix` (12 new IR constructors).
- [x] **Monadic Stage Builders & Type-Linked Varyings:** `Vertex.Build` / `Fragment.Build` state monads (`let*`/`let+`/`return`), `S.Syntax` `let*`/`let+`/`>>=`/`<--`/`!.`, `'a varying` handles shared between stages so varying name+type cannot drift, and `Vertex.Build.( <-- )` writes.
- [ ] **Additional Built-In Stage Inputs:** Expose `gl_VertexID`, `gl_InstanceID`, and `gl_FrontFacing`.
- [x] **Swizzle Writes:** `v.<mask> = e`, `v.<mask> op= e`, and `v.x++`/`--` on float `vec2`/`vec3`/`vec4` locals, outputs, and `gl_Position` — unique-component masks enforced, lowered via temporary snapshot + whole-vector reconstruction for WGSL compatibility.
- [x] **Fixed-Size Local Arrays:** `Ty.array`/`E.array`/`E.index`/`S.assign_index` in the eDSL and `T name[N] = T[N](...)`, `w[i]`, `w[i] = e`, `w[i] op= e`, `w[i]++`/`--` in the PPX — GLSL `T name[N]` and WGSL `array<T, N>` emission on all three backends.
- [ ] **Custom Structs:** User-defined record structs for multi-light loops and skeletal skinning.
- [ ] **Assign-Form `for`:** `for (i = 0; ...)` headers on existing variables.

### Phase 2: Modern GPU Resource & Memory Model
- [x] **Host Interface Reflection on `program`:** Return typed attribute locations and uniform stage/type records; the WebGL2 harness validates active GPU types and resolves bindings from metadata.
- [x] **Explicit WGSL Resource Layout Metadata:** `program.bindings` exposes each uniform's `@group`/`@binding` (plus `resource_sampler_binding` for texture/sampler pairs) computed once by the compiler and shared by WGSL emission and host bind-group setup.
- [ ] **Uniform Buffers (UBOs) & Storage Buffers (SSBOs):** Shared per-frame camera/scene blocks with automatic `std140`/`std430` memory layout alignment.
- [ ] **Compute Shaders (`Compute` Stage):** `@compute @workgroup_size(...)`, read/write storage buffers, barriers, and atomics for particle simulations and post-processing.

### Phase 3: Engine Architecture & Ecosystem
- [ ] **Composable Material Mixins:** Type-safe shader chunks/functors that compose lighting, shadows, and post-processing without fragile `#ifdef` macro spaghetti.
- [x] **Ergonomic Binding Syntax:** `S.Syntax` (`let*`/`let+`/`>>=`/`<--`/`!.`) for builder bodies and scoped `E.F`/`E.V2`/`E.V3`/`E.V4` math modules shipped in `v0.2`; opt-in infix operators remain a possible future nicety.
- [ ] **Source Maps & Cookbook:** `#line` directives mapping GPU compiler errors back to `.ml` lines, plus `odoc` examples for PBR, shadow mapping, and post-processing.
