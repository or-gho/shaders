# Shaders of OCaml

A statically typed eDSL and PPX for writing **OpenGL 3.3 (`GLSL`)**, **WebGL2 (`GLSL_ES`)**, and **WebGPU (`WGSL`)** shaders in OCaml.

Instead of maintaining raw GLSL or WGSL strings that only fail at runtime, you describe shaders as typed OCaml values or embedded `[%shader.*]` blocks. The OCaml compiler and PPX verify types, stage boundaries, and varying interfaces at build time, and `Compile.pair` emits validated source code for all three targets.

You can author shaders in two ways:

1. **Typed Builder eDSL:** Call functions such as `Vertex.attribute`, `Fragment.output`, `E.mat4_mul_vec4`, and `S.assign`. Inputs (`attribute`, `uniform`, fragment `varying`) are read-only `'a expr` handles, while outputs and locals are writable `'a var` handles.
2. **PPX Syntax (`[%shader.vertex]` / `[%shader.fragment]`):** Write clean shader syntax inside `{| ... |}`. The PPX parses and type-checks it at compile time with exact payload-relative line/column diagnostics.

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

### 1. Builder eDSL

```ocaml
open Shaders_of_ocaml

let vertex_shader =
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vb, color    = Vertex.attribute "color" Ty.vec3 vb in
  let vb, mvp      = Vertex.uniform "mvp" Ty.mat4 vb in
  let vb, v_color  = Vertex.varying "v_color" Ty.vec3 vb in
  Vertex.body vb (fun gl_position ->
    [ S.assign v_color color
    ; S.assign gl_position
        (E.mat4_mul_vec4 mvp
           (E.vec4_of_vec3 position (E.float 1.0)))
    ])

let fragment_shader =
  let fb = Fragment.create () in
  let fb, v_color    = Fragment.varying "v_color" Ty.vec3 fb in
  let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
  Fragment.body fb
    [ S.assign frag_color (E.vec4_of_vec3 v_color (E.float 1.0)) ]

let compiled =
  match Compile.pair ~backend:WGSL vertex_shader fragment_shader with
  | Ok program -> program
  | Error err -> failwith (string_of_error err)
```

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
       output  frag_color : vec4;
       void {
         frag_color = vec4(v_color, 1.0);
       } |}]
```

Switch targets simply by changing `~backend`:
- `~backend:GLSL` — Desktop OpenGL 3.30 (`#version 330 core`)
- `~backend:GLSL_ES` — WebGL2 / OpenGL ES 3.00 (`#version 300 es` + precision qualifiers)
- `~backend:WGSL` — WebGPU (`@vertex` / `@fragment` WGSL with `@group`/`@binding` layouts)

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

The Melange app in `web/` provides selectable color-cube, Blinn-Phong, and derivative-grid scenes, with each shader authored using `[%shader.vertex]` / `[%shader.fragment]`. The Playwright check exercises both the GLSL ES WebGL2 path and the WGSL WebGPU path:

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

Discovered while authoring the Fresnel multi-light scene (`web/scene.ml`):

- **Helper functions cannot read stage inputs:** Varyings, attributes, fragment outputs, `frag_coord()`, and `gl_Position` are `main`-scope only; helpers must receive them as parameters. Uniforms, parameters, locals, and builtins are allowed inside helpers.
- **No loops:** `for`/`while` are not supported in `[%shader.*]` bodies; repeated work must be unrolled or expressed with `step`/`smoothstep` math.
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
- [ ] **PPX Loops:** `for`/`while` loops inside `[%shader.*]` bodies.
- [ ] **Additional Built-In Stage Inputs:** Expose `gl_VertexID`, `gl_InstanceID`, and `gl_FrontFacing`.
- [ ] **Custom Structs & Fixed-Size Arrays:** User-defined record structs and `T[N]` arrays for multi-light loops and skeletal skinning.

### Phase 2: Modern GPU Resource & Memory Model
- [x] **Host Interface Reflection on `program`:** Return typed attribute locations and uniform stage/type records; the WebGL2 harness validates active GPU types and resolves bindings from metadata.
- [ ] **Explicit WGSL Resource Layout Metadata:** Expose `@group`/`@binding` and uniform-buffer member offsets for general-purpose WebGPU binding.
- [ ] **Uniform Buffers (UBOs) & Storage Buffers (SSBOs):** Shared per-frame camera/scene blocks with automatic `std140`/`std430` memory layout alignment.
- [ ] **Compute Shaders (`Compute` Stage):** `@compute @workgroup_size(...)`, read/write storage buffers, barriers, and atomics for particle simulations and post-processing.

### Phase 3: Engine Architecture & Ecosystem
- [ ] **Composable Material Mixins:** Type-safe shader chunks/functors that compose lighting, shadows, and post-processing without fragile `#ifdef` macro spaghetti.
- [ ] **Optional Ergonomic Syntax (`E.Infix` / `let*`):** Opt-in infix math operators and binding syntax for hand-written builder shaders.
- [ ] **Source Maps & Cookbook:** `#line` directives mapping GPU compiler errors back to `.ml` lines, plus `odoc` examples for PBR, shadow mapping, and post-processing.
