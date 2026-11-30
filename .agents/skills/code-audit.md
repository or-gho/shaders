# Skill: Code Audit, Compiler Boundaries & GPU Lifecycle

Use this guide for architectural audits and PR reviews that cross the shader
DSL, PPX, IR, transpiler, or WebGL/WebGPU boundary. Treat each boundary as an
airlock: producer checks make invalid state hard to construct, and consumer
checks reject invalid state before emission or GPU use.

## 1. Two-Party Contracts (Assertion Pairs)

For every value crossing a boundary, identify both the producer invariant and
the consumer assertion. Do not rely on a PPX or builder being the only caller.

- **eDSL / PPX -> `Shader.t`:** constructors and PPX expansion validate
  declaration kind and stage, names, types, assignment targets, and helper
  references. PPX errors should retain payload source locations.
- **`Shader.t` -> `Transpile.validate_shader`:** validate again before emission:
  stage structure (`gl_Position` in vertex shaders), declaration and binder
  hygiene, helper placement/calls, loop and control-flow scopes, and referenced
  names. `Compile` must propagate validation errors rather than emitting
  invalid source.
- **`Shader.t` / reflection -> WebGL:** in `web/gl_herness.ml`, validate
  reflected interleaved layout and buffer data before setting up attributes.
  `create_interleaved_mesh` owns stride/offset calculation and
  `vertex_attrib_pointer`; `create_rgba_texture` checks `width * height * 4`
  pixels and owns texture parameter/image setup; `uniform_loc_any` centralizes
  fallback uniform names. Keep these details out of `web/scene.ml`.
- **Layout / shader pair -> WebGPU:** in `web/webgpu.ml`, validate binding
  uniqueness and resource/layout compatibility before creating bind groups and
  pipelines. Keep layout metadata single-sourced with compilation/reflection;
  do not independently re-derive binding indices in the renderer.

Audit checklist:
- [ ] What invariant does the producer guarantee, and where does the consumer
      re-check it?
- [ ] Are errors returned or surfaced at the boundary with enough context?
- [ ] Can malformed values bypass the producer through a public constructor,
      PPX expansion, or direct `Shader.t` construction?

## 2. Names, Scope & Determinism

- `S` allocates provisional local names with a monotonic `Atomic` counter.
  Never rewind/reset it: blocks constructed before a `body` call, including
  separately prebuilt blocks, must not collide.
- `Transpile.local_renames` walks a shader in deterministic order and emits
  per-shader `_l1` ... `_lN` names. All references use the same map. Thus
  source output is stable regardless of process/build history even though
  construction IDs are globally unique.
- `_lN`, `_pN`, `_fN`, and `_fn_...` are compiler-owned namespaces. Keep
  identifier checks and GLSL/WGSL keyword tables synchronized between
  `lib/utils/shader.ml` and `ppx/shaders_ppx_ast.ml` (the PPX duplicates these
  tables because it cannot depend on `shaders_utils`). Check both files when
  adding or changing reserved names.
- Helpers may read only their parameters, helper-local variables, and
  module-scope uniforms. Reject capture of stage attributes, varyings, outputs,
  built-ins, or outer body locals. Helper parameters cannot be samplers.
  Enforce stage validity for fragment-only operations such as `frag_coord`,
  `dpdx`, and `dpdy`; they must not leak into vertex stages or vertex helpers.

Audit checklist:
- [ ] Are generated names unique at construction and normalized deterministically
      at emission?
- [ ] Are names checked consistently by both runtime builders and PPX?
- [ ] Does each helper obey its isolated scope and shader-stage capabilities?

## 3. PPX Lowering & Discovery

Preserve source-level binding and scope semantics during desugaring, not just
in the parsed AST.

- Lower a `for` loop's step statements in the **outer loop scope**, then splice
  those lowered statements into generated `continue` branches. Otherwise an
  inner declaration shadowing the counter can cause `continue` to update the
  wrong variable.
- Bind the canonical loop variable before checking the loop bound, so the
  bound resolves to the loop binder in cases such as
  `for (int i = 0; i < 4 - i; i++)` rather than an outer `i`.
- Implicit fragment output discovery must recurse into loop bodies as well as
  `if` branches. Visit `SFor`, `SWhile`, and nested `SBlock` bodies, and detect
  direct and swizzle/compound writes (`SSwizzleAssign`, `SSwizzleCompound`) to
  `frag_color`.

Audit checklist:
- [ ] Does lowering preserve lexical scope and `continue`/step behavior?
- [ ] Are bounds checked with the intended loop-variable binding?
- [ ] Do discovery walks cover every nested statement form that can contain a
      write, including loops, blocks, and swizzle assignments?
- [ ] Add located PPX error cases for invalid syntax/scope and an executable
      regression test for each discovery or lowering bug.

## 4. WebGL2 / WebGPU Abstraction & Async Lifetime

- Keep WebGL state mechanics in contract-checked helpers in
  `web/gl_herness.ml`: VAO/VBO stride math and `vertex_attrib_pointer` loops,
  `tex_parameter_i` and texture setup, and fallback uniform lookup. Prefer
  `create_interleaved_mesh`, `create_rgba_texture`, and `uniform_loc_any` so
  `web/scene.ml` describes scene data and intent rather than GL plumbing.
- Treat a WebGPU current-frame texture as short-lived. Complete asynchronous
  shader-module/pipeline compilation and any other `await`-requiring setup
  **before** calling `get_current_texture ()`; acquire the swapchain texture
  only for the frame that will use it, and do not retain it across an await.

Audit checklist:
- [ ] Is low-level API setup hidden behind a helper that checks its inputs?
- [ ] Is `get_current_texture ()` called after all asynchronous compilation,
      with no await between acquisition and submission/presentation?
- [ ] Does renderer-facing code remain declarative and backend-independent?

## 5. Build & Test Hygiene

- Keep `(modes byte native melange)` in both `lib/dune` and
  `lib/utils/dune`; the byte build is required by the PPX/test workflow.
- In `justfile`, use portable Dune aliases such as `dune build @web`; never
  encode a developer's checkout-specific path.
- Compare screenshot or binary `Buffer` contents, not object identity. In
  Node-based tests use `assert.notDeepEqual` (or a byte/content comparison such
  as `Buffer.equals`); `assert.notEqual` only checks references and can pass for
  buffers with identical contents.
- Run the narrow test first, then the relevant project gates. Shader output
  changes should include `naga` validation for WGSL and `glslangValidator`
  validation for GLSL/GLSL ES; missing required validators must fail loudly.
  Follow the repository dogfood gate for ergonomic DSL changes.

Audit checklist:
- [ ] Are all three library modes preserved?
- [ ] Are Dune aliases portable?
- [ ] Do binary assertions compare bytes?
- [ ] Have the relevant type-check, tests, and external shader validators run?
