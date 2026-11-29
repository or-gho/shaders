# Skill: Using `shaders_of_ocaml` & `[%shader.*]` PPX

## 1. Inspecting the Exact Shader API First
Before writing shaders or host bindings, read the installed `shaders_of_ocaml.mli` to verify exact function signatures:
```bash
cat "\$(opam var lib)/shaders_of_ocaml/shaders_of_ocaml.mli"
```
*(Or inspect `lib/shaders_of_ocaml.mli` directly if vendored in the workspace.)*

## 2. Writing Shaders via PPX (`[%shader.vertex]` / `[%shader.fragment]`)
- **Prefer PPX syntax** for static shaders so `ocaml-lsp` / `dune build` validates types and line/column errors at compile time:
  ```ocaml
  let vertex_shader =
    [%shader.vertex
      {| attribute position : vec3;
         uniform   mvp      : mat4;
         varying   v_pos    : vec3;
         void {
           v_pos = position;
           gl_Position = mvp * vec4(position, 1.0);
         } |}]

  let fragment_shader =
    [%shader.fragment
      {| varying v_pos      : vec3;
         output  frag_color : vec4;
         void {
           frag_color = vec4(v_pos, 1.0);
         } |}]
  ```
- **Stage Rules (Enforced by Type System & PPX):**
  - `attribute`, `uniform`, and fragment `varying` inputs are **read-only**—never assign to them.
  - `discard` is valid **only** inside fragment shaders.
  - Every `varying` read in the fragment shader must match the exact name and type declared in the vertex shader.

## 3. Compiling & Binding in Melange (WebGL2 / WebGPU)
- **Choose the right backend target:**
  - Use `Compile.pair ~backend:GLSL_ES vs fs` when targeting browser **WebGL2**.
  - Use `Compile.pair ~backend:WGSL vs fs` when targeting browser **WebGPU**.
- **Handle `Interface_mismatch` cleanly:** `Compile.pair` returns `(program, error) result`—never ignore the `Error` branch with `Result.get_ok` in production rendering code.
- **Log DSL Limitations:** If a shader requires a feature not yet supported by `shaders_of_ocaml` (e.g., UBOs, arrays, missing built-ins), document it in `docs/DSL_LIMITATIONS.md` rather than writing raw GLSL/WGSL strings by hand.

