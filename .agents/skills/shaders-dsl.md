# Skill: Using `shaders_of_ocaml` & `[%shader.*]` PPX

## 1. Inspecting the Exact Shader API First
Before writing shaders or host bindings, read the installed `shaders_of_ocaml.mli` to verify exact function signatures:
```bash
cat "$(opam var lib)/shaders_of_ocaml/shaders_of_ocaml.mli"
```
*(Or inspect `lib/shaders_of_ocaml.mli` directly if vendored in the workspace.)*

## 2. Authoring Styles (both lower to the same IR)

### A. Typed Builder eDSL (preferred for dynamic/composed shaders)
- `Vertex.Build` / `Fragment.Build` state monads give `let*`/`let+`/`return` sequencing over declaration actions; `S.Syntax` adds `let*`/`let+`/`>>=`/`<--`/`!.` statement syntax inside bodies.
- Scoped math modules keep bodies readable: `E.F.( ... )` for float scalars, `E.V2`/`E.V3`/`E.V4` for vectors (`+ - * / ~-`, `*.`, `/.`, `dot`, `normalize`, `length`, `splat`, `min`/`max`/`clamp`/`mix`; `cross` is V3-only). Named functions (`E.add_v3`, `E.scale_v3`, …) remain available.
- **Type-linked varyings:** `Vertex.Build.varying "uv" Ty.vec2` returns an `'a varying` handle; pass *that handle* to `Fragment.Build.varying` — name and type cannot drift. `Vertex.Build.( <-- )` writes it.
- **Fixed-size local arrays:** `Ty.array n elem` (n > 0, non-array elem), `E.array` (arity must equal n), `E.index`, `S.assign_index`. Arrays are **locals only** — attributes/uniforms/varyings/outputs and helper params/returns reject them. Whole-array assignment/copy-init is rejected; write elements via `S.assign_index`.
- Tuple API (`Vertex.create`/`attribute`/`uniform`/`varying`/`body`, `Fragment.*`) remains for manual builder threading; `Fn.def0..def4{,_block,_void}` declare helpers (no array params/returns).

### B. PPX (`[%shader.vertex]` / `[%shader.fragment]`)
```ocaml
let fragment_shader =
  [%shader.fragment
    {| varying v_color    : vec3;
       uniform u_time      : float;
       float pulse(float t) { return 0.8 + 0.2 * sin(t); }
       void {
         float wts[2] = float[2](1.0, 0.5);
         vec3 tint = vec3(1.0) * pulse(u_time);
         for (int i = 0; i < 2; i++) { tint += v_color * wts[i] * 0.05; }
         tint.rgb *= 0.9;
         frag_color = vec4(tint, 1.0);
       } |}]
```
- Bodies: type-first locals (incl. `T name[N] = T[N](...)`), `w[i]` reads/writes/`op=`/`++`, reassignment, compound assigns, `++`/`--`, swizzle writes (`v.xy = e`, `v.rgb *= 0.5`, `v.x++`), `for`/`while` + `break`/`continue`, `if`/`else`, `discard`, helpers with `return`, splats, swizzles.
- Swizzle writes: float `vec2`/`vec3`/`vec4` only, unique in-range mask components, writable locals/varyings/outputs/`gl_Position`; lowered via temp snapshot + whole-vector rebuild (WGSL forbids swizzle assignment).
- Helpers may read only their own parameters, locals declared in their own bodies, and module-scope uniforms. They cannot capture outer locals or read stage attributes, varyings, outputs, or built-ins such as `frag_coord()`/`gl_Position`; pass stage values as parameters. Stage `main` may read its stage declarations and its own locals. Helper parameters and return types cannot be arrays or samplers; module-scope sampler uniforms remain usable inside helpers. `break`/`continue` are rejected inside helpers and outside loops.
- PPX internals live in `ppx/shaders_ppx_{ast,parse,check,emit}.ml` behind a thin `shaders_ppx.ml` entrypoint. Name validation is unified in `check_decl_name`/`check_local_name` (`shaders_ppx_check.ml`) and mirrors `Shader.check_name`'s full reserved set — `gl_`/`__` prefixes, GLSL+WGSL keywords, generated `_lN`/`_pN`/`_fN`, and the `_fn_` helper-emission prefix — so bad names are located PPX errors, not runtime `Invalid_argument`s.

## 3. Stage Rules (Enforced by Types, PPX, and the IR airlock)
- `attribute`, `uniform`, and fragment `varying` inputs are **read-only**—never assign to them.
- `discard` is valid **only** inside fragment shaders.
- Every `varying` read in the fragment shader must match the exact name and type declared in the vertex shader — `Compile.pair` returns `Interface_mismatch` otherwise.
- Names colliding with generated `_lN` (locals), `_pN` (params), `_fN` (for-vars), the `_fn_` helper-emission prefix, `gl_*`, `__*`, or GLSL/WGSL keywords are rejected.

## 4. Compiling & Binding in Melange (WebGL2 / WebGPU)
- `Compile.pair ~backend:GLSL_ES vs fs` for **WebGL2**; `Compile.pair ~backend:WGSL vs fs` for **WebGPU**. Default backend is `GLSL`.
- `Compile.pair` returns `(program, error) result`. `program` carries `vertex`/`fragment` sources plus reflection: `attributes` (locations; matrices consume consecutive locations), `uniforms` (name/type/stages), and **`bindings`** — per-uniform `resource_binding` records (`resource_group`, `resource_binding`, `resource_sampler_binding`) that are the *single source of truth* for WGSL `@group`/`@binding` layout and host bind-group setup. Never re-derive layout host-side.
- Handle `Interface_mismatch` cleanly: never `Result.get_ok` in production rendering code.
- Log DSL limitations (UBOs/SSBOs, structs, compute, matrix vertex attributes on WGSL) in `docs/` rather than hand-writing raw GLSL/WGSL.
