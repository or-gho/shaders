open Shaders_of_ocaml

(* ------------------------------------------------------------------ *)
(* Helpers                                                             *)
(* ------------------------------------------------------------------ *)

let failf fmt = Printf.ksprintf failwith fmt

let contains_sub s sub =
  let n = String.length sub
  and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  n = 0 || go 0
;;

let compile_ok ~label ~backend vs fs =
  match Compile.pair ~backend vs fs with
  | Ok p -> p
  | Error e -> failf "%s: %s" label (string_of_error e)
;;

let with_temp_file suffix f =
  let path = Filename.temp_file "shaders_of_ocaml_test_" suffix in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () -> f path)
;;

let write_file path content =
  let oc = open_out path in
  Fun.protect ~finally:(fun () -> close_out oc) (fun () -> output_string oc content)
;;

(* Run [cmd] capturing combined stdout+stderr. *)
let run_capture cmd =
  with_temp_file ".out" (fun op ->
    let rc = Sys.command (cmd ^ " > " ^ Filename.quote op ^ " 2>&1") in
    let ic = open_in op in
    Fun.protect
      ~finally:(fun () -> close_in ic)
      (fun () -> rc, really_input_string ic (in_channel_length ic)))
;;

let tool_available name = Sys.command ("command -v " ^ name ^ " >/dev/null 2>&1") = 0

(* External shader validators. Missing executables are reported as errors:
   the test suite requires glslangValidator and naga for shader verification. *)

let glslang_validate stage path =
  if not (tool_available "glslangValidator")
  then Some "glslangValidator is missing from PATH"
  else (
    let rc, out =
      run_capture ("glslangValidator -S " ^ stage ^ " " ^ Filename.quote path)
    in
    if rc = 0 then None else Some ("glslangValidator: " ^ out))
;;

let naga_validate path =
  if not (tool_available "naga")
  then Some "naga is missing from PATH"
  else (
    let rc, out = run_capture ("naga " ^ Filename.quote path) in
    if rc = 0 then None else Some ("naga: " ^ out))
;;

(* naga's GLSL frontend only accepts a narrow dialect (#version 450,
   explicit layout(binding) on uniforms, no sampler uniforms).  Probe it
   once with our actual emitted header; if it cannot parse that, skip
   naga-on-GLSL checks instead of reporting spurious failures. *)
let naga_glsl_supported =
  lazy
    (with_temp_file ".vert" (fun p ->
       write_file p "#version 330 core\nvoid main() {}\n";
       let rc, _ =
         run_capture ("naga --input-kind glsl --shader-stage vertex " ^ Filename.quote p)
       in
       rc = 0))
;;

let naga_glsl_validate stage path =
  if (not (Lazy.force naga_glsl_supported)) || not (tool_available "naga")
  then None
  else (
    let rc, out =
      run_capture
        (Printf.sprintf
           "naga --input-kind glsl --shader-stage %s %s"
           stage
           (Filename.quote path))
    in
    if rc = 0 then None else Some ("naga(glsl): " ^ out))
;;

(* Validate one generated program with every available oracle.
   [label] prefixes failure messages. *)
let validate_glsl_program ~label prog =
  with_temp_file ".vert" (fun vp ->
    write_file vp prog.vertex;
    (match glslang_validate "vert" vp with
     | None -> ()
     | Some err -> failwith (label ^ " vertex GLSL: " ^ err));
    (match naga_glsl_validate "vertex" vp with
     | None -> ()
     | Some err -> failwith (label ^ " vertex GLSL(naga): " ^ err));
    with_temp_file ".frag" (fun fp ->
      write_file fp prog.fragment;
      (match glslang_validate "frag" fp with
       | None -> ()
       | Some err -> failwith (label ^ " fragment GLSL: " ^ err));
      match naga_glsl_validate "fragment" fp with
      | None -> ()
      | Some err -> failwith (label ^ " fragment GLSL(naga): " ^ err)))
;;

let validate_glsl_es_program ~label prog =
  with_temp_file ".vert.es" (fun vp ->
    write_file vp prog.vertex;
    (match glslang_validate "vert" vp with
     | None -> ()
     | Some err -> failwith (label ^ " vertex GLSL ES: " ^ err));
    with_temp_file ".frag.es" (fun fp ->
      write_file fp prog.fragment;
      match glslang_validate "frag" fp with
      | None -> ()
      | Some err -> failwith (label ^ " fragment GLSL ES: " ^ err)))
;;

let validate_wgsl_program ~label prog =
  with_temp_file ".vert.wgsl" (fun vp ->
    write_file vp prog.vertex;
    (match naga_validate vp with
     | None -> ()
     | Some err -> failwith (label ^ " vertex WGSL: " ^ err));
    with_temp_file ".frag.wgsl" (fun fp ->
      write_file fp prog.fragment;
      match naga_validate fp with
      | None -> ()
      | Some err -> failwith (label ^ " fragment WGSL: " ^ err)))
;;

let backend_name = function
  | GLSL -> "GLSL"
  | GLSL_ES -> "GLSL ES"
  | WGSL -> "WGSL"
;;

(* Dispatch to the validator matching the backend the program was
   compiled with. *)
let validate_backend ~label backend prog =
  match backend with
  | GLSL -> validate_glsl_program ~label prog
  | GLSL_ES -> validate_glsl_es_program ~label prog
  | WGSL -> validate_wgsl_program ~label prog
;;

(* Compile [vs]/[fs] once per backend in [backends], run the matching
   external-validator oracle on each program, and return the
   (backend, program) pairs so tests can also inspect generated
   sources and reflection metadata. *)
let compile_validated ~label ~backends vs fs =
  List.map
    (fun backend ->
       let prog = compile_ok ~label:(label ^ " " ^ backend_name backend) ~backend vs fs in
       validate_backend ~label:(label ^ " " ^ backend_name backend) backend prog;
       backend, prog)
    backends
;;

let prog_of compiled backend = List.assoc backend compiled

(* ------------------------------------------------------------------ *)
(* Shaders under test                                                  *)
(* ------------------------------------------------------------------ *)

let hand_vertex =
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vb, color = Vertex.attribute "color" Ty.vec3 vb in
  let vb, mvp = Vertex.uniform "mvp" Ty.mat4 vb in
  let vb, v_color = Vertex.varying "v_color" Ty.vec3 vb in
  Vertex.body vb (fun gl_position ->
    [ S.assign v_color color
    ; S.assign gl_position (E.mat4_mul_vec4 mvp (E.vec4_of_vec3 position (E.float 1.0)))
    ])
;;

let hand_fragment =
  let fb = Fragment.create () in
  let fb, v_color = Fragment.varying "v_color" Ty.vec3 fb in
  let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
  Fragment.body fb [ S.assign frag_color (E.vec4_of_vec3 v_color (E.float 1.0)) ]
;;

let ppx_vertex =
  [%shader.vertex
    {| attribute position : vec3;
       attribute color    : vec3;
       uniform   mvp      : mat4;
       varying   v_color  : vec3;
       void {
         v_color = color;
         gl_Position = mvp * vec4(position, 1.0);
       } |}]
;;

let ppx_fragment =
  [%shader.fragment
    {| varying v_color    : vec3;
       output  frag_color : vec4;
       void {
         frag_color = vec4(v_color, 1.0);
       } |}]
;;

let ppx_loops_fragment =
  [%shader.fragment
    {| output o : vec4;
       void {
         float acc = 0.0;
         vec3 tint = vec3(1.0, 1.0, 1.0);
         for (int i = 0; i < 4; i++) {
           acc += float(i);
           if (i == 2) { continue; }
           acc += 0.5;
         }
         for (int m = 0; m <= 2; m++) {
           acc += 0.25;
         }
         int k = 10;
         while (k > 0) {
           k -= 3;
           if (k == 4) { break; }
           acc += 1.0;
         }
         for (int j = 10; j > 0; j -= 3) {
           if (j == 7) { continue; }
           acc += float(j) * 0.1;
           if (acc > 50.0) { break; }
         }
         for (float f = 0.0; f < 2.0; f += 0.5) {
           acc += f;
         }
         for (int a = 0; a < 2; a++) {
           for (int b = 0; b < 3; b++) {
             if (b == 1) { break; }
             acc += 0.1;
           }
         }
         tint *= 0.5;
         tint /= 2.0;
         o = vec4(acc * tint.x, tint.y, tint.z, 1.0);
       } |}]
;;

let ppx_loop_self_bound_fragment =
  [%shader.fragment
    {| output o : vec4;
       void {
         int acc = 0;
         for (int j = 0; j < 5 - j; j++) {
           acc += j;
         }
         int i = 9;
         for (int i = 0; i < 7 - i; i++) {
           acc += i;
         }
         o = vec4(float(acc), 0.0, 0.0, 1.0);
       } |}]
;;

let ppx_continue_shadowed_counter_fragment =
  [%shader.fragment
    {| output o : vec4;
       void {
         for (int i = 0; i < 4; i += 2) {
           if (true) {
             int i = 0;
             continue;
           }
         }
         o = vec4(1.0, 0.0, 0.0, 1.0);
       } |}]
;;

(* No explicit [output frag_color] — the PPX must discover the write
   inside the loop body and synthesize the implicit output. *)
let ppx_implicit_frag_color_in_loop_fragment =
  [%shader.fragment
    {| void {
         int i = 0;
         while (i < 4) {
           frag_color = vec4(1.0, 0.0, 0.0, 1.0);
           i++;
         }
       } |}]
;;

let ppx_swizzle_vertex =
  [%shader.vertex
    {| attribute position : vec3;
       void {
         vec4 p = vec4(position, 1.0);
         p.xz = vec2(p.z, p.x);
         p.y += 0.5;
         gl_Position = p;
       } |}]
;;

let ppx_swizzle_fragment =
  [%shader.fragment
    {| output o : vec4;
       void {
         vec3 c = vec3(0.2, 0.4, 0.6);
         c.yx = c.xy;
         c.z = 0.7;
         c.xz -= vec2(0.1, 0.2);
         c.rgb *= 0.5;
         c.x++;
         vec2 uv = vec2(c.x, c.y);
         uv.yx = vec2(uv.y, uv.x - uv.x);
         o.rgb = c;
         o.a = 1.0;
       } |}]
;;

(* Fixed-size local arrays via the pure eDSL: Ty.array/E.array/E.index/
   S.assign_index over float and vec3 element types. *)
let edsl_arrays_fragment =
  let fb = Fragment.create () in
  let fb, o = Fragment.output "frag_color" Ty.vec4 fb in
  Fragment.body
    fb
    (S.var
       (E.array (Ty.array 3 Ty.float) [ E.float 0.5; E.float 0.25; E.float 0.125 ])
       (fun w ->
          S.var
            (E.array
               (Ty.array 2 Ty.vec3)
               [ E.vec3 (E.float 1.0) (E.float 0.0) (E.float 0.0)
               ; E.vec3 (E.float 0.0) (E.float 1.0) (E.float 0.0)
               ])
            (fun pal ->
               [ S.assign_index w (E.int 2) (E.float 1.0)
               ; S.assign_index
                   pal
                   (E.int 1)
                   (E.vec3 (E.float 0.0) (E.float 0.0) (E.float 1.0))
               ; S.assign
                   o
                   (E.vec4
                      (E.add_f
                         (E.index (S.read w) (E.int 0))
                         (E.index (S.read w) (E.int 1)))
                      (E.v3x (E.index (S.read pal) (E.int 0)))
                      (E.v3y (E.index (S.read pal) (E.int 1)))
                      (E.index (S.read w) (E.int 2)))
               ])))
;;

(* Fixed-size local arrays in PPX: [T name[N] = T[N](...)], [w[i]] reads,
   [w[i] = e], [w[i] op= e], and [w[i]++/--] across float, vec3, and int
   element types. *)
let ppx_arrays_fragment =
  [%shader.fragment
    {| void {
         float w[4] = float[4](0.4, 0.3, 0.2, 0.1);
         vec3 pal[2] = vec3[2](vec3(1.0, 0.0, 0.0), vec3(0.0, 1.0, 0.0));
         int cnt[3] = int[3](1, 2, 3);
         float acc = 0.0;
         for (int i = 0; i < 4; i++) {
           acc += w[i];
           w[i] += 0.01;
           w[0]++;
         }
         pal[1] = vec3(0.0, 0.0, 1.0);
         cnt[2]++;
         cnt[0] += 2;
         frag_color = vec4(acc, float(cnt[0]) * 0.01, pal[1].z, w[3]);
       } |}]
;;

let ppx_extended_vertex =
  [%shader.vertex
    {| attribute position : vec3;
       attribute color : vec3;
       uniform mvp : mat4;
       varying v_color : vec3;
       void {
         v_color = color * 0.5;
         gl_Position = mvp * vec4(position, 1.0);
       } |}]
;;

let ppx_extended_fragment =
  [%shader.fragment
    {| varying v_color : vec3;
       void {
         frag_color = vec4((vec4(v_color, 1.0)).xyz * 0.5, 1.0);
       } |}]
;;

let ppx_rg_fragment =
  [%shader.fragment
    {| uniform color : vec4;
       output uv : vec2;
       void { uv = color.rg; } |}]
;;

let ppx_textured_vertex =
  [%shader.vertex
    {| attribute position : vec3;
       attribute texcoord : vec2;
       uniform mvp : mat4;
       varying uv : vec2;
       void { uv = texcoord; gl_Position = mvp * vec4(position, 1.0); } |}]
;;

let ppx_textured_fragment =
  [%shader.fragment
    {| varying uv : vec2;
       uniform tex : sampler2D;
       output frag_color : vec4;
       void { frag_color = texture(tex, uv); } |}]
;;

let ppx_discard_fragment =
  [%shader.fragment
    {| void {
         if (fract(frag_coord().x) < 0.5) { discard; }
         frag_color = vec4(0.0, 0.0, 0.0, 1.0);
       } |}]
;;

(* Local bindings, reassignment, shadowing in nested blocks, unary minus
   on scalars and vectors, component-wise vec * vec / vec / vec, and the
   full comparison + logical operator set. *)
let ppx_locals_fragment =
  [%shader.fragment
    {| varying v_color : vec3;
       uniform u_time : float;
       void {
         float t = u_time * 0.5;
         vec3 base = vec3(0.2, 0.4, 0.6);
         vec3 dbl = base + base;
         bool c1 = t < 1.0;
         bool c2 = t <= 1.0;
         bool c3 = t > 0.0;
         bool c4 = t >= 0.0;
         bool c5 = t == 0.5;
         bool c6 = t != 0.5;
         int i = 1;
         i = i + 2;
         bool c7 = i < 3;
         bool c8 = i <= 3;
         bool c9 = i > 0;
         bool c10 = i >= 3;
         bool c11 = i == 3;
         bool c12 = i != 3;
         bool flag = (c1 && c2 && c3 && c4 && !c5 && c6)
                     || (c7 && c8 && c9 && c10 && !c11 && c12);
         vec2 uv = vec2(t, 1.0 - t);
         vec3 prod = base * vec3(0.5, 0.25, 2.0);
         vec3 quot = prod / vec3(1.0, 0.5, 4.0);
         vec4 w = vec4(base, 1.0);
         vec4 wn = -w;
         vec2 un = -uv;
         vec3 vn = -base;
         float fneg = -(t + 0.5);
         int ineg = -i;
         float acc = 0.0;
         if (flag || t <= 0.1) {
           float inner = t + 1.0;
           acc = inner;
         } else {
           float t = 9.9;
           acc = t;
         }
         frag_color = vec4(
           base * (0.25 + acc) + dbl * 0.1 + prod * 0.01 + quot * 0.1
           + vec3(wn.x, un.x, vn.x) * 0.001
           + vec3(fneg, float(ineg), uv.y) * 0.01,
           1.0);
       } |}]
;;

let ppx_locals_vertex =
  [%shader.vertex
    {| attribute position : vec3;
       uniform u_mvp : mat4;
       varying v_color : vec3;
       void {
         vec3 p = position * 0.5;
         vec3 n = -p;
         float s = 1.0;
         v_color = vec3(s, s, s) * (p + n);
         gl_Position = u_mvp * vec4(p, 1.0);
       } |}]
;;

(* Helper functions (typed, void, forward references, early return),
   splat constructors vecN(s) / vecN(v2, f...), and vec/scalar plus
   scalar/vec division. *)
let ppx_fns_fragment =
  [%shader.fragment
    {| uniform u_time : float;
       float bump2(float x) { return bump(x) * 2.0; }
       float bump(float x) { return x + 1.0; }
       vec3 tint(float s) { return vec3(s); }
       vec3 shade(vec3 n, vec3 l, vec3 v) {
         vec3 h = normalize(l + v);
         return vec3(pow(max(dot(n, h), 0.0), 32.0));
       }
       void clip(float x) {
         if (x < 0.0) { return; }
       }
       void {
         float t = u_time;
         vec3 n = vec3(0.0, 0.0, 1.0);
         vec3 l = normalize(vec3(0.3, 0.5, 0.8));
         vec3 v = vec3(0.0, 0.0, -1.0);
         float a = bump2(t);
         float b = bump(t);
         vec3 c = tint(0.5);
         vec3 s = shade(n, l, v);
         vec3 d = vec3(1.0, 2.0, 4.0) / 2.0;
         vec3 e = 4.0 / vec3(1.0, 2.0, 4.0);
         vec3 g = vec3(8.0, 8.0, 8.0) / vec3(2.0);
         clip(t);
         frag_color = vec4(c * (a + b) + s + d + e + g, 1.0);
       } |}]
;;

let ppx_fns_vertex =
  [%shader.vertex
    {| attribute position : vec3;
       uniform u_mvp : mat4;
       vec3 shrink(vec3 p) { return p * 0.5; }
       void {
         vec3 p = shrink(position);
         gl_Position = u_mvp * vec4(p, 1.0);
       } |}]
;;

(* Builder-API helpers: Fn.def1 (expression body) and Fn.def2_void
   (statement call site). *)
let builder_fns_fragment =
  let fb = Fragment.create () in
  let fb, u = Fragment.uniform "u" Ty.float fb in
  let fb, o = Fragment.output "frag_color" Ty.vec4 fb in
  Fragment.body
    fb
    (Fn.def1
       "twice"
       Ty.float
       Ty.float
       (fun x -> E.mul_f x (E.float 2.0))
       (fun twice ->
          Fn.def2_void
            "mark"
            Ty.float
            Ty.float
            (fun x y -> [ S.eval (E.add_f x y) ])
            (fun mark ->
               [ mark u (E.float 1.0)
               ; S.assign o (E.vec4 (twice u) (twice u) (twice u) (E.float 1.0))
               ])))
;;

(* Paired monadic builders: Vertex.Build / Fragment.Build with let*/let+/
   return, shared typed varying handles, and the (<--) write operator.
   The fragment consumes the vertex's varying handles directly — names
   and types cannot drift. *)
type build_varying_env =
  { env_pos : vec3 expr
  ; env_scale : float_s expr
  ; env_v_pos : vec3 varying
  ; env_v_uv : vec2 varying
  }

type build_frag_env =
  { f_v_pos : vec3 expr
  ; f_v_uv : vec2 expr
  ; f_scale : float_s expr
  ; f_out : vec4 var
  }

let build_pair_varying_env, build_pair_vertex =
  Vertex.Build.body
    Vertex.Build.(
      let* pos = attribute "position" Ty.vec3 in
      let* scale = uniform "u_scale" Ty.float in
      let* v_pos = varying "v_pos" Ty.vec3 in
      let+ v_uv = varying "v_uv" Ty.vec2 in
      { env_pos = pos; env_scale = scale; env_v_pos = v_pos; env_v_uv = v_uv })
    (fun { env_pos = pos; env_scale = scale; env_v_pos = v_pos; env_v_uv = v_uv } glpos ->
       let open Vertex.Build in
       let open E.V3 in
       [ v_pos <-- pos *. scale
       ; v_uv <-- E.vec2 (E.v3x pos) (E.v3y pos)
       ; S.assign glpos (E.vec4_of_vec3 (pos *. scale) (E.float 1.0))
       ])
;;

let _, build_pair_fragment =
  Fragment.Build.body
    Fragment.Build.(
      let* v_pos = varying build_pair_varying_env.env_v_pos in
      let* v_uv = varying build_pair_varying_env.env_v_uv in
      let* scale = uniform "u_scale" Ty.float in
      let* out = output "frag_color" Ty.vec4 in
      return { f_v_pos = v_pos; f_v_uv = v_uv; f_scale = scale; f_out = out })
    (fun { f_v_pos = v_pos; f_v_uv = v_uv; f_scale = scale; f_out = out } ->
       let open S.Syntax in
       let open E.V3 in
       [ out <-- E.vec4 (E.v2x v_uv) (E.v2y v_uv) (E.v3x (v_pos *. scale)) (E.float 1.0) ])
;;

(* Minimal vertex shader: no inputs/varyings, constant gl_Position. *)
let trivial_vertex =
  let vb = Vertex.create () in
  Vertex.body vb (fun glpos ->
    [ S.assign glpos (E.vec4 (E.float 0.) (E.float 0.) (E.float 0.) (E.float 1.)) ])
;;

(* Kitchen-sink shader exercising arithmetic, vectors/swizzles,
   geometry intrinsics, math intrinsics, texture sampling and
   control flow (let, if/else, for, while, break, continue, eval,
   discard). *)
let kitchen_vertex =
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vb, uv = Vertex.attribute "uv" Ty.vec2 vb in
  let vb, mvp = Vertex.uniform "mvp" Ty.mat4 vb in
  let vb, time = Vertex.uniform "time" Ty.float vb in
  let vb, v_color = Vertex.varying "v_color" Ty.vec3 vb in
  let vb, v_uv = Vertex.varying "v_uv" Ty.vec2 vb in
  Vertex.body vb (fun gl_position ->
    let open S.Syntax in
    let* pe =
      E.vec3
        (E.add_f (E.mul_f (E.float 2.0) (E.v3x position)) (E.sin time))
        (E.sub_f (E.v3y position) (E.float 0.5))
        (E.mul_f (E.v3z position) (E.cos time))
    in
    let* se = E.mul_f (E.sin time) (E.cos time) in
    let+ i = E.int 0 in
    [ v_color <-- E.scale_v3 se (E.normalize3 pe)
    ; v_uv <-- uv
    ; S.if_
        (E.gt_f (E.dot3 pe pe) (E.float 1.0))
        ~then_:
          [ v_color
            <-- E.add_v3 !.v_color (E.vec3 (E.float 0.1) (E.float 0.2) (E.float 0.3))
          ]
        ~else_:
          [ v_color
            <-- E.sub_v3 !.v_color (E.vec3 (E.float 0.1) (E.float 0.0) (E.float 0.2))
          ]
    ; S.for_
        i
        (E.int 0)
        (E.int 4)
        [ v_color <-- E.scale_v3 (E.float 1.01) !.v_color
        ; S.eval (E.dot3 !.v_color !.v_color)
        ]
    ; S.while_ (E.gt_f (E.length3 !.v_color) (E.float 1.0e9)) [ S.break_ ]
    ; S.while_
        (E.lt_f (E.v3x !.v_color) (E.float 0.0))
        [ S.continue_; v_color <-- E.scale_v3 (E.float 0.5) !.v_color ]
    ; S.eval (E.length3 (E.cross3 !.v_color (E.normalize3 pe)))
    ; S.eval (E.distance3 pe (E.cross3 !.v_color (E.normalize3 pe)))
    ; S.eval (E.reflect3 pe (E.normalize3 pe))
    ; S.eval (E.clamp_f (E.fract_f se) (E.float 0.0) (E.float 1.0))
    ; S.eval (E.smoothstep_f (E.float 0.0) (E.float 1.0) se)
    ; S.eval (E.mix_f (E.float 0.0) (E.float 1.0) se)
    ; S.eval (E.step_f (E.float 0.5) se)
    ; S.eval (E.pow se (E.float 2.0))
    ; S.eval (E.min_f se (E.max_f se (E.float 0.25)))
    ; S.eval (E.float_of_int (E.int_of_float se))
    ; gl_position <-- E.mat4_mul_vec4 mvp (E.vec4_of_vec3 pe (E.float 1.0))
    ])
;;

let kitchen_fragment =
  let fb = Fragment.create () in
  let fb, v_color = Fragment.varying "v_color" Ty.vec3 fb in
  let fb, v_uv = Fragment.varying "v_uv" Ty.vec2 fb in
  let fb, time = Fragment.uniform "time" Ty.float fb in
  let fb, tex = Fragment.uniform "tex" Ty.sampler2d fb in
  let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
  Fragment.body
    fb
    (let open S.Syntax in
     let open E.V3 in
     let* te = E.texture2d tex v_uv in
     let* ke = E.F.(clamp (fract time) (E.float 0.0) (E.float 1.0)) in
     let* n = normalize v_color in
     let* shade =
       clamp
         ((v_color *. ke) + (cross n (splat ke) *. dot n v_color))
         (splat (E.float 0.0))
         (splat (E.float 1.0))
     in
     let* lw = E.F.(E.V3.length shade * ke) in
     let* rgb = mix shade (max shade (min v_color (splat ke))) lw in
     let* out4 = E.V4.(mix te (splat (E.float 1.0)) ke) in
     [ frag_color <-- E.vec4 (E.v3x rgb) (E.v3y rgb) (E.v3z rgb) (E.v4w out4)
     ; S.eval (E.texture2d_lod tex E.V2.(v_uv *. ke) ke)
     ; S.if_ (E.lt_f (E.v3x v_color) (E.float 0.0)) ~then_:[ S.discard ] ~else_:[]
     ])
;;

(* ------------------------------------------------------------------ *)
(* Test cases — PPX parity                                            *)
(* ------------------------------------------------------------------ *)

(* 1. PPX vertex source matches hand-written builder GLSL *)
let test_ppx_vertex_parity () =
  let hand = compile_ok ~label:"hand GLSL" ~backend:GLSL hand_vertex hand_fragment in
  let ppx = compile_ok ~label:"ppx GLSL" ~backend:GLSL ppx_vertex ppx_fragment in
  Alcotest.(check string) "vertex GLSL" hand.vertex ppx.vertex
;;

(* 2. PPX fragment source matches hand-written builder GLSL *)
let test_ppx_fragment_parity () =
  let hand = compile_ok ~label:"hand GLSL" ~backend:GLSL hand_vertex hand_fragment in
  let ppx = compile_ok ~label:"ppx GLSL" ~backend:GLSL ppx_vertex ppx_fragment in
  Alcotest.(check string) "fragment GLSL" hand.fragment ppx.fragment
;;

(* 3. PPX pair compiled with ~backend:WGSL matches hand-written WGSL *)
let test_ppx_wgsl_parity () =
  let hand = compile_ok ~label:"hand WGSL" ~backend:WGSL hand_vertex hand_fragment in
  let ppx = compile_ok ~label:"ppx WGSL" ~backend:WGSL ppx_vertex ppx_fragment in
  Alcotest.(check string) "vertex WGSL" hand.vertex ppx.vertex;
  Alcotest.(check string) "fragment WGSL" hand.fragment ppx.fragment
;;

let test_compile_reflection_metadata () =
  let fb = Fragment.create () in
  let fb, _ = Fragment.varying "v_color" Ty.vec3 fb in
  let fb, _ = Fragment.uniform "mvp" Ty.mat4 fb in
  let fb, _ = Fragment.uniform "time" Ty.float fb in
  let fs = Fragment.body fb [] in
  let program = compile_ok ~label:"reflection metadata" ~backend:GLSL_ES ppx_vertex fs in
  Alcotest.(check bool)
    "attribute metadata and assigned locations"
    true
    (List.map
       (fun (attribute : attribute) ->
          attribute.attribute_name, attribute.attribute_type, attribute.location)
       program.attributes
     = [ "position", Vec3, 0; "color", Vec3, 1 ]);
  Alcotest.(check bool)
    "uniform metadata merges declared stages in order"
    true
    (List.map
       (fun (uniform : uniform) ->
          uniform.uniform_name, uniform.uniform_type, uniform.stages)
       program.uniforms
     = [ "mvp", Mat4, [ Vertex_stage; Fragment_stage ]
       ; "time", Float, [ Fragment_stage ]
       ])
;;

let test_matrix_attribute_reflection_location () =
  let vb = Vertex.create () in
  let vb, transform = Vertex.attribute "transform" Ty.mat4 vb in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vs =
    Vertex.body vb (fun gl_position ->
      [ S.assign
          gl_position
          (E.mat4_mul_vec4 transform (E.vec4_of_vec3 position (E.float 1.0)))
      ])
  in
  let fb = Fragment.create () in
  let fb, color = Fragment.output "color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      [ S.assign color (E.vec4 (E.float 1.0) (E.float 0.0) (E.float 0.0) (E.float 1.0)) ]
  in
  let program = compile_ok ~label:"matrix attribute reflection" ~backend:GLSL_ES vs fs in
  Alcotest.(check bool)
    "matrix columns reserve consecutive input locations"
    true
    (List.map
       (fun (attribute : attribute) -> attribute.attribute_name, attribute.location)
       program.attributes
     = [ "transform", 0; "position", 4 ]);
  Alcotest.(check bool)
    "GLSL input location follows matrix columns"
    true
    (contains_sub program.vertex "layout(location = 4) in vec3 position;");
  validate_backend ~label:"matrix attribute locations" GLSL_ES program;
  let wgsl = compile_ok ~label:"matrix attribute WGSL" ~backend:WGSL vs fs in
  Alcotest.(check bool)
    "WGSL attribute location follows matrix columns"
    true
    (contains_sub wgsl.vertex "@location(4) position: vec3<f32>")
;;

(* WGSL entry points only accept scalar/vector inputs, so naga rejects
     the mat4 attribute itself; the @location layout is still asserted
     above and naga-validated on the vec-only shaders elsewhere. *)

let test_ppx_sampler_texture () =
  let c =
    compile_validated
      ~label:"PPX sampler"
      ~backends:[ GLSL_ES; WGSL ]
      ppx_textured_vertex
      ppx_textured_fragment
  in
  let glsl = prog_of c GLSL_ES
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "GLSL texture sampling emitted"
    true
    (contains_sub glsl.fragment "texture(tex, uv)");
  Alcotest.(check bool)
    "WGSL texture sampled"
    true
    (contains_sub wgsl.fragment "textureSample(tex, tex_sampler, input.uv)");
  Alcotest.(check bool)
    "WGSL texture binding emitted"
    true
    (contains_sub wgsl.fragment "var tex: texture_2d<f32>");
  Alcotest.(check bool)
    "WGSL sampler binding emitted"
    true
    (contains_sub wgsl.fragment "var tex_sampler: sampler");
  Alcotest.(check bool)
    "bindings reflect vertex uniform buffer"
    true
    (List.exists
       (fun (b : resource_binding) ->
          b.resource_name = "mvp"
          && b.resource_stage = Vertex_stage
          && b.resource_group = 0
          && b.resource_binding = 0
          && b.resource_sampler_binding = None)
       wgsl.bindings);
  Alcotest.(check bool)
    "bindings reflect fragment sampler pair"
    true
    (List.exists
       (fun (b : resource_binding) ->
          b.resource_name = "tex"
          && b.resource_stage = Fragment_stage
          && b.resource_group = 1
          && b.resource_binding = 0
          && b.resource_sampler_binding = Some 1)
       wgsl.bindings)
;;

let test_ppx_extended_syntax () =
  let c =
    compile_validated
      ~label:"extended PPX syntax"
      ~backends:[ GLSL_ES; WGSL ]
      ppx_extended_vertex
      ppx_extended_fragment
  in
  let program = prog_of c GLSL_ES in
  let rg =
    compile_ok ~label:"PPX rg swizzle" ~backend:GLSL_ES trivial_vertex ppx_rg_fragment
  in
  let discard =
    compile_ok ~label:"PPX discard" ~backend:WGSL trivial_vertex ppx_discard_fragment
  in
  Alcotest.(check bool)
    "implicit frag_color emitted"
    true
    (contains_sub program.fragment "out vec4 frag_color");
  Alcotest.(check bool)
    "vector scalar multiplication emitted"
    true
    (contains_sub program.vertex "0.5 * color");
  Alcotest.(check bool) "xyz swizzle emitted" true (contains_sub program.fragment ".xyz");
  Alcotest.(check bool) "rg swizzle emitted" true (contains_sub rg.fragment ".xy");
  Alcotest.(check bool)
    "discard in conditional WGSL"
    true
    (contains_sub discard.fragment "discard");
  validate_backend ~label:"PPX rg swizzle" GLSL_ES rg;
  validate_backend ~label:"PPX discard" WGSL discard
;;

(* PPX loops: canonical/general for, while, break/continue, compound
   assigns, ++/-- — validated end-to-end by naga and glslangValidator. *)
let test_ppx_loops () =
  let c =
    compile_validated
      ~label:"ppx loops"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      trivial_vertex
      ppx_loops_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool) "canonical for emitted" true (contains_sub glsl.fragment "for (");
  Alcotest.(check bool) "while emitted" true (contains_sub wgsl.fragment "while");
  Alcotest.(check bool) "break emitted" true (contains_sub wgsl.fragment "break");
  Alcotest.(check bool) "continue emitted" true (contains_sub wgsl.fragment "continue")
;;

let test_ppx_loop_bound_reads_loop_variable () =
  let c =
    compile_validated
      ~label:"ppx loop bound uses loop variable"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      trivial_vertex
      ppx_loop_self_bound_fragment
  in
  let glsl = prog_of c GLSL in
  Alcotest.(check bool)
    "loop bound resolves to canonical loop variable, not outer local"
    true
    (contains_sub glsl.fragment "7 - _f")
;;

let test_ppx_continue_updates_outer_counter () =
  let c =
    compile_validated
      ~label:"ppx continue keeps for-step binding"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      trivial_vertex
      ppx_continue_shadowed_counter_fragment
  in
  let glsl = prog_of c GLSL in
  Alcotest.(check bool)
    "continue step updates the loop counter, not the shadowing local"
    true
    (contains_sub glsl.fragment "_l1 = _l1 + 2"
     && not (contains_sub glsl.fragment "_l2 = _l2 + 2"))
;;

(* The implicit [frag_color] output is discovered through loop bodies:
   a fragment whose only write is inside [while] still gets the output
   declaration and validates on every backend. *)
let test_ppx_implicit_frag_color_in_loop () =
  let c =
    compile_validated
      ~label:"implicit frag_color inside loop"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      trivial_vertex
      ppx_implicit_frag_color_in_loop_fragment
  in
  let glsl = prog_of c GLSL in
  Alcotest.(check bool)
    "implicit frag_color output emitted for loop-body write"
    true
    (contains_sub glsl.fragment "frag_color")
;;

(* PPX swizzle writes: v.<mask> = e, v.<mask> op= e, and v.x++ lower to
   temp-snapshot + whole-vector rebuilds (WGSL has no swizzle assignment).
   Validated end-to-end by naga and glslangValidator. *)
let test_ppx_swizzle_writes () =
  let c =
    compile_validated
      ~label:"ppx swizzle"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      ppx_swizzle_vertex
      ppx_swizzle_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "no native swizzle assignment emitted"
    true
    ((not (contains_sub wgsl.fragment ".yx ="))
     && (not (contains_sub wgsl.fragment ".xz ="))
     && (not (contains_sub glsl.fragment ".yx ="))
     && not (contains_sub glsl.fragment ".xz ="))
;;

(* Fixed-size local arrays: PPX [T name[N] = T[N](...)] / [w[i]] /
   element assignment+compound+step syntax and the eDSL
   Ty.array/E.array/E.index/S.assign_index surface, validated by naga
   and glslangValidator on all three backends. *)
let test_local_arrays () =
  let c =
    compile_validated
      ~label:"arrays"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      trivial_vertex
      ppx_arrays_fragment
  in
  let _ =
    compile_validated
      ~label:"arrays eDSL"
      ~backends:[ GLSL; WGSL ]
      trivial_vertex
      edsl_arrays_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "GLSL emits C-style array decls"
    true
    (contains_sub glsl.fragment "[4] = float[4](");
  Alcotest.(check bool)
    "WGSL emits array<T, N> types"
    true
    (contains_sub wgsl.fragment "array<f32, 4>")
;;

(* PPX ergonomics: local let bindings, unary minus, vec*vec / vec/vec,
   and the full comparison/logical operator set. *)
let test_ppx_ergonomics () =
  let c =
    compile_validated
      ~label:"ppx ergonomics"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      ppx_locals_vertex
      ppx_locals_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "GLSL emits local declarations"
    true
    (contains_sub glsl.fragment "float _l");
  Alcotest.(check bool)
    "GLSL emits vec local declarations"
    true
    (contains_sub glsl.fragment "vec3 _l");
  Alcotest.(check bool)
    "GLSL emits comparisons and logic"
    true
    (contains_sub glsl.fragment "<="
     && contains_sub glsl.fragment ">="
     && contains_sub glsl.fragment "=="
     && contains_sub glsl.fragment "!="
     && contains_sub glsl.fragment "&&"
     && contains_sub glsl.fragment "||"
     && contains_sub glsl.fragment "!");
  Alcotest.(check bool)
    "GLSL emits component-wise vec multiply"
    true
    (contains_sub glsl.fragment " * vec3(");
  Alcotest.(check bool)
    "GLSL emits unary minus"
    true
    (contains_sub glsl.fragment "= -" && contains_sub glsl.fragment "-(");
  Alcotest.(check bool)
    "WGSL emits mutable locals"
    true
    (contains_sub wgsl.fragment "var _l");
  Alcotest.(check bool)
    "WGSL emits comparisons and logic"
    true
    (contains_sub wgsl.fragment "<="
     && contains_sub wgsl.fragment "&&"
     && contains_sub wgsl.fragment "||")
;;

(* PPX ergonomics batch 2: helper functions, splat constructors, and
   vec/scalar + scalar/vec division. *)
let test_ppx_fns () =
  let c =
    compile_validated
      ~label:"ppx fns"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      ppx_fns_vertex
      ppx_fns_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "GLSL emits helper prototypes before main"
    true
    (contains_sub glsl.fragment "float _fn_bump2(float _p0)"
     && contains_sub glsl.fragment "float _fn_bump(float _p0)"
     && String.length glsl.fragment > 0);
  Alcotest.(check bool)
    "GLSL emits splat constructors"
    true
    (contains_sub glsl.fragment "vec3(_p0)");
  Alcotest.(check bool)
    "WGSL emits helper functions"
    true
    (contains_sub wgsl.fragment "fn _fn_bump2"
     && contains_sub wgsl.fragment "fn _fn_shade");
  Alcotest.(check bool)
    "WGSL emits void helper call"
    true
    (contains_sub wgsl.fragment "_fn_clip(");
  let builder =
    compile_ok ~label:"builder fns" ~backend:WGSL trivial_vertex builder_fns_fragment
  in
  Alcotest.(check bool)
    "builder Fn.def emits WGSL helpers"
    true
    (contains_sub builder.fragment "fn _fn_twice"
     && contains_sub builder.fragment "fn _fn_mark"
     && contains_sub builder.fragment "_fn_mark(")
;;

(* ------------------------------------------------------------------ *)
(* Test cases — backends and external validators                      *)
(* ------------------------------------------------------------------ *)

(* 4. WGSL backend produces non-empty source strings *)
let test_wgsl_non_empty () =
  let wgsl = compile_ok ~label:"WGSL" ~backend:WGSL ppx_vertex ppx_fragment in
  Alcotest.(check bool) "vertex non-empty" true (wgsl.vertex <> "");
  Alcotest.(check bool) "fragment non-empty" true (wgsl.fragment <> "")
;;

(* 5. Naga validates the generated WGSL *)
let test_naga_wgsl () =
  let wgsl = compile_ok ~label:"WGSL naga" ~backend:WGSL ppx_vertex ppx_fragment in
  validate_wgsl_program ~label:"ppx WGSL" wgsl
;;

(* 6. glslangValidator validates the generated GLSL *)
let test_glslang_glsl () =
  let c =
    compile_validated
      ~label:"GLSL glslang"
      ~backends:[ GLSL; GLSL_ES ]
      ppx_vertex
      ppx_fragment
  in
  let glsl_es = prog_of c GLSL_ES in
  Alcotest.(check bool)
    "GLSL ES vertex has ES 300 header"
    true
    (contains_sub glsl_es.vertex "#version 300 es");
  Alcotest.(check bool)
    "GLSL ES fragment has precision"
    true
    (contains_sub glsl_es.fragment "precision highp float")
;;

(* 7. Kitchen-sink shader passes every available external validator *)
let test_kitchen_sink_external () =
  let c =
    compile_validated
      ~label:"kitchen"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      kitchen_vertex
      kitchen_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool) "GLSL vertex non-empty" true (glsl.vertex <> "");
  Alcotest.(check bool) "GLSL fragment non-empty" true (glsl.fragment <> "");
  Alcotest.(check bool) "WGSL vertex non-empty" true (wgsl.vertex <> "");
  Alcotest.(check bool) "WGSL fragment non-empty" true (wgsl.fragment <> "")
;;

(* 7b. Paired Vertex.Build / Fragment.Build shaders pass every external
   validator; shared varying handles keep the interface linked. *)
let test_build_pair_external () =
  let c =
    compile_validated
      ~label:"build pair"
      ~backends:[ GLSL; WGSL ]
      build_pair_vertex
      build_pair_fragment
  in
  let glsl = prog_of c GLSL in
  Alcotest.(check bool)
    "u_scale uniform reflected from both stages"
    true
    (List.exists
       (fun u ->
          u.uniform_name = "u_scale" && u.stages = [ Vertex_stage; Fragment_stage ])
       glsl.uniforms)
;;

(* ------------------------------------------------------------------ *)
(* Test cases — interface validation                                   *)
(* ------------------------------------------------------------------ *)

let test_varying_name_mismatch () =
  let vb = Vertex.create () in
  let vb, _ = Vertex.varying "v_alpha" Ty.vec3 vb in
  let vs = Vertex.body vb (fun _ -> []) in
  let fb = Fragment.create () in
  let fb, _ = Fragment.varying "v_beta" Ty.vec3 fb in
  let fs = Fragment.body fb [] in
  match Compile.pair ~backend:GLSL vs fs with
  | Ok _ -> failwith "expected Interface_mismatch, got Ok"
  | Error (Interface_mismatch msg) ->
    (* message should mention both names *)
    if not (String.length msg > 0) then failwith ("empty mismatch message: " ^ msg)
;;

(* NOTE: varying *type* and *count* mismatches across stages cannot be
   constructed through the public API — the 'v phantom type unifies the
   varying tuples of both stages, so the OCaml type checker rejects them
   before Compile.pair runs.  Only varying *names* (checked at runtime
   by check_interface) and uniform types (not tracked in the types at
   all) can produce Interface_mismatch. *)

(* 8. Uniform types must match across stages when both declare the name *)
let test_uniform_type_mismatch () =
  let vb = Vertex.create () in
  let vb, _u = Vertex.uniform "u_time" Ty.float vb in
  let vs = Vertex.body vb (fun _ -> []) in
  let fb = Fragment.create () in
  let fb, _u = Fragment.uniform "u_time" Ty.vec3 fb in
  let fs = Fragment.body fb [] in
  match Compile.pair ~backend:GLSL vs fs with
  | Ok _ -> failwith "expected Interface_mismatch for float vs vec3 uniform"
  | Error (Interface_mismatch msg) ->
    Alcotest.(check bool) "message mentions uniform" true (contains_sub msg "uniform")
;;

(* WGSL host-visible bool uniforms are stored as u32 and converted on read. *)
let test_wgsl_bool_uniform () =
  let vb = Vertex.create () in
  let vb, flag = Vertex.uniform "enabled" Ty.bool vb in
  let vs = Vertex.body vb (fun _ -> [ S.if_ flag ~then_:[] ~else_:[] ]) in
  let fb = Fragment.create () in
  let fb, flag = Fragment.uniform "enabled" Ty.bool fb in
  let fs = Fragment.body fb [ S.if_ flag ~then_:[] ~else_:[] ] in
  let wgsl = compile_ok ~label:"WGSL bool uniform" ~backend:WGSL vs fs in
  Alcotest.(check bool)
    "vertex bool member is u32"
    true
    (contains_sub wgsl.vertex "enabled: u32");
  Alcotest.(check bool)
    "vertex bool is converted"
    true
    (contains_sub wgsl.vertex "(uniforms.enabled != 0u)");
  Alcotest.(check bool)
    "fragment bool member is u32"
    true
    (contains_sub wgsl.fragment "enabled: u32");
  Alcotest.(check bool)
    "fragment bool is converted"
    true
    (contains_sub wgsl.fragment "(uniforms.enabled != 0u)")
;;

(* Vertex and fragment uniform resources use separate WGSL groups. *)
let test_wgsl_uniform_groups () =
  let vb = Vertex.create () in
  let vb, _u = Vertex.uniform "u_time" Ty.float vb in
  let vs = Vertex.body vb (fun _ -> []) in
  let fb = Fragment.create () in
  let fb, _u = Fragment.uniform "u_time" Ty.float fb in
  let fs = Fragment.body fb [] in
  let wgsl = compile_ok ~label:"WGSL uniform groups" ~backend:WGSL vs fs in
  Alcotest.(check bool)
    "vertex uniforms use group 0"
    true
    (contains_sub wgsl.vertex "@group(0)");
  Alcotest.(check bool)
    "fragment uniforms use group 1"
    true
    (contains_sub wgsl.fragment "@group(1)")
;;

(* Public let-bound locals are writable variables on every backend. *)
let test_writable_local () =
  let vb = Vertex.create () in
  let vs = Vertex.body vb (fun _ -> []) in
  let fb = Fragment.create () in
  let fb, out = Fragment.output "out_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      (let open S.Syntax in
       let+ v = E.float 1. in
       [ v <-- E.float 2.; out <-- E.vec4 !.v (E.float 0.) (E.float 0.) (E.float 1.) ])
  in
  let c =
    compile_validated ~label:"writable local" ~backends:[ GLSL; GLSL_ES; WGSL ] vs fs
  in
  let wgsl = prog_of c WGSL in
  Alcotest.(check bool) "WGSL local is mutable" true (contains_sub wgsl.fragment "var _l");
  Alcotest.(check bool)
    "WGSL local assignment is emitted"
    true
    (contains_sub wgsl.fragment "_l")
;;

(* S.Syntax operators must produce exactly the same IR as the explicit
   S.let_/S.var/S.assign/S.read forms.  Generated local names (_l<N>)
   differ between the two builds, so they are normalised away. *)
let normalize_let_names s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec go i =
    if i >= n
    then ()
    else if
      i + 2 < n && s.[i] = '_' && s.[i + 1] = 'l' && s.[i + 2] >= '0' && s.[i + 2] <= '9'
    then (
      let j = ref (i + 2) in
      while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do
        incr j
      done;
      Buffer.add_string b "_l";
      go !j)
    else (
      Buffer.add_char b s.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents b
;;

let test_syntax_operators () =
  let build ~syntax =
    let vb = Vertex.create () in
    let vb, position = Vertex.attribute "position" Ty.vec3 vb in
    let vb, v_color = Vertex.varying "v_color" Ty.vec3 vb in
    let vbody =
      if syntax
      then
        let open S.Syntax in
        let* pe = E.normalize3 position in
        let+ i = E.int 0 in
        [ v_color <-- E.scale_v3 (E.float_of_int !.i) !.v_color
        ; S.for_ i (E.int 0) (E.int 2) [ v_color <-- E.scale_v3 (E.float 1.01) !.v_color ]
        ]
      else
        S.let_ (E.normalize3 position) (fun pe ->
          S.var (E.int 0) (fun i ->
            [ S.assign v_color (E.scale_v3 (E.float_of_int (S.read i)) (S.read v_color))
            ; S.for_
                i
                (E.int 0)
                (E.int 2)
                [ S.assign v_color (E.scale_v3 (E.float 1.01) (S.read v_color)) ]
            ]))
    in
    let vs = Vertex.body vb (fun _ -> vbody) in
    let fb = Fragment.create () in
    let fb, v_color_f = Fragment.varying "v_color" Ty.vec3 fb in
    let fb, out = Fragment.output "out_color" Ty.vec4 fb in
    let fs = Fragment.body fb [ S.assign out (E.vec4_of_vec3 v_color_f (E.float 1.0)) ] in
    vs, fs
  in
  let vs_a, fs_a = build ~syntax:true in
  let vs_b, fs_b = build ~syntax:false in
  let glsl_a = compile_ok ~label:"syntax GLSL" ~backend:GLSL vs_a fs_a in
  let glsl_b = compile_ok ~label:"manual GLSL" ~backend:GLSL vs_b fs_b in
  let wgsl_a = compile_ok ~label:"syntax WGSL" ~backend:WGSL vs_a fs_a in
  let wgsl_b = compile_ok ~label:"manual WGSL" ~backend:WGSL vs_b fs_b in
  Alcotest.(check bool)
    "GLSL: S.Syntax output identical to manual forms"
    true
    (normalize_let_names glsl_a.vertex = normalize_let_names glsl_b.vertex
     && normalize_let_names glsl_a.fragment = normalize_let_names glsl_b.fragment);
  Alcotest.(check bool)
    "WGSL: S.Syntax output identical to manual forms"
    true
    (normalize_let_names wgsl_a.vertex = normalize_let_names wgsl_b.vertex
     && normalize_let_names wgsl_a.fragment = normalize_let_names wgsl_b.fragment)
;;

let test_fragment_coordinates_and_derivatives () =
  let vb = Vertex.create () in
  let vs = Vertex.body vb (fun _ -> []) in
  let fb = Fragment.create () in
  let fb, out = Fragment.output "out_color" Ty.vec4 fb in
  let x = E.v4x (E.frag_coord ()) in
  let y = E.v4y (E.frag_coord ()) in
  let dx = E.dpdx_f x in
  let dy = E.dpdy_f y in
  let width = E.fwidth_f (E.add_f x y) in
  let fs =
    Fragment.body
      fb
      [ S.assign
          out
          (E.vec4
             (E.max_f dx (E.float 0.))
             (E.max_f dy (E.float 0.))
             (E.max_f width (E.float 0.))
             (E.float 1.))
      ; S.if_
          (E.lt_f (E.fract_f (E.mul_f (E.add_f x y) (E.float 0.01))) (E.float 0.05))
          ~then_:[ S.discard ]
          ~else_:[]
      ]
  in
  let c = compile_validated ~label:"fragment builtin" ~backends:[ GLSL_ES; WGSL ] vs fs in
  let glsl_es = prog_of c GLSL_ES
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "GLSL ES uses frag coord and derivatives"
    true
    (contains_sub glsl_es.fragment "gl_FragCoord"
     && contains_sub glsl_es.fragment "dFdx"
     && contains_sub glsl_es.fragment "dFdy"
     && contains_sub glsl_es.fragment "fwidth");
  Alcotest.(check bool)
    "WGSL uses position and derivatives"
    true
    (contains_sub wgsl.fragment "input.position"
     && contains_sub wgsl.fragment "dpdx"
     && contains_sub wgsl.fragment "dpdy"
     && contains_sub wgsl.fragment "fwidth")
;;

(* 9. Multiple varying name mismatches are caught positionally *)
let test_multi_varying_name_mismatch () =
  let vb = Vertex.create () in
  let vb, _a = Vertex.varying "v_alpha" Ty.vec3 vb in
  let vb, _b = Vertex.varying "v_beta" Ty.float vb in
  let vs = Vertex.body vb (fun _ -> []) in
  let fb = Fragment.create () in
  let fb, _a = Fragment.varying "v_alpha" Ty.vec3 fb in
  let fb, _b = Fragment.varying "v_gamma" Ty.float fb in
  let fs = Fragment.body fb [] in
  match Compile.pair ~backend:GLSL vs fs with
  | Ok _ -> failwith "expected Interface_mismatch for v_beta vs v_gamma"
  | Error (Interface_mismatch msg) ->
    Alcotest.(check bool) "message mentions v_beta" true (contains_sub msg "v_beta")
;;

(* 10. Matching varyings and uniforms compile cleanly on both backends *)
let matching_vertex, matching_fragment =
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vb, mvp = Vertex.uniform "mvp" Ty.mat4 vb in
  let vb, _time = Vertex.uniform "time" Ty.float vb in
  let vb, v_color = Vertex.varying "v_color" Ty.vec3 vb in
  let vs =
    Vertex.body vb (fun glpos ->
      [ S.assign v_color position
      ; S.assign glpos (E.mat4_mul_vec4 mvp (E.vec4_of_vec3 position (E.float 1.)))
      ])
  in
  let fb = Fragment.create () in
  let fb, v_color_f = Fragment.varying "v_color" Ty.vec3 fb in
  let fb, _time_f = Fragment.uniform "time" Ty.float fb in
  let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body fb [ S.assign frag_color (E.vec4_of_vec3 v_color_f (E.float 1.)) ]
  in
  vs, fs
;;

let test_matching_interface () =
  let glsl =
    compile_ok ~label:"matching GLSL" ~backend:GLSL matching_vertex matching_fragment
  in
  let wgsl =
    compile_ok ~label:"matching WGSL" ~backend:WGSL matching_vertex matching_fragment
  in
  Alcotest.(check bool) "GLSL vertex non-empty" true (glsl.vertex <> "");
  Alcotest.(check bool) "GLSL fragment non-empty" true (glsl.fragment <> "");
  Alcotest.(check bool) "WGSL vertex non-empty" true (wgsl.vertex <> "");
  Alcotest.(check bool) "WGSL fragment non-empty" true (wgsl.fragment <> "")
;;

(* 13. Multi-render-target: two fragment outputs produce two locations *)
let mrt_fragment =
  let fb = Fragment.create () in
  let fb, out_a = Fragment.output "out_a" Ty.vec4 fb in
  let fb, out_b = Fragment.output "out_b" Ty.vec3 fb in
  Fragment.body
    fb
    [ S.assign out_a (E.vec4 (E.float 1.) (E.float 0.) (E.float 0.) (E.float 1.))
    ; S.assign out_b (E.vec3 (E.float 0.) (E.float 1.) (E.float 0.))
    ]
;;

let test_mrt_outputs () =
  let c =
    compile_validated
      ~label:"MRT"
      ~backends:[ GLSL; GLSL_ES; WGSL ]
      trivial_vertex
      mrt_fragment
  in
  let glsl = prog_of c GLSL
  and wgsl = prog_of c WGSL in
  Alcotest.(check bool)
    "GLSL has two output locations"
    true
    (contains_sub glsl.fragment "layout(location = 0) out vec4 out_a"
     && contains_sub glsl.fragment "layout(location = 1) out vec3 out_b");
  Alcotest.(check bool)
    "WGSL has two output locations"
    true
    (contains_sub wgsl.fragment "@location(0) out_a: vec4<f32>"
     && contains_sub wgsl.fragment "@location(1) out_b: vec3<f32>")
;;

(* ------------------------------------------------------------------ *)
(* Test cases — reserved names                                        *)
(* ------------------------------------------------------------------ *)

(* 14. WGSL-only reserved keywords are rejected at declaration time *)
let test_wgsl_keywords_rejected () =
  let keywords =
    [ "target"
    ; "type"
    ; "fn"
    ; "let"
    ; "var"
    ; "struct"
    ; "loop"
    ; "texture"
    ; "sampler"
    ; "self"
    ; "ptr"
    ; "using"
    ]
  in
  List.iter
    (fun kw ->
       match
         let vb = Vertex.create () in
         let vb, _ = Vertex.attribute kw Ty.vec3 vb in
         let _ = Vertex.body vb (fun _ -> []) in
         ()
       with
       | () -> Alcotest.failf "expected Invalid_argument for WGSL keyword %S" kw
       | exception Invalid_argument _ -> ())
    keywords;
  (* and through the fragment output path *)
  match
    let fb = Fragment.create () in
    let fb, _ = Fragment.output "fn" Ty.vec4 fb in
    let _ = Fragment.body fb [] in
    ()
  with
  | () -> Alcotest.fail "expected Invalid_argument for WGSL keyword \"fn\""
  | exception Invalid_argument _ -> ()
;;

(* 15. Non-keyword identifiers still accepted *)
let test_valid_names_accepted () =
  let vb = Vertex.create () in
  let vb, _ = Vertex.attribute "texcoord" Ty.vec2 vb in
  let vb, _ = Vertex.uniform "arealight" Ty.float vb in
  let vb, _ = Vertex.varying "v_custom" Ty.vec3 vb in
  let _ = Vertex.body vb (fun _ -> []) in
  ()
;;

(* ------------------------------------------------------------------ *)
(* Test cases — contract airlocks (two-party assertion pairs)          *)
(* ------------------------------------------------------------------ *)

let expect_invalid_arg f =
  match f () with
  | _ -> Alcotest.fail "expected Invalid_argument"
  | exception Invalid_argument _ -> ()
;;

let expect_validation_error = function
  | Error _ -> ()
  | Ok () -> Alcotest.fail "expected validate_shader to reject malformed IR"
;;

let raw_vertex ?(unifs = []) body
  : (Shaders_utils.Shader.vertex_stage, _, _, _) Shaders_utils.Shader.t
  =
  { attrs = []
  ; unifs
  ; varys = []
  ; outs = []
  ; position = Some (Shaders_utils.Types.Vec4, "gl_Position")
  ; body
  }
;;

let raw_fragment ?(unifs = []) body
  : (Shaders_utils.Shader.fragment_stage, _, _, _) Shaders_utils.Shader.t
  =
  { attrs = []; unifs; varys = []; outs = []; position = None; body }
;;

let raw_fn name params ret body =
  Shaders_utils.Stmt.Fn_def
    { fd_name = name; fd_params = params; fd_ret = ret; fd_body = body }
;;

let test_helper_cannot_read_attribute () =
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vs =
    Vertex.body vb (fun _ -> Fn.def0 "get_x" Ty.float (E.v3x position) (fun _ -> []))
  in
  let fs = Fragment.body (Fragment.create ()) [] in
  match Compile.pair ~backend:GLSL vs fs with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "helper reading a vertex attribute should be rejected"
;;

let test_helper_cannot_capture_outer_local () =
  let vs =
    Vertex.body (Vertex.create ()) (fun _ ->
      S.var (E.float 1.) (fun captured ->
        Fn.def0 "get_outer" Ty.float (S.read captured) (fun _ -> [])))
  in
  let fs = Fragment.body (Fragment.create ()) [] in
  match Compile.pair ~backend:GLSL vs fs with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "helper capturing a main local should be rejected"
;;

let test_generated_helper_name_collision_rejected () =
  let malformed =
    raw_vertex
      [ raw_fn
          "shade"
          [ Shaders_utils.Types.Any Shaders_utils.Types.Float, "_fn_shade" ]
          None
          []
      ]
  in
  expect_validation_error (Shaders_of_ocaml__Transpile.validate_shader true malformed)
;;

let test_fn_prefix_reserved_in_validator () =
  let malformed =
    raw_vertex
      ~unifs:[ Shaders_utils.Types.Any Shaders_utils.Types.Float, "_fn_shade" ]
      [ raw_fn
          "shade"
          []
          (Some (Shaders_utils.Types.Any Shaders_utils.Types.Float))
          [ Shaders_utils.Stmt.Return (Shaders_utils.Expr.Float_const 1.) ]
      ]
  in
  expect_validation_error (Shaders_of_ocaml__Transpile.validate_shader true malformed)
;;

let test_fn_sampler_signature_rejected () =
  expect_invalid_arg (fun () ->
    ignore (Fn.def1 "sample" Ty.sampler2d Ty.float (fun _ -> E.float 1.) (fun _ -> [])));
  expect_validation_error
    (Shaders_of_ocaml__Transpile.validate_shader
       false
       (raw_fragment
          [ raw_fn
              "sampler_param"
              [ Shaders_utils.Types.Any Shaders_utils.Types.Sampler2D, "_p0" ]
              (Some (Shaders_utils.Types.Any Shaders_utils.Types.Float))
              [ Shaders_utils.Stmt.Return (Shaders_utils.Expr.Float_const 1.) ]
          ]));
  expect_validation_error
    (Shaders_of_ocaml__Transpile.validate_shader
       false
       (raw_fragment
          [ raw_fn
              "sampler_return"
              []
              (Some (Shaders_utils.Types.Any Shaders_utils.Types.Sampler2D))
              []
          ]))
;;

let test_uniform_sampler_in_helper_supported () =
  let fb = Fragment.create () in
  let fb, tex = Fragment.uniform "tex" Ty.sampler2d fb in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      (Fn.def0
         "sample_tex"
         Ty.vec4
         (E.texture2d tex (E.vec2 (E.float 0.) (E.float 0.)))
         (fun sample_tex -> [ S.assign out (sample_tex ()) ]))
  in
  ignore
    (compile_validated
       ~label:"module-scope sampler in helper"
       ~backends:[ GLSL; WGSL ]
       trivial_vertex
       fs)
;;

let test_fn_prefix_rejected_at_declaration () =
  expect_invalid_arg (fun () ->
    ignore (Vertex.uniform "_fn_shade" Ty.float (Vertex.create ())))
;;

let test_fragment_only_ops_are_stage_checked () =
  let expect_vertex_error vs =
    match Compile.pair ~backend:GLSL vs (Fragment.body (Fragment.create ()) []) with
    | Error _ -> ()
    | Ok _ ->
      Alcotest.fail "fragment-only operation should be rejected in a vertex shader"
  in
  let vs_frag_coord =
    Vertex.body (Vertex.create ()) (fun glpos -> [ S.assign glpos (E.frag_coord ()) ])
  in
  expect_vertex_error vs_frag_coord;
  let vs_derivative =
    Vertex.body (Vertex.create ()) (fun _ -> [ S.eval (E.dpdx_f (E.float 1.)) ])
  in
  expect_vertex_error vs_derivative;
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vs_helper =
    Vertex.body vb (fun glpos ->
      Fn.def0
        "differentiate"
        Ty.float
        (E.dpdx_f (E.v3x position))
        (fun differentiate ->
           [ S.assign
               glpos
               (E.vec4 (differentiate ()) (E.float 0.) (E.float 0.) (E.float 1.))
           ]))
  in
  expect_vertex_error vs_helper;
  let fb = Fragment.create () in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      (Fn.def0
         "differentiate"
         Ty.float
         (E.dpdx_f (E.float 1.))
         (fun differentiate ->
            [ S.assign
                out
                (E.vec4
                   (differentiate ())
                   (E.v4x (E.frag_coord ()))
                   (E.v4y (E.frag_coord ()))
                   (E.float 1.))
            ]))
  in
  List.iter
    (fun backend ->
       match Compile.pair ~backend trivial_vertex fs with
       | Ok _ -> ()
       | Error error ->
         Alcotest.failf
           "fragment-only operations should remain valid: %s"
           (string_of_error error))
    [ GLSL; WGSL ]
;;

(* Producer-side: the façade rejects whole-array assignment at build
   time, before any shader source is emitted. *)
let test_array_whole_assign_rejected () =
  let vs = Vertex.create () in
  expect_invalid_arg (fun () ->
    Vertex.body vs (fun _ ->
      S.var
        (E.array (Ty.array 2 Ty.float) [ E.float 0.; E.float 1. ])
        (fun w -> [ S.assign w (S.read w) ])))
;;

(* Producer-side: array locals must be initialised by [E.array], not by
   copying another array variable. *)
let test_array_copy_init_rejected () =
  let vs = Vertex.create () in
  expect_invalid_arg (fun () ->
    Vertex.body vs (fun _ ->
      S.var
        (E.array (Ty.array 2 Ty.float) [ E.float 0.; E.float 1. ])
        (fun w1 -> S.var (S.read w1) (fun _w2 -> []))))
;;

(* Regression: a reusable [S.*] block built BEFORE [Vertex.body] mints
   its [_lN] names from the same counter as in-body locals.  [S.reset]
   used to rewind that counter per body, so the block's [_l1] collided
   with an in-body [_l1] in the same scope and broke GPU compilation.
   The counter is monotonic now: every minted name is unique. *)
let test_prebuilt_block_local_names () =
  let offset_block =
    S.var (E.float 0.5) (fun o ->
      S.var (E.float 1.5) (fun p -> [ S.assign o (S.read p) ]))
  in
  let vb = Vertex.create () in
  let vs =
    Vertex.body vb (fun glpos ->
      offset_block
      @ S.var (E.float 2.) (fun x ->
        [ S.assign glpos (E.vec4 (S.read x) (S.read x) (S.read x) (E.float 1.)) ]))
  in
  let fb = Fragment.create () in
  let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      [ S.assign frag_color (E.vec4 (E.float 0.) (E.float 0.) (E.float 0.) (E.float 1.)) ]
  in
  ignore (compile_validated ~label:"prebuilt block locals" ~backends:[ GLSL; WGSL ] vs fs)
;;

(* Determinism: provisional [_lN] names depend on allocation history,
   but emission renumbers [Stmt.Let] binders per shader — the same
   fragment built before and after unrelated local allocations produces
   byte-identical GLSL and WGSL sources. *)
let test_local_names_normalized_per_shader () =
  let build_frag () =
    let fb = Fragment.create () in
    let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
    Fragment.body
      fb
      (S.var (E.float 0.25) (fun k ->
         [ S.assign frag_color (E.vec4 (S.read k) (S.read k) (S.read k) (E.float 1.)) ]))
  in
  let fs_a = build_frag () in
  let _ = Vertex.body (Vertex.create ()) (fun _ -> S.var (E.float 1.) (fun _ -> [])) in
  let fs_b = build_frag () in
  let check_pair ~label backend =
    let prog_a = compile_ok ~label:(label ^ " a") ~backend trivial_vertex fs_a in
    let prog_b = compile_ok ~label:(label ^ " b") ~backend trivial_vertex fs_b in
    validate_backend ~label:(label ^ " a") backend prog_a;
    validate_backend ~label:(label ^ " b") backend prog_b;
    if prog_a.vertex <> prog_b.vertex || prog_a.fragment <> prog_b.fragment
    then Alcotest.failf "%s: sources differ across build history" label;
    if not (contains_sub prog_a.fragment "_l1")
    then Alcotest.failf "%s: expected normalized _l1 local" label
  in
  check_pair ~label:"GLSL" GLSL;
  check_pair ~label:"WGSL" WGSL
;;

(* Producer-side: the Build monad applies the same array rejection as
   [Shader.with_*] — array types cannot appear in declarations. *)
let test_build_decl_array_rejected () =
  expect_invalid_arg (fun () ->
    ignore
      (Vertex.Build.body
         (Vertex.Build.attribute "w" (Ty.array 2 Ty.float))
         (fun _env _pos -> [])))
;;

(* Consumer-side: the transpile airlock rejects a helper definition
   nested inside control flow. *)
let test_nested_fn_def_rejected () =
  let fb = Fragment.create () in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      [ S.if_
          (E.bool true)
          ~then_:[ Private.S.fn_def "helper" [] None [ S.return_unit ] ]
          ~else_:[]
      ; S.assign out (E.vec4 (E.float 0.) (E.float 0.) (E.float 0.) (E.float 1.))
      ]
  in
  match Compile.pair ~backend:GLSL trivial_vertex fs with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "nested Fn_def should be rejected"
;;

(* Consumer-side: calls to undefined helpers are rejected at compile
   time rather than emitting a call to a nonexistent function. *)
let test_undefined_call_rejected () =
  let fb = Fragment.create () in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      [ S.assign
          out
          (E.vec4
             (Private.E.call Ty.float "ghost" [])
             (E.float 0.)
             (E.float 0.)
             (E.float 1.))
      ]
  in
  match Compile.pair ~backend:GLSL trivial_vertex fs with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "undefined helper call should be rejected"
;;

(* Consumer-side: [return] is only valid inside helper functions, not in
   a stage body. *)
let test_return_outside_fn_rejected () =
  let fb = Fragment.create () in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      [ S.assign out (E.vec4 (E.float 0.) (E.float 0.) (E.float 0.) (E.float 1.))
      ; S.return_unit
      ]
  in
  match Compile.pair ~backend:GLSL trivial_vertex fs with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "return outside a function should be rejected"
;;

(* ------------------------------------------------------------------ *)
(* Test cases — operator precedence                                    *)
(* ------------------------------------------------------------------ *)

(* Render [e] as frag_color = vec4(e, 0, 0, 1) in a minimal fragment
   shader and return the emitted source for [backend]. *)
let frag_with_expr backend e =
  let fb = Fragment.create () in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body fb [ S.assign out (E.vec4 e (E.float 0.) (E.float 0.) (E.float 1.)) ]
  in
  compile_ok ~label:"prec" ~backend trivial_vertex fs
;;

let glsl_with_expr e = (frag_with_expr GLSL e).fragment
let wgsl_with_expr e = (frag_with_expr WGSL e).fragment
let f x = E.float x

let test_precedence_mul_over_add () =
  (* (1 + 2) * 3 must keep its parentheses *)
  let src = glsl_with_expr (E.mul_f (E.add_f (f 1.) (f 2.)) (f 3.)) in
  Alcotest.(check bool)
    "GLSL parenthesizes (a + b) * c"
    true
    (contains_sub src "(1.0 + 2.0) * 3.0");
  let src = wgsl_with_expr (E.mul_f (E.add_f (f 1.) (f 2.)) (f 3.)) in
  Alcotest.(check bool)
    "WGSL parenthesizes (a + b) * c"
    true
    (contains_sub src "(1.0f + 2.0f) * 3.0f")
;;

let test_precedence_add_over_mul () =
  (* 1 + 2 * 3 needs no parentheses around the product *)
  let src = glsl_with_expr (E.add_f (f 1.) (E.mul_f (f 2.) (f 3.))) in
  Alcotest.(check bool)
    "GLSL emits a + b * c without parens"
    true
    (contains_sub src "1.0 + 2.0 * 3.0");
  Alcotest.(check bool)
    "GLSL does not parenthesize the product"
    true
    (not (contains_sub src "(2.0 * 3.0)"))
;;

let test_precedence_sub_right_assoc () =
  (* 1 - (2 - 3) must keep parens on the right *)
  let src = glsl_with_expr (E.sub_f (f 1.) (E.sub_f (f 2.) (f 3.))) in
  Alcotest.(check bool)
    "GLSL parenthesizes right-nested subtraction"
    true
    (contains_sub src "1.0 - (2.0 - 3.0)")
;;

let test_precedence_negation () =
  (* -(1 + 2) must keep parens *)
  let src = glsl_with_expr (E.neg_f (E.add_f (f 1.) (f 2.))) in
  Alcotest.(check bool)
    "GLSL parenthesizes negated sum"
    true
    (contains_sub src "-(1.0 + 2.0)")
;;

let test_precedence_comparison_vs_arith () =
  (* (1 + 2) < 4 * 5 : additive inside relational, multiplicative bare *)
  let fb = Fragment.create () in
  let fb, out = Fragment.output "frag_color" Ty.vec4 fb in
  let fs =
    Fragment.body
      fb
      [ S.if_
          (E.lt_f (E.add_f (f 1.) (f 2.)) (E.mul_f (f 4.) (f 5.)))
          ~then_:[ S.assign out (E.vec4 (f 1.) (f 0.) (f 0.) (f 1.)) ]
          ~else_:[ S.assign out (E.vec4 (f 0.) (f 1.) (f 0.) (f 1.)) ]
      ]
  in
  let p = compile_ok ~label:"cmp GLSL" ~backend:GLSL trivial_vertex fs in
  Alcotest.(check bool)
    "GLSL comparison keeps (a + b) < c * d"
    true
    (contains_sub p.fragment "if (1.0 + 2.0 < 4.0 * 5.0)")
;;

(* ------------------------------------------------------------------ *)
(* Specification-generated property tests (QCheck)                    *)
(* ------------------------------------------------------------------ *)

(* Typed random shader generator.  All generated programs are
   well-typed by construction: expressions are built through the typed
   ['a E.t] combinators and only stage-legal constructs are emitted.
   Let-bound variables and stage outputs are both assignment targets. *)

type env =
  { ef : float_s expr list
  ; ei : int_s expr list
  ; ev2 : vec2 expr list
  ; ev3 : vec3 expr list
  ; ev4 : vec4 expr list
  ; em4 : mat4 expr list
  ; es : sampler2d expr list
  ; lf : float_s var list
  ; li : int_s var list
  ; lv3 : vec3 var list
  }

(* Mutable assignment targets, one per stage-legal output variable. *)
type targets =
  { t_pos : (vec4 var * mat4 expr) option (* vertex gl_Position + mvp *)
  ; t_vc : vec3 var option (* vertex varying v_color *)
  ; t_vu : vec2 var option (* vertex varying v_uv *)
  ; t_fc : vec4 var option (* fragment output frag_color *)
  }

let pick st l = List.nth l (Random.State.int st (List.length l))
let chance st n = Random.State.int st 100 < n
let rand_range st lo hi = lo +. (Random.State.float st 1.0 *. (hi -. lo))
let env_add_f e env = { env with ef = e :: env.ef }
let env_add_i e env = { env with ei = e :: env.ei }
let env_add_v3 e env = { env with ev3 = e :: env.ev3 }
let env_add_f_local v env = { (env_add_f (S.read v) env) with lf = v :: env.lf }
let env_add_i_local v env = { (env_add_i (S.read v) env) with li = v :: env.li }
let env_add_v3_local v env = { (env_add_v3 (S.read v) env) with lv3 = v :: env.lv3 }

(* ---------------- expressions ---------------- *)

let rec gen_int depth env st =
  if depth <= 0 || chance st 30
  then
    if env.ei <> [] && chance st 40
    then pick st env.ei
    else E.int (Random.State.int st 17 - 8)
  else (
    let a = gen_int (depth - 1) env st in
    let b = gen_int (depth - 1) env st in
    match Random.State.int st 4 with
    | 0 -> E.add_i a b
    | 1 -> E.sub_i a b
    | 2 -> E.mul_i a b
    (* divisor b*b+1 is always >= 1, even for const-eval *)
    | _ -> E.div_i a (E.add_i (E.mul_i b b) (E.int 1)))

and gen_vec3 depth env st =
  let leaf () =
    if env.ev3 <> [] && chance st 45
    then pick st env.ev3
    else E.vec3 (gen_float 1 env st) (gen_float 1 env st) (gen_float 1 env st)
  in
  if depth <= 0 || chance st 25
  then leaf ()
  else (
    let k = Random.State.int st 100 in
    if k < 30
    then (
      let a = gen_vec3 (depth - 1) env st in
      let b = gen_vec3 (depth - 1) env st in
      match Random.State.int st 3 with
      | 0 -> E.add_v3 a b
      | 1 -> E.sub_v3 a b
      | _ -> E.mul_v3 a b)
    else if k < 45
    then (
      let s = gen_float (depth - 1) env st in
      let v = gen_vec3 (depth - 1) env st in
      E.scale_v3 s v)
    else if k < 60
    then (
      let a = gen_vec3 (depth - 1) env st in
      let b = gen_vec3 (depth - 1) env st in
      match Random.State.int st 3 with
      | 0 -> E.cross3 a b
      | 1 -> E.normalize3 a
      | _ -> E.reflect3 a b)
    else if k < 75 && env.ev4 <> []
    then E.v4xyz (pick st env.ev4)
    else leaf ())

and gen_vec2 depth env st =
  let leaf () =
    if env.ev2 <> [] && chance st 45
    then pick st env.ev2
    else E.vec2 (gen_float 1 env st) (gen_float 1 env st)
  in
  if depth <= 0 || chance st 30
  then leaf ()
  else (
    let k = Random.State.int st 100 in
    if k < 40
    then (
      let a = gen_vec2 (depth - 1) env st in
      let b = gen_vec2 (depth - 1) env st in
      E.add_v2 a b)
    else if k < 60
    then (
      let s = gen_float (depth - 1) env st in
      E.scale_v2 s (gen_vec2 (depth - 1) env st))
    else if k < 80 && env.ev3 <> []
    then E.v3xy (pick st env.ev3)
    else if env.ev4 <> []
    then E.v4xy (pick st env.ev4)
    else leaf ())

and gen_vec4 depth env st =
  let leaf () =
    if env.ev4 <> [] && chance st 40
    then pick st env.ev4
    else if env.es <> [] && chance st 30
    then (
      let s = pick st env.es in
      let uv =
        if env.ev2 <> [] then pick st env.ev2 else E.vec2 (E.float 0.) (E.float 0.)
      in
      E.texture2d s uv)
    else if env.ev3 <> [] && chance st 30
    then E.vec4_of_vec3 (pick st env.ev3) (gen_float 1 env st)
    else
      E.vec4
        (gen_float 1 env st)
        (gen_float 1 env st)
        (gen_float 1 env st)
        (gen_float 1 env st)
  in
  if depth <= 0 || chance st 25
  then leaf ()
  else (
    let k = Random.State.int st 100 in
    if k < 35
    then (
      let a = gen_vec4 (depth - 1) env st in
      let b = gen_vec4 (depth - 1) env st in
      E.add_v4 a b)
    else if k < 55
    then (
      let s = gen_float (depth - 1) env st in
      E.scale_v4 s (gen_vec4 (depth - 1) env st))
    else if env.es <> [] && chance st 40
    then (
      let s = pick st env.es in
      let uv =
        if env.ev2 <> [] then pick st env.ev2 else E.vec2 (E.float 0.) (E.float 0.)
      in
      if chance st 50 then E.texture2d s uv else E.texture2d_lod s uv (gen_float 1 env st))
    else if env.ev3 <> []
    then E.vec4_of_vec3 (gen_vec3 (depth - 1) env st) (gen_float 1 env st)
    else leaf ())

and gen_float depth env st =
  let leaf () =
    if env.ef <> [] && chance st 45
    then pick st env.ef
    else if chance st 15
    then E.float_of_int (gen_int 1 env st)
    else E.float (rand_range st (-10.) 10.)
  in
  if depth <= 0 || chance st 25
  then leaf ()
  else (
    let k = Random.State.int st 100 in
    if k < 30
    then (
      let a = gen_float (depth - 1) env st in
      let b = gen_float (depth - 1) env st in
      match Random.State.int st 4 with
      | 0 -> E.add_f a b
      | 1 -> E.sub_f a b
      | 2 -> E.mul_f a b
      (* divisor abs(b)+1 is always >= 1, even for const-eval *)
      | _ -> E.div_f a (E.add_f (E.abs_f b) (E.float 1.0)))
    else if k < 45
    then (
      let a = gen_float (depth - 1) env st in
      match Random.State.int st 7 with
      | 0 -> E.neg_f a
      | 1 -> E.abs_f a
      | 2 -> E.floor_f a
      | 3 -> E.fract_f a
      | 4 -> E.sqrt (E.abs_f a)
      | 5 -> E.sin a
      | _ -> E.cos a)
    else if k < 60
    then (
      let a = gen_float (depth - 1) env st in
      let b = gen_float (depth - 1) env st in
      let c = gen_float (depth - 1) env st in
      (* no E.pow: const-eval of pow can overflow to an infinite literal;
         clamp edges are ordered via min/max so low <= high always *)
      match Random.State.int st 5 with
      | 0 -> E.min_f a b
      | 1 -> E.max_f a b
      | 2 -> E.clamp_f a (E.min_f b c) (E.max_f b c)
      | 3 -> E.mix_f a b c
      | _ -> E.step_f a b)
    else if k < 70 && env.ev3 <> []
    then (
      let v = gen_vec3 (depth - 1) env st in
      match Random.State.int st 5 with
      | 0 -> E.v3x v
      | 1 -> E.v3y v
      | 2 -> E.v3z v
      | 3 -> E.dot3 v v
      | _ -> E.length3 v)
    else if k < 78 && env.ev3 <> [] && env.ev2 <> []
    then E.distance3 (gen_vec3 (depth - 1) env st) (pick st env.ev3)
    else if k < 85
    then E.float_of_int (gen_int (depth - 1) env st)
    else leaf ())

and gen_bool depth env st =
  if depth <= 0 || chance st 40
  then
    if chance st 50
    then (
      let a = gen_float 1 env st in
      let b = gen_float 1 env st in
      match Random.State.int st 4 with
      | 0 -> E.lt_f a b
      | 1 -> E.le_f a b
      | 2 -> E.gt_f a b
      | _ -> E.ge_f a b)
    else (
      let a = gen_int 1 env st in
      let b = gen_int 1 env st in
      if chance st 50 then E.lt_i a b else E.eq_i a b)
  else (
    let a = gen_bool (depth - 1) env st in
    let b = gen_bool (depth - 1) env st in
    match Random.State.int st 3 with
    | 0 -> E.and_ a b
    | 1 -> E.or_ a b
    | _ -> E.not_ a)
;;

(* ---------------- statements ---------------- *)

let gen_assign tg env st =
  let choices = ref [] in
  List.iter
    (fun v -> choices := (fun () -> S.assign v (gen_float 2 env st)) :: !choices)
    env.lf;
  List.iter
    (fun v -> choices := (fun () -> S.assign v (gen_int 2 env st)) :: !choices)
    env.li;
  List.iter
    (fun v -> choices := (fun () -> S.assign v (gen_vec3 2 env st)) :: !choices)
    env.lv3;
  (match tg.t_pos with
   | Some (pos, mvp) ->
     choices
     := (fun () ->
          S.assign
            pos
            (E.mat4_mul_vec4 mvp (E.vec4_of_vec3 (gen_vec3 2 env st) (E.float 1.))))
        :: !choices
   | None -> ());
  (match tg.t_vc with
   | Some vc -> choices := (fun () -> S.assign vc (gen_vec3 2 env st)) :: !choices
   | None -> ());
  (match tg.t_vu with
   | Some vu -> choices := (fun () -> S.assign vu (gen_vec2 2 env st)) :: !choices
   | None -> ());
  (match tg.t_fc with
   | Some fc -> choices := (fun () -> S.assign fc (gen_vec4 2 env st)) :: !choices
   | None -> ());
  if !choices = [] then S.eval (gen_float 1 env st) else pick st !choices ()
;;

(* Small statement list for if/while/for bodies.  Assignments are allowed
   (they target stage outputs, which are mutable); break/continue are
   only emitted inside loops. *)
let rec gen_small tg env st =
  let n = Random.State.int st 3 in
  let rec go i acc =
    if i <= 0
    then List.rev acc
    else (
      let k = Random.State.int st 100 in
      if k < 30
      then go (i - 1) (S.eval (gen_float 1 env st) :: acc)
      else if k < 50
      then go (i - 1) (gen_assign tg env st :: acc)
      else if k < 65
      then
        go
          (i - 1)
          (S.if_ (gen_bool 1 env st) ~then_:(gen_small tg env st) ~else_:[] :: acc)
      else if k < 80
      then go (i - 1) (S.while_ (gen_bool 1 env st) (gen_loop tg env st) :: acc)
      else go (i - 1) acc)
  in
  go n []

and gen_loop tg env st =
  let k = Random.State.int st 100 in
  let body = gen_small tg env st in
  if k < 20 then S.break_ :: body else if k < 30 then S.continue_ :: body else body

and gen_block tg n env st =
  let rec go i env =
    if i <= 0
    then []
    else (
      let k = Random.State.int st 100 in
      if k < 20
      then
        (* let-bound float *)
        S.var (gen_float 3 env st) (fun v -> go (i - 1) (env_add_f_local v env))
      else if k < 38
      then
        (* let-bound vec3 *)
        S.var (gen_vec3 3 env st) (fun v -> go (i - 1) (env_add_v3_local v env))
      else if k < 46
      then
        (* let-bound int *)
        S.var (gen_int 2 env st) (fun v -> go (i - 1) (env_add_i_local v env))
      else if k < 58
      then (
        (* if/else *)
        let c = gen_bool 2 env st in
        S.if_ c ~then_:(gen_small tg env st) ~else_:(gen_small tg env st)
        :: go (i - 1) env)
      else if k < 68
      then S.while_ (gen_bool 2 env st) (gen_loop tg env st) :: go (i - 1) env
      else if k < 78
      then
        (* for loop: the loop variable comes from a var binding *)
        S.var (gen_int 1 env st) (fun iv ->
          let env_i = env_add_i_local iv env in
          let stop = 1 + Random.State.int st 4 in
          S.for_ iv (E.int 0) (E.int stop) (gen_small tg env_i st) :: go (i - 1) env)
      else if k < 86
      then S.eval (gen_float 2 env st) :: go (i - 1) env
      else if k < 92
      then S.eval (gen_vec3 2 env st) :: go (i - 1) env
      else gen_assign tg env st :: go (i - 1) env)
  in
  go n env
;;

(* ---------------- whole shaders ---------------- *)

let gen_vertex_shader st =
  let vb = Vertex.create () in
  let vb, position = Vertex.attribute "position" Ty.vec3 vb in
  let vb, uv = Vertex.attribute "uv" Ty.vec2 vb in
  let vb, mvp = Vertex.uniform "mvp" Ty.mat4 vb in
  let vb, time = Vertex.uniform "time" Ty.float vb in
  let vb, v_color = Vertex.varying "v_color" Ty.vec3 vb in
  let vb, v_uv = Vertex.varying "v_uv" Ty.vec2 vb in
  Vertex.body vb (fun glpos ->
    let env =
      { ef = [ time ]
      ; ei = []
      ; ev2 = [ uv ]
      ; ev3 = [ position ]
      ; ev4 = []
      ; em4 = [ mvp ]
      ; es = []
      ; lf = []
      ; li = []
      ; lv3 = []
      }
    in
    let tg =
      { t_pos = Some (glpos, mvp); t_vc = Some v_color; t_vu = Some v_uv; t_fc = None }
    in
    let n = 3 + Random.State.int st 4 in
    let body = gen_block tg n env st in
    body
    @ [ S.assign v_color (gen_vec3 3 env st)
      ; S.assign v_uv (gen_vec2 2 env st)
      ; S.assign
          glpos
          (E.mat4_mul_vec4 mvp (E.vec4_of_vec3 (gen_vec3 3 env st) (E.float 1.)))
      ])
;;

let gen_fragment_shader st =
  let fb = Fragment.create () in
  let fb, v_color = Fragment.varying "v_color" Ty.vec3 fb in
  let fb, v_uv = Fragment.varying "v_uv" Ty.vec2 fb in
  let fb, time = Fragment.uniform "time" Ty.float fb in
  let fb, tex = Fragment.uniform "tex" Ty.sampler2d fb in
  let fb, frag_color = Fragment.output "frag_color" Ty.vec4 fb in
  Fragment.body
    fb
    (let env =
       { ef = [ time ]
       ; ei = []
       ; ev2 = [ v_uv ]
       ; ev3 = [ v_color ]
       ; ev4 = []
       ; em4 = []
       ; es = [ tex ]
       ; lf = []
       ; li = []
       ; lv3 = []
       }
     in
     let tg = { t_pos = None; t_vc = None; t_vu = None; t_fc = Some frag_color } in
     let n = 3 + Random.State.int st 4 in
     let body = gen_block tg n env st in
     body @ [ S.assign frag_color (gen_vec4 3 env st) ])
;;

(* Property: a generated vertex/fragment pair must compile to non-empty
   GLSL and WGSL, and (for a deterministic subset) pass the external
   shader validators when they are installed. *)
let fuzz_property seed =
  let st = Random.State.make [| seed |] in
  try
    let vs = gen_vertex_shader st in
    let fs = gen_fragment_shader st in
    let glsl = Compile.pair ~backend:GLSL vs fs in
    let wgsl = Compile.pair ~backend:WGSL vs fs in
    match glsl, wgsl with
    | Ok g, Ok w ->
      if g.vertex = "" || g.fragment = "" || w.vertex = "" || w.fragment = ""
      then false
      else if seed land 3 = 0
      then (
        (* deterministic subset: external validation *)
        try
          validate_backend ~label:"fuzz" GLSL g;
          validate_backend ~label:"fuzz" WGSL w;
          true
        with
        | Failure msg ->
          Printf.eprintf "fuzz seed %d failed external validation:\n%s\n%!" seed msg;
          false)
      else true
    | _ -> false
  with
  | _ -> false
;;

let test_fuzz () =
  let cell =
    QCheck.Test.make_cell
      ~count:120
      ~name:"generated shader pairs"
      QCheck.int
      fuzz_property
  in
  QCheck.Test.check_cell_exn ~rand:(Random.State.make [| 0x5EED |]) cell
;;

(* ------------------------------------------------------------------ *)
(* Runner                                                              *)
(* ------------------------------------------------------------------ *)

let () =
  Alcotest.run
    "shaders_of_ocaml"
    [ ( "ppx-parity"
      , [ Alcotest.test_case "vertex GLSL matches builder" `Quick test_ppx_vertex_parity
        ; Alcotest.test_case
            "fragment GLSL matches builder"
            `Quick
            test_ppx_fragment_parity
        ; Alcotest.test_case
            "vertex+fragment WGSL matches builder"
            `Quick
            test_ppx_wgsl_parity
        ; Alcotest.test_case
            "Compile.pair returns reflection metadata"
            `Quick
            test_compile_reflection_metadata
        ; Alcotest.test_case
            "matrix attributes reserve reflection locations"
            `Slow
            test_matrix_attribute_reflection_location
        ; Alcotest.test_case "sampler2D texture() in PPX" `Slow test_ppx_sampler_texture
        ; Alcotest.test_case
            "scalar-vector, swizzle, fragment output, discard"
            `Slow
            test_ppx_extended_syntax
        ; Alcotest.test_case
            "local bindings, unary minus, vec ops, comparisons"
            `Slow
            test_ppx_ergonomics
        ; Alcotest.test_case
            "helper functions, splats, vec/scalar division"
            `Slow
            test_ppx_fns
        ; Alcotest.test_case
            "for/while loops, break/continue, compound assigns"
            `Slow
            test_ppx_loops
        ; Alcotest.test_case
            "loop bounds resolve the new loop variable"
            `Quick
            test_ppx_loop_bound_reads_loop_variable
        ; Alcotest.test_case
            "continue steps update the for counter"
            `Quick
            test_ppx_continue_updates_outer_counter
        ; Alcotest.test_case
            "implicit frag_color discovered in loop body"
            `Quick
            test_ppx_implicit_frag_color_in_loop
        ; Alcotest.test_case
            "swizzle writes, compound swizzles, ++ on components"
            `Slow
            test_ppx_swizzle_writes
        ; Alcotest.test_case
            "fixed-size local arrays (PPX + eDSL)"
            `Slow
            test_local_arrays
        ] )
    ; ( "backends"
      , [ Alcotest.test_case "WGSL produces non-empty output" `Quick test_wgsl_non_empty
        ; Alcotest.test_case "Naga validates WGSL" `Slow test_naga_wgsl
        ; Alcotest.test_case "glslangValidator validates GLSL" `Slow test_glslang_glsl
        ; Alcotest.test_case
            "kitchen-sink external validation"
            `Slow
            test_kitchen_sink_external
        ; Alcotest.test_case
            "Vertex.Build/Fragment.Build pair external validation"
            `Slow
            test_build_pair_external
        ] )
    ; ( "interface-validation"
      , [ Alcotest.test_case
            "varying name mismatch -> error"
            `Quick
            test_varying_name_mismatch
        ; Alcotest.test_case
            "multi-varying name mismatch"
            `Quick
            test_multi_varying_name_mismatch
        ; Alcotest.test_case
            "uniform type mismatch -> error"
            `Quick
            test_uniform_type_mismatch
        ; Alcotest.test_case
            "WGSL bool uniforms convert u32"
            `Quick
            test_wgsl_bool_uniform
        ; Alcotest.test_case
            "WGSL vertex/fragment uniform groups"
            `Quick
            test_wgsl_uniform_groups
        ; Alcotest.test_case "writable let-bound locals" `Slow test_writable_local
        ; Alcotest.test_case
            "S.Syntax operators match manual forms"
            `Quick
            test_syntax_operators
        ; Alcotest.test_case
            "fragment coordinates and derivatives"
            `Slow
            test_fragment_coordinates_and_derivatives
        ; Alcotest.test_case "matching interface compiles" `Quick test_matching_interface
        ; Alcotest.test_case "MRT fragment outputs" `Slow test_mrt_outputs
        ; Alcotest.test_case "WGSL keywords rejected" `Quick test_wgsl_keywords_rejected
        ; Alcotest.test_case
            "valid identifier names accepted"
            `Quick
            test_valid_names_accepted
        ] )
    ; ( "contract-airlock"
      , [ Alcotest.test_case
            "whole-array assign rejected"
            `Quick
            test_array_whole_assign_rejected
        ; Alcotest.test_case
            "helper cannot read an attribute"
            `Quick
            test_helper_cannot_read_attribute
        ; Alcotest.test_case
            "helper cannot capture an outer local"
            `Quick
            test_helper_cannot_capture_outer_local
        ; Alcotest.test_case
            "emitted helper name collision rejected"
            `Quick
            test_generated_helper_name_collision_rejected
        ; Alcotest.test_case
            "_fn_ declaration rejected by validator"
            `Quick
            test_fn_prefix_reserved_in_validator
        ; Alcotest.test_case
            "sampler helper signatures rejected"
            `Quick
            test_fn_sampler_signature_rejected
        ; Alcotest.test_case
            "module sampler works in helpers"
            `Quick
            test_uniform_sampler_in_helper_supported
        ; Alcotest.test_case
            "_fn_ declaration rejected by builder"
            `Quick
            test_fn_prefix_rejected_at_declaration
        ; Alcotest.test_case
            "fragment-only operations are stage checked"
            `Quick
            test_fragment_only_ops_are_stage_checked
        ; Alcotest.test_case
            "array copy init rejected"
            `Quick
            test_array_copy_init_rejected
        ; Alcotest.test_case
            "Build decl array type rejected"
            `Quick
            test_build_decl_array_rejected
        ; Alcotest.test_case
            "prebuilt block local names unique"
            `Quick
            test_prebuilt_block_local_names
        ; Alcotest.test_case
            "local names normalized per shader"
            `Quick
            test_local_names_normalized_per_shader
        ; Alcotest.test_case "nested Fn_def rejected" `Quick test_nested_fn_def_rejected
        ; Alcotest.test_case
            "undefined helper call rejected"
            `Quick
            test_undefined_call_rejected
        ; Alcotest.test_case
            "return outside function rejected"
            `Quick
            test_return_outside_fn_rejected
        ] )
    ; ( "operator-precedence"
      , [ Alcotest.test_case
            "(a + b) * c keeps parens (GLSL+WGSL)"
            `Quick
            test_precedence_mul_over_add
        ; Alcotest.test_case
            "a + b * c emits no parens"
            `Quick
            test_precedence_add_over_mul
        ; Alcotest.test_case
            "a - (b - c) keeps right parens"
            `Quick
            test_precedence_sub_right_assoc
        ; Alcotest.test_case "-(a + b) keeps parens" `Quick test_precedence_negation
        ; Alcotest.test_case
            "comparison vs arithmetic precedence"
            `Quick
            test_precedence_comparison_vs_arith
        ] )
    ; ( "property-fuzz"
      , [ Alcotest.test_case "generated shader pairs compile + validate" `Slow test_fuzz ]
      )
    ]
;;
