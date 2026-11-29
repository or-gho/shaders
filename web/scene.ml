open Shaders_of_ocaml

type scene =
  | Cube
  | Lighting
  | Procedural

let scene_of_string = function
  | "lighting" -> Lighting
  | "procedural" -> Procedural
  | _ -> Cube
;;

(* ------------------------------------------------------------------ *)
(* Shader programs expressed in the statically checked PPX DSL.       *)
(* ------------------------------------------------------------------ *)

let vertex_shader =
  [%shader.vertex
    {| attribute position : vec3;
       attribute color : vec3;
       uniform u_mvp : mat4;
       varying v_color : vec3;
       void {
         v_color = color;
         gl_Position = u_mvp * vec4(position, 1.0);
       } |}]
;;

let fragment_shader =
  [%shader.fragment
    {| varying v_color : vec3;
       uniform u_time : float;
       void {
         frag_color =
           vec4(v_color * (0.8 + 0.2 * sin(u_time)), 1.0);
       } |}]
;;

let lighting_vertex_shader =
  [%shader.vertex
    {| attribute position : vec3;
       attribute color : vec3;
       attribute normal : vec3;
       uniform u_mvp : mat4;
       uniform u_model : mat4;
       varying v_color : vec3;
       varying v_normal : vec3;
       varying v_position : vec3;
       void {
         v_color = color;
         v_normal = normalize((u_model * vec4(normal, 0.0)).xyz);
         v_position = (u_model * vec4(position, 1.0)).xyz;
         gl_Position = u_mvp * vec4(position, 1.0);
       } |}]
;;

let lighting_fragment_shader =
  [%shader.fragment
    {| varying v_color : vec3;
       varying v_normal : vec3;
       varying v_position : vec3;
       uniform u_time : float;
       void {
         frag_color = vec4(
           (0.15 + 0.04 * sin(u_time)
             + max(dot(normalize(v_normal),
                       normalize(vec3(0.4, 0.8, 1.0))), 0.0))
               * v_color
             + vec3(
                 pow(
                   max(
                     dot(
                       normalize(v_normal),
                       normalize(
                         normalize(vec3(0.4, 0.8, 1.0))
                         + normalize(vec3(0.0, 0.0, 3.0) - v_position))),
                     0.0),
                   24.0),
                 pow(
                   max(
                     dot(
                       normalize(v_normal),
                       normalize(
                         normalize(vec3(0.4, 0.8, 1.0))
                         + normalize(vec3(0.0, 0.0, 3.0) - v_position))),
                     0.0),
                   24.0),
                 pow(
                   max(
                     dot(
                       normalize(v_normal),
                       normalize(
                         normalize(vec3(0.4, 0.8, 1.0))
                         + normalize(vec3(0.0, 0.0, 3.0) - v_position))),
                     0.0),
                   24.0)),
           1.0);
       } |}]
;;

let procedural_fragment_shader =
  [%shader.fragment
    {| varying v_color : vec3;
       uniform u_time : float;
       void {
         frag_color = vec4(
           v_color * (
             max(
               smoothstep(
                 max(
                   fwidth(frag_coord().x / 28.0 + u_time),
                   abs(dpdx(frag_coord().x / 28.0 + u_time))),
                 max(
                   fwidth(frag_coord().x / 28.0 + u_time),
                   abs(dpdx(frag_coord().x / 28.0 + u_time))) * 2.0,
                 min(
                   fract(frag_coord().x / 28.0 + u_time),
                   1.0 - fract(frag_coord().x / 28.0 + u_time))),
               smoothstep(
                 max(
                   fwidth(frag_coord().y / 28.0),
                   abs(dpdy(frag_coord().y / 28.0))),
                 max(
                   fwidth(frag_coord().y / 28.0),
                   abs(dpdy(frag_coord().y / 28.0))) * 2.0,
                 min(
                   fract(frag_coord().y / 28.0),
                   1.0 - fract(frag_coord().y / 28.0))))
               * mix(
                   0.2,
                   1.0,
                   fract(
                     floor(frag_coord().x / 28.0 + u_time)
                     + floor(frag_coord().y / 28.0)))),
           1.0);
         if (fract(
               (frag_coord().x / 28.0 + u_time)
               + frag_coord().y / 28.0) < 0.025) {
           discard;
         }
       } |}]
;;

let program ?(backend = GLSL_ES) scene =
  let compile vertex fragment =
    match Compile.pair ~backend vertex fragment with
    | Ok p -> p
    | Error e -> failwith (string_of_error e)
  in
  match scene with
  | Cube -> compile vertex_shader fragment_shader
  | Lighting -> compile lighting_vertex_shader lighting_fragment_shader
  | Procedural -> compile vertex_shader procedural_fragment_shader
;;

(* ------------------------------------------------------------------ *)
(* Geometry — unit cube, 6 faces, per-face colour and normal.          *)
(* Interleaved [x y z r g b nx ny nz] floats.                          *)
(* ------------------------------------------------------------------ *)

let half = 0.8

let cube_faces =
  [ ( [ half, -.half, -.half; half, half, -.half; half, half, half; half, -.half, half ]
    , (1.0, 0.25, 0.25)
    , (1.0, 0.0, 0.0) )
  ; ( [ -.half, -.half, half
      ; -.half, half, half
      ; -.half, half, -.half
      ; -.half, -.half, -.half
      ]
    , (0.25, 1.0, 0.25)
    , (-1.0, 0.0, 0.0) )
  ; ( [ -.half, half, -.half; -.half, half, half; half, half, half; half, half, -.half ]
    , (0.25, 0.25, 1.0)
    , (0.0, 1.0, 0.0) )
  ; ( [ -.half, -.half, half
      ; -.half, -.half, -.half
      ; half, -.half, -.half
      ; half, -.half, half
      ]
    , (1.0, 1.0, 0.25)
    , (0.0, -1.0, 0.0) )
  ; ( [ -.half, -.half, half; half, -.half, half; half, half, half; -.half, half, half ]
    , (1.0, 0.25, 1.0)
    , (0.0, 0.0, 1.0) )
  ; ( [ half, -.half, -.half
      ; -.half, -.half, -.half
      ; -.half, half, -.half
      ; half, half, -.half
      ]
    , (0.25, 1.0, 1.0)
    , (0.0, 0.0, -1.0) )
  ]
;;

let vertex_count = 36
let stride_floats = 9
let stride_bytes = stride_floats * 4

let cube_vertex_data : float array =
  let floats = ref [] in
  let push f = floats := f :: !floats in
  List.iter
    (fun (verts, (r, g, b), (nx, ny, nz)) ->
       let emit (x, y, z) =
         push x;
         push y;
         push z;
         push r;
         push g;
         push b;
         push nx;
         push ny;
         push nz
       in
       match verts with
       | [ a; b; c; d ] -> List.iter emit [ a; b; c; a; c; d ]
       | _ -> invalid_arg "cube_faces: expected 4 corners per face")
    cube_faces;
  Array.of_list (List.rev !floats)
;;

(* ------------------------------------------------------------------ *)
(* Column-major mat4 helpers                                           *)
(* ------------------------------------------------------------------ *)

let mat4_mul (a : float array) (b : float array) : float array =
  Array.init 16 (fun i ->
    let c = i / 4
    and r = i mod 4 in
    (a.((0 * 4) + r) *. b.((c * 4) + 0))
    +. (a.((1 * 4) + r) *. b.((c * 4) + 1))
    +. (a.((2 * 4) + r) *. b.((c * 4) + 2))
    +. (a.((3 * 4) + r) *. b.((c * 4) + 3)))
;;

let mat4_perspective fovy_rad aspect near far =
  let f = 1.0 /. tan (fovy_rad /. 2.0) in
  let a = (far +. near) /. (near -. far) in
  let b = 2.0 *. far *. near /. (near -. far) in
  [| f /. aspect; 0.0; 0.0; 0.0; 0.0; f; 0.0; 0.0; 0.0; 0.0; a; -1.0; 0.0; 0.0; b; 0.0 |]
;;

let mat4_rot_y theta =
  let c = cos theta
  and s = sin theta in
  [| c; 0.0; -.s; 0.0; 0.0; 1.0; 0.0; 0.0; s; 0.0; c; 0.0; 0.0; 0.0; 0.0; 1.0 |]
;;

let mat4_rot_x theta =
  let c = cos theta
  and s = sin theta in
  [| 1.0; 0.0; 0.0; 0.0; 0.0; c; s; 0.0; 0.0; -.s; c; 0.0; 0.0; 0.0; 0.0; 1.0 |]
;;

let mat4_translate_z z =
  [| 1.0; 0.0; 0.0; 0.0; 0.0; 1.0; 0.0; 0.0; 0.0; 0.0; 1.0; 0.0; 0.0; 0.0; z; 1.0 |]
;;

let model_for angle = mat4_mul (mat4_rot_x 0.35) (mat4_rot_y angle)

let mvp_for angle =
  let aspect = 640.0 /. 480.0 in
  let proj = mat4_perspective (60.0 *. Float.pi /. 180.0) aspect 0.1 10.0 in
  let view = mat4_translate_z (-3.0) in
  mat4_mul proj (mat4_mul view (model_for angle))
;;

let render_frame_webgpu ~scene ~angle ~time =
  let shader_program = program ~backend:WGSL scene in
  Webgpu.render_frame
    { Webgpu.vertex_source = shader_program.vertex
    ; fragment_source = shader_program.fragment
    ; attributes = shader_program.attributes
    ; uniforms = shader_program.uniforms
    ; vertex_data = Js.Typed_array.Float32Array.make cube_vertex_data
    ; mvp = Js.Typed_array.Float32Array.make (mvp_for angle)
    ; model = Js.Typed_array.Float32Array.make (model_for angle)
    ; time
    ; width = 640
    ; height = 480
    }
;;

(* ------------------------------------------------------------------ *)
(* GPU state — compiled once per gl context                           *)
(* ------------------------------------------------------------------ *)

type gpu =
  { program : Gl_herness.linked_program
  ; vao : Gl_herness.gl_vao
  ; mvp_loc : Gl_herness.gl_uniform_location
  ; time_loc : Gl_herness.gl_uniform_location
  ; model_loc : Gl_herness.gl_uniform_location option
  }

let gpu_cache : (Gl_herness.gl * scene * gpu) list ref = ref []

let setup gl scene =
  let src = program scene in
  let prog = Gl_herness.compile_and_link gl src in
  let attribute_location index required =
    match
      List.find_opt
        (fun binding -> binding.Gl_herness.source_attribute.location = index)
        prog.attributes
    with
    | Some
        { attribute_location = Some location
        ; source_attribute = { attribute_type = Vec3; _ }
        } -> Some location
    | Some { attribute_location = None; _ } when not required -> None
    | Some { source_attribute = { attribute_type; _ }; _ } ->
      failwith
        (Printf.sprintf
           "Scene vertex attribute at location %d has type %s, expected vec3"
           index
           (match attribute_type with
            | Float -> "float"
            | Vec2 -> "vec2"
            | Vec3 -> "vec3"
            | Vec4 -> "vec4"
            | _ -> "non-vec3"))
    | None when required ->
      failwith (Printf.sprintf "Missing scene attribute at location %d" index)
    | None -> None
  in
  let required_attribute index =
    match attribute_location index true with
    | Some location -> location
    | None -> failwith "Required scene attribute is unavailable"
  in
  let pos = required_attribute 0 in
  let col = required_attribute 1 in
  let normal = attribute_location 2 false in
  let uniforms =
    List.filter_map
      (fun binding ->
         Option.map
           (fun location -> binding.Gl_herness.source_uniform.uniform_type, location)
           binding.uniform_location)
      prog.uniforms
  in
  let uniforms_of_type typ =
    List.filter (fun (uniform_type, _) -> uniform_type = typ) uniforms
  in
  let mvp_loc =
    match uniforms_of_type Mat4 with
    | (_, location) :: _ -> location
    | [] -> failwith "Scene program has no active mat4 uniform"
  in
  let model_loc =
    match uniforms_of_type Mat4 with
    | _ :: (_, location) :: _ -> Some location
    | _ -> None
  in
  let time_loc =
    match uniforms_of_type Float with
    | (_, location) :: _ -> location
    | [] -> failwith "Scene program has no active float uniform"
  in
  let vao = Gl_herness.create_vertex_array gl in
  Gl_herness.bind_vertex_array gl vao;
  let vbo = Gl_herness.create_buffer gl in
  Gl_herness.bind_buffer gl Gl_herness.array_buffer vbo;
  Gl_herness.buffer_data_f32
    gl
    Gl_herness.array_buffer
    (Js.Typed_array.Float32Array.make cube_vertex_data)
    Gl_herness.static_draw;
  Gl_herness.enable_vertex_attrib_array gl pos;
  Gl_herness.vertex_attrib_pointer gl pos 3 Gl_herness.float_type false stride_bytes 0;
  Gl_herness.enable_vertex_attrib_array gl col;
  Gl_herness.vertex_attrib_pointer
    gl
    col
    3
    Gl_herness.float_type
    false
    stride_bytes
    (3 * 4);
  Option.iter
    (fun normal ->
       Gl_herness.enable_vertex_attrib_array gl normal;
       Gl_herness.vertex_attrib_pointer
         gl
         normal
         3
         Gl_herness.float_type
         false
         stride_bytes
         (6 * 4))
    normal;
  Gl_herness.enable gl Gl_herness.depth_test;
  { program = prog; vao; mvp_loc; time_loc; model_loc }
;;

let get_gpu gl scene =
  match List.find_opt (fun (g, s, _) -> g == gl && s = scene) !gpu_cache with
  | Some (_, _, gpu) -> gpu
  | None ->
    let gpu = setup gl scene in
    gpu_cache := (gl, scene, gpu) :: !gpu_cache;
    gpu
;;

(* ------------------------------------------------------------------ *)
(* Frame                                                               *)
(* ------------------------------------------------------------------ *)

let render_frame gl ~scene ~width ~height ~angle ~time =
  let gpu = get_gpu gl scene in
  Gl_herness.use_program gl gpu.program.handle;
  Gl_herness.uniform_matrix_4fv
    gl
    gpu.mvp_loc
    false
    (Js.Typed_array.Float32Array.make (mvp_for angle));
  Option.iter
    (fun loc ->
       Gl_herness.uniform_matrix_4fv
         gl
         loc
         false
         (Js.Typed_array.Float32Array.make (model_for angle)))
    gpu.model_loc;
  Gl_herness.uniform_1f gl gpu.time_loc time;
  Gl_herness.bind_vertex_array gl gpu.vao;
  Gl_herness.viewport gl 0 0 width height;
  Gl_herness.clear_color gl 0.05 0.05 0.08 1.0;
  Gl_herness.clear gl (Gl_herness.color_buffer_bit lor Gl_herness.depth_buffer_bit);
  Gl_herness.draw_arrays gl Gl_herness.triangles 0 vertex_count;
  Gl_herness.read_center_pixel gl ~width ~height
;;
