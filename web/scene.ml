open Shaders_of_ocaml

type scene =
  | Cube
  | Lighting
  | Procedural
  | Textured
  | Fresnel

let scene_of_string = function
  | "lighting" -> Lighting
  | "procedural" -> Procedural
  | "textured" -> Textured
  | "fresnel" -> Fresnel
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

let fresnel_vertex_shader =
  [%shader.vertex
    {| attribute position : vec3;
       attribute color : vec3;
       attribute normal : vec3;
       uniform u_mvp : mat4;
       uniform u_model : mat4;
       uniform u_camera_pos : vec3;
       varying v_color : vec3;
       varying v_normal : vec3;
       varying v_position : vec3;
       varying v_view : vec3;
       void {
         v_color = color;
         v_normal = normalize((u_model * vec4(normal, 0.0)).xyz);
         v_position = (u_model * vec4(position, 1.0)).xyz;
         v_view = u_camera_pos - v_position;
         gl_Position = u_mvp * vec4(position, 1.0);
       } |}]
;;

let fresnel_fragment_shader =
  [%shader.fragment
    {| varying v_color : vec3;
       varying v_normal : vec3;
       varying v_position : vec3;
       varying v_view : vec3;
       uniform u_camera_pos : vec3;
       uniform u_light_dir : vec3;
       uniform u_time : float;
       uniform u_rim_power : float;
       void {
         frag_color = vec4(
           v_color * mix(0.12, 0.25, 0.5 + 0.5 * sin(u_time))
           + v_color * max(
               dot(normalize(v_normal), normalize(u_light_dir)), 0.0)
           + v_color * 0.5 * max(
               dot(
                 normalize(v_normal),
                 normalize(
                   vec3(0.9, 0.1, 0.4) - vec3(0.4, 0.8, 1.0))),
               0.0)
           + vec3(1.0, 0.9, 0.7) * (
               pow(
                 max(
                   dot(
                     normalize(v_normal),
                     normalize(
                       normalize(u_light_dir)
                       + normalize(
                           vec4(u_camera_pos - v_position, 0.0).xyz))),
                   0.0),
                 48.0) * 0.8)
           + vec3(0.5, 0.7, 1.0) * (
               pow(
                 max(
                   dot(
                     normalize(v_normal),
                     normalize(
                       normalize(vec3(0.9, 0.1, 0.4) - vec3(0.4, 0.8, 1.0))
                       + normalize(
                           vec4(u_camera_pos - v_position, 0.0).xyz))),
                   0.0),
                 32.0) * 0.5)
           + v_color * pow(
               smoothstep(
                 0.0,
                 0.6,
                 1.0 - max(
                   dot(
                     normalize(v_normal),
                     normalize(
                       vec4(u_camera_pos - v_position, 0.0).xyz)),
                   0.0)),
               clamp(u_rim_power, 1.0, 8.0))
               * (0.4 + 0.6 * sin(u_time)),
           1.0);
       } |}]
;;

let textured_vertex_shader =
  [%shader.vertex
    {| attribute position : vec3;
       attribute texcoord : vec2;
       uniform mvp : mat4;
       varying uv : vec2;
       void {
         uv = texcoord;
         gl_Position = mvp * vec4(position, 1.0);
       } |}]
;;

let textured_fragment_shader =
  [%shader.fragment
    {| varying uv : vec2;
       uniform tex : sampler2D;
       output frag_color : vec4;
       void { frag_color = texture(tex, uv); } |}]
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
  | Textured -> compile textured_vertex_shader textured_fragment_shader
  | Fresnel -> compile fresnel_vertex_shader fresnel_fragment_shader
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

let textured_vertex_data =
  [| -1.2
   ; -1.0
   ; 0.0
   ; 0.0
   ; 0.0
   ; 1.2
   ; -1.0
   ; 0.0
   ; 1.0
   ; 0.0
   ; 1.2
   ; 1.0
   ; 0.0
   ; 1.0
   ; 1.0
   ; -1.2
   ; -1.0
   ; 0.0
   ; 0.0
   ; 0.0
   ; 1.2
   ; 1.0
   ; 0.0
   ; 1.0
   ; 1.0
   ; -1.2
   ; 1.0
   ; 0.0
   ; 0.0
   ; 1.0
  |]
;;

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

let cube_color_vertex_data =
  Array.init (vertex_count * 6) (fun index ->
    let vertex = index / 6 in
    let component = index mod 6 in
    cube_vertex_data.((vertex * stride_floats) + component))
;;

let vertex_data_for_scene = function
  | Textured -> textured_vertex_data
  | Lighting | Fresnel -> cube_vertex_data
  | Cube | Procedural -> cube_color_vertex_data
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

let model_for ?(yaw = 0.0) ?(pitch = 0.0) angle =
  mat4_mul (mat4_rot_x (0.35 +. pitch)) (mat4_rot_y (angle +. yaw))
;;

let mvp_for ?(yaw = 0.0) ?(pitch = 0.0) ?(zoom = 1.0) angle =
  let aspect = 640.0 /. 480.0 in
  let proj = mat4_perspective (60.0 *. Float.pi /. 180.0) aspect 0.1 10.0 in
  let view = mat4_translate_z (-3.0 /. max 0.25 (min 4.0 zoom)) in
  mat4_mul proj (mat4_mul view (model_for ~yaw ~pitch angle))
;;

let webgpu_frame ?(yaw = 0.0) ?(pitch = 0.0) ?(zoom = 1.0) ~scene ~angle ~time () =
  let shader_program = program ~backend:WGSL scene in
  { Webgpu.vertex_source = shader_program.vertex
  ; fragment_source = shader_program.fragment
  ; attributes = shader_program.attributes
  ; uniforms = shader_program.uniforms
  ; vertex_data = Js.Typed_array.Float32Array.make (vertex_data_for_scene scene)
  ; mvp = Js.Typed_array.Float32Array.make (mvp_for ~yaw ~pitch ~zoom angle)
  ; model = Js.Typed_array.Float32Array.make (model_for ~yaw ~pitch angle)
  ; camera_pos = Js.Typed_array.Float32Array.make [| 0.0; 0.0; 3.0 |]
  ; light_dir = Js.Typed_array.Float32Array.make [| 0.4; 0.8; 1.0 |]
  ; rim_power = 3.0
  ; time
  ; width = 640
  ; height = 480
  }
;;

let render_frame_webgpu ?(yaw = 0.0) ?(pitch = 0.0) ?(zoom = 1.0) ~scene ~angle ~time () =
  Webgpu.render_frame (webgpu_frame ~yaw ~pitch ~zoom ~scene ~angle ~time ())
;;

let render_canvas_webgpu
      ?(yaw = 0.0)
      ?(pitch = 0.0)
      ?(zoom = 1.0)
      canvas
      ~scene
      ~angle
      ~time
      ()
  =
  Webgpu.render_canvas (webgpu_frame ~yaw ~pitch ~zoom ~scene ~angle ~time ()) canvas
;;

(* ------------------------------------------------------------------ *)
(* GPU state — compiled once per gl context                           *)
(* ------------------------------------------------------------------ *)

type gpu =
  { program : Gl_herness.linked_program
  ; vao : Gl_herness.gl_vao
  ; mvp_loc : Gl_herness.gl_uniform_location option
  ; time_loc : Gl_herness.gl_uniform_location option
  ; model_loc : Gl_herness.gl_uniform_location option
  ; camera_pos_loc : Gl_herness.gl_uniform_location option
  ; light_dir_loc : Gl_herness.gl_uniform_location option
  ; rim_power_loc : Gl_herness.gl_uniform_location option
  ; sampler_locs : Gl_herness.gl_uniform_location list
  ; texture : Gl_herness.gl_texture option
  ; vertex_count : int
  }

let gpu_cache : (Gl_herness.gl * scene * gpu) list ref = ref []

let attribute_size = function
  | Vec2 -> 2
  | Vec3 -> 3
  | Vec4 -> 4
  | _ -> failwith "Scene attributes must be float vec2, vec3, or vec4"
;;

let make_checker_texture gl =
  let texture =
    match Js.Nullable.toOption (Gl_herness.create_texture gl) with
    | Some texture -> texture
    | None -> failwith "WebGL failed to create checker texture"
  in
  let pixels = Js.Typed_array.Uint8Array.fromLength (8 * 8 * 4) in
  for y = 0 to 7 do
    for x = 0 to 7 do
      let offset = ((y * 8) + x) * 4 in
      let light = ((x / 2) + (y / 2)) mod 2 = 0 in
      Js.Typed_array.Uint8Array.unsafe_set pixels offset (if light then 240 else 30);
      Js.Typed_array.Uint8Array.unsafe_set pixels (offset + 1) (if light then 190 else 70);
      Js.Typed_array.Uint8Array.unsafe_set pixels (offset + 2) (if light then 60 else 220);
      Js.Typed_array.Uint8Array.unsafe_set pixels (offset + 3) 255
    done
  done;
  Gl_herness.bind_texture gl Gl_herness.texture_2d texture;
  Gl_herness.tex_parameter_i
    gl
    Gl_herness.texture_2d
    Gl_herness.texture_min_filter
    Gl_herness.linear;
  Gl_herness.tex_parameter_i
    gl
    Gl_herness.texture_2d
    Gl_herness.texture_mag_filter
    Gl_herness.linear;
  Gl_herness.tex_parameter_i
    gl
    Gl_herness.texture_2d
    Gl_herness.texture_wrap_s
    Gl_herness.clamp_to_edge;
  Gl_herness.tex_parameter_i
    gl
    Gl_herness.texture_2d
    Gl_herness.texture_wrap_t
    Gl_herness.clamp_to_edge;
  Gl_herness.tex_image_2d
    gl
    Gl_herness.texture_2d
    0
    Gl_herness.rgba
    8
    8
    0
    Gl_herness.rgba
    Gl_herness.unsigned_byte
    pixels;
  texture
;;

let setup gl scene =
  let src = program scene in
  let prog = Gl_herness.compile_and_link gl src in
  let attributes =
    List.sort
      (fun (a : Gl_herness.reflected_attribute) (b : Gl_herness.reflected_attribute) ->
         Stdlib.compare a.source_attribute.location b.source_attribute.location)
      prog.attributes
  in
  let stride_floats =
    List.fold_left
      (fun n (attr : Gl_herness.reflected_attribute) ->
         n + attribute_size attr.source_attribute.attribute_type)
      0
      attributes
  in
  let data = vertex_data_for_scene scene in
  if stride_floats = 0 then failwith "Scene program has no vertex attributes";
  if Array.length data mod stride_floats <> 0
  then failwith "Scene vertex data does not match its reflected layout";
  let expected_vertex_count = if scene = Textured then 6 else vertex_count in
  if Array.length data / stride_floats <> expected_vertex_count
  then failwith "Scene vertex data has an unexpected vertex count";
  let vao = Gl_herness.create_vertex_array gl in
  Gl_herness.bind_vertex_array gl vao;
  let vbo = Gl_herness.create_buffer gl in
  Gl_herness.bind_buffer gl Gl_herness.array_buffer vbo;
  Gl_herness.buffer_data_f32
    gl
    Gl_herness.array_buffer
    (Js.Typed_array.Float32Array.make data)
    Gl_herness.static_draw;
  let offset = ref 0 in
  List.iter
    (fun (attr : Gl_herness.reflected_attribute) ->
       match attr.attribute_location with
       | None ->
         failwith
           ("Scene attribute was optimized out: " ^ attr.source_attribute.attribute_name)
       | Some location ->
         let components = attribute_size attr.source_attribute.attribute_type in
         Gl_herness.enable_vertex_attrib_array gl location;
         Gl_herness.vertex_attrib_pointer
           gl
           location
           components
           Gl_herness.float_type
           false
           (stride_floats * 4)
           (!offset * 4);
         offset := !offset + components)
    attributes;
  let uniform_location name =
    Option.bind
      (List.find_opt
         (fun (binding : Gl_herness.reflected_uniform) ->
            binding.source_uniform.uniform_name = name)
         prog.uniforms)
      (fun binding -> binding.uniform_location)
  in
  let sampler_locs =
    List.filter_map
      (fun (binding : Gl_herness.reflected_uniform) ->
         match binding.source_uniform.uniform_type, binding.uniform_location with
         | Sampler2d, Some location -> Some location
         | Sampler2d, None -> None
         | _, _ -> None)
      prog.uniforms
  in
  let texture = if sampler_locs <> [] then Some (make_checker_texture gl) else None in
  Gl_herness.enable gl Gl_herness.depth_test;
  { program = prog
  ; vao
  ; mvp_loc =
      (uniform_location "u_mvp"
       |> fun x ->
       match x with
       | Some _ -> x
       | None -> uniform_location "mvp")
  ; time_loc =
      (uniform_location "u_time"
       |> fun x ->
       match x with
       | Some _ -> x
       | None -> uniform_location "time")
  ; model_loc =
      (uniform_location "u_model"
       |> fun x ->
       match x with
       | Some _ -> x
       | None -> uniform_location "model")
  ; camera_pos_loc = uniform_location "u_camera_pos"
  ; light_dir_loc = uniform_location "u_light_dir"
  ; rim_power_loc = uniform_location "u_rim_power"
  ; sampler_locs
  ; texture
  ; vertex_count = Array.length data / stride_floats
  }
;;

let get_gpu gl scene =
  match List.find_opt (fun (g, s, _) -> g == gl && s = scene) !gpu_cache with
  | Some (_, _, gpu) -> gpu
  | None ->
    let gpu = setup gl scene in
    gpu_cache := (gl, scene, gpu) :: !gpu_cache;
    gpu
;;

let webgl_uniform_activity gl scene =
  let gpu = get_gpu gl scene in
  List.map
    (fun (binding : Gl_herness.reflected_uniform) ->
       binding.source_uniform.uniform_name, Option.is_some binding.uniform_location)
    gpu.program.uniforms
;;

(* ------------------------------------------------------------------ *)
(* Frame                                                               *)
(* ------------------------------------------------------------------ *)

let render_frame
      ?(yaw = 0.0)
      ?(pitch = 0.0)
      ?(zoom = 1.0)
      gl
      ~scene
      ~width
      ~height
      ~angle
      ~time
  =
  let gpu = get_gpu gl scene in
  Gl_herness.use_program gl gpu.program.handle;
  Option.iter
    (fun loc ->
       Gl_herness.uniform_matrix_4fv
         gl
         loc
         false
         (Js.Typed_array.Float32Array.make (mvp_for ~yaw ~pitch ~zoom angle)))
    gpu.mvp_loc;
  Option.iter
    (fun loc ->
       Gl_herness.uniform_matrix_4fv
         gl
         loc
         false
         (Js.Typed_array.Float32Array.make (model_for ~yaw ~pitch angle)))
    gpu.model_loc;
  Option.iter (fun loc -> Gl_herness.uniform_1f gl loc time) gpu.time_loc;
  Option.iter
    (fun loc ->
       Gl_herness.uniform_3fv
         gl
         loc
         (Js.Typed_array.Float32Array.make [| 0.0; 0.0; 3.0 |]))
    gpu.camera_pos_loc;
  Option.iter
    (fun loc ->
       Gl_herness.uniform_3fv
         gl
         loc
         (Js.Typed_array.Float32Array.make [| 0.4; 0.8; 1.0 |]))
    gpu.light_dir_loc;
  Option.iter (fun loc -> Gl_herness.uniform_1f gl loc 3.0) gpu.rim_power_loc;
  (match gpu.texture with
   | Some texture ->
     List.iteri
       (fun unit loc ->
          Gl_herness.active_texture gl (Gl_herness.texture0 + unit);
          Gl_herness.bind_texture gl Gl_herness.texture_2d texture;
          Gl_herness.uniform_1i gl loc unit)
       gpu.sampler_locs
   | None -> ());
  Gl_herness.bind_vertex_array gl gpu.vao;
  Gl_herness.viewport gl 0 0 width height;
  Gl_herness.clear_color gl 0.05 0.05 0.08 1.0;
  Gl_herness.clear gl (Gl_herness.color_buffer_bit lor Gl_herness.depth_buffer_bit);
  Gl_herness.draw_arrays gl Gl_herness.triangles 0 gpu.vertex_count;
  Gl_herness.read_center_pixel gl ~width ~height
;;
