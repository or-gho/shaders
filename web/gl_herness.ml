open Webapi.Dom
open Shaders_of_ocaml

type gl
type gl_shader
type gl_program
type gl_buffer
type gl_vao
type gl_uniform_location
type gl_texture
type webgl_active_info
type navigator
type clipboard

external set_window_property : 'a -> string -> 'b -> unit = "" [@@mel.set_index]
external get_navigator : 'a -> navigator = "navigator" [@@mel.get]
external get_clipboard : navigator -> clipboard Js.Nullable.t = "clipboard" [@@mel.get]

external write_text : string -> (clipboard[@mel.this]) -> unit Js.Promise.t = "writeText"
[@@mel.send]

type reflected_attribute =
  { source_attribute : attribute
  ; attribute_location : int option
  }

type reflected_uniform =
  { source_uniform : uniform
  ; uniform_location : gl_uniform_location option
  }

type linked_program =
  { handle : gl_program
  ; attributes : reflected_attribute list
  ; uniforms : reflected_uniform list
  }

external get_webgl2 : Element.t -> (_[@mel.as "webgl2"]) -> gl Js.nullable = "getContext"
[@@mel.send]

external create_shader : gl -> int -> gl_shader = "createShader" [@@mel.send]
external shader_source : gl -> gl_shader -> string -> unit = "shaderSource" [@@mel.send]
external compile_shader : gl -> gl_shader -> unit = "compileShader" [@@mel.send]

external get_shader_parameter : gl -> gl_shader -> int -> bool = "getShaderParameter"
[@@mel.send]

external get_shader_info_log : gl -> gl_shader -> string = "getShaderInfoLog" [@@mel.send]
external create_program : gl -> gl_program = "createProgram" [@@mel.send]

external attach_shader : gl -> gl_program -> gl_shader -> unit = "attachShader"
[@@mel.send]

external link_program : gl -> gl_program -> unit = "linkProgram" [@@mel.send]

external get_program_parameter : gl -> gl_program -> int -> bool = "getProgramParameter"
[@@mel.send]

external get_program_parameter_int
  :  gl
  -> gl_program
  -> int
  -> int
  = "getProgramParameter"
[@@mel.send]

external get_program_info_log : gl -> gl_program -> string = "getProgramInfoLog"
[@@mel.send]

external use_program : gl -> gl_program -> unit = "useProgram" [@@mel.send]

external get_attrib_location : gl -> gl_program -> string -> int = "getAttribLocation"
[@@mel.send]

external get_uniform_location
  :  gl
  -> gl_program
  -> string
  -> gl_uniform_location Js.nullable
  = "getUniformLocation"
[@@mel.send]

external get_active_attrib
  :  gl
  -> gl_program
  -> int
  -> webgl_active_info Js.nullable
  = "getActiveAttrib"
[@@mel.send]

external get_active_uniform
  :  gl
  -> gl_program
  -> int
  -> webgl_active_info Js.nullable
  = "getActiveUniform"
[@@mel.send]

external active_info_type : webgl_active_info -> int = "type" [@@mel.get]
external active_info_name : webgl_active_info -> string = "name" [@@mel.get]

external uniform_1f : gl -> gl_uniform_location -> float -> unit = "uniform1f"
[@@mel.send]

external uniform_1i : gl -> gl_uniform_location -> int -> unit = "uniform1i" [@@mel.send]
external create_texture : gl -> gl_texture Js.nullable = "createTexture" [@@mel.send]
external active_texture : gl -> int -> unit = "activeTexture" [@@mel.send]
external bind_texture : gl -> int -> gl_texture -> unit = "bindTexture" [@@mel.send]
external tex_parameter_i : gl -> int -> int -> int -> unit = "texParameteri" [@@mel.send]

external tex_image_2d
  :  gl
  -> int
  -> int
  -> int
  -> int
  -> int
  -> int
  -> int
  -> int
  -> Js.Typed_array.Uint8Array.t
  -> unit
  = "texImage2D"
[@@mel.send]

external uniform_matrix_4fv
  :  gl
  -> gl_uniform_location
  -> bool
  -> Js.Typed_array.Float32Array.t
  -> unit
  = "uniformMatrix4fv"
[@@mel.send]

external uniform_3fv
  :  gl
  -> gl_uniform_location
  -> Js.Typed_array.Float32Array.t
  -> unit
  = "uniform3fv"
[@@mel.send]

external clear_color : gl -> float -> float -> float -> float -> unit = "clearColor"
[@@mel.send]

external enable : gl -> int -> unit = "enable" [@@mel.send]
external clear : gl -> int -> unit = "clear" [@@mel.send]
external draw_arrays : gl -> int -> int -> int -> unit = "drawArrays" [@@mel.send]

external read_pixels
  :  gl
  -> int
  -> int
  -> int
  -> int
  -> int
  -> int
  -> Js.Typed_array.Uint8Array.t
  -> unit
  = "readPixels"
[@@mel.send]

external viewport : gl -> int -> int -> int -> int -> unit = "viewport" [@@mel.send]
external create_vertex_array : gl -> gl_vao = "createVertexArray" [@@mel.send]
external bind_vertex_array : gl -> gl_vao -> unit = "bindVertexArray" [@@mel.send]
external create_buffer : gl -> gl_buffer = "createBuffer" [@@mel.send]
external bind_buffer : gl -> int -> gl_buffer -> unit = "bindBuffer" [@@mel.send]

external buffer_data_f32
  :  gl
  -> int
  -> Js.Typed_array.Float32Array.t
  -> int
  -> unit
  = "bufferData"
[@@mel.send]

external enable_vertex_attrib_array : gl -> int -> unit = "enableVertexAttribArray"
[@@mel.send]

external vertex_attrib_pointer
  :  gl
  -> int
  -> int
  -> int
  -> bool
  -> int
  -> int
  -> unit
  = "vertexAttribPointer"
[@@mel.send]

(* WebGL2 constants *)
let vertex_shader = 0x8B31
let fragment_shader = 0x8B30
let compile_status = 0x8B81
let link_status = 0x8B82
let color_buffer_bit = 0x00004000
let depth_buffer_bit = 0x00000100
let depth_test = 0x0B71
let triangles = 0x0004
let rgba = 0x1908
let unsigned_byte = 0x1401
let array_buffer = 0x8892
let static_draw = 0x88E4
let float_type = 0x1406
let active_attributes = 0x8B89
let active_uniforms = 0x8B86
let texture_2d = 0x0DE1
let texture0 = 0x84C0
let texture_min_filter = 0x2801
let texture_mag_filter = 0x2800
let texture_wrap_s = 0x2802
let texture_wrap_t = 0x2803
let linear = 0x2601
let clamp_to_edge = 0x812F

let gl_type_of_shader_type = function
  | Float -> 0x1406
  | Int -> 0x1404
  | UInt -> 0x1405
  | Bool -> 0x8B56
  | Vec2 -> 0x8B50
  | Vec3 -> 0x8B51
  | Vec4 -> 0x8B52
  | IVec2 -> 0x8B53
  | IVec3 -> 0x8B54
  | IVec4 -> 0x8B55
  | UVec2 -> 0x8DC6
  | UVec3 -> 0x8DC7
  | UVec4 -> 0x8DC8
  | BVec2 -> 0x8B57
  | BVec3 -> 0x8B58
  | BVec4 -> 0x8B59
  | Mat2 -> 0x8B5A
  | Mat3 -> 0x8B5B
  | Mat4 -> 0x8B5C
  | Sampler2d -> 0x8B5E
  | Sampler3d -> 0x8B5F
  | Sampler_cube -> 0x8B60
  | Sampler2d_array -> 0x8DC1
  | Sampler2d_shadow -> 0x8B62
  | Isampler2d -> 0x8DCA
  | Usampler2d -> 0x8DD2
;;

let active_info_list get_info gl program count =
  List.init count (fun index ->
    match Js.Nullable.toOption (get_info gl program index) with
    | Some info -> active_info_name info, active_info_type info
    | None -> failwith "WebGL returned a missing active interface record")
;;

let reflect_program gl handle (source : program) =
  let active_attrs =
    active_info_list
      get_active_attrib
      gl
      handle
      (get_program_parameter_int gl handle active_attributes)
  in
  let active_unifs =
    active_info_list
      get_active_uniform
      gl
      handle
      (get_program_parameter_int gl handle active_uniforms)
  in
  let attributes =
    List.map
      (fun (source_attribute : attribute) ->
         match List.assoc_opt source_attribute.attribute_name active_attrs with
         | None -> { source_attribute; attribute_location = None }
         | Some actual_type ->
           let expected_type = gl_type_of_shader_type source_attribute.attribute_type in
           if actual_type <> expected_type
           then
             failwith
               (Printf.sprintf
                  "Attribute %S has WebGL type 0x%x, expected 0x%x"
                  source_attribute.attribute_name
                  actual_type
                  expected_type);
           let location = get_attrib_location gl handle source_attribute.attribute_name in
           if location <> source_attribute.location
           then
             failwith
               (Printf.sprintf
                  "Attribute %S linked at location %d, expected %d"
                  source_attribute.attribute_name
                  location
                  source_attribute.location);
           { source_attribute; attribute_location = Some location })
      source.attributes
  in
  let uniforms =
    List.map
      (fun (source_uniform : uniform) ->
         match List.assoc_opt source_uniform.uniform_name active_unifs with
         | None -> { source_uniform; uniform_location = None }
         | Some actual_type ->
           let expected_type = gl_type_of_shader_type source_uniform.uniform_type in
           if actual_type <> expected_type
           then
             failwith
               (Printf.sprintf
                  "Uniform %S has WebGL type 0x%x, expected 0x%x"
                  source_uniform.uniform_name
                  actual_type
                  expected_type);
           let location =
             Js.Nullable.toOption
               (get_uniform_location gl handle source_uniform.uniform_name)
           in
           (match location with
            | Some _ -> ()
            | None ->
              failwith
                ("Active uniform has no WebGL location: " ^ source_uniform.uniform_name));
           { source_uniform; uniform_location = location })
      source.uniforms
  in
  { handle; attributes; uniforms }
;;

let compile_and_link gl (source : program) =
  let compile kind src =
    let sh = create_shader gl kind in
    shader_source gl sh src;
    compile_shader gl sh;
    if not (get_shader_parameter gl sh compile_status)
    then
      failwith
        ("Shader compile error:\n" ^ get_shader_info_log gl sh ^ "\nSource:\n" ^ src);
    sh
  in
  let vs = compile vertex_shader source.vertex in
  let fs = compile fragment_shader source.fragment in
  let prog = create_program gl in
  attach_shader gl prog vs;
  attach_shader gl prog fs;
  link_program gl prog;
  if not (get_program_parameter gl prog link_status)
  then failwith ("Program link error:\n" ^ get_program_info_log gl prog);
  reflect_program gl prog source
;;

let read_center_pixel gl ~width ~height =
  let buf = Js.Typed_array.Uint8Array.fromLength 4 in
  read_pixels gl (width / 2) (height / 2) 1 1 rgba unsigned_byte buf;
  ( Js.Typed_array.Uint8Array.unsafe_get buf 0
  , Js.Typed_array.Uint8Array.unsafe_get buf 1
  , Js.Typed_array.Uint8Array.unsafe_get buf 2
  , Js.Typed_array.Uint8Array.unsafe_get buf 3 )
;;

(* ------------------------------------------------------------------ *)
(* Declarative resource helpers                                        *)
(* ------------------------------------------------------------------ *)

let attribute_component_count = function
  | Vec2 -> 2
  | Vec3 -> 3
  | Vec4 -> 4
  | _ -> failwith "Scene attributes must be float vec2, vec3, or vec4"
;;

let create_rgba_texture
      gl
      ~width
      ~height
      ?(filter = linear)
      ?(wrap = clamp_to_edge)
      pixels
  =
  if Js.Typed_array.Uint8Array.length pixels <> width * height * 4
  then failwith "RGBA texture pixels must contain width * height * 4 texels";
  let texture =
    match Js.Nullable.toOption (create_texture gl) with
    | Some texture -> texture
    | None -> failwith "WebGL failed to create texture"
  in
  bind_texture gl texture_2d texture;
  tex_parameter_i gl texture_2d texture_min_filter filter;
  tex_parameter_i gl texture_2d texture_mag_filter filter;
  tex_parameter_i gl texture_2d texture_wrap_s wrap;
  tex_parameter_i gl texture_2d texture_wrap_t wrap;
  tex_image_2d gl texture_2d 0 rgba width height 0 rgba unsigned_byte pixels;
  texture
;;

let create_interleaved_mesh gl attributes ~data ~expected_vertex_count =
  let attributes =
    List.sort
      (fun (a : reflected_attribute) (b : reflected_attribute) ->
         Stdlib.compare a.source_attribute.location b.source_attribute.location)
      attributes
  in
  let stride_floats =
    List.fold_left
      (fun n (attr : reflected_attribute) ->
         n + attribute_component_count attr.source_attribute.attribute_type)
      0
      attributes
  in
  if stride_floats = 0 then failwith "Scene program has no vertex attributes";
  if Array.length data mod stride_floats <> 0
  then failwith "Scene vertex data does not match its reflected layout";
  if Array.length data / stride_floats <> expected_vertex_count
  then failwith "Scene vertex data has an unexpected vertex count";
  let vao = create_vertex_array gl in
  bind_vertex_array gl vao;
  let vbo = create_buffer gl in
  bind_buffer gl array_buffer vbo;
  buffer_data_f32 gl array_buffer (Js.Typed_array.Float32Array.make data) static_draw;
  let offset = ref 0 in
  List.iter
    (fun (attr : reflected_attribute) ->
       match attr.attribute_location with
       | None ->
         failwith
           ("Scene attribute was optimized out: " ^ attr.source_attribute.attribute_name)
       | Some location ->
         let components =
           attribute_component_count attr.source_attribute.attribute_type
         in
         enable_vertex_attrib_array gl location;
         vertex_attrib_pointer
           gl
           location
           components
           float_type
           false
           (stride_floats * 4)
           (!offset * 4);
         offset := !offset + components)
    attributes;
  vao, Array.length data / stride_floats
;;

let uniform_loc (prog : linked_program) (name : string) : gl_uniform_location option =
  Option.bind
    (List.find_opt
       (fun (binding : reflected_uniform) -> binding.source_uniform.uniform_name = name)
       prog.uniforms)
    (fun binding -> binding.uniform_location)
;;

let uniform_loc_any (prog : linked_program) (names : string list)
  : gl_uniform_location option
  =
  List.fold_left
    (fun acc name ->
       match acc with
       | Some _ -> acc
       | None -> uniform_loc prog name)
    None
    names
;;

let sampler2d_locations (prog : linked_program) : gl_uniform_location list =
  List.filter_map
    (fun (binding : reflected_uniform) ->
       match binding.source_uniform.uniform_type, binding.uniform_location with
       | Sampler2d, Some location -> Some location
       | _, _ -> None)
    prog.uniforms
;;

let expose_render_frame render_frame =
  set_window_property window "__renderFrame" render_frame
;;

let copy_source text =
  match Js.Nullable.toOption (get_clipboard (get_navigator window)) with
  | None -> Option.none
  | Some clipboard -> Option.some (write_text text clipboard)
;;
