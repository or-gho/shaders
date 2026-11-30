open Webapi.Dom
open Shaders_of_ocaml

(* Raw WebGL2 handles. All values are opaque; callers must not inspect them. *)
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

val set_window_property : 'a -> string -> 'b -> unit
val get_navigator : 'a -> navigator
val get_clipboard : navigator -> clipboard Js.Nullable.t
val write_text : string -> clipboard -> unit Js.Promise.t

(* Host-side reflection of a linked program: the compiler's declared
   attributes/uniforms cross-checked against what the GL driver actually
   kept active after linking. *)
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

val get_webgl2 : Element.t -> gl Js.nullable
val create_shader : gl -> int -> gl_shader
val shader_source : gl -> gl_shader -> string -> unit
val compile_shader : gl -> gl_shader -> unit
val get_shader_parameter : gl -> gl_shader -> int -> bool
val get_shader_info_log : gl -> gl_shader -> string
val create_program : gl -> gl_program
val attach_shader : gl -> gl_program -> gl_shader -> unit
val link_program : gl -> gl_program -> unit
val get_program_parameter : gl -> gl_program -> int -> bool
val get_program_parameter_int : gl -> gl_program -> int -> int
val get_program_info_log : gl -> gl_program -> string
val use_program : gl -> gl_program -> unit
val get_attrib_location : gl -> gl_program -> string -> int
val get_uniform_location : gl -> gl_program -> string -> gl_uniform_location Js.nullable
val get_active_attrib : gl -> gl_program -> int -> webgl_active_info Js.nullable
val get_active_uniform : gl -> gl_program -> int -> webgl_active_info Js.nullable
val active_info_type : webgl_active_info -> int
val active_info_name : webgl_active_info -> string
val uniform_1f : gl -> gl_uniform_location -> float -> unit
val uniform_1i : gl -> gl_uniform_location -> int -> unit
val create_texture : gl -> gl_texture Js.nullable
val active_texture : gl -> int -> unit
val bind_texture : gl -> int -> gl_texture -> unit
val tex_parameter_i : gl -> int -> int -> int -> unit

val tex_image_2d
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

val uniform_matrix_4fv
  :  gl
  -> gl_uniform_location
  -> bool
  -> Js.Typed_array.Float32Array.t
  -> unit

val uniform_3fv : gl -> gl_uniform_location -> Js.Typed_array.Float32Array.t -> unit
val clear_color : gl -> float -> float -> float -> float -> unit
val enable : gl -> int -> unit
val clear : gl -> int -> unit
val draw_arrays : gl -> int -> int -> int -> unit

val read_pixels
  :  gl
  -> int
  -> int
  -> int
  -> int
  -> int
  -> int
  -> Js.Typed_array.Uint8Array.t
  -> unit

val viewport : gl -> int -> int -> int -> int -> unit
val create_vertex_array : gl -> gl_vao
val bind_vertex_array : gl -> gl_vao -> unit
val create_buffer : gl -> gl_buffer
val bind_buffer : gl -> int -> gl_buffer -> unit
val buffer_data_f32 : gl -> int -> Js.Typed_array.Float32Array.t -> int -> unit
val enable_vertex_attrib_array : gl -> int -> unit
val vertex_attrib_pointer : gl -> int -> int -> int -> bool -> int -> int -> unit

(* WebGL2 constants *)
val vertex_shader : int
val fragment_shader : int
val compile_status : int
val link_status : int
val color_buffer_bit : int
val depth_buffer_bit : int
val depth_test : int
val triangles : int
val rgba : int
val unsigned_byte : int
val array_buffer : int
val static_draw : int
val float_type : int
val active_attributes : int
val active_uniforms : int
val texture_2d : int
val texture0 : int
val texture_min_filter : int
val texture_mag_filter : int
val texture_wrap_s : int
val texture_wrap_t : int
val linear : int
val clamp_to_edge : int

(** Compile [source] for [gl] and reflect it into a [linked_program].
    Fails with [failwith] if either stage fails to compile or the program
    fails to link; also fails if a declared attribute/uniform's GL type
    differs from its shader type, or an attribute's linked location
    differs from its declared location. *)
val compile_and_link : gl -> program -> linked_program

(** Read the RGBA value of the single pixel at the canvas centre.
    [width]/[height] are the drawing-buffer dimensions. *)
val read_center_pixel : gl -> width:int -> height:int -> int * int * int * int

(** Create a 2D texture from tightly packed RGBA8 pixels.

    Preconditions:
    - [pixels] contains exactly [width * height * 4] elements
      ([Uint8Array.length pixels = width * height * 4]).

    Postconditions:
    - The texture is bound to [texture_2d] on the active texture unit,
      configured with [filter] for MIN/MAG filtering and [wrap] for
      WRAP_S/WRAP_T, and its storage uploaded via [texImage2D].
    - Returns a live [gl_texture]; raises [Failure] if the driver
      returns null. *)
val create_rgba_texture
  :  gl
  -> width:int
  -> height:int
  -> ?filter:int
  -> ?wrap:int
  -> Js.Typed_array.Uint8Array.t
  -> gl_texture

(** Build an interleaved vertex buffer + VAO from reflected attributes.

    Preconditions:
    - [attributes] are the program's reflected attributes; their
      [source_attribute.location] values determine buffer order (sorted
      ascending) and their [attribute_location] must all be [Some]
      (an attribute optimized out by the linker fails).
    - [data] is tightly packed floats; its length must be a multiple of
      the summed attribute component count, and
      [Array.length data / stride] must equal [expected_vertex_count].
    - Each attribute's [source_attribute.attribute_type] must be
      [Vec2], [Vec3], or [Vec4] (float vectors only).

    Postconditions:
    - A VAO is created, bound, populated with one VBO holding [data]
      ([STATIC_DRAW]), and each attribute is enabled and pointed at its
      byte offset within the shared stride.
    - Returns [(vao, vertex_count)] where [vertex_count] equals
      [expected_vertex_count]. *)
val create_interleaved_mesh
  :  gl
  -> reflected_attribute list
  -> data:float array
  -> expected_vertex_count:int
  -> gl_vao * int

(** Look up the GL uniform location recorded for [name] in [prog], or
    [None] if the program does not declare an active uniform with that
    name. *)
val uniform_loc : linked_program -> string -> gl_uniform_location option

(** [uniform_loc] over a priority-ordered name list: returns the location
    of the first name that resolves, else [None]. *)
val uniform_loc_any : linked_program -> string list -> gl_uniform_location option

(** GL locations of every active [Sampler2d] uniform in [prog], in
    declaration order. Used to bind texture units for sampler uniforms. *)
val sampler2d_locations : linked_program -> gl_uniform_location list

val expose_render_frame : 'a -> unit
val copy_source : string -> unit Js.Promise.t option
