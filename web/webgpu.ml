open Shaders_of_ocaml

let ( let* ) p f = Js.Promise.then_ f p

(* Opaque WebGPU handles. *)
type navigator
type navigator_gpu
type adapter
type device
type shader_module
type compilation_info
type compilation_message
type render_pipeline
type gpu_buffer
type gpu_texture
type texture_view
type bind_group
type bind_group_layout
type command_encoder
type render_pass_encoder
type command_buffer
type queue
type gpu_error
type gpu_sampler
type bind_group_entry
type gpu_canvas_context

let buffer_usage_map_read = 0x0001
let buffer_usage_copy_src = 0x0004
let buffer_usage_copy_dst = 0x0008
let buffer_usage_vertex = 0x0020
let buffer_usage_uniform = 0x0040
let texture_usage_copy_src = 0x01
let texture_usage_copy_dst = 0x02
let texture_usage_binding = 0x04
let texture_usage_render_attachment = 0x10
let map_mode_read = 0x0001

external get_navigator : 'a -> navigator = "navigator" [@@mel.get]
external get_gpu : navigator -> navigator_gpu Js.nullable = "gpu" [@@mel.get]

external preferred_canvas_format
  :  navigator_gpu
  -> unit
  -> string
  = "getPreferredCanvasFormat"
[@@mel.send]

external request_adapter
  :  navigator_gpu
  -> unit
  -> adapter Js.nullable Js.Promise.t
  = "requestAdapter"
[@@mel.send]

external request_device
  :  adapter
  -> unit
  -> device Js.nullable Js.Promise.t
  = "requestDevice"
[@@mel.send]

external create_shader_module : device -> 'a -> shader_module = "createShaderModule"
[@@mel.send]

external get_compilation_info
  :  shader_module
  -> unit
  -> compilation_info Js.Promise.t
  = "getCompilationInfo"
[@@mel.send]

external compilation_messages : compilation_info -> compilation_message array = "messages"
[@@mel.get]

external message_type : compilation_message -> string = "type" [@@mel.get]
external message_line_num : compilation_message -> int = "lineNum" [@@mel.get]
external message_line_pos : compilation_message -> int = "linePos" [@@mel.get]
external message_text : compilation_message -> string = "message" [@@mel.get]

external vertex_state
  :  module_:(shader_module[@mel.as "module"])
  -> entryPoint:string
  -> buffers:'a
  -> 'b
  = ""
[@@mel.obj]

external fragment_state
  :  module_:(shader_module[@mel.as "module"])
  -> entryPoint:string
  -> targets:'a
  -> 'b
  = ""
[@@mel.obj]

external create_render_pipeline : device -> 'a -> render_pipeline = "createRenderPipeline"
[@@mel.send]

external push_error_scope : device -> string -> unit = "pushErrorScope" [@@mel.send]

external pop_error_scope
  :  device
  -> unit
  -> gpu_error Js.nullable Js.Promise.t
  = "popErrorScope"
[@@mel.send]

external gpu_error_message : gpu_error -> string = "message" [@@mel.get]
external create_buffer : device -> 'a -> gpu_buffer = "createBuffer" [@@mel.send]
external get_queue : device -> queue = "queue" [@@mel.get]

external write_buffer : queue -> gpu_buffer -> int -> 'a -> unit = "writeBuffer"
[@@mel.send]

external create_texture : device -> 'a -> gpu_texture = "createTexture" [@@mel.send]
external create_sampler : device -> 'a -> gpu_sampler = "createSampler" [@@mel.send]

external make_bind_group_entry : binding:int -> resource:'a -> bind_group_entry = ""
[@@mel.obj]

external write_texture
  :  queue
  -> 'a
  -> Js.Typed_array.Uint8Array.t
  -> 'b
  -> 'c
  -> unit
  = "writeTexture"
[@@mel.send]

external create_view : gpu_texture -> unit -> texture_view = "createView" [@@mel.send]
external create_bind_group : device -> 'a -> bind_group = "createBindGroup" [@@mel.send]

external get_bind_group_layout
  :  render_pipeline
  -> int
  -> bind_group_layout
  = "getBindGroupLayout"
[@@mel.send]

external create_texture_view : gpu_texture -> unit -> texture_view = "createView"
[@@mel.send]

external get_webgpu_context
  :  Webapi.Dom.Element.t
  -> string
  -> gpu_canvas_context Js.Nullable.t
  = "getContext"
[@@mel.send]

external configure_canvas_context : gpu_canvas_context -> 'a -> unit = "configure"
[@@mel.send]

external get_current_texture
  :  gpu_canvas_context
  -> unit
  -> gpu_texture
  = "getCurrentTexture"
[@@mel.send]

external create_command_encoder
  :  device
  -> unit
  -> command_encoder
  = "createCommandEncoder"
[@@mel.send]

external begin_render_pass
  :  command_encoder
  -> 'a
  -> render_pass_encoder
  = "beginRenderPass"
[@@mel.send]

external set_pipeline : render_pass_encoder -> render_pipeline -> unit = "setPipeline"
[@@mel.send]

external set_vertex_buffer
  :  render_pass_encoder
  -> int
  -> gpu_buffer
  -> unit
  = "setVertexBuffer"
[@@mel.send]

external set_bind_group
  :  render_pass_encoder
  -> int
  -> bind_group
  -> unit
  = "setBindGroup"
[@@mel.send]

external draw : render_pass_encoder -> int -> unit -> unit = "draw" [@@mel.send]
external end_pass : render_pass_encoder -> unit -> unit = "end" [@@mel.send]

external copy_texture_to_buffer
  :  command_encoder
  -> 'a
  -> 'b
  -> 'c
  -> unit
  = "copyTextureToBuffer"
[@@mel.send]

external finish : command_encoder -> unit -> command_buffer = "finish" [@@mel.send]
external submit : queue -> command_buffer array -> unit = "submit" [@@mel.send]

external map_async : gpu_buffer -> int -> unit -> unit Js.Promise.t = "mapAsync"
[@@mel.send]

external get_mapped_range : gpu_buffer -> unit -> Js.arrayBuffer = "getMappedRange"
[@@mel.send]

external unmap : gpu_buffer -> unit -> unit = "unmap" [@@mel.send]
external destroy_buffer : gpu_buffer -> unit -> unit = "destroy" [@@mel.send]
external destroy_texture : gpu_texture -> unit -> unit = "destroy" [@@mel.send]

(* Frame type for render_frame. *)
type frame =
  { vertex_source : string
  ; fragment_source : string
  ; attributes : attribute list
  ; uniforms : uniform list
  ; bindings : resource_binding list
  ; vertex_data : Js.Typed_array.Float32Array.t
  ; mvp : Js.Typed_array.Float32Array.t
  ; model : Js.Typed_array.Float32Array.t
  ; camera_pos : Js.Typed_array.Float32Array.t
  ; light_dir : Js.Typed_array.Float32Array.t
  ; rim_power : float
  ; time : float
  ; width : int
  ; height : int
  }

let device_cache : device Js.Promise.t option ref = ref None

let available () =
  Js.Nullable.toOption (get_gpu (get_navigator Webapi.Dom.window)) <> None
;;

let get_device () : device Js.Promise.t =
  match !device_cache with
  | Some promise -> promise
  | None ->
    let p =
      match Js.Nullable.toOption (get_gpu (get_navigator Webapi.Dom.window)) with
      | None -> failwith "WebGPU is unavailable in this browser"
      | Some gpu ->
        let* adapter = request_adapter gpu () in
        (match Js.Nullable.toOption adapter with
         | None -> failwith "WebGPU did not provide an adapter"
         | Some adapter ->
           let* device = request_device adapter () in
           (match Js.Nullable.toOption device with
            | Some device -> Js.Promise.resolve device
            | None -> failwith "WebGPU did not provide a device"))
    in
    device_cache := Some p;
    p
;;

let align_to n alignment = (n + alignment - 1) / alignment * alignment
let pipeline_cache : (string, render_pipeline) Hashtbl.t = Hashtbl.create 8

let checked_shader_module device code label =
  let module_ = create_shader_module device [%mel.obj { code }] in
  let* info = get_compilation_info module_ () in
  let errors =
    Array.to_list (compilation_messages info)
    |> List.filter (fun msg -> message_type msg = "error")
  in
  match errors with
  | [] -> Js.Promise.resolve module_
  | messages ->
    let details =
      List.map
        (fun msg ->
           Printf.sprintf
             "%d:%d %s"
             (message_line_num msg)
             (message_line_pos msg)
             (message_text msg))
        messages
      |> String.concat "\n"
    in
    failwith (label ^ " WGSL compilation failed:\n" ^ details)
;;

let create_pipeline device (frame : frame) ~target_format =
  let cache_key =
    frame.vertex_source ^ "\000" ^ frame.fragment_source ^ "\000" ^ target_format
  in
  match Hashtbl.find_opt pipeline_cache cache_key with
  | Some pipeline -> Js.Promise.resolve pipeline
  | None ->
    let* vertex_module = checked_shader_module device frame.vertex_source "Vertex" in
    let* fragment_module =
      checked_shader_module device frame.fragment_source "Fragment"
    in
    let attrs =
      List.sort (fun a b -> Stdlib.compare a.location b.location) frame.attributes
    in
    let attributes =
      List.map
        (fun attr ->
           let format =
             match attr.attribute_type with
             | Vec2 -> "float32x2"
             | Vec3 -> "float32x3"
             | _ ->
               failwith
                 (Printf.sprintf "WebGPU attribute %d must be vec2 or vec3" attr.location)
           in
           let offset =
             List.fold_left
               (fun n prior ->
                  n
                  +
                  match prior.attribute_type with
                  | Vec2 -> 8
                  | Vec3 -> 12
                  | _ -> failwith "Unsupported WebGPU attribute type")
               0
               (List.filter (fun prior -> prior.location < attr.location) attrs)
           in
           [%mel.obj { shaderLocation = attr.location; offset; format }])
        attrs
    in
    let array_stride =
      List.fold_left
        (fun n attr ->
           n
           +
           match attr.attribute_type with
           | Vec2 -> 8
           | Vec3 -> 12
           | _ -> failwith "Unsupported WebGPU attribute type")
        0
        attrs
    in
    let buffer_layout =
      [%mel.obj
        { arrayStride = array_stride
        ; stepMode = "vertex"
        ; attributes = Array.of_list attributes
        }]
    in
    let vertex =
      vertex_state ~module_:vertex_module ~entryPoint:"main" ~buffers:[| buffer_layout |]
    in
    let color_target = [%mel.obj { format = target_format }] in
    let fragment =
      fragment_state
        ~module_:fragment_module
        ~entryPoint:"main"
        ~targets:[| color_target |]
    in
    let primitive = [%mel.obj { topology = "triangle-list" }] in
    let depth_stencil =
      [%mel.obj
        { format = "depth24plus"; depthWriteEnabled = true; depthCompare = "less" }]
    in
    let descriptor =
      [%mel.obj
        { layout = "auto"; vertex; fragment; primitive; depthStencil = depth_stencil }]
    in
    push_error_scope device "validation";
    let pipeline = create_render_pipeline device descriptor in
    let* validation_error = pop_error_scope device () in
    (match Js.Nullable.toOption validation_error with
     | Some err ->
       failwith ("WebGPU render pipeline validation failed: " ^ gpu_error_message err)
     | None ->
       Hashtbl.replace pipeline_cache cache_key pipeline;
       Js.Promise.resolve pipeline)
;;

(* WGSL uniform-address-space member layout: (alignment, size) in bytes.
   The generated `struct Uniforms` relies on natural WGSL member layout, so
   the host buffer must place each member at the same offset. *)
let wgsl_member_layout (ty : shader_type) =
  match ty with
  | Float | Int | UInt | Bool -> 4, 4
  | Vec2 -> 8, 8
  | Vec3 -> 16, 12
  | Vec4 -> 16, 16
  | Mat2 -> 8, 16
  | Mat3 -> 16, 48
  | Mat4 -> 16, 64
  | Sampler2d
  | Sampler3d
  | Sampler_cube
  | Sampler2d_array
  | Sampler2d_shadow
  | Isampler2d
  | Usampler2d -> failwith "WebGPU scene runner does not pack sampler uniforms"
  | IVec2 | IVec3 | IVec4 | UVec2 | UVec3 | UVec4 | BVec2 | BVec3 | BVec4 ->
    failwith "Unsupported WebGPU scene uniform type"
;;

let unsupported_uniform _name = failwith "Unsupported WebGPU scene uniform type"

let uniform_bytes (frame : frame) ~is_vertex =
  let stage = if is_vertex then Vertex_stage else Fragment_stage in
  let uniforms = List.filter (fun u -> List.mem stage u.stages) frame.uniforms in
  let uniforms = List.filter (fun u -> u.uniform_type <> Sampler2d) uniforms in
  match uniforms with
  | [] -> None
  | _ ->
    let size = ref 0 in
    let matrix_index = ref 0 in
    let writes =
      List.map
        (fun u ->
           let align, member_size = wgsl_member_layout u.uniform_type in
           size := align_to !size align;
           let at = !size in
           let value =
             match u.uniform_type with
             | Mat4 ->
               let value = if !matrix_index = 0 then frame.mvp else frame.model in
               incr matrix_index;
               value
             | Float ->
               Js.Typed_array.Float32Array.make
                 [| (if u.uniform_name = "u_rim_power"
                     then frame.rim_power
                     else frame.time)
                 |]
             | Vec3 ->
               (match u.uniform_name with
                | "u_camera_pos" -> frame.camera_pos
                | "u_light_dir" -> frame.light_dir
                | _ ->
                  failwith ("WebGPU scene has no vec3 value for uniform " ^ u.uniform_name))
             | other -> unsupported_uniform other
           in
           size := !size + member_size;
           at, value)
        uniforms
    in
    let byte_length = align_to !size 16 in
    let array_buffer = Js.Typed_array.ArrayBuffer.make byte_length in
    let target = Js.Typed_array.Float32Array.fromBuffer array_buffer () in
    List.iter
      (fun (byte_offset, data) ->
         for index = 0 to Js.Typed_array.Float32Array.length data - 1 do
           Js.Typed_array.Float32Array.unsafe_set
             target
             ((byte_offset / 4) + index)
             (Js.Typed_array.Float32Array.unsafe_get data index)
         done)
      writes;
    Some (Js.Typed_array.Uint8Array.fromBuffer array_buffer ())
;;

let make_uniform_bind_group device pipeline frame ~is_vertex texture_view sampler
  : (gpu_buffer option * bind_group) option
  =
  let group_index = if is_vertex then 0 else 1 in
  let stage = if is_vertex then Vertex_stage else Fragment_stage in
  let uniforms = List.filter (fun u -> List.mem stage u.stages) frame.uniforms in
  let data_uniforms =
    List.filter
      (fun u ->
         match u.uniform_type with
         | Sampler2d -> false
         | _ -> true)
      uniforms
  in
  List.iter
    (fun u ->
       match u.uniform_type with
       | Float | Mat4 | Vec3 | Sampler2d -> ()
       | _ -> failwith ("Unsupported WebGPU uniform type for " ^ u.uniform_name))
    data_uniforms;
  let packed = uniform_bytes frame ~is_vertex in
  let stage_bindings =
    List.filter
      (fun b -> b.resource_stage = stage && b.resource_group = group_index)
      frame.bindings
  in
  let entries : bind_group_entry list ref = ref [] in
  let buffers = ref [] in
  (match packed with
   | None -> ()
   | Some bytes ->
     let size = Js.Typed_array.Uint8Array.byteLength bytes in
     let buffer =
       create_buffer
         device
         [%mel.obj { size; usage = buffer_usage_uniform lor buffer_usage_copy_dst }]
     in
     write_buffer (get_queue device) buffer 0 bytes;
     buffers := [ buffer ];
     let ubo_binding =
       match
         List.find_opt (fun b -> b.resource_sampler_binding = None) stage_bindings
       with
       | Some b -> b.resource_binding
       | None -> 0
     in
     entries
     := make_bind_group_entry ~binding:ubo_binding ~resource:[%mel.obj { buffer }]
        :: !entries);
  List.iter
    (fun b ->
       match b.resource_sampler_binding with
       | Some sampler_binding ->
         entries
         := make_bind_group_entry ~binding:b.resource_binding ~resource:texture_view
            :: !entries;
         entries
         := make_bind_group_entry ~binding:sampler_binding ~resource:sampler :: !entries
       | None -> ())
    stage_bindings;
  if !entries = []
  then None
  else (
    let layout = get_bind_group_layout pipeline group_index in
    let bind_group =
      create_bind_group
        device
        [%mel.obj { layout; entries = Array.of_list (List.rev !entries) }]
    in
    let buffer =
      match !buffers with
      | b :: _ -> Some b
      | [] -> None
    in
    Some (buffer, bind_group))
;;

(* Defense-in-depth airlock on the [Layout] contract in
   [Shaders_of_ocaml.Compile]: within each (stage, group) the binding
   indices that become bind-group entries must be unique.  Every data
   uniform records the shared [Uniforms] buffer binding, so that index
   is counted once; sampler uniforms contribute their texture and
   sampler bindings. *)
let check_bindings_layout bindings =
  let groups : (shader_stage * int, resource_binding list) Hashtbl.t = Hashtbl.create 8 in
  List.iter
    (fun b ->
       let key = b.resource_stage, b.resource_group in
       let l =
         match Hashtbl.find_opt groups key with
         | Some l -> l
         | None -> []
       in
       Hashtbl.replace groups key (b :: l))
    bindings;
  Hashtbl.iter
    (fun (stage, group) bs ->
       let ubo = List.filter (fun b -> b.resource_sampler_binding = None) bs in
       let samplers = List.filter (fun b -> b.resource_sampler_binding <> None) bs in
       (match ubo with
        | [] -> ()
        | u0 :: _ ->
          List.iter
            (fun b ->
               if b.resource_binding <> u0.resource_binding
               then
                 failwith
                   ("WebGPU: inconsistent Uniforms binding for uniform " ^ b.resource_name))
            ubo);
       let indices =
         (match ubo with
          | [] -> []
          | u :: _ -> [ u.resource_binding ])
         @ List.concat_map
             (fun b ->
                match b.resource_sampler_binding with
                | Some s -> [ b.resource_binding; s ]
                | None -> [])
             samplers
       in
       if List.length (List.sort_uniq compare indices) <> List.length indices
       then
         failwith
           (Printf.sprintf
              "WebGPU: duplicate @binding index in %s group %d"
              (match stage with
               | Vertex_stage -> "vertex"
               | Fragment_stage -> "fragment")
              group))
    groups
;;

type render_target =
  { view : texture_view
  ; texture : gpu_texture option
  ; format : string
  }

(* Surface textures returned by [getCurrentTexture] are only valid for
   the current frame: they can expire while an async pipeline wait is
   in flight, and a concurrent [configure] invalidates them.  The plan
   therefore resolves everything synchronous up front (canvas format,
   context handle) but defers [configure]/[getCurrentTexture]/[createView]
   to [acquire], which the caller runs immediately before encoding. *)
type render_target_plan =
  { plan_format : string
  ; acquire : unit -> render_target
  }

let render_target_plan device (frame : frame) canvas : render_target_plan =
  match canvas with
  | None ->
    { plan_format = "rgba8unorm"
    ; acquire =
        (fun () ->
          let texture =
            create_texture
              device
              [%mel.obj
                { size = [| frame.width; frame.height |]
                ; format = "rgba8unorm"
                ; usage = texture_usage_render_attachment lor texture_usage_copy_src
                }]
          in
          { view = create_view texture (); texture = Some texture; format = "rgba8unorm" })
    }
  | Some canvas ->
    let gpu =
      match Js.Nullable.toOption (get_gpu (get_navigator Webapi.Dom.window)) with
      | Some gpu -> gpu
      | None -> failwith "WebGPU is unavailable in this browser"
    in
    let format = preferred_canvas_format gpu () in
    let context =
      match Js.Nullable.toOption (get_webgpu_context canvas "webgpu") with
      | Some context -> context
      | None -> failwith "Unable to acquire WebGPU context for the preview canvas"
    in
    { plan_format = format
    ; acquire =
        (fun () ->
          configure_canvas_context
            context
            [%mel.obj { device; format; alphaMode = "opaque" }];
          let texture = get_current_texture context () in
          { view = create_view texture (); texture = None; format })
    }
;;

let render_frame_internal (frame : frame) canvas =
  check_bindings_layout frame.bindings;
  let* device = get_device () in
  let target_plan = render_target_plan device frame canvas in
  let* pipeline = create_pipeline device frame ~target_format:target_plan.plan_format in
  let vertex_size = Js.Typed_array.Float32Array.byteLength frame.vertex_data in
  let vertex_buffer =
    create_buffer
      device
      [%mel.obj
        { size = vertex_size; usage = buffer_usage_vertex lor buffer_usage_copy_dst }]
  in
  write_buffer (get_queue device) vertex_buffer 0 frame.vertex_data;
  let sampled_texture =
    create_texture
      device
      [%mel.obj
        { size = [| 8; 8; 1 |]
        ; format = "rgba8unorm"
        ; usage = texture_usage_binding lor texture_usage_copy_dst
        }]
  in
  let checker = Js.Typed_array.Uint8Array.fromLength (8 * 8 * 4) in
  for y = 0 to 7 do
    for x = 0 to 7 do
      let i = ((y * 8) + x) * 4 in
      let light = ((x / 2) + (y / 2)) mod 2 = 0 in
      Js.Typed_array.Uint8Array.unsafe_set checker i (if light then 240 else 30);
      Js.Typed_array.Uint8Array.unsafe_set checker (i + 1) (if light then 190 else 70);
      Js.Typed_array.Uint8Array.unsafe_set checker (i + 2) (if light then 60 else 220);
      Js.Typed_array.Uint8Array.unsafe_set checker (i + 3) 255
    done
  done;
  let texture_dst = [%mel.obj { texture = sampled_texture }] in
  let texture_layout = [%mel.obj { offset = 0; bytesPerRow = 8 * 4; rowsPerImage = 8 }] in
  let texture_size = [%mel.obj { width = 8; height = 8; depthOrArrayLayers = 1 }] in
  write_texture (get_queue device) texture_dst checker texture_layout texture_size;
  let sampled_view = create_texture_view sampled_texture () in
  let sampler =
    create_sampler device [%mel.obj { magFilter = "nearest"; minFilter = "nearest" }]
  in
  let vertex_uniforms =
    make_uniform_bind_group device pipeline frame ~is_vertex:true sampled_view sampler
  in
  let fragment_uniforms =
    make_uniform_bind_group device pipeline frame ~is_vertex:false sampled_view sampler
  in
  let depth_texture =
    create_texture
      device
      [%mel.obj
        { size = [| frame.width; frame.height |]
        ; format = "depth24plus"
        ; usage = texture_usage_render_attachment
        }]
  in
  (* All asynchronous preparation (device, shader compilation, pipeline,
     buffers, bind groups) is complete: acquire the surface texture now
     so it cannot expire before the draw is encoded and submitted. *)
  let target = target_plan.acquire () in
  let readback =
    match target.texture with
    | None -> None
    | Some _ ->
      let bytes_per_row = align_to (frame.width * 4) 256 in
      Some
        ( bytes_per_row
        , create_buffer
            device
            [%mel.obj
              { size = bytes_per_row * frame.height
              ; usage = buffer_usage_copy_dst lor buffer_usage_map_read
              }] )
  in
  let encoder = create_command_encoder device () in
  let depth_view = create_view depth_texture () in
  let clear_value = [%mel.obj { r = 0.05; g = 0.05; b = 0.08; a = 1.0 }] in
  let color_attachment =
    [%mel.obj
      { view = target.view
      ; clearValue = clear_value
      ; loadOp = "clear"
      ; storeOp = "store"
      }]
  in
  let depth_attachment =
    [%mel.obj
      { view = depth_view
      ; depthClearValue = 1.0
      ; depthLoadOp = "clear"
      ; depthStoreOp = "store"
      }]
  in
  let pass_descriptor =
    [%mel.obj
      { colorAttachments = [| color_attachment |]
      ; depthStencilAttachment = depth_attachment
      }]
  in
  let pass = begin_render_pass encoder pass_descriptor in
  set_pipeline pass pipeline;
  set_vertex_buffer pass 0 vertex_buffer;
  (match vertex_uniforms with
   | Some (_, group) -> set_bind_group pass 0 group
   | None -> ());
  (match fragment_uniforms with
   | Some (_, group) -> set_bind_group pass 1 group
   | None -> ());
  let stride_bytes =
    List.fold_left
      (fun n attr ->
         n
         +
         match attr.attribute_type with
         | Vec2 -> 8
         | Vec3 -> 12
         | _ -> failwith "Unsupported WebGPU attribute type")
      0
      frame.attributes
  in
  if stride_bytes = 0 || vertex_size mod stride_bytes <> 0
  then failwith "WebGPU vertex data does not match its reflected attribute layout";
  let vertex_count = vertex_size / stride_bytes in
  draw pass vertex_count ();
  end_pass pass ();
  (match target.texture, readback with
   | Some texture, Some (bytes_per_row, readback) ->
     let texture_source = [%mel.obj { texture }] in
     let buffer_destination =
       [%mel.obj
         { buffer = readback; bytesPerRow = bytes_per_row; rowsPerImage = frame.height }]
     in
     let copy_size =
       [%mel.obj { width = frame.width; height = frame.height; depthOrArrayLayers = 1 }]
     in
     copy_texture_to_buffer encoder texture_source buffer_destination copy_size
   | _ -> ());
  submit (get_queue device) [| finish encoder () |];
  let cleanup () =
    destroy_buffer vertex_buffer ();
    Option.iter
      (fun (buffer, _) -> Option.iter (fun b -> destroy_buffer b ()) buffer)
      vertex_uniforms;
    Option.iter
      (fun (buffer, _) -> Option.iter (fun b -> destroy_buffer b ()) buffer)
      fragment_uniforms;
    Option.iter (fun texture -> destroy_texture texture ()) target.texture;
    destroy_texture depth_texture ();
    destroy_texture sampled_texture ();
    Option.iter (fun (_, buffer) -> destroy_buffer buffer ()) readback
  in
  match readback with
  | None ->
    cleanup ();
    Js.Promise.resolve ""
  | Some (bytes_per_row, readback) ->
    let* () = map_async readback map_mode_read () in
    let pixels = Js.Typed_array.Uint8Array.fromBuffer (get_mapped_range readback ()) () in
    let offset = (frame.height / 2 * bytes_per_row) + (frame.width / 2 * 4) in
    let rgba =
      Array.init 4 (fun i -> Js.Typed_array.Uint8Array.unsafe_get pixels (offset + i))
    in
    unmap readback ();
    cleanup ();
    Js.Promise.resolve (String.concat "," (Array.to_list (Array.map string_of_int rgba)))
;;

let render_frame (frame : frame) = render_frame_internal frame None
let render_canvas (frame : frame) canvas = render_frame_internal frame (Some canvas)
