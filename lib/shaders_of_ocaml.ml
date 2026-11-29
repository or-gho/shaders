open Shaders_utils

(* ---- Phantom markers, equal to the internal ones ---- *)
type float_s = Types.float_s
type int_s = Types.int_s
type uint_s = Types.uint_s
type bool_s = Types.bool_s
type vec2 = Types.vec2
type vec3 = Types.vec3
type vec4 = Types.vec4
type ivec2 = Types.ivec2
type ivec3 = Types.ivec3
type ivec4 = Types.ivec4
type uvec2 = Types.uvec2
type uvec3 = Types.uvec3
type uvec4 = Types.uvec4
type bvec2 = Types.bvec2
type bvec3 = Types.bvec3
type bvec4 = Types.bvec4
type mat2 = Types.mat2
type mat3 = Types.mat3
type mat4 = Types.mat4
type sampler2d = Types.sampler2d
type sampler3d = Types.sampler3d
type sampler_cube = Types.sampler_cube
type sampler2d_shadow = Types.sampler2d_shadow

(* Phantom for fixed-size arrays (locals only). *)
type 'a farray = 'a Types.farray

(* ---- Core types ---- *)
type 'a ty = 'a Types.t
type 'a expr = 'a Expr.t
type 'a var = 'a Stmt.ref_
type 'stage stmt = 'stage Stmt.stmt
type 'stage block = 'stage stmt list

type backend = Transpile.backend =
  | GLSL
  | GLSL_ES
  | WGSL

type shader_type =
  | Float
  | Int
  | UInt
  | Bool
  | Vec2
  | Vec3
  | Vec4
  | IVec2
  | IVec3
  | IVec4
  | UVec2
  | UVec3
  | UVec4
  | BVec2
  | BVec3
  | BVec4
  | Mat2
  | Mat3
  | Mat4
  | Sampler2d
  | Sampler3d
  | Sampler_cube
  | Sampler2d_array
  | Sampler2d_shadow
  | Isampler2d
  | Usampler2d

type attribute =
  { attribute_name : string
  ; attribute_type : shader_type
  ; location : int
  }

type shader_stage =
  | Vertex_stage
  | Fragment_stage

type uniform =
  { uniform_name : string
  ; uniform_type : shader_type
  ; stages : shader_stage list
  }

type resource_binding =
  { resource_name : string
  ; resource_type : shader_type
  ; resource_stage : shader_stage
  ; resource_group : int
  ; resource_binding : int
  ; resource_sampler_binding : int option
  }

type program =
  { vertex : string
  ; fragment : string
  ; attributes : attribute list
  ; uniforms : uniform list
  ; bindings : resource_binding list
  }

let reflection_type (Shader.Any ty) =
  match ty with
  | Types.Float -> Float
  | Types.Int -> Int
  | Types.UInt -> UInt
  | Types.Bool -> Bool
  | Types.Vec2 -> Vec2
  | Types.Vec3 -> Vec3
  | Types.Vec4 -> Vec4
  | Types.IVec2 -> IVec2
  | Types.IVec3 -> IVec3
  | Types.IVec4 -> IVec4
  | Types.UVec2 -> UVec2
  | Types.UVec3 -> UVec3
  | Types.UVec4 -> UVec4
  | Types.BVec2 -> BVec2
  | Types.BVec3 -> BVec3
  | Types.BVec4 -> BVec4
  | Types.Mat2 -> Mat2
  | Types.Mat3 -> Mat3
  | Types.Mat4 -> Mat4
  | Types.Sampler2D -> Sampler2d
  | Types.Sampler3D -> Sampler3d
  | Types.SamplerCube -> Sampler_cube
  | Types.Sampler2DArray -> Sampler2d_array
  | Types.Sampler2DShadow -> Sampler2d_shadow
  | Types.ISampler2D -> Isampler2d
  | Types.USampler2D -> Usampler2d
  | Types.Array _ -> assert false (* arrays are locals-only; never reflected *)
;;

let attribute_location_width = function
  | Mat2 -> 2
  | Mat3 -> 3
  | Mat4 -> 4
  | _ -> 1
;;

let reflect_attributes attrs =
  let next_location = ref 0 in
  List.map
    (fun (typ, name) ->
       let ty = reflection_type typ in
       let attribute =
         { attribute_name = name; attribute_type = ty; location = !next_location }
       in
       next_location := !next_location + attribute_location_width ty;
       attribute)
    attrs
;;

let reflect_uniforms vertex fragment =
  let add_stage stage uniforms (typ, name) =
    match List.find_opt (fun uniform -> uniform.uniform_name = name) uniforms with
    | None ->
      uniforms
      @ [ { uniform_name = name; uniform_type = reflection_type typ; stages = [ stage ] }
        ]
    | Some _ ->
      List.map
        (fun uniform ->
           if uniform.uniform_name = name && not (List.mem stage uniform.stages)
           then { uniform with stages = uniform.stages @ [ stage ] }
           else uniform)
        uniforms
  in
  let add_declarations stage uniforms declarations =
    List.fold_left (add_stage stage) uniforms declarations
  in
  let with_vertex = add_declarations Vertex_stage [] vertex in
  add_declarations Fragment_stage with_vertex fragment
;;

type error = Interface_mismatch of string

let string_of_error (Interface_mismatch msg) = "shader interface mismatch: " ^ msg

type vertex_stage = Shader.vertex_stage
type fragment_stage = Shader.fragment_stage

type ('stage, 'inputs, 'varyings, 'outputs) builder =
  ('stage, 'inputs, 'varyings, 'outputs) Shader.builder

type ('stage, 'inputs, 'varyings, 'outputs) shader =
  ('stage, 'inputs, 'varyings, 'outputs) Shader.shader

(* ---- Type descriptors ---- *)
module Ty = struct
  let float = Types.Float
  let int = Types.Int
  let uint = Types.UInt
  let bool = Types.Bool
  let vec2 = Types.Vec2
  let vec3 = Types.Vec3
  let vec4 = Types.Vec4
  let ivec2 = Types.IVec2
  let ivec3 = Types.IVec3
  let ivec4 = Types.IVec4
  let uvec2 = Types.UVec2
  let uvec3 = Types.UVec3
  let uvec4 = Types.UVec4
  let bvec2 = Types.BVec2
  let bvec3 = Types.BVec3
  let bvec4 = Types.BVec4
  let mat2 = Types.Mat2
  let mat3 = Types.Mat3
  let mat4 = Types.Mat4
  let sampler2d = Types.Sampler2D
  let sampler3d = Types.Sampler3D
  let sampler_cube = Types.SamplerCube
  let sampler2d_shadow = Types.Sampler2DShadow

  let array n elem =
    if n <= 0 then invalid_arg "Ty.array: size must be positive";
    if Types.is_array elem then invalid_arg "Ty.array: nested arrays are not supported";
    Types.Array (n, elem)
  ;;
end

(* ---- Expressions ---- *)
module E = struct
  let float x = Expr.Float_const x
  let int x = Expr.Int_const x
  let uint x = Expr.UInt_const x
  let bool x = Expr.Bool_const x
  let frag_coord () = Expr.Frag_coord
  let add_f a b = Expr.Fadd (a, b)
  let sub_f a b = Expr.Fsub (a, b)
  let mul_f a b = Expr.Fmul (a, b)
  let div_f a b = Expr.Fdiv (a, b)
  let neg_f a = Expr.Fneg a
  let add_i a b = Expr.Iadd (a, b)
  let sub_i a b = Expr.Isub (a, b)
  let mul_i a b = Expr.Imul (a, b)
  let div_i a b = Expr.Idiv (a, b)
  let neg_i a = Expr.Ineg a
  let lt_f a b = Expr.Flt (a, b)
  let le_f a b = Expr.Fle (a, b)
  let gt_f a b = Expr.Fgt (a, b)
  let ge_f a b = Expr.Fge (a, b)
  let eq_f a b = Expr.Feq_f (a, b)
  let ne_f a b = Expr.Fne_f (a, b)
  let lt_i a b = Expr.Ilt (a, b)
  let le_i a b = Expr.Ile (a, b)
  let gt_i a b = Expr.Igt (a, b)
  let ge_i a b = Expr.Ige (a, b)
  let eq_i a b = Expr.Ieq (a, b)
  let ne_i a b = Expr.Ine (a, b)
  let and_ a b = Expr.And (a, b)
  let or_ a b = Expr.Or (a, b)
  let not_ a = Expr.Not a
  let vec2 x y = Expr.Vec2_of_ff (x, y)
  let vec3 x y z = Expr.Vec3_of_fff (x, y, z)
  let vec4 x y z w = Expr.Vec4_of_ffff (x, y, z, w)
  let vec2_splat x = Expr.Vec2_of_f x
  let vec3_splat x = Expr.Vec3_of_f x
  let vec4_splat x = Expr.Vec4_of_f x
  let vec3_of_v2 v f = Expr.Vec3_of_v2_f (v, f)
  let vec4_of_v2 v f g = Expr.Vec4_of_v2_ff (v, f, g)
  let vec4_of_vec3 v w = Expr.Vec4_of_v3_f (v, w)
  let add_v2 a b = Expr.V2add (a, b)
  let sub_v2 a b = Expr.V2sub (a, b)
  let mul_v2 a b = Expr.V2mul (a, b)
  let div_v2 a b = Expr.V2div (a, b)
  let divs_v2 v s = Expr.V2div (v, Expr.Vec2_of_f s)
  let sdiv_v2 s v = Expr.V2div (Expr.Vec2_of_f s, v)
  let scale_v2 s v = Expr.V2scale (s, v)
  let neg_v2 v = Expr.V2neg v
  let add_v3 a b = Expr.V3add (a, b)
  let sub_v3 a b = Expr.V3sub (a, b)
  let mul_v3 a b = Expr.V3mul (a, b)
  let div_v3 a b = Expr.V3div (a, b)
  let divs_v3 v s = Expr.V3div (v, Expr.Vec3_of_f s)
  let sdiv_v3 s v = Expr.V3div (Expr.Vec3_of_f s, v)
  let scale_v3 s v = Expr.V3scale (s, v)
  let neg_v3 v = Expr.V3neg v
  let add_v4 a b = Expr.V4add (a, b)
  let sub_v4 a b = Expr.V4sub (a, b)
  let mul_v4 a b = Expr.V4mul (a, b)
  let div_v4 a b = Expr.V4div (a, b)
  let divs_v4 v s = Expr.V4div (v, Expr.Vec4_of_f s)
  let sdiv_v4 s v = Expr.V4div (Expr.Vec4_of_f s, v)
  let scale_v4 s v = Expr.V4scale (s, v)
  let neg_v4 v = Expr.V4neg v
  let v2x v = Expr.V2x v
  let v2y v = Expr.V2y v
  let v3x v = Expr.V3x v
  let v3y v = Expr.V3y v
  let v3z v = Expr.V3z v
  let v3xy v = Expr.V3xy v
  let v4x v = Expr.V4x v
  let v4y v = Expr.V4y v
  let v4z v = Expr.V4z v
  let v4w v = Expr.V4w v
  let v4xy v = Expr.V4xy v
  let v4xyz v = Expr.V4xyz v
  let dot3 a b = Expr.Dot_v3 (a, b)
  let cross3 a b = Expr.Cross_v3 (a, b)
  let length3 v = Expr.Length_v3 v
  let normalize3 v = Expr.Normalize_v3 v
  let distance3 a b = Expr.Distance_v3 (a, b)
  let reflect3 a b = Expr.Reflect_v3 (a, b)
  let dpdx_f x = Expr.Dpdx_f x
  let dpdy_f x = Expr.Dpdy_f x
  let fwidth_f x = Expr.Fwidth_f x
  let mat4_mul_vec4 m v = Expr.Mat4_mul_vec4 (m, v)
  let abs_f x = Expr.Abs_f x
  let floor_f x = Expr.Floor x
  let fract_f x = Expr.Fract x
  let sqrt x = Expr.Sqrt x
  let pow a b = Expr.Pow (a, b)
  let sin x = Expr.Sin x
  let cos x = Expr.Cos x
  let min_f a b = Expr.Min_f (a, b)
  let max_f a b = Expr.Max_f (a, b)
  let clamp_f x lo hi = Expr.Clamp_f (x, lo, hi)
  let mix_f a b t = Expr.Mix_f (a, b, t)
  let step_f edge x = Expr.Step_f (edge, x)
  let smoothstep_f lo hi x = Expr.Smoothstep_f (lo, hi, x)
  let float_of_int x = Expr.Float_of_int x
  let int_of_float x = Expr.Int_of_float x
  let texture2d s uv = Expr.Texture2D (s, uv)
  let texture2d_lod s uv lod = Expr.Texture2D_lod (s, uv, lod)
  let texture_cube s dir = Expr.TextureCube (s, dir)

  let array (d : 'a farray ty) es =
    let n =
      match d with
      | Types.Array (n, _) -> n
      | _ -> assert false
    in
    if List.length es <> n
    then invalid_arg "E.array: element count does not match array size";
    Expr.Arr_make (d, es)
  ;;

  let index (a : 'a farray expr) (i : int_s expr) : 'a expr =
    Expr.Arr_get (Expr.ty a, a, i)
  ;;

  module F = struct
    let ( + ) = add_f
    let ( - ) = sub_f
    let ( * ) = mul_f
    let ( / ) = div_f
    let ( ~- ) = neg_f
    let min = min_f
    let max = max_f
    let clamp = clamp_f
    let mix = mix_f
    let abs = abs_f
    let floor = floor_f
    let fract = fract_f
    let smoothstep = smoothstep_f
  end

  module V2 = struct
    let ( + ) = add_v2
    let ( - ) = sub_v2
    let ( * ) = mul_v2
    let ( / ) = div_v2
    let ( ~- ) = neg_v2
    let ( *. ) v s = scale_v2 s v
    let ( /. ) v s = divs_v2 v s
    let dot a b = Expr.Dot_v2 (a, b)
    let normalize v = Expr.Normalize_v2 v
    let length v = Expr.Length_v2 v
    let splat = vec2_splat
    let min a b = Expr.V2min (a, b)
    let max a b = Expr.V2max (a, b)
    let clamp a lo hi = Expr.V2clamp (a, lo, hi)
    let mix a b t = Expr.V2mix (a, b, t)
  end

  module V3 = struct
    let ( + ) = add_v3
    let ( - ) = sub_v3
    let ( * ) = mul_v3
    let ( / ) = div_v3
    let ( ~- ) = neg_v3
    let ( *. ) v s = scale_v3 s v
    let ( /. ) v s = divs_v3 v s
    let dot = dot3
    let cross = cross3
    let normalize = normalize3
    let length = length3
    let splat = vec3_splat
    let min a b = Expr.V3min (a, b)
    let max a b = Expr.V3max (a, b)
    let clamp a lo hi = Expr.V3clamp (a, lo, hi)
    let mix a b t = Expr.V3mix (a, b, t)
  end

  module V4 = struct
    let ( + ) = add_v4
    let ( - ) = sub_v4
    let ( * ) = mul_v4
    let ( / ) = div_v4
    let ( ~- ) = neg_v4
    let ( *. ) v s = scale_v4 s v
    let ( /. ) v s = divs_v4 v s
    let dot a b = Expr.Dot_v4 (a, b)
    let normalize v = Expr.Normalize_v4 v
    let length v = Expr.Length_v4 v
    let splat = vec4_splat
    let min a b = Expr.V4min (a, b)
    let max a b = Expr.V4max (a, b)
    let clamp a lo hi = Expr.V4clamp (a, lo, hi)
    let mix a b t = Expr.V4mix (a, b, t)
  end
end

(* ---- Statements ---- *)
module S = struct
  let counter = Atomic.make 0
  let fresh () = Printf.sprintf "_l%d" (Atomic.fetch_and_add counter 1 + 1)

  let let_ init k =
    let ty = Expr.ty init in
    let name = fresh () in
    Stmt.Let (ty, name, init) :: k (Expr.Var (ty, name))
  ;;

  let var init k =
    let ty = Expr.ty init in
    let name = fresh () in
    Stmt.Let (ty, name, init) :: k (ty, name)
  ;;

  let read ((ty, name) : 'a var) : 'a expr = Expr.Var (ty, name)
  let assign v e = Stmt.Assign (v, e)
  let assign_index v i e = Stmt.Assign_index (v, i, e)
  let if_ c ~then_ ~else_ = Stmt.If (c, then_, else_)
  let while_ c body = Stmt.While (c, body)
  let for_ v start stop body = Stmt.For (v, start, stop, body)
  let break_ = Stmt.Break
  let continue_ = Stmt.Continue
  let discard = Stmt.Discard
  let eval e = Stmt.Expr_stmt e
  let return_ e = Stmt.Return e
  let return_unit = Stmt.Return_unit

  module Syntax = struct
    let ( let* ) = let_
    let ( let+ ) = var
    let ( >>= ) = let_
    let ( <-- ) = assign
    let ( !. ) = read
  end
end

(* ---- PPX / Fn plumbing (kept out of the public signature) ---- *)
module Private = struct
  type any_typ = Types.any_typ

  let any ty = Types.Any ty

  module E = struct
    type packed_expr = Expr.packed

    let pack x = Expr.Pack x
    let call ty name args = Expr.Call (ty, name, args)
    let param ty name = Expr.Var (ty, name)
  end

  module S = struct
    let fn_def name params ret body =
      Stmt.Fn_def
        { Stmt.fd_name = name; fd_params = params; fd_ret = ret; fd_body = body }
    ;;

    let mkvar ty name = ty, name
    let fcall name args = Stmt.Fn_apply (name, args)
  end
end

(* ---- User-defined shader functions ---- *)
module Fn = struct
  let param i = "_p" ^ string_of_int i

  let check_local_only what (Types.Any ty) =
    if Types.is_array ty
    then
      invalid_arg
        (Printf.sprintf "Fn.%s: arrays are only supported for local variables" what)
  ;;

  let decl name params ret body =
    List.iter (fun (t, _) -> check_local_only "parameter" t) params;
    Option.iter (check_local_only "return type") ret;
    Stmt.Fn_def { Stmt.fd_name = name; fd_params = params; fd_ret = ret; fd_body = body }
  ;;

  let call_expr rty name args = Expr.Call (rty, name, args)
  let call_stmt name args = Stmt.Fn_apply (name, args)

  let def0 name rty body k =
    let d = decl name [] (Some (Types.Any rty)) [ Stmt.Return body ] in
    d :: k (fun () -> call_expr rty name [])
  ;;

  let def0_block name rty body k =
    let d = decl name [] (Some (Types.Any rty)) (body ()) in
    d :: k (fun () -> call_expr rty name [])
  ;;

  let def0_void name body k =
    let d = decl name [] None (body ()) in
    d :: k (fun () -> call_stmt name [])
  ;;

  let def1 name pty rty body k =
    let p = Expr.Var (pty, param 0) in
    let d =
      decl name [ Types.Any pty, param 0 ] (Some (Types.Any rty)) [ Stmt.Return (body p) ]
    in
    d :: k (fun x -> call_expr rty name [ Expr.Pack x ])
  ;;

  let def1_block name pty rty body k =
    let p = Expr.Var (pty, param 0) in
    let d = decl name [ Types.Any pty, param 0 ] (Some (Types.Any rty)) (body p) in
    d :: k (fun x -> call_expr rty name [ Expr.Pack x ])
  ;;

  let def1_void name pty body k =
    let p = Expr.Var (pty, param 0) in
    let d = decl name [ Types.Any pty, param 0 ] None (body p) in
    d :: k (fun x -> call_stmt name [ Expr.Pack x ])
  ;;

  let def2 name pty qty rty body k =
    let p = Expr.Var (pty, param 0)
    and q = Expr.Var (qty, param 1) in
    let d =
      decl
        name
        [ Types.Any pty, param 0; Types.Any qty, param 1 ]
        (Some (Types.Any rty))
        [ Stmt.Return (body p q) ]
    in
    d :: k (fun x y -> call_expr rty name [ Expr.Pack x; Expr.Pack y ])
  ;;

  let def2_block name pty qty rty body k =
    let p = Expr.Var (pty, param 0)
    and q = Expr.Var (qty, param 1) in
    let d =
      decl
        name
        [ Types.Any pty, param 0; Types.Any qty, param 1 ]
        (Some (Types.Any rty))
        (body p q)
    in
    d :: k (fun x y -> call_expr rty name [ Expr.Pack x; Expr.Pack y ])
  ;;

  let def2_void name pty qty body k =
    let p = Expr.Var (pty, param 0)
    and q = Expr.Var (qty, param 1) in
    let d =
      decl name [ Types.Any pty, param 0; Types.Any qty, param 1 ] None (body p q)
    in
    d :: k (fun x y -> call_stmt name [ Expr.Pack x; Expr.Pack y ])
  ;;

  let def3 name pty qty sty rty body k =
    let p = Expr.Var (pty, param 0)
    and q = Expr.Var (qty, param 1)
    and s = Expr.Var (sty, param 2) in
    let d =
      decl
        name
        [ Types.Any pty, param 0; Types.Any qty, param 1; Types.Any sty, param 2 ]
        (Some (Types.Any rty))
        [ Stmt.Return (body p q s) ]
    in
    d :: k (fun x y z -> call_expr rty name [ Expr.Pack x; Expr.Pack y; Expr.Pack z ])
  ;;

  let def3_block name pty qty sty rty body k =
    let p = Expr.Var (pty, param 0)
    and q = Expr.Var (qty, param 1)
    and s = Expr.Var (sty, param 2) in
    let d =
      decl
        name
        [ Types.Any pty, param 0; Types.Any qty, param 1; Types.Any sty, param 2 ]
        (Some (Types.Any rty))
        (body p q s)
    in
    d :: k (fun x y z -> call_expr rty name [ Expr.Pack x; Expr.Pack y; Expr.Pack z ])
  ;;

  let def3_void name pty qty sty body k =
    let p = Expr.Var (pty, param 0)
    and q = Expr.Var (qty, param 1)
    and s = Expr.Var (sty, param 2) in
    let d =
      decl
        name
        [ Types.Any pty, param 0; Types.Any qty, param 1; Types.Any sty, param 2 ]
        None
        (body p q s)
    in
    d :: k (fun x y z -> call_stmt name [ Expr.Pack x; Expr.Pack y; Expr.Pack z ])
  ;;

  let def4 name aty bty cty dty rty body k =
    let a = Expr.Var (aty, param 0)
    and b = Expr.Var (bty, param 1)
    and c = Expr.Var (cty, param 2)
    and d = Expr.Var (dty, param 3) in
    let params =
      [ Types.Any aty, param 0
      ; Types.Any bty, param 1
      ; Types.Any cty, param 2
      ; Types.Any dty, param 3
      ]
    in
    let dcl = decl name params (Some (Types.Any rty)) [ Stmt.Return (body a b c d) ] in
    dcl
    :: k (fun w x y z ->
      call_expr rty name [ Expr.Pack w; Expr.Pack x; Expr.Pack y; Expr.Pack z ])
  ;;

  let def4_block name aty bty cty dty rty body k =
    let a = Expr.Var (aty, param 0)
    and b = Expr.Var (bty, param 1)
    and c = Expr.Var (cty, param 2)
    and d = Expr.Var (dty, param 3) in
    let params =
      [ Types.Any aty, param 0
      ; Types.Any bty, param 1
      ; Types.Any cty, param 2
      ; Types.Any dty, param 3
      ]
    in
    let dcl = decl name params (Some (Types.Any rty)) (body a b c d) in
    dcl
    :: k (fun w x y z ->
      call_expr rty name [ Expr.Pack w; Expr.Pack x; Expr.Pack y; Expr.Pack z ])
  ;;

  let def4_void name aty bty cty dty body k =
    let a = Expr.Var (aty, param 0)
    and b = Expr.Var (bty, param 1)
    and c = Expr.Var (cty, param 2)
    and d = Expr.Var (dty, param 3) in
    let params =
      [ Types.Any aty, param 0
      ; Types.Any bty, param 1
      ; Types.Any cty, param 2
      ; Types.Any dty, param 3
      ]
    in
    let dcl = decl name params None (body a b c d) in
    dcl
    :: k (fun w x y z ->
      call_stmt name [ Expr.Pack w; Expr.Pack x; Expr.Pack y; Expr.Pack z ])
  ;;
end

(* ---- Monadic stage builders ---- *)

(** A typed varying handle shared between a vertex output and a
    fragment input. *)
type 'a varying =
  { vname : string
  ; vty : 'a ty
  }

(* Shared state monad: the state is the list of declarations emitted so
   far (in reverse order). Phantom-erased, so [Build.body] produces
   shaders at [(stage, unit, unit, unit)] — pairable with each other
   and validated by [check_interface] at [Compile.pair] time. *)
module BuildM = struct
  type decl =
    | BAttr of Types.any_typ * string
    | BUnif of Types.any_typ * string
    | BVary of Types.any_typ * string
    | BOut of Types.any_typ * string

  type 'a t = decl list -> 'a * decl list

  let return (a : 'a) : 'a t = fun s -> a, s

  let bind (m : 'a t) (f : 'a -> 'b t) : 'b t =
    fun s ->
    let a, s' = m s in
    f a s'
  ;;

  let map m f = bind m (fun x -> return (f x))

  let names s =
    List.map
      (function
        | BAttr (_, n) | BUnif (_, n) | BVary (_, n) | BOut (_, n) -> n)
      s
  ;;

  let check kind name s = Shader.check_name kind name (names s)

  let partition decls =
    let attrs, unifs, varys, outs =
      List.fold_left
        (fun (attrs, unifs, varys, outs) d ->
           match d with
           | BAttr (ty, n) -> (ty, n) :: attrs, unifs, varys, outs
           | BUnif (ty, n) -> attrs, (ty, n) :: unifs, varys, outs
           | BVary (ty, n) -> attrs, unifs, (ty, n) :: varys, outs
           | BOut (ty, n) -> attrs, unifs, varys, (ty, n) :: outs)
        ([], [], [], [])
        decls
    in
    List.rev attrs, List.rev unifs, List.rev varys, List.rev outs
  ;;

  let sort_varys varys = List.sort (fun (_, a) (_, b) -> String.compare a b) varys
end

(* ---- Stages ---- *)
module Vertex = struct
  let create = Shader.create_vertex
  let as_expr (ty, name) = Expr.Var (ty, name)

  let attribute name ty builder =
    let builder, var = Shader.with_attribute name ty builder in
    builder, as_expr var
  ;;

  let uniform name ty builder =
    let builder, var = Shader.with_uniform name ty builder in
    builder, as_expr var
  ;;

  let varying name ty builder = Shader.with_varying name ty builder
  let body builder main = Shader.vertex_body builder (fun pos -> main pos)

  module Build = struct
    type 'a t = 'a BuildM.t

    let ( let* ) = BuildM.bind
    let ( let+ ) m f = BuildM.map m f
    let return = BuildM.return

    let attribute name ty s =
      BuildM.check "attribute" name s;
      Expr.Var (ty, name), BuildM.BAttr (Types.Any ty, name) :: s
    ;;

    let uniform name ty s =
      BuildM.check "uniform" name s;
      Expr.Var (ty, name), BuildM.BUnif (Types.Any ty, name) :: s
    ;;

    let varying name ty s =
      BuildM.check "varying" name s;
      { vname = name; vty = ty }, BuildM.BVary (Types.Any ty, name) :: s
    ;;

    let write_varying (v : 'a varying) : 'a var = v.vty, v.vname

    let ( <-- ) (v : 'a varying) (e : 'a expr) : vertex_stage stmt =
      S.assign (write_varying v) e
    ;;

    let body prog main =
      let env, decls = prog [] in
      let attrs, unifs, varys, _ = BuildM.partition (List.rev decls) in
      let glpos : vec4 Stmt.ref_ = Types.Vec4, "gl_Position" in
      ( env
      , { Shader.attrs
        ; unifs
        ; varys = BuildM.sort_varys varys
        ; outs = []
        ; position = Some glpos
        ; body = main env glpos
        } )
    ;;
  end
end

module Fragment = struct
  let create = Shader.create_fragment
  let as_expr (ty, name) = Expr.Var (ty, name)

  let uniform name ty builder =
    let builder, var = Shader.with_uniform name ty builder in
    builder, as_expr var
  ;;

  let varying name ty builder =
    let builder, var = Shader.with_varying name ty builder in
    builder, as_expr var
  ;;

  let output = Shader.with_output
  let body = Shader.fragment_body

  module Build = struct
    type 'a t = 'a BuildM.t

    let ( let* ) = BuildM.bind
    let ( let+ ) m f = BuildM.map m f
    let return = BuildM.return

    let uniform name ty s =
      BuildM.check "uniform" name s;
      Expr.Var (ty, name), BuildM.BUnif (Types.Any ty, name) :: s
    ;;

    let varying (v : 'a varying) s =
      BuildM.check "varying" v.vname s;
      Expr.Var (v.vty, v.vname), BuildM.BVary (Types.Any v.vty, v.vname) :: s
    ;;

    let output name ty s =
      BuildM.check "output" name s;
      (ty, name), BuildM.BOut (Types.Any ty, name) :: s
    ;;

    let body prog main =
      let env, decls = prog [] in
      let _, unifs, varys, outs = BuildM.partition (List.rev decls) in
      ( env
      , { Shader.attrs = []
        ; unifs
        ; varys = BuildM.sort_varys varys
        ; outs
        ; position = None
        ; body = main env
        } )
    ;;
  end
end

(* ---- Compilation ---- *)
module Compile = struct
  let pair ?(backend = GLSL) vs fs =
    match Transpile.compile_pair backend vs fs with
    | Ok (vertex, fragment) ->
      let to_binding stage (info : Transpile.Layout.uniform_info) =
        { resource_name = info.unif_name
        ; resource_type = reflection_type info.unif_ty
        ; resource_stage = stage
        ; resource_group = info.unif_group
        ; resource_binding = info.unif_binding
        ; resource_sampler_binding = info.unif_sampler_binding
        }
      in
      let stage_bindings stage sh =
        let group = if stage = Vertex_stage then 0 else 1 in
        List.map
          (to_binding stage)
          (Transpile.Layout.uniforms ~group sh.Shader.unifs).ul_infos
      in
      Ok
        { vertex
        ; fragment
        ; attributes = reflect_attributes vs.Shader.attrs
        ; uniforms = reflect_uniforms vs.Shader.unifs fs.Shader.unifs
        ; bindings = stage_bindings Vertex_stage vs @ stage_bindings Fragment_stage fs
        }
    | Error msg -> Error (Interface_mismatch msg)
  ;;
end
