open Types

type _ t =
  (* ---------------- Constants ---------------- *)
  | Float_const : float -> float_s t
  | Int_const : int -> int_s t
  | UInt_const : int -> uint_s t
  | Bool_const : bool -> bool_s t
  (* ---------------- Variables ---------------- *)
  | Var : 'a Types.t * string -> 'a t
  | Frag_coord : vec4 t
  (* ---------------- Float scalar arithmetic ---------------- *)
  | Fadd : float_s t * float_s t -> float_s t
  | Fsub : float_s t * float_s t -> float_s t
  | Fmul : float_s t * float_s t -> float_s t
  | Fdiv : float_s t * float_s t -> float_s t
  | Fneg : float_s t -> float_s t
  (* ---------------- Int scalar arithmetic ---------------- *)
  | Iadd : int_s t * int_s t -> int_s t
  | Isub : int_s t * int_s t -> int_s t
  | Imul : int_s t * int_s t -> int_s t
  | Idiv : int_s t * int_s t -> int_s t
  | Ineg : int_s t -> int_s t
  (* ---------------- Scalar comparisons ---------------- *)
  | Flt : float_s t * float_s t -> bool_s t
  | Fle : float_s t * float_s t -> bool_s t
  | Fgt : float_s t * float_s t -> bool_s t
  | Fge : float_s t * float_s t -> bool_s t
  | Feq_f : float_s t * float_s t -> bool_s t
  | Fne_f : float_s t * float_s t -> bool_s t
  | Ilt : int_s t * int_s t -> bool_s t
  | Ile : int_s t * int_s t -> bool_s t
  | Igt : int_s t * int_s t -> bool_s t
  | Ige : int_s t * int_s t -> bool_s t
  | Ieq : int_s t * int_s t -> bool_s t
  | Ine : int_s t * int_s t -> bool_s t
  (* ---------------- Bool logic ---------------- *)
  | And : bool_s t * bool_s t -> bool_s t
  | Or : bool_s t * bool_s t -> bool_s t
  | Not : bool_s t -> bool_s t
  (* ---------------- Vector construction ---------------- *)
  | Vec2_of_f : float_s t -> vec2 t
  | Vec2_of_ff : float_s t * float_s t -> vec2 t
  | Vec3_of_f : float_s t -> vec3 t
  | Vec3_of_fff : float_s t * float_s t * float_s t -> vec3 t
  | Vec3_of_v2_f : vec2 t * float_s t -> vec3 t
  | Vec4_of_f : float_s t -> vec4 t
  | Vec4_of_ffff : float_s t * float_s t * float_s t * float_s t -> vec4 t
  | Vec4_of_v3_f : vec3 t * float_s t -> vec4 t
  | Vec4_of_v2_ff : vec2 t * float_s t * float_s t -> vec4 t
  (* ---------------- Vector arithmetic (float vecs) ---------------- *)
  | V2add : vec2 t * vec2 t -> vec2 t
  | V2sub : vec2 t * vec2 t -> vec2 t
  | V2mul : vec2 t * vec2 t -> vec2 t
  | V2div : vec2 t * vec2 t -> vec2 t
  | V2scale : float_s t * vec2 t -> vec2 t
  | V2neg : vec2 t -> vec2 t
  | V3add : vec3 t * vec3 t -> vec3 t
  | V3sub : vec3 t * vec3 t -> vec3 t
  | V3mul : vec3 t * vec3 t -> vec3 t
  | V3div : vec3 t * vec3 t -> vec3 t
  | V3scale : float_s t * vec3 t -> vec3 t
  | V3neg : vec3 t -> vec3 t
  | V4add : vec4 t * vec4 t -> vec4 t
  | V4sub : vec4 t * vec4 t -> vec4 t
  | V4mul : vec4 t * vec4 t -> vec4 t
  | V4div : vec4 t * vec4 t -> vec4 t
  | V4scale : float_s t * vec4 t -> vec4 t
  | V4neg : vec4 t -> vec4 t
  (* ---------------- Component-wise vector min/max/clamp/mix ---------------- *)
  | V2min : vec2 t * vec2 t -> vec2 t
  | V2max : vec2 t * vec2 t -> vec2 t
  | V2clamp : vec2 t * vec2 t * vec2 t -> vec2 t
  | V2mix : vec2 t * vec2 t * float_s t -> vec2 t
  | V3min : vec3 t * vec3 t -> vec3 t
  | V3max : vec3 t * vec3 t -> vec3 t
  | V3clamp : vec3 t * vec3 t * vec3 t -> vec3 t
  | V3mix : vec3 t * vec3 t * float_s t -> vec3 t
  | V4min : vec4 t * vec4 t -> vec4 t
  | V4max : vec4 t * vec4 t -> vec4 t
  | V4clamp : vec4 t * vec4 t * vec4 t -> vec4 t
  | V4mix : vec4 t * vec4 t * float_s t -> vec4 t
  (* ---------------- Swizzles (component selection) ---------------- *)
  | V2x : vec2 t -> float_s t
  | V2y : vec2 t -> float_s t
  | V3x : vec3 t -> float_s t
  | V3y : vec3 t -> float_s t
  | V3z : vec3 t -> float_s t
  | V3xy : vec3 t -> vec2 t
  | V4x : vec4 t -> float_s t
  | V4y : vec4 t -> float_s t
  | V4z : vec4 t -> float_s t
  | V4w : vec4 t -> float_s t
  | V4xyz : vec4 t -> vec3 t
  | V4xy : vec4 t -> vec2 t
  (* ---------------- Geometric builtins ---------------- *)
  | Dot_v2 : vec2 t * vec2 t -> float_s t
  | Dot_v3 : vec3 t * vec3 t -> float_s t
  | Dot_v4 : vec4 t * vec4 t -> float_s t
  | Cross_v3 : vec3 t * vec3 t -> vec3 t
  | Length_v2 : vec2 t -> float_s t
  | Length_v3 : vec3 t -> float_s t
  | Length_v4 : vec4 t -> float_s t
  | Distance_v3 : vec3 t * vec3 t -> float_s t
  | Normalize_v2 : vec2 t -> vec2 t
  | Normalize_v3 : vec3 t -> vec3 t
  | Normalize_v4 : vec4 t -> vec4 t
  | Reflect_v3 : vec3 t * vec3 t -> vec3 t
  | Refract_v3 : vec3 t * vec3 t * float_s t -> vec3 t
  | Dpdx_f : float_s t -> float_s t
  | Dpdy_f : float_s t -> float_s t
  | Fwidth_f : float_s t -> float_s t
  (* ---------------- Matrix ops ---------------- *)
  | Mat2_mul_vec2 : mat2 t * vec2 t -> vec2 t
  | Mat3_mul_vec3 : mat3 t * vec3 t -> vec3 t
  | Mat4_mul_vec4 : mat4 t * vec4 t -> vec4 t
  | Mat2_mul_mat2 : mat2 t * mat2 t -> mat2 t
  | Mat3_mul_mat3 : mat3 t * mat3 t -> mat3 t
  | Mat4_mul_mat4 : mat4 t * mat4 t -> mat4 t
  | Transpose_m2 : mat2 t -> mat2 t
  | Transpose_m3 : mat3 t -> mat3 t
  | Transpose_m4 : mat4 t -> mat4 t
  | Inverse_m4 : mat4 t -> mat4 t
  | Determinant_m4 : mat4 t -> float_s t
  (* ---------------- Math builtins ---------------- *)
  | Abs_f : float_s t -> float_s t
  | Sign_f : float_s t -> float_s t
  | Floor : float_s t -> float_s t
  | Ceil : float_s t -> float_s t
  | Fract : float_s t -> float_s t
  | Sqrt : float_s t -> float_s t
  | InverseSqrt : float_s t -> float_s t
  | Pow : float_s t * float_s t -> float_s t
  | Exp : float_s t -> float_s t
  | Log : float_s t -> float_s t
  | Sin : float_s t -> float_s t
  | Cos : float_s t -> float_s t
  | Tan : float_s t -> float_s t
  | Asin : float_s t -> float_s t
  | Acos : float_s t -> float_s t
  | Atan : float_s t -> float_s t
  | Atan2 : float_s t * float_s t -> float_s t
  | Min_f : float_s t * float_s t -> float_s t
  | Max_f : float_s t * float_s t -> float_s t
  | Clamp_f : float_s t * float_s t * float_s t -> float_s t
  | Mix_f : float_s t * float_s t * float_s t -> float_s t
  | Step_f : float_s t * float_s t -> float_s t
  | Smoothstep_f : float_s t * float_s t * float_s t -> float_s t
  (* ---------------- Conversions ---------------- *)
  | Float_of_int : int_s t -> float_s t
  | Int_of_float : float_s t -> int_s t
  | UInt_of_int : int_s t -> uint_s t
  | Int_of_uint : uint_s t -> int_s t
  (* ---------------- Texture sampling ---------------- *)
  | Texture2D : sampler2d t * vec2 t -> vec4 t
  | Texture2D_lod : sampler2d t * vec2 t * float_s t -> vec4 t
  | Texture2DShadow : sampler2d_shadow t * vec3 t -> float_s t
  | TextureCube : sampler_cube t * vec3 t -> vec4 t
  | TexelFetch2D : sampler2d t * ivec2 t * int_s t -> vec4 t
  (* ---------------- Fixed-size arrays ---------------- *)
  | Arr_make : 'a farray Types.t * 'a t list -> 'a farray t
  | Arr_get : 'a farray Types.t * 'a farray t * int_s t -> 'a t
  (* ---------------- User-defined function calls ---------------- *)
  | Call : 'a Types.t * string * packed list -> 'a t

(* Existential wrapper so heterogeneous argument lists can be stored in
   [Call].  Built only through the typed façade. *)
and packed = Pack : 'a t -> packed

(* Generic depth-first traversal shared by all consumers (e.g. the WGSL
   [_mat4_inverse] helper detection).  [exists p e] applies the
   rank-2 predicate [p] to every node, including nodes nested inside
   [Call] arguments. *)
let children (type a) (e : a t) : packed list =
  match e with
  | Float_const _ | Int_const _ | UInt_const _ | Bool_const _ -> []
  | Var _ | Frag_coord -> []
  (* float_s -> float_s *)
  | Fneg a
  | Abs_f a
  | Dpdx_f a
  | Dpdy_f a
  | Fwidth_f a
  | Sign_f a
  | Floor a
  | Ceil a
  | Fract a
  | Sqrt a
  | InverseSqrt a
  | Exp a
  | Log a
  | Sin a
  | Cos a
  | Tan a
  | Asin a
  | Acos a
  | Atan a -> [ Pack a ]
  | Ineg a -> [ Pack a ]
  | Not a -> [ Pack a ]
  | Vec2_of_f a -> [ Pack a ]
  | Vec3_of_f a -> [ Pack a ]
  | Vec4_of_f a -> [ Pack a ]
  | V2x a | V2y a -> [ Pack a ]
  | V3x a | V3y a | V3z a -> [ Pack a ]
  | V3xy a -> [ Pack a ]
  | V4x a | V4y a | V4z a | V4w a -> [ Pack a ]
  | V4xyz a -> [ Pack a ]
  | V4xy a -> [ Pack a ]
  | Length_v2 a -> [ Pack a ]
  | Length_v3 a -> [ Pack a ]
  | Length_v4 a -> [ Pack a ]
  | Normalize_v2 a -> [ Pack a ]
  | Normalize_v3 a -> [ Pack a ]
  | Normalize_v4 a -> [ Pack a ]
  | V2neg a -> [ Pack a ]
  | V3neg a -> [ Pack a ]
  | V4neg a -> [ Pack a ]
  | Float_of_int a -> [ Pack a ]
  | Int_of_float a -> [ Pack a ]
  | UInt_of_int a -> [ Pack a ]
  | Int_of_uint a -> [ Pack a ]
  | Transpose_m2 a -> [ Pack a ]
  | Transpose_m3 a -> [ Pack a ]
  | Transpose_m4 a -> [ Pack a ]
  | Determinant_m4 a -> [ Pack a ]
  | Inverse_m4 a -> [ Pack a ]
  (* float_s * float_s -> float_s *)
  | Fadd (a, b)
  | Fsub (a, b)
  | Fmul (a, b)
  | Fdiv (a, b)
  | Pow (a, b)
  | Atan2 (a, b)
  | Min_f (a, b)
  | Max_f (a, b)
  | Step_f (a, b) -> [ Pack a; Pack b ]
  (* float_s * float_s -> bool_s *)
  | Flt (a, b) | Fle (a, b) | Fgt (a, b) | Fge (a, b) | Feq_f (a, b) | Fne_f (a, b) ->
    [ Pack a; Pack b ]
  (* int_s * int_s -> int_s *)
  | Iadd (a, b) | Isub (a, b) | Imul (a, b) | Idiv (a, b) -> [ Pack a; Pack b ]
  (* int_s * int_s -> bool_s *)
  | Ilt (a, b) | Ile (a, b) | Igt (a, b) | Ige (a, b) | Ieq (a, b) | Ine (a, b) ->
    [ Pack a; Pack b ]
  | And (a, b) | Or (a, b) -> [ Pack a; Pack b ]
  (* vec2 constructors *)
  | Vec2_of_ff (a, b) -> [ Pack a; Pack b ]
  (* vec3 constructors *)
  | Vec3_of_v2_f (a, b) -> [ Pack a; Pack b ]
  | Vec3_of_fff (a, b, c) -> [ Pack a; Pack b; Pack c ]
  (* vec4 constructors *)
  | Vec4_of_v3_f (a, b) -> [ Pack a; Pack b ]
  | Vec4_of_v2_ff (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | Vec4_of_ffff (a, b, c, d) -> [ Pack a; Pack b; Pack c; Pack d ]
  (* vec2 arithmetic: vec2 * vec2 -> vec2 *)
  | V2add (a, b) | V2sub (a, b) | V2mul (a, b) | V2div (a, b) | V2min (a, b) | V2max (a, b)
    -> [ Pack a; Pack b ]
  | V2scale (a, b) -> [ Pack a; Pack b ]
  | Dot_v2 (a, b) -> [ Pack a; Pack b ]
  | V2clamp (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | V2mix (a, b, c) -> [ Pack a; Pack b; Pack c ]
  (* vec3 arithmetic: vec3 * vec3 -> vec3 *)
  | V3add (a, b)
  | V3sub (a, b)
  | V3mul (a, b)
  | V3div (a, b)
  | V3min (a, b)
  | V3max (a, b)
  | Cross_v3 (a, b)
  | Reflect_v3 (a, b) -> [ Pack a; Pack b ]
  | V3scale (a, b) -> [ Pack a; Pack b ]
  | Dot_v3 (a, b) -> [ Pack a; Pack b ]
  | Distance_v3 (a, b) -> [ Pack a; Pack b ]
  | V3clamp (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | V3mix (a, b, c) -> [ Pack a; Pack b; Pack c ]
  (* vec4 arithmetic: vec4 * vec4 -> vec4 *)
  | V4add (a, b) | V4sub (a, b) | V4mul (a, b) | V4div (a, b) | V4min (a, b) | V4max (a, b)
    -> [ Pack a; Pack b ]
  | V4scale (a, b) -> [ Pack a; Pack b ]
  | Dot_v4 (a, b) -> [ Pack a; Pack b ]
  | V4clamp (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | V4mix (a, b, c) -> [ Pack a; Pack b; Pack c ]
  (* matrix ops *)
  | Mat2_mul_vec2 (a, b) -> [ Pack a; Pack b ]
  | Mat3_mul_vec3 (a, b) -> [ Pack a; Pack b ]
  | Mat4_mul_vec4 (a, b) -> [ Pack a; Pack b ]
  | Mat2_mul_mat2 (a, b) -> [ Pack a; Pack b ]
  | Mat3_mul_mat3 (a, b) -> [ Pack a; Pack b ]
  | Mat4_mul_mat4 (a, b) -> [ Pack a; Pack b ]
  (* textures *)
  | Texture2D (a, b) -> [ Pack a; Pack b ]
  | Texture2DShadow (a, b) -> [ Pack a; Pack b ]
  | TextureCube (a, b) -> [ Pack a; Pack b ]
  | Texture2D_lod (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | TexelFetch2D (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | Refract_v3 (a, b, c) -> [ Pack a; Pack b; Pack c ]
  | Clamp_f (a, b, c) | Mix_f (a, b, c) | Smoothstep_f (a, b, c) ->
    [ Pack a; Pack b; Pack c ]
  | Arr_make (_, es) -> List.map (fun e -> Pack e) es
  | Arr_get (_, a, i) -> [ Pack a; Pack i ]
  | Call (_, _, args) -> args
;;

let rec exists : type a. ('b. 'b t -> bool) -> a t -> bool =
  fun p e ->
  p e
  || List.exists
       (fun pk ->
          match pk with
          | Pack x -> exists p x)
       (children e)
;;

(* Element type descriptor of an array type. *)
let array_elem_ty : type a. a Types.farray Types.t -> a Types.t = Types.array_elem

(* [is_arr_make e] is true iff [e] is an array constructor. Unlike a
   direct match on [Arr_make], it does not unify [e]'s phantom type
   with ['a farray], so it is safe on existentially-typed expressions. *)
let is_arr_make : type a. a t -> bool = function
  | Arr_make _ -> true
  | _ -> false
;;

(* Result type descriptor of an expression node, used by the façade to
   infer declaration types (e.g. [S.let_]/[S.var]). *)
let ty (type a) : a t -> a Types.t = function
  | Float_const _ -> Types.Float
  | Int_const _ -> Types.Int
  | UInt_const _ -> Types.UInt
  | Bool_const _ -> Types.Bool
  | Var (ty, _) -> ty
  | Frag_coord -> Types.Vec4
  | Fadd (_, _) -> Types.Float
  | Fsub (_, _) -> Types.Float
  | Fmul (_, _) -> Types.Float
  | Fdiv (_, _) -> Types.Float
  | Fneg _ -> Types.Float
  | Iadd (_, _) -> Types.Int
  | Isub (_, _) -> Types.Int
  | Imul (_, _) -> Types.Int
  | Idiv (_, _) -> Types.Int
  | Ineg _ -> Types.Int
  | Flt (_, _) -> Types.Bool
  | Fle (_, _) -> Types.Bool
  | Fgt (_, _) -> Types.Bool
  | Fge (_, _) -> Types.Bool
  | Feq_f (_, _) -> Types.Bool
  | Fne_f (_, _) -> Types.Bool
  | Ilt (_, _) -> Types.Bool
  | Ile (_, _) -> Types.Bool
  | Igt (_, _) -> Types.Bool
  | Ige (_, _) -> Types.Bool
  | Ieq (_, _) -> Types.Bool
  | Ine (_, _) -> Types.Bool
  | And (_, _) -> Types.Bool
  | Or (_, _) -> Types.Bool
  | Not _ -> Types.Bool
  | Vec2_of_f _ -> Types.Vec2
  | Vec2_of_ff (_, _) -> Types.Vec2
  | Vec3_of_f _ -> Types.Vec3
  | Vec3_of_fff (_, _, _) -> Types.Vec3
  | Vec3_of_v2_f (_, _) -> Types.Vec3
  | Vec4_of_f _ -> Types.Vec4
  | Vec4_of_ffff (_, _, _, _) -> Types.Vec4
  | Vec4_of_v3_f (_, _) -> Types.Vec4
  | Vec4_of_v2_ff (_, _, _) -> Types.Vec4
  | V2add (_, _) -> Types.Vec2
  | V2sub (_, _) -> Types.Vec2
  | V2mul (_, _) -> Types.Vec2
  | V2div (_, _) -> Types.Vec2
  | V2scale (_, _) -> Types.Vec2
  | V2neg _ -> Types.Vec2
  | V3add (_, _) -> Types.Vec3
  | V3sub (_, _) -> Types.Vec3
  | V3mul (_, _) -> Types.Vec3
  | V3div (_, _) -> Types.Vec3
  | V3scale (_, _) -> Types.Vec3
  | V3neg _ -> Types.Vec3
  | V4add (_, _) -> Types.Vec4
  | V4sub (_, _) -> Types.Vec4
  | V4mul (_, _) -> Types.Vec4
  | V4div (_, _) -> Types.Vec4
  | V4scale (_, _) -> Types.Vec4
  | V4neg _ -> Types.Vec4
  | V2min (_, _) -> Types.Vec2
  | V2max (_, _) -> Types.Vec2
  | V2clamp (_, _, _) -> Types.Vec2
  | V2mix (_, _, _) -> Types.Vec2
  | V3min (_, _) -> Types.Vec3
  | V3max (_, _) -> Types.Vec3
  | V3clamp (_, _, _) -> Types.Vec3
  | V3mix (_, _, _) -> Types.Vec3
  | V4min (_, _) -> Types.Vec4
  | V4max (_, _) -> Types.Vec4
  | V4clamp (_, _, _) -> Types.Vec4
  | V4mix (_, _, _) -> Types.Vec4
  | V2x _ -> Types.Float
  | V2y _ -> Types.Float
  | V3x _ -> Types.Float
  | V3y _ -> Types.Float
  | V3z _ -> Types.Float
  | V3xy _ -> Types.Vec2
  | V4x _ -> Types.Float
  | V4y _ -> Types.Float
  | V4z _ -> Types.Float
  | V4w _ -> Types.Float
  | V4xyz _ -> Types.Vec3
  | V4xy _ -> Types.Vec2
  | Dot_v2 (_, _) -> Types.Float
  | Dot_v3 (_, _) -> Types.Float
  | Dot_v4 (_, _) -> Types.Float
  | Cross_v3 (_, _) -> Types.Vec3
  | Length_v2 _ -> Types.Float
  | Length_v3 _ -> Types.Float
  | Length_v4 _ -> Types.Float
  | Distance_v3 (_, _) -> Types.Float
  | Normalize_v2 _ -> Types.Vec2
  | Normalize_v3 _ -> Types.Vec3
  | Normalize_v4 _ -> Types.Vec4
  | Reflect_v3 (_, _) -> Types.Vec3
  | Refract_v3 (_, _, _) -> Types.Vec3
  | Dpdx_f _ -> Types.Float
  | Dpdy_f _ -> Types.Float
  | Fwidth_f _ -> Types.Float
  | Mat2_mul_vec2 (_, _) -> Types.Vec2
  | Mat3_mul_vec3 (_, _) -> Types.Vec3
  | Mat4_mul_vec4 (_, _) -> Types.Vec4
  | Mat2_mul_mat2 (_, _) -> Types.Mat2
  | Mat3_mul_mat3 (_, _) -> Types.Mat3
  | Mat4_mul_mat4 (_, _) -> Types.Mat4
  | Transpose_m2 _ -> Types.Mat2
  | Transpose_m3 _ -> Types.Mat3
  | Transpose_m4 _ -> Types.Mat4
  | Inverse_m4 _ -> Types.Mat4
  | Determinant_m4 _ -> Types.Float
  | Abs_f _ -> Types.Float
  | Sign_f _ -> Types.Float
  | Floor _ -> Types.Float
  | Ceil _ -> Types.Float
  | Fract _ -> Types.Float
  | Sqrt _ -> Types.Float
  | InverseSqrt _ -> Types.Float
  | Pow (_, _) -> Types.Float
  | Exp _ -> Types.Float
  | Log _ -> Types.Float
  | Sin _ -> Types.Float
  | Cos _ -> Types.Float
  | Tan _ -> Types.Float
  | Asin _ -> Types.Float
  | Acos _ -> Types.Float
  | Atan _ -> Types.Float
  | Atan2 (_, _) -> Types.Float
  | Min_f (_, _) -> Types.Float
  | Max_f (_, _) -> Types.Float
  | Clamp_f (_, _, _) -> Types.Float
  | Mix_f (_, _, _) -> Types.Float
  | Step_f (_, _) -> Types.Float
  | Smoothstep_f (_, _, _) -> Types.Float
  | Float_of_int _ -> Types.Float
  | Int_of_float _ -> Types.Int
  | UInt_of_int _ -> Types.UInt
  | Int_of_uint _ -> Types.Int
  | Texture2D (_, _) -> Types.Vec4
  | Texture2D_lod (_, _, _) -> Types.Vec4
  | Texture2DShadow (_, _) -> Types.Float
  | TextureCube (_, _) -> Types.Vec4
  | TexelFetch2D (_, _, _) -> Types.Vec4
  | Arr_make (d, _) -> d
  | Arr_get (d, _, _) -> array_elem_ty d
  | Call (ty, _, _) -> ty
;;
