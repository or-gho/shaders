open Shaders_utils
open Shader

(* ================================================================== *)
(* Shared                                                              *)
(* ================================================================== *)

type backend =
  | GLSL
  | GLSL_ES
  | WGSL

let float_lit (f : float) : string =
  match classify_float f with
  | FP_nan -> "0.0"
  | FP_infinite -> if f > 0.0 then "1e38" else "-1e38"
  | _ ->
    let s = string_of_float f in
    let len = String.length s in
    if len > 0 && s.[len - 1] = '.' then s ^ "0" else s
;;

let pad n = String.make n ' '

(* GLSL + WGSL share precedence levels because the operators coincide *)
let p_low = 0
let p_or = 3
let p_and = 4
let p_eq = 5
let p_rel = 6
let p_add = 7
let p_mul = 8
let p_unary = 9
let p_post = 10
let paren ~prec ~min_prec s = if prec < min_prec then "(" ^ s ^ ")" else s

(* avoid emitting "--x" which GLSL lexes as decrement *)
let unary_minus_guard s = if String.length s > 0 && s.[0] = '-' then " " ^ s else s

(* User-defined helpers are emitted as [_fn_<name>] so they cannot collide
   with GLSL/WGSL builtins or user declarations. *)
let fn_name name = "_fn_" ^ name

(* Hoist user-defined helpers out of [main]; emitters decide ordering
   and signature syntax per backend. *)
let split_fns body =
  let fns, rest =
    List.partition
      (fun s ->
         match s with
         | Stmt.Fn_def _ -> true
         | _ -> false)
      body
  in
  ( List.map
      (fun s ->
         match s with
         | Stmt.Fn_def d -> d
         | _ -> assert false)
      fns
  , rest )
;;

(* [Expr.packed] is existential; consumers match [Expr.Pack] inline and
   feed the inner expression to a GADT-polymorphic function. *)
let packed_args : ('a. 'a Expr.t -> string) -> Expr.packed list -> string =
  fun emit args ->
  String.concat
    ", "
    (List.map
       (fun a ->
          match a with
          | Expr.Pack e -> emit e)
       args)
;;

(* ================================================================== *)
(* Layout: single source of truth for attribute locations and          *)
(* uniform/sampler bindings.  Both shader emission and host reflection *)
(* consume these records so they can never diverge.                    *)
(* ================================================================== *)

module Layout = struct
  type attribute_info =
    { attr_name : string
    ; attr_ty : any_typ
    ; attr_location : int
    ; attr_width : int
    }

  type uniform_info =
    { unif_name : string
    ; unif_ty : any_typ
    ; unif_group : int
    ; unif_binding : int
    ; unif_sampler_binding : int option
    }

  type uniform_layout =
    { ul_data : (any_typ * string) list
      (* non-sampler uniforms, in declaration order; packed into the
       single [Uniforms] struct *)
    ; ul_samplers : (any_typ * string * int * int) list
      (* (ty, name, texture_binding, sampler_binding) in declaration order *)
    ; ul_infos : uniform_info list
    }

  let is_sampler (Any t) = Types.is_sampler t

  let sampler_kind (Any t) =
    match t with
    | Types.Sampler2DShadow -> Some "sampler_comparison"
    | Types.Sampler2D | Types.Sampler3D | Types.SamplerCube | Types.Sampler2DArray ->
      Some "sampler"
    | _ -> None
  ;;

  let attr_width (Any t) =
    match t with
    | Types.Mat2 -> 2
    | Types.Mat3 -> 3
    | Types.Mat4 -> 4
    | _ -> 1
  ;;

  (* Vertex attributes occupy consecutive locations; matrices consume
     [attr_width] locations each (std140-style), matching the host-side
     vertex buffer layout in [reflect_attributes]. *)
  let attributes attrs : attribute_info list =
    let next = ref 0 in
    List.map
      (fun (any, name) ->
         let info =
           { attr_name = name
           ; attr_ty = any
           ; attr_location = !next
           ; attr_width = attr_width any
           }
         in
         next := !next + info.attr_width;
         info)
      attrs
  ;;

  (* WGSL binding assignment for one stage's uniforms: non-sampler
     uniforms share the [Uniforms] struct at binding 0; each sampler
     uniform then claims two consecutive bindings (texture object then
     sampler object) in declaration order.  [group] is the stage's
     @group index (0 = vertex, 1 = fragment). *)
  let uniforms ~group unifs : uniform_layout =
    let data, samplers = List.partition (fun (any, _) -> not (is_sampler any)) unifs in
    let first_sampler_binding = if data = [] then 0 else 1 in
    let samplers_with_bindings =
      List.mapi
        (fun i (any, name) ->
           let tex = first_sampler_binding + (i * 2) in
           any, name, tex, tex + 1)
        samplers
    in
    let infos =
      (* data uniforms all live in the Uniforms struct at binding 0 *)
      List.map
        (fun (any, name) ->
           { unif_name = name
           ; unif_ty = any
           ; unif_group = group
           ; unif_binding = 0
           ; unif_sampler_binding = None
           })
        data
      @ List.map
          (fun (any, name, tex, samp) ->
             { unif_name = name
             ; unif_ty = any
             ; unif_group = group
             ; unif_binding = tex
             ; unif_sampler_binding = Some samp
             })
          samplers_with_bindings
    in
    { ul_data = data; ul_samplers = samplers_with_bindings; ul_infos = infos }
  ;;
end

(* ================================================================== *)
(* Deterministic local-name normalization                              *)
(* ================================================================== *)

(* Local names minted by the eDSL allocator are globally unique — the
   counter never rewinds, so prebuilt [S.*] blocks and concurrent builds
   cannot collide — but their numbering depends on build history.  At
   emission time we therefore renumber every [Stmt.Let] binder in
   deterministic traversal order to [_l1], [_l2], ... and resolve all
   references through the same map, so emitted sources are reproducible
   per shader.  [recurse_fns] controls whether [Fn_def] bodies are
   included: renaming wants them (their locals are emitted too), while
   the uniqueness check wants each function scope checked separately. *)
let rec let_names_of_stmts : type s. bool -> s Stmt.stmt list -> string list =
  fun recurse_fns ss -> List.concat_map (let_names_of_stmt recurse_fns) ss

and let_names_of_stmt : type s. bool -> s Stmt.stmt -> string list =
  fun recurse_fns s ->
  match s with
  | Stmt.Let (_, name, _) -> [ name ]
  | Stmt.If (_, thn, els) ->
    let_names_of_stmts recurse_fns thn @ let_names_of_stmts recurse_fns els
  | Stmt.For (_, _, _, body)
  | Stmt.While (_, body)
  | Stmt.DoWhile (body, _)
  | Stmt.Block body -> let_names_of_stmts recurse_fns body
  | Stmt.Switch (_, cases, dflt) ->
    List.concat_map (fun (_, b) -> let_names_of_stmts recurse_fns b) cases
    @
      (match dflt with
      | None -> []
      | Some b -> let_names_of_stmts recurse_fns b)
  | Stmt.Fn_def d ->
    if recurse_fns then let_names_of_stmts recurse_fns d.Stmt.fd_body else []
  | _ -> []
;;

let rec local_names_of_stmts : type s. s Stmt.stmt list -> string list =
  fun ss -> List.concat_map local_names_of_stmt ss

and local_names_of_stmt : type s. s Stmt.stmt -> string list =
  fun s ->
  match s with
  | Stmt.Let (_, name, _) -> [ name ]
  | Stmt.If (_, thn, els) -> local_names_of_stmts thn @ local_names_of_stmts els
  | Stmt.For ((_, name), _, _, body) -> name :: local_names_of_stmts body
  | Stmt.While (_, body) | Stmt.DoWhile (body, _) | Stmt.Block body ->
    local_names_of_stmts body
  | Stmt.Switch (_, cases, dflt) ->
    List.concat_map (fun (_, b) -> local_names_of_stmts b) cases
    @
      (match dflt with
      | None -> []
      | Some b -> local_names_of_stmts b)
  | Stmt.Fn_def d -> local_names_of_stmts d.Stmt.fd_body
  | _ -> []
;;

(* Map every distinct [Stmt.Let] name in [body] (including helper
   function bodies) to a sequential [_lN] name.  Returns the identity
   function for names outside the map (interface variables, [_fN]
   for-loop variables, function names), which cannot collide with
   [_lN] generated names. *)
let local_renames (body : 'a Stmt.stmt list) : string -> string =
  let tbl = Hashtbl.create 32 in
  List.iteri
    (fun i name -> Hashtbl.replace tbl name (Printf.sprintf "_l%d" (i + 1)))
    (let_names_of_stmts true body);
  fun name ->
    match Hashtbl.find_opt tbl name with
    | Some renamed -> renamed
    | None -> name
;;

let find_duplicate names =
  let rec scan = function
    | a :: (b :: _ as t) -> if a = b then Some a else scan t
    | _ -> None
  in
  scan (List.sort compare names)
;;

module String_set = Set.Make (String)

(* ================================================================== *)
(* GLSL backend                                                        *)
(* ================================================================== *)

module Glsl = struct
  (* [make_stmt] closes the recursive emitters over [renames], which
     maps provisional [_lN] allocator names to deterministic per-shader
     names, so the emitter bodies need no extra parameter. *)
  let make_stmt renames =
    let rec expr : type a. ?min_prec:int -> a Expr.t -> string =
      fun ?(min_prec = p_low) e ->
      let go : type b. int -> b Expr.t -> string = fun p x -> expr ~min_prec:p x in
      match e with
      | Expr.Float_const f -> float_lit f
      | Expr.Int_const i -> string_of_int i
      | Expr.UInt_const i -> string_of_int i ^ "u"
      | Expr.Bool_const b -> if b then "true" else "false"
      | Expr.Var (_, name) -> renames name
      | Expr.Frag_coord -> "gl_FragCoord"
      | Expr.Dpdx_f a -> "dFdx(" ^ go p_low a ^ ")"
      | Expr.Dpdy_f a -> "dFdy(" ^ go p_low a ^ ")"
      | Expr.Fwidth_f a -> "fwidth(" ^ go p_low a ^ ")"
      | Expr.Fadd (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
      | Expr.Fsub (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
      | Expr.Fmul (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.Fdiv (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
      | Expr.Fneg a ->
        paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
      | Expr.Iadd (a, b) -> paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go p_add b)
      | Expr.Isub (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
      | Expr.Imul (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.Idiv (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
      | Expr.Ineg a ->
        paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
      | Expr.Flt (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " < " ^ go (p_rel + 1) b)
      | Expr.Fle (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " <= " ^ go (p_rel + 1) b)
      | Expr.Fgt (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " > " ^ go (p_rel + 1) b)
      | Expr.Fge (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " >= " ^ go (p_rel + 1) b)
      | Expr.Feq_f (a, b) ->
        paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " == " ^ go (p_eq + 1) b)
      | Expr.Fne_f (a, b) ->
        paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " != " ^ go (p_eq + 1) b)
      | Expr.Ilt (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " < " ^ go (p_rel + 1) b)
      | Expr.Ile (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " <= " ^ go (p_rel + 1) b)
      | Expr.Igt (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " > " ^ go (p_rel + 1) b)
      | Expr.Ige (a, b) ->
        paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " >= " ^ go (p_rel + 1) b)
      | Expr.Ieq (a, b) ->
        paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " == " ^ go (p_eq + 1) b)
      | Expr.Ine (a, b) ->
        paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " != " ^ go (p_eq + 1) b)
      | Expr.And (a, b) ->
        paren ~prec:p_and ~min_prec (go (p_and + 1) a ^ " && " ^ go (p_and + 1) b)
      | Expr.Or (a, b) ->
        paren ~prec:p_or ~min_prec (go (p_or + 1) a ^ " || " ^ go (p_or + 1) b)
      | Expr.Not a -> paren ~prec:p_unary ~min_prec ("!" ^ go (p_unary + 1) a)
      | Expr.Vec2_of_f a -> "vec2(" ^ go p_low a ^ ")"
      | Expr.Vec2_of_ff (a, b) -> "vec2(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Vec3_of_f a -> "vec3(" ^ go p_low a ^ ")"
      | Expr.Vec3_of_fff (a, b, c) ->
        "vec3(" ^ go p_low a ^ ", " ^ go p_low b ^ ", " ^ go p_low c ^ ")"
      | Expr.Vec3_of_v2_f (v, f) -> "vec3(" ^ go p_low v ^ ", " ^ go p_low f ^ ")"
      | Expr.Vec4_of_f a -> "vec4(" ^ go p_low a ^ ")"
      | Expr.Vec4_of_ffff (a, b, c, d) ->
        "vec4("
        ^ go p_low a
        ^ ", "
        ^ go p_low b
        ^ ", "
        ^ go p_low c
        ^ ", "
        ^ go p_low d
        ^ ")"
      | Expr.Vec4_of_v3_f (v, f) -> "vec4(" ^ go p_low v ^ ", " ^ go p_low f ^ ")"
      | Expr.Vec4_of_v2_ff (v, f, g) ->
        "vec4(" ^ go p_low v ^ ", " ^ go p_low f ^ ", " ^ go p_low g ^ ")"
      | Expr.V2add (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
      | Expr.V2sub (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
      | Expr.V2mul (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.V2div (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
      | Expr.V2scale (s, v) ->
        paren ~prec:p_mul ~min_prec (go p_mul s ^ " * " ^ go (p_mul + 1) v)
      | Expr.V2neg a ->
        paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
      | Expr.V3add (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
      | Expr.V3sub (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
      | Expr.V3mul (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.V3div (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
      | Expr.V3scale (s, v) ->
        paren ~prec:p_mul ~min_prec (go p_mul s ^ " * " ^ go (p_mul + 1) v)
      | Expr.V3neg a ->
        paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
      | Expr.V4add (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
      | Expr.V4sub (a, b) ->
        paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
      | Expr.V4mul (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.V4div (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
      | Expr.V4scale (s, v) ->
        paren ~prec:p_mul ~min_prec (go p_mul s ^ " * " ^ go (p_mul + 1) v)
      | Expr.V4neg a ->
        paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
      | Expr.V2min (a, b) -> "min(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.V2max (a, b) -> "max(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.V2clamp (a, lo, hi) ->
        "clamp(" ^ go p_low a ^ ", " ^ go p_low lo ^ ", " ^ go p_low hi ^ ")"
      | Expr.V2mix (a, b, t) ->
        "mix(" ^ go p_low a ^ ", " ^ go p_low b ^ ", " ^ go p_low t ^ ")"
      | Expr.V3min (a, b) -> "min(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.V3max (a, b) -> "max(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.V3clamp (a, lo, hi) ->
        "clamp(" ^ go p_low a ^ ", " ^ go p_low lo ^ ", " ^ go p_low hi ^ ")"
      | Expr.V3mix (a, b, t) ->
        "mix(" ^ go p_low a ^ ", " ^ go p_low b ^ ", " ^ go p_low t ^ ")"
      | Expr.V4min (a, b) -> "min(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.V4max (a, b) -> "max(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.V4clamp (a, lo, hi) ->
        "clamp(" ^ go p_low a ^ ", " ^ go p_low lo ^ ", " ^ go p_low hi ^ ")"
      | Expr.V4mix (a, b, t) ->
        "mix(" ^ go p_low a ^ ", " ^ go p_low b ^ ", " ^ go p_low t ^ ")"
      | Expr.V2x v -> go p_post v ^ ".x"
      | Expr.V2y v -> go p_post v ^ ".y"
      | Expr.V3x v -> go p_post v ^ ".x"
      | Expr.V3y v -> go p_post v ^ ".y"
      | Expr.V3z v -> go p_post v ^ ".z"
      | Expr.V3xy v -> go p_post v ^ ".xy"
      | Expr.V4x v -> go p_post v ^ ".x"
      | Expr.V4y v -> go p_post v ^ ".y"
      | Expr.V4z v -> go p_post v ^ ".z"
      | Expr.V4w v -> go p_post v ^ ".w"
      | Expr.V4xyz v -> go p_post v ^ ".xyz"
      | Expr.V4xy v -> go p_post v ^ ".xy"
      | Expr.Dot_v2 (a, b) -> "dot(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Dot_v3 (a, b) -> "dot(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Dot_v4 (a, b) -> "dot(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Cross_v3 (a, b) -> "cross(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Length_v2 v -> "length(" ^ go p_low v ^ ")"
      | Expr.Length_v3 v -> "length(" ^ go p_low v ^ ")"
      | Expr.Length_v4 v -> "length(" ^ go p_low v ^ ")"
      | Expr.Distance_v3 (a, b) -> "distance(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Normalize_v2 v -> "normalize(" ^ go p_low v ^ ")"
      | Expr.Normalize_v3 v -> "normalize(" ^ go p_low v ^ ")"
      | Expr.Normalize_v4 v -> "normalize(" ^ go p_low v ^ ")"
      | Expr.Reflect_v3 (i, n) -> "reflect(" ^ go p_low i ^ ", " ^ go p_low n ^ ")"
      | Expr.Refract_v3 (i, n, e) ->
        "refract(" ^ go p_low i ^ ", " ^ go p_low n ^ ", " ^ go p_low e ^ ")"
      | Expr.Mat2_mul_vec2 (m, v) ->
        paren ~prec:p_mul ~min_prec (go p_mul m ^ " * " ^ go (p_mul + 1) v)
      | Expr.Mat3_mul_vec3 (m, v) ->
        paren ~prec:p_mul ~min_prec (go p_mul m ^ " * " ^ go (p_mul + 1) v)
      | Expr.Mat4_mul_vec4 (m, v) ->
        paren ~prec:p_mul ~min_prec (go p_mul m ^ " * " ^ go (p_mul + 1) v)
      | Expr.Mat2_mul_mat2 (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.Mat3_mul_mat3 (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.Mat4_mul_mat4 (a, b) ->
        paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
      | Expr.Transpose_m2 m -> "transpose(" ^ go p_low m ^ ")"
      | Expr.Transpose_m3 m -> "transpose(" ^ go p_low m ^ ")"
      | Expr.Transpose_m4 m -> "transpose(" ^ go p_low m ^ ")"
      | Expr.Inverse_m4 m -> "inverse(" ^ go p_low m ^ ")"
      | Expr.Determinant_m4 m -> "determinant(" ^ go p_low m ^ ")"
      | Expr.Abs_f a -> "abs(" ^ go p_low a ^ ")"
      | Expr.Sign_f a -> "sign(" ^ go p_low a ^ ")"
      | Expr.Floor a -> "floor(" ^ go p_low a ^ ")"
      | Expr.Ceil a -> "ceil(" ^ go p_low a ^ ")"
      | Expr.Fract a -> "fract(" ^ go p_low a ^ ")"
      | Expr.Sqrt a -> "sqrt(" ^ go p_low a ^ ")"
      | Expr.InverseSqrt a -> "inversesqrt(" ^ go p_low a ^ ")"
      | Expr.Pow (a, b) -> "pow(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Exp a -> "exp(" ^ go p_low a ^ ")"
      | Expr.Log a -> "log(" ^ go p_low a ^ ")"
      | Expr.Sin a -> "sin(" ^ go p_low a ^ ")"
      | Expr.Cos a -> "cos(" ^ go p_low a ^ ")"
      | Expr.Tan a -> "tan(" ^ go p_low a ^ ")"
      | Expr.Asin a -> "asin(" ^ go p_low a ^ ")"
      | Expr.Acos a -> "acos(" ^ go p_low a ^ ")"
      | Expr.Atan a -> "atan(" ^ go p_low a ^ ")"
      | Expr.Atan2 (y, x) -> "atan(" ^ go p_low y ^ ", " ^ go p_low x ^ ")"
      | Expr.Min_f (a, b) -> "min(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Max_f (a, b) -> "max(" ^ go p_low a ^ ", " ^ go p_low b ^ ")"
      | Expr.Clamp_f (x, lo, hi) ->
        "clamp(" ^ go p_low x ^ ", " ^ go p_low lo ^ ", " ^ go p_low hi ^ ")"
      | Expr.Mix_f (a, b, t) ->
        "mix(" ^ go p_low a ^ ", " ^ go p_low b ^ ", " ^ go p_low t ^ ")"
      | Expr.Step_f (e, x) -> "step(" ^ go p_low e ^ ", " ^ go p_low x ^ ")"
      | Expr.Smoothstep_f (e0, e1, x) ->
        "smoothstep(" ^ go p_low e0 ^ ", " ^ go p_low e1 ^ ", " ^ go p_low x ^ ")"
      | Expr.Float_of_int i -> "float(" ^ go p_low i ^ ")"
      | Expr.Int_of_float f -> "int(" ^ go p_low f ^ ")"
      | Expr.UInt_of_int i -> "uint(" ^ go p_low i ^ ")"
      | Expr.Int_of_uint u -> "int(" ^ go p_low u ^ ")"
      | Expr.Texture2D (s, uv) -> "texture(" ^ go p_low s ^ ", " ^ go p_low uv ^ ")"
      | Expr.Texture2D_lod (s, uv, l) ->
        "textureLod(" ^ go p_low s ^ ", " ^ go p_low uv ^ ", " ^ go p_low l ^ ")"
      | Expr.Texture2DShadow (s, uv) -> "texture(" ^ go p_low s ^ ", " ^ go p_low uv ^ ")"
      | Expr.TextureCube (s, d) -> "texture(" ^ go p_low s ^ ", " ^ go p_low d ^ ")"
      | Expr.TexelFetch2D (s, c, l) ->
        "texelFetch(" ^ go p_low s ^ ", " ^ go p_low c ^ ", " ^ go p_low l ^ ")"
      | Expr.Arr_make (d, es) ->
        Types.glsl_name d
        ^ "("
        ^ String.concat ", " (List.map (fun e -> go p_low e) es)
        ^ ")"
      | Expr.Arr_get (_, a, i) -> go p_low a ^ "[" ^ go p_low i ^ "]"
      | Expr.Call (_, name, args) ->
        fn_name name ^ "(" ^ packed_args (fun e -> go p_low e) args ^ ")"
    in
    let rec stmt : type a. indent:int -> a Stmt.stmt -> string =
      fun ~indent s ->
      let p1 = pad indent
      and p2 = pad (indent + 2) in
      let seq n ss = String.concat "" (List.map (stmt ~indent:n) ss) in
      match s with
      | Stmt.Assign ((_, name), e) -> p1 ^ renames name ^ " = " ^ expr e ^ ";\n"
      | Stmt.Assign_index ((_, name), i, e) ->
        p1 ^ renames name ^ "[" ^ expr i ^ "] = " ^ expr e ^ ";\n"
      | Stmt.Let (typ, name, e) ->
        (match typ with
         | Types.Array (n, elem) ->
           p1
           ^ Types.glsl_name elem
           ^ " "
           ^ renames name
           ^ "["
           ^ string_of_int n
           ^ "] = "
           ^ expr e
           ^ ";\n"
         | _ -> p1 ^ Types.glsl_name typ ^ " " ^ renames name ^ " = " ^ expr e ^ ";\n")
      | Stmt.Expr_stmt e -> p1 ^ expr e ^ ";\n"
      | Stmt.If (c, thn, els) ->
        if els = []
        then p1 ^ "if (" ^ expr c ^ ") {\n" ^ seq (indent + 2) thn ^ p1 ^ "}\n"
        else
          p1
          ^ "if ("
          ^ expr c
          ^ ") {\n"
          ^ seq (indent + 2) thn
          ^ p1
          ^ "} else {\n"
          ^ seq (indent + 2) els
          ^ p1
          ^ "}\n"
      | Stmt.For ((typ, i), start, stop, body) ->
        p1
        ^ "for ("
        ^ Types.glsl_name typ
        ^ " "
        ^ renames i
        ^ " = "
        ^ expr start
        ^ "; "
        ^ renames i
        ^ " < "
        ^ expr stop
        ^ "; "
        ^ renames i
        ^ "++) {\n"
        ^ seq (indent + 2) body
        ^ p1
        ^ "}\n"
      | Stmt.While (c, body) ->
        p1 ^ "while (" ^ expr c ^ ") {\n" ^ seq (indent + 2) body ^ p1 ^ "}\n"
      | Stmt.DoWhile (body, c) ->
        p1 ^ "do {\n" ^ seq (indent + 2) body ^ p1 ^ "} while (" ^ expr c ^ ");\n"
      | Stmt.Switch (e, cases, default) ->
        let case_s (v, body) =
          p2
          ^ "case "
          ^ string_of_int v
          ^ ":\n"
          ^ seq (indent + 4) body
          ^ p2
          ^ "  break;\n"
        in
        let dflt =
          match default with
          | None -> ""
          | Some body -> p2 ^ "default:\n" ^ seq (indent + 4) body ^ p2 ^ "  break;\n"
        in
        p1
        ^ "switch ("
        ^ expr e
        ^ ") {\n"
        ^ String.concat "" (List.map case_s cases)
        ^ dflt
        ^ p1
        ^ "}\n"
      | Stmt.Break -> p1 ^ "break;\n"
      | Stmt.Continue -> p1 ^ "continue;\n"
      | Stmt.Discard -> p1 ^ "discard;\n"
      | Stmt.Block body -> p1 ^ "{\n" ^ seq (indent + 2) body ^ p1 ^ "}\n"
      | Stmt.Return e -> p1 ^ "return " ^ expr e ^ ";\n"
      | Stmt.Return_unit -> p1 ^ "return;\n"
      | Stmt.Fn_apply (name, args) ->
        p1 ^ fn_name name ^ "(" ^ packed_args (fun e -> expr e) args ^ ");\n"
      | Stmt.Fn_def _ -> invalid_arg "transpile: function definitions must be top-level"
    in
    stmt
  ;;

  let ret_ty_name = function
    | None -> "void"
    | Some (Any ty) -> Types.glsl_name ty
  ;;

  let fn_signature fd =
    let params =
      String.concat
        ", "
        (List.map (fun (Any ty, n) -> Types.glsl_name ty ^ " " ^ n) fd.Stmt.fd_params)
    in
    ret_ty_name fd.Stmt.fd_ret ^ " " ^ fn_name fd.Stmt.fd_name ^ "(" ^ params ^ ")"
  ;;

  (* Prototypes first so helpers may call each other regardless of
     definition order (GLSL has no forward references). *)
  let emit_fn_defs b stmt fns =
    List.iter
      (fun fd -> Printf.ksprintf (Buffer.add_string b) "%s;\n" (fn_signature fd))
      fns;
    List.iter
      (fun fd ->
         Printf.ksprintf (Buffer.add_string b) "%s {\n" (fn_signature fd);
         List.iter (fun s -> Buffer.add_string b (stmt ~indent:2 s)) fd.Stmt.fd_body;
         Buffer.add_string b "}\n")
      fns
  ;;

  (* ----- emit whole vertex shader ----- *)
  let emit_es_precision () =
    "precision highp float;\n\
     precision highp int;\n\
     precision highp sampler2D;\n\
     precision highp sampler3D;\n\
     precision highp samplerCube;\n\
     precision highp sampler2DShadow;\n\n"
  ;;

  let emit_vertex ~es (sh : (Shader.vertex_stage, _, _, _) Shader.t) : string =
    let b = Buffer.create 4096 in
    let addf fmt = Printf.ksprintf (Buffer.add_string b) fmt in
    if es
    then addf "#version 300 es\n\n%s" (emit_es_precision ())
    else addf "#version 330 core\n\n";
    List.iter
      (fun info ->
         match info.Layout.attr_ty with
         | Any typ ->
           addf
             "layout(location = %d) in %s %s;\n"
             info.Layout.attr_location
             (Types.glsl_name typ)
             info.Layout.attr_name)
      (Layout.attributes sh.attrs);
    List.iter
      (fun (Any typ, name) -> addf "uniform %s %s;\n" (Types.glsl_name typ) name)
      sh.unifs;
    List.iter
      (fun (Any typ, name) -> addf "out %s %s;\n" (Types.glsl_name typ) name)
      sh.varys;
    let stmt = make_stmt (local_renames sh.body) in
    let fns, body = split_fns sh.body in
    emit_fn_defs b stmt fns;
    addf "\nvoid main() {\n";
    List.iter (fun s -> Buffer.add_string b (stmt ~indent:2 s)) body;
    addf "}\n";
    Buffer.contents b
  ;;

  (* ----- emit whole fragment shader ----- *)
  let emit_fragment ~es (sh : (Shader.fragment_stage, _, _, _) Shader.t) : string =
    let b = Buffer.create 4096 in
    let addf fmt = Printf.ksprintf (Buffer.add_string b) fmt in
    if es
    then addf "#version 300 es\n\n%s" (emit_es_precision ())
    else addf "#version 330 core\n\n";
    List.iter
      (fun (Any typ, name) -> addf "in %s %s;\n" (Types.glsl_name typ) name)
      sh.varys;
    List.iter
      (fun (Any typ, name) -> addf "uniform %s %s;\n" (Types.glsl_name typ) name)
      sh.unifs;
    List.iteri
      (fun i (Any typ, name) ->
         addf "layout(location = %d) out %s %s;\n" i (Types.glsl_name typ) name)
      sh.outs;
    let stmt = make_stmt (local_renames sh.body) in
    let fns, body = split_fns sh.body in
    emit_fn_defs b stmt fns;
    addf "\nvoid main() {\n";
    List.iter (fun s -> Buffer.add_string b (stmt ~indent:2 s)) body;
    addf "}\n";
    Buffer.contents b
  ;;
end

(* ================================================================== *)
(* WGSL backend                                                        *)
(* ================================================================== *)

module Wgsl = struct
  type scope =
    { attrs : string list
    ; unifs : string list (* non-sampler uniforms inside struct Uniforms *)
    ; bool_unifs : string list
    ; varys : string list
    ; outs : string list
    ; position : string option
    ; is_vertex : bool
    ; renames : string -> string (* provisional [_lN] -> per-shader name *)
    }

  let ref_of scope name =
    match scope.position with
    | Some pos when pos = name -> "output.position"
    | _ ->
      if List.mem name scope.attrs
      then "input." ^ name
      else if List.mem name scope.bool_unifs
      then "(uniforms." ^ name ^ " != 0u)"
      else if List.mem name scope.unifs
      then "uniforms." ^ name
      else if List.mem name scope.varys
      then if scope.is_vertex then "output." ^ name else "input." ^ name
      else if List.mem name scope.outs
      then "output." ^ name
      else scope.renames name
  ;;

  let sampler_name : type a. scope -> a Expr.t -> string =
    fun sc e ->
    match e with
    | Expr.Var (_, name) -> sc.renames name ^ "_sampler"
    | _ -> "samp"
  ;;

  let uses_inverse_stmt body =
    Stmt.exists
      (fun (type a) (e : a Expr.t) ->
         match e with
         | Expr.Inverse_m4 _ -> true
         | _ -> false)
      (fun (type s) (_ : s Stmt.stmt) -> false)
      body
  ;;

  let mat4_inverse_helper =
    "fn _mat4_inverse(m: mat4x4<f32>) -> mat4x4<f32> {\n"
    ^ "  let c00 = m[2][2] * m[3][3] - m[3][2] * m[2][3];\n"
    ^ "  let c02 = m[1][2] * m[3][3] - m[3][2] * m[1][3];\n"
    ^ "  let c03 = m[1][2] * m[2][3] - m[2][2] * m[1][3];\n"
    ^ "  let c04 = m[2][1] * m[3][3] - m[3][1] * m[2][3];\n"
    ^ "  let c06 = m[1][1] * m[3][3] - m[3][1] * m[1][3];\n"
    ^ "  let c07 = m[1][1] * m[2][3] - m[2][1] * m[1][3];\n"
    ^ "  let c08 = m[2][1] * m[3][2] - m[3][1] * m[2][2];\n"
    ^ "  let c10 = m[1][1] * m[3][2] - m[3][1] * m[1][2];\n"
    ^ "  let c11 = m[1][1] * m[2][2] - m[2][1] * m[1][2];\n"
    ^ "  let c12 = m[2][0] * m[3][3] - m[3][0] * m[2][3];\n"
    ^ "  let c14 = m[1][0] * m[3][3] - m[3][0] * m[1][3];\n"
    ^ "  let c15 = m[1][0] * m[2][3] - m[2][0] * m[1][3];\n"
    ^ "  let c16 = m[2][0] * m[3][2] - m[3][0] * m[2][2];\n"
    ^ "  let c18 = m[1][0] * m[3][2] - m[3][0] * m[1][2];\n"
    ^ "  let c19 = m[1][0] * m[2][2] - m[2][0] * m[1][2];\n"
    ^ "  let c20 = m[2][0] * m[3][1] - m[3][0] * m[2][1];\n"
    ^ "  let c22 = m[1][0] * m[3][1] - m[3][0] * m[1][1];\n"
    ^ "  let c23 = m[1][0] * m[2][1] - m[2][0] * m[1][1];\n"
    ^ "  let f0 = vec4<f32>(c00, c00, c02, c03);\n"
    ^ "  let f1 = vec4<f32>(c04, c04, c06, c07);\n"
    ^ "  let f2 = vec4<f32>(c08, c08, c10, c11);\n"
    ^ "  let f3 = vec4<f32>(c12, c12, c14, c15);\n"
    ^ "  let f4 = vec4<f32>(c16, c16, c18, c19);\n"
    ^ "  let f5 = vec4<f32>(c20, c20, c22, c23);\n"
    ^ "  let v0 = vec4<f32>(m[1][0], m[0][0], m[0][0], m[0][0]);\n"
    ^ "  let v1 = vec4<f32>(m[1][1], m[0][1], m[0][1], m[0][1]);\n"
    ^ "  let v2 = vec4<f32>(m[1][2], m[0][2], m[0][2], m[0][2]);\n"
    ^ "  let v3 = vec4<f32>(m[1][3], m[0][3], m[0][3], m[0][3]);\n"
    ^ "  let i0 = v1 * f0 - v2 * f1 + v3 * f2;\n"
    ^ "  let i1 = v0 * f0 - v2 * f3 + v3 * f4;\n"
    ^ "  let i2 = v0 * f1 - v1 * f3 + v3 * f5;\n"
    ^ "  let i3 = v0 * f2 - v1 * f4 + v2 * f5;\n"
    ^ "  let sa = vec4<f32>(1.0, -1.0, 1.0, -1.0);\n"
    ^ "  let sb = vec4<f32>(-1.0, 1.0, -1.0, 1.0);\n"
    ^ "  let inv = mat4x4<f32>(i0 * sa, i1 * sb, i2 * sa, i3 * sb);\n"
    ^ "  let r0 = vec4<f32>(inv[0][0], inv[1][0], inv[2][0], inv[3][0]);\n"
    ^ "  let det = dot(m[0], r0);\n"
    ^ "  return inv * (1.0 / det);\n"
    ^ "}\n\n"
  ;;

  let rec expr : type a. ?min_prec:int -> scope -> a Expr.t -> string =
    fun ?(min_prec = p_low) scope e ->
    let go : type b. int -> b Expr.t -> string = fun p x -> expr ~min_prec:p scope x in
    let go0 : type b. b Expr.t -> string = fun x -> expr scope x in
    match e with
    (* the `f` suffix makes literals concrete f32; bare literals are
       AbstractFloat and naga rejects them in non-const-expressions *)
    | Expr.Float_const f -> float_lit f ^ "f"
    | Expr.Int_const i -> string_of_int i
    | Expr.UInt_const i -> string_of_int i ^ "u"
    | Expr.Bool_const b -> if b then "true" else "false"
    | Expr.Var (_, name) -> ref_of scope name
    | Expr.Frag_coord -> "input.position"
    | Expr.Dpdx_f a -> "dpdx(" ^ go0 a ^ ")"
    | Expr.Dpdy_f a -> "dpdy(" ^ go0 a ^ ")"
    | Expr.Fwidth_f a -> "fwidth(" ^ go0 a ^ ")"
    | Expr.Fadd (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
    | Expr.Fsub (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
    | Expr.Fmul (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.Fdiv (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
    | Expr.Fneg a ->
      paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
    | Expr.Iadd (a, b) -> paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go p_add b)
    | Expr.Isub (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
    | Expr.Imul (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.Idiv (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
    | Expr.Ineg a ->
      paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
    | Expr.Flt (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " < " ^ go (p_rel + 1) b)
    | Expr.Fle (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " <= " ^ go (p_rel + 1) b)
    | Expr.Fgt (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " > " ^ go (p_rel + 1) b)
    | Expr.Fge (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " >= " ^ go (p_rel + 1) b)
    | Expr.Feq_f (a, b) ->
      paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " == " ^ go (p_eq + 1) b)
    | Expr.Fne_f (a, b) ->
      paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " != " ^ go (p_eq + 1) b)
    | Expr.Ilt (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " < " ^ go (p_rel + 1) b)
    | Expr.Ile (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " <= " ^ go (p_rel + 1) b)
    | Expr.Igt (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " > " ^ go (p_rel + 1) b)
    | Expr.Ige (a, b) ->
      paren ~prec:p_rel ~min_prec (go (p_rel + 1) a ^ " >= " ^ go (p_rel + 1) b)
    | Expr.Ieq (a, b) ->
      paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " == " ^ go (p_eq + 1) b)
    | Expr.Ine (a, b) ->
      paren ~prec:p_eq ~min_prec (go (p_eq + 1) a ^ " != " ^ go (p_eq + 1) b)
    | Expr.And (a, b) ->
      paren ~prec:p_and ~min_prec (go (p_and + 1) a ^ " && " ^ go (p_and + 1) b)
    | Expr.Or (a, b) ->
      paren ~prec:p_or ~min_prec (go (p_or + 1) a ^ " || " ^ go (p_or + 1) b)
    | Expr.Not a -> paren ~prec:p_unary ~min_prec ("!" ^ go (p_unary + 1) a)
    (* vector constructors need explicit generic *)
    | Expr.Vec2_of_f a -> "vec2<f32>(" ^ go0 a ^ ")"
    | Expr.Vec2_of_ff (a, b) -> "vec2<f32>(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Vec3_of_f a -> "vec3<f32>(" ^ go0 a ^ ")"
    | Expr.Vec3_of_fff (a, b, c) ->
      "vec3<f32>(" ^ go0 a ^ ", " ^ go0 b ^ ", " ^ go0 c ^ ")"
    | Expr.Vec3_of_v2_f (v, f) -> "vec3<f32>(" ^ go0 v ^ ", " ^ go0 f ^ ")"
    | Expr.Vec4_of_f a -> "vec4<f32>(" ^ go0 a ^ ")"
    | Expr.Vec4_of_ffff (a, b, c, d) ->
      "vec4<f32>(" ^ go0 a ^ ", " ^ go0 b ^ ", " ^ go0 c ^ ", " ^ go0 d ^ ")"
    | Expr.Vec4_of_v3_f (v, f) -> "vec4<f32>(" ^ go0 v ^ ", " ^ go0 f ^ ")"
    | Expr.Vec4_of_v2_ff (v, f, g) ->
      "vec4<f32>(" ^ go0 v ^ ", " ^ go0 f ^ ", " ^ go0 g ^ ")"
    | Expr.V2add (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
    | Expr.V2sub (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
    | Expr.V2mul (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.V2div (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
    | Expr.V2scale (s, v) ->
      paren ~prec:p_mul ~min_prec (go p_mul s ^ " * " ^ go (p_mul + 1) v)
    | Expr.V2neg a ->
      paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
    | Expr.V3add (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
    | Expr.V3sub (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
    | Expr.V3mul (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.V3div (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
    | Expr.V3scale (s, v) ->
      paren ~prec:p_mul ~min_prec (go p_mul s ^ " * " ^ go (p_mul + 1) v)
    | Expr.V3neg a ->
      paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
    | Expr.V4add (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " + " ^ go (p_add + 1) b)
    | Expr.V4sub (a, b) ->
      paren ~prec:p_add ~min_prec (go p_add a ^ " - " ^ go (p_add + 1) b)
    | Expr.V4mul (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.V4div (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " / " ^ go (p_mul + 1) b)
    | Expr.V4scale (s, v) ->
      paren ~prec:p_mul ~min_prec (go p_mul s ^ " * " ^ go (p_mul + 1) v)
    | Expr.V4neg a ->
      paren ~prec:p_unary ~min_prec ("-" ^ unary_minus_guard (go (p_unary + 1) a))
    | Expr.V2min (a, b) -> "min(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.V2max (a, b) -> "max(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.V2clamp (a, lo, hi) -> "clamp(" ^ go0 a ^ ", " ^ go0 lo ^ ", " ^ go0 hi ^ ")"
    | Expr.V2mix (a, b, t) ->
      "mix(" ^ go0 a ^ ", " ^ go0 b ^ ", vec2<f32>(" ^ go0 t ^ "))"
    | Expr.V3min (a, b) -> "min(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.V3max (a, b) -> "max(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.V3clamp (a, lo, hi) -> "clamp(" ^ go0 a ^ ", " ^ go0 lo ^ ", " ^ go0 hi ^ ")"
    | Expr.V3mix (a, b, t) ->
      "mix(" ^ go0 a ^ ", " ^ go0 b ^ ", vec3<f32>(" ^ go0 t ^ "))"
    | Expr.V4min (a, b) -> "min(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.V4max (a, b) -> "max(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.V4clamp (a, lo, hi) -> "clamp(" ^ go0 a ^ ", " ^ go0 lo ^ ", " ^ go0 hi ^ ")"
    | Expr.V4mix (a, b, t) ->
      "mix(" ^ go0 a ^ ", " ^ go0 b ^ ", vec4<f32>(" ^ go0 t ^ "))"
    | Expr.V2x v -> go p_post v ^ ".x"
    | Expr.V2y v -> go p_post v ^ ".y"
    | Expr.V3x v -> go p_post v ^ ".x"
    | Expr.V3y v -> go p_post v ^ ".y"
    | Expr.V3z v -> go p_post v ^ ".z"
    | Expr.V3xy v -> go p_post v ^ ".xy"
    | Expr.V4x v -> go p_post v ^ ".x"
    | Expr.V4y v -> go p_post v ^ ".y"
    | Expr.V4z v -> go p_post v ^ ".z"
    | Expr.V4w v -> go p_post v ^ ".w"
    | Expr.V4xyz v -> go p_post v ^ ".xyz"
    | Expr.V4xy v -> go p_post v ^ ".xy"
    | Expr.Dot_v2 (a, b) -> "dot(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Dot_v3 (a, b) -> "dot(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Dot_v4 (a, b) -> "dot(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Cross_v3 (a, b) -> "cross(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Length_v2 v -> "length(" ^ go0 v ^ ")"
    | Expr.Length_v3 v -> "length(" ^ go0 v ^ ")"
    | Expr.Length_v4 v -> "length(" ^ go0 v ^ ")"
    | Expr.Distance_v3 (a, b) -> "distance(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Normalize_v2 v -> "normalize(" ^ go0 v ^ ")"
    | Expr.Normalize_v3 v -> "normalize(" ^ go0 v ^ ")"
    | Expr.Normalize_v4 v -> "normalize(" ^ go0 v ^ ")"
    | Expr.Reflect_v3 (i, n) -> "reflect(" ^ go0 i ^ ", " ^ go0 n ^ ")"
    | Expr.Refract_v3 (i, n, e) -> "refract(" ^ go0 i ^ ", " ^ go0 n ^ ", " ^ go0 e ^ ")"
    | Expr.Mat2_mul_vec2 (m, v) ->
      paren ~prec:p_mul ~min_prec (go p_mul m ^ " * " ^ go (p_mul + 1) v)
    | Expr.Mat3_mul_vec3 (m, v) ->
      paren ~prec:p_mul ~min_prec (go p_mul m ^ " * " ^ go (p_mul + 1) v)
    | Expr.Mat4_mul_vec4 (m, v) ->
      paren ~prec:p_mul ~min_prec (go p_mul m ^ " * " ^ go (p_mul + 1) v)
    | Expr.Mat2_mul_mat2 (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.Mat3_mul_mat3 (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.Mat4_mul_mat4 (a, b) ->
      paren ~prec:p_mul ~min_prec (go p_mul a ^ " * " ^ go (p_mul + 1) b)
    | Expr.Transpose_m2 m -> "transpose(" ^ go0 m ^ ")"
    | Expr.Transpose_m3 m -> "transpose(" ^ go0 m ^ ")"
    | Expr.Transpose_m4 m -> "transpose(" ^ go0 m ^ ")"
    | Expr.Inverse_m4 m -> "_mat4_inverse(" ^ go0 m ^ ")"
    | Expr.Determinant_m4 m -> "determinant(" ^ go0 m ^ ")"
    | Expr.Abs_f a -> "abs(" ^ go0 a ^ ")"
    | Expr.Sign_f a -> "sign(" ^ go0 a ^ ")"
    | Expr.Floor a -> "floor(" ^ go0 a ^ ")"
    | Expr.Ceil a -> "ceil(" ^ go0 a ^ ")"
    | Expr.Fract a -> "fract(" ^ go0 a ^ ")"
    | Expr.Sqrt a -> "sqrt(" ^ go0 a ^ ")"
    | Expr.InverseSqrt a -> "inverseSqrt(" ^ go0 a ^ ")"
    | Expr.Pow (a, b) -> "pow(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Exp a -> "exp(" ^ go0 a ^ ")"
    | Expr.Log a -> "log(" ^ go0 a ^ ")"
    | Expr.Sin a -> "sin(" ^ go0 a ^ ")"
    | Expr.Cos a -> "cos(" ^ go0 a ^ ")"
    | Expr.Tan a -> "tan(" ^ go0 a ^ ")"
    | Expr.Asin a -> "asin(" ^ go0 a ^ ")"
    | Expr.Acos a -> "acos(" ^ go0 a ^ ")"
    | Expr.Atan a -> "atan(" ^ go0 a ^ ")"
    | Expr.Atan2 (y, x) -> "atan2(" ^ go0 y ^ ", " ^ go0 x ^ ")"
    | Expr.Min_f (a, b) -> "min(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Max_f (a, b) -> "max(" ^ go0 a ^ ", " ^ go0 b ^ ")"
    | Expr.Clamp_f (x, lo, hi) -> "clamp(" ^ go0 x ^ ", " ^ go0 lo ^ ", " ^ go0 hi ^ ")"
    | Expr.Mix_f (a, b, t) -> "mix(" ^ go0 a ^ ", " ^ go0 b ^ ", " ^ go0 t ^ ")"
    | Expr.Step_f (e, x) -> "step(" ^ go0 e ^ ", " ^ go0 x ^ ")"
    | Expr.Smoothstep_f (e0, e1, x) ->
      "smoothstep(" ^ go0 e0 ^ ", " ^ go0 e1 ^ ", " ^ go0 x ^ ")"
    | Expr.Float_of_int i -> "f32(" ^ go0 i ^ ")"
    | Expr.Int_of_float f -> "i32(" ^ go0 f ^ ")"
    | Expr.UInt_of_int i -> "u32(" ^ go0 i ^ ")"
    | Expr.Int_of_uint u -> "i32(" ^ go0 u ^ ")"
    | Expr.Texture2D (s, uv) ->
      "textureSample(" ^ go0 s ^ ", " ^ sampler_name scope s ^ ", " ^ go0 uv ^ ")"
    | Expr.Texture2D_lod (s, uv, l) ->
      "textureSampleLevel("
      ^ go0 s
      ^ ", "
      ^ sampler_name scope s
      ^ ", "
      ^ go0 uv
      ^ ", "
      ^ go0 l
      ^ ")"
    | Expr.Texture2DShadow (s, uv) ->
      let uv_s = go p_post uv in
      "textureSampleCompare("
      ^ go0 s
      ^ ", "
      ^ sampler_name scope s
      ^ ", "
      ^ uv_s
      ^ ".xy, "
      ^ uv_s
      ^ ".z)"
    | Expr.TextureCube (s, d) ->
      "textureSample(" ^ go0 s ^ ", " ^ sampler_name scope s ^ ", " ^ go0 d ^ ")"
    | Expr.TexelFetch2D (s, c, l) ->
      "textureLoad(" ^ go0 s ^ ", " ^ go0 c ^ ", " ^ go0 l ^ ")"
    | Expr.Arr_make (d, es) ->
      Types.wgsl_name d ^ "(" ^ String.concat ", " (List.map go0 es) ^ ")"
    | Expr.Arr_get (_, a, i) -> go0 a ^ "[" ^ go0 i ^ "]"
    | Expr.Call (_, name, args) ->
      fn_name name ^ "(" ^ packed_args (fun e -> go0 e) args ^ ")"
  ;;

  let rec stmt : type a. indent:int -> scope -> a Stmt.stmt -> string =
    fun ~indent scope s ->
    let p1 = pad indent
    and p2 = pad (indent + 2) in
    let seq n ss = String.concat "" (List.map (stmt ~indent:n scope) ss) in
    match s with
    | Stmt.Assign ((_, name), e) -> p1 ^ ref_of scope name ^ " = " ^ expr scope e ^ ";\n"
    | Stmt.Assign_index ((_, name), i, e) ->
      p1 ^ ref_of scope name ^ "[" ^ expr scope i ^ "] = " ^ expr scope e ^ ";\n"
    | Stmt.Let (typ, name, e) ->
      p1
      ^ "var "
      ^ scope.renames name
      ^ ": "
      ^ Types.wgsl_name typ
      ^ " = "
      ^ expr scope e
      ^ ";\n"
    | Stmt.Expr_stmt e -> p1 ^ "_ = " ^ expr scope e ^ ";\n"
    | Stmt.If (c, thn, els) ->
      if els = []
      then p1 ^ "if " ^ expr scope c ^ " {\n" ^ seq (indent + 2) thn ^ p1 ^ "}\n"
      else
        p1
        ^ "if "
        ^ expr scope c
        ^ " {\n"
        ^ seq (indent + 2) thn
        ^ p1
        ^ "} else {\n"
        ^ seq (indent + 2) els
        ^ p1
        ^ "}\n"
    | Stmt.For ((typ, i), start, stop, body) ->
      p1
      ^ "for (var "
      ^ scope.renames i
      ^ ": "
      ^ Types.wgsl_name typ
      ^ " = "
      ^ expr scope start
      ^ "; "
      ^ scope.renames i
      ^ " < "
      ^ expr scope stop
      ^ "; "
      ^ scope.renames i
      ^ "++) {\n"
      ^ seq (indent + 2) body
      ^ p1
      ^ "}\n"
    | Stmt.While (c, body) ->
      p1 ^ "while " ^ expr scope c ^ " {\n" ^ seq (indent + 2) body ^ p1 ^ "}\n"
    | Stmt.DoWhile (body, c) ->
      p1
      ^ "loop {\n"
      ^ seq (indent + 2) body
      ^ p2
      ^ "if !("
      ^ expr scope c
      ^ ") { break; }\n"
      ^ p1
      ^ "}\n"
    | Stmt.Switch (e, cases, default) ->
      let case_s (v, body) =
        p2 ^ "case " ^ string_of_int v ^ ": {\n" ^ seq (indent + 4) body ^ p2 ^ "}\n"
      in
      let dflt =
        match default with
        | None -> p2 ^ "default: {}\n"
        | Some body -> p2 ^ "default: {\n" ^ seq (indent + 4) body ^ p2 ^ "}\n"
      in
      p1
      ^ "switch "
      ^ expr scope e
      ^ " {\n"
      ^ String.concat "" (List.map case_s cases)
      ^ dflt
      ^ p1
      ^ "}\n"
    | Stmt.Break -> p1 ^ "break;\n"
    | Stmt.Continue -> p1 ^ "continue;\n"
    | Stmt.Discard -> p1 ^ "discard;\n"
    | Stmt.Block body -> p1 ^ "{\n" ^ seq (indent + 2) body ^ p1 ^ "}\n"
    | Stmt.Return e -> p1 ^ "return " ^ expr scope e ^ ";\n"
    | Stmt.Return_unit -> p1 ^ "return;\n"
    | Stmt.Fn_apply (name, args) ->
      p1 ^ fn_name name ^ "(" ^ packed_args (fun e -> expr scope e) args ^ ");\n"
    | Stmt.Fn_def _ -> invalid_arg "transpile: function definitions must be top-level"
  ;;

  let emit_fn_defs b scope fns =
    List.iter
      (fun fd ->
         let params =
           String.concat
             ", "
             (List.map
                (fun (Any ty, n) -> n ^ ": " ^ Types.wgsl_name ty)
                fd.Stmt.fd_params)
         in
         let name = fn_name fd.Stmt.fd_name in
         (match fd.Stmt.fd_ret with
          | None -> Printf.ksprintf (Buffer.add_string b) "fn %s(%s) {\n" name params
          | Some (Any ty) ->
            Printf.ksprintf
              (Buffer.add_string b)
              "fn %s(%s) -> %s {\n"
              name
              params
              (Types.wgsl_name ty));
         List.iter (fun s -> Buffer.add_string b (stmt ~indent:2 scope s)) fd.Stmt.fd_body;
         Buffer.add_string b "}\n")
      fns
  ;;

  (* ----- helpers to emit struct and resource definitions ----- *)
  let emit_location_struct name fields =
    let b = Buffer.create 256 in
    Buffer.add_string b (Printf.sprintf "struct %s {\n" name);
    List.iter
      (fun (Any typ, n, loc) ->
         Buffer.add_string
           b
           (Printf.sprintf "  @location(%d) %s: %s,\n" loc n (Types.wgsl_name typ)))
      fields;
    Buffer.add_string b "}\n\n";
    Buffer.contents b
  ;;

  let emit_vertex_output_struct fields =
    let b = Buffer.create 512 in
    Buffer.add_string b "struct VertexOutput {\n";
    Buffer.add_string b "  @builtin(position) position: vec4<f32>,\n";
    List.iter
      (fun (Any typ, n, loc) ->
         Buffer.add_string
           b
           (Printf.sprintf "  @location(%d) %s: %s,\n" loc n (Types.wgsl_name typ)))
      fields;
    Buffer.add_string b "}\n\n";
    Buffer.contents b
  ;;

  let emit_fragment_input_struct fields =
    let b = Buffer.create 512 in
    Buffer.add_string b "struct FragmentInput {\n";
    Buffer.add_string b "  @builtin(position) position: vec4<f32>,\n";
    List.iter
      (fun (Any typ, n, loc) ->
         Buffer.add_string
           b
           (Printf.sprintf "  @location(%d) %s: %s,\n" loc n (Types.wgsl_name typ)))
      fields;
    Buffer.add_string b "}\n\n";
    Buffer.contents b
  ;;

  let emit_uniforms b ~group unifs =
    let open Layout in
    let ul = uniforms ~group unifs in
    if ul.ul_data <> []
    then (
      Buffer.add_string b "struct Uniforms {\n";
      List.iter
        (fun (Any typ, n) ->
           let member_type =
             match typ with
             | Types.Bool -> "u32"
             | _ -> Types.wgsl_name typ
           in
           Buffer.add_string b (Printf.sprintf "  %s: %s,\n" n member_type))
        ul.ul_data;
      Buffer.add_string b "}\n\n";
      Buffer.add_string
        b
        (Printf.sprintf "@group(%d) @binding(0) var<uniform> uniforms: Uniforms;\n" group));
    List.iter
      (fun (any, n, tex_binding, samp_binding) ->
         match any with
         | Any typ ->
           Buffer.add_string
             b
             (Printf.sprintf
                "@group(%d) @binding(%d) var %s: %s;\n"
                group
                tex_binding
                n
                (Types.wgsl_name typ));
           (match sampler_kind any with
            | Some sk ->
              Buffer.add_string
                b
                (Printf.sprintf
                   "@group(%d) @binding(%d) var %s_sampler: %s;\n"
                   group
                   samp_binding
                   n
                   sk)
            | None -> ()))
      ul.ul_samplers;
    if ul.ul_data <> [] || ul.ul_samplers <> [] then Buffer.add_string b "\n";
    let data_names = List.map snd ul.ul_data in
    let bool_names =
      List.filter_map
        (fun (Any typ, n) ->
           match typ with
           | Types.Bool -> Some n
           | _ -> None)
        ul.ul_data
    in
    data_names, bool_names
  ;;

  let located fields = List.mapi (fun i (t, n) -> t, n, i) fields

  let attr_fields attrs =
    List.map
      (fun info -> info.Layout.attr_ty, info.Layout.attr_name, info.Layout.attr_location)
      (Layout.attributes attrs)
  ;;

  (* ----- vertex shader ----- *)
  let emit_vertex (sh : (Shader.vertex_stage, _, _, _) Shader.t) : string =
    let b = Buffer.create 4096 in
    let addf fmt = Printf.ksprintf (Buffer.add_string b) fmt in
    let varys = sh.varys in
    if sh.attrs <> []
    then Buffer.add_string b (emit_location_struct "VertexInput" (attr_fields sh.attrs));
    Buffer.add_string b (emit_vertex_output_struct (located varys));
    let data_unif_names, bool_unif_names = emit_uniforms b ~group:0 sh.unifs in
    if uses_inverse_stmt sh.body then Buffer.add_string b mat4_inverse_helper;
    let scope =
      { attrs = List.map snd sh.attrs
      ; unifs = data_unif_names
      ; bool_unifs = bool_unif_names
      ; varys = List.map snd varys
      ; outs = []
      ; position = Option.map snd sh.position
      ; is_vertex = true
      ; renames = local_renames sh.body
      }
    in
    let fns, body = split_fns sh.body in
    emit_fn_defs b scope fns;
    if sh.attrs <> []
    then addf "@vertex\nfn main(input: VertexInput) -> VertexOutput {\n"
    else addf "@vertex\nfn main() -> VertexOutput {\n";
    addf "  var output: VertexOutput;\n";
    List.iter (fun s -> Buffer.add_string b (stmt ~indent:2 scope s)) body;
    addf "  return output;\n}\n";
    Buffer.contents b
  ;;

  (* ----- fragment shader ----- *)
  let emit_fragment (sh : (Shader.fragment_stage, _, _, _) Shader.t) : string =
    let b = Buffer.create 4096 in
    let addf fmt = Printf.ksprintf (Buffer.add_string b) fmt in
    let varys = sh.varys in
    Buffer.add_string b (emit_fragment_input_struct (located varys));
    if sh.outs <> []
    then Buffer.add_string b (emit_location_struct "FragmentOutput" (located sh.outs));
    let data_unif_names, bool_unif_names = emit_uniforms b ~group:1 sh.unifs in
    if uses_inverse_stmt sh.body then Buffer.add_string b mat4_inverse_helper;
    let params = "input: FragmentInput" in
    let ret = if sh.outs <> [] then " -> FragmentOutput" else "" in
    let scope =
      { attrs = []
      ; unifs = data_unif_names
      ; bool_unifs = bool_unif_names
      ; varys = List.map snd varys
      ; outs = List.map snd sh.outs
      ; position = None
      ; is_vertex = false
      ; renames = local_renames sh.body
      }
    in
    let fns, body = split_fns sh.body in
    emit_fn_defs b scope fns;
    addf "@fragment\nfn main(%s)%s {\n" params ret;
    if sh.outs <> [] then addf "  var output: FragmentOutput;\n";
    List.iter (fun s -> Buffer.add_string b (stmt ~indent:2 scope s)) body;
    if sh.outs <> [] then addf "  return output;\n";
    addf "}\n";
    Buffer.contents b
  ;;
end

(* ================================================================== *)
(* Interface validation & Public API                                   *)
(* ================================================================== *)

(* ================================================================== *)
(* IR validation — consumer-side airlock for [Shader.t] invariants.     *)
(* Producers (the façade and the PPX) check contracts at construction  *)
(* time; we re-assert them here so malformed IR fails loudly instead   *)
(* of emitting invalid GLSL/WGSL.                                       *)
(* ================================================================== *)

let validate_shader : type s. bool -> (s, _, _, _) Shader.t -> (unit, string) result =
  fun is_vertex sh ->
  let ( >>= ) = Result.bind in
  let err fmt = Printf.ksprintf (fun m -> Error ("transpile: " ^ m)) fmt in
  (* ---- stage structure ---- *)
  let stage_check =
    if is_vertex
    then (
      match sh.position with
      | None -> err "vertex shader has no gl_Position output"
      | Some (_, n) ->
        if n <> "gl_Position"
        then err "vertex position output must be named gl_Position"
        else if sh.outs <> []
        then err "vertex shader cannot have outputs"
        else Ok ())
    else if sh.position <> None
    then err "fragment shader cannot have a gl_Position output"
    else if sh.attrs <> []
    then err "fragment shader cannot have attributes"
    else Ok ()
  in
  stage_check
  (* ---- declaration hygiene: unique, valid, non-array names ---- *)
  >>= fun () ->
  let decls =
    List.map (fun (Any ty, n) -> "attribute", Any ty, n) sh.attrs
    @ List.map (fun (Any ty, n) -> "uniform", Any ty, n) sh.unifs
    @ List.map (fun (Any ty, n) -> "varying", Any ty, n) sh.varys
    @ List.map (fun (Any ty, n) -> "output", Any ty, n) sh.outs
  in
  let names = List.map (fun (_, _, n) -> n) decls in
  if List.length names <> List.length (List.sort_uniq compare names)
  then err "duplicate declaration name"
  else (
    let rec go = function
      | [] -> Ok ()
      | (kind, Any ty, name) :: rest ->
        if Types.is_array ty
        then err "%s %S: arrays are only supported for local variables" kind name
        else (
          match
            try Ok (Shader.check_name kind name []) with
            | Invalid_argument m -> Error m
          with
          | Error _ as e -> e
          | Ok () -> go rest)
    in
    go decls
    (* ---- function table from top-level Fn_defs ---- *)
    >>= fun () ->
    let fns, top_body = split_fns sh.body in
    let fn_tbl = Hashtbl.create 8 in
    let rec add_fns = function
      | [] -> Ok ()
      | fd :: rest ->
        if Hashtbl.mem fn_tbl fd.Stmt.fd_name
        then err "duplicate function %S" fd.Stmt.fd_name
        else (
          Hashtbl.add fn_tbl fd.Stmt.fd_name fd;
          if not (Shader.is_ident fd.Stmt.fd_name)
          then err "%S is not a valid function name" fd.Stmt.fd_name
          else if
            String.starts_with ~prefix:"gl_" fd.Stmt.fd_name
            || String.starts_with ~prefix:"__" fd.Stmt.fd_name
            || Shader.is_generated_prefix fd.Stmt.fd_name
          then err "%S is reserved" fd.Stmt.fd_name
          else (
            match
              List.find_map
                (fun (Any pty, pn) ->
                   if Types.is_array pty
                   then
                     Some
                       (Printf.sprintf
                          "function %S: array parameters are not supported"
                          fd.Stmt.fd_name)
                   else if Types.is_sampler pty
                   then
                     Some
                       (Printf.sprintf
                          "function %S: sampler types are not supported in helper \
                           function signatures"
                          fd.Stmt.fd_name)
                   else if not (Shader.is_ident pn)
                   then
                     Some
                       (Printf.sprintf
                          "function %S: %S is not a valid parameter name"
                          fd.Stmt.fd_name
                          pn)
                   else None)
                fd.Stmt.fd_params
            with
            | Some m -> err "%s" m
            | None ->
              (match fd.Stmt.fd_ret with
               | Some (Any rty) when Types.is_array rty ->
                 err "function %S: array return types are not supported" fd.Stmt.fd_name
               | Some (Any rty) when Types.is_sampler rty ->
                 err
                   "function %S: sampler types are not supported in helper function \
                    signatures"
                   fd.Stmt.fd_name
               | _ -> add_fns rest)))
    in
    add_fns fns
    (* ---- per-function-scope local-name uniqueness ---- *)
    >>= fun () ->
    let check_scope label ss =
      match find_duplicate (let_names_of_stmts false ss) with
      | None -> Ok ()
      | Some n -> err "%s: duplicate local name %S" label n
    in
    check_scope "main" top_body
    >>= fun () ->
    List.fold_left
      (fun acc fd ->
         match acc with
         | Error _ -> acc
         | Ok () -> check_scope fd.Stmt.fd_name fd.Stmt.fd_body)
      (Ok ())
      fns
    >>= fun () ->
    let locals =
      local_names_of_stmts top_body
      @ List.concat_map
          (fun fd ->
             List.map snd fd.Stmt.fd_params @ local_names_of_stmts fd.Stmt.fd_body)
          fns
    in
    let name_collisions =
      List.find_opt
        (fun emitted -> List.mem emitted names || List.mem emitted locals)
        (List.map (fun fd -> fn_name fd.Stmt.fd_name) fns)
    in
    (match name_collisions with
     | Some name -> err "emitted helper name %S collides with a declaration or local" name
     | None -> Ok ())
    (* ---- bodies ---- *)
    >>= fun () ->
    let check_any pk =
      match pk with
      | Expr.Pack e ->
        let bad = ref None in
        let note m = if !bad = None then bad := Some m in
        ignore
          (Expr.exists
             (fun (type c) (x : c Expr.t) ->
                (match x with
                 | Expr.Call (ty, name, args) ->
                   (match Hashtbl.find_opt fn_tbl name with
                    | None -> note (Printf.sprintf "call to undefined function %S" name)
                    | Some fd ->
                      (match fd.Stmt.fd_ret with
                       | None ->
                         note
                           (Printf.sprintf "%S returns void; call it as a statement" name)
                       | Some (Any rty) ->
                         if List.length args <> List.length fd.Stmt.fd_params
                         then
                           note
                             (Printf.sprintf
                                "%S expects %d argument(s), got %d"
                                name
                                (List.length fd.Stmt.fd_params)
                                (List.length args))
                         else if not (Types.equal_any_typ (Types.Any ty) (Types.Any rty))
                         then note (Printf.sprintf "%S return type mismatch" name)));
                   List.iter
                     (fun pk ->
                        match pk with
                        | Expr.Pack a ->
                          if Types.is_array (Expr.ty a)
                          then note "array argument to a function")
                     args
                 | Expr.Frag_coord when is_vertex ->
                   note "fragment-only expression in vertex shader"
                 | (Expr.Dpdx_f _ | Expr.Dpdy_f _ | Expr.Fwidth_f _) when is_vertex ->
                   note "fragment-only derivative in vertex shader"
                 | Expr.Arr_make (d, es) ->
                   (match d with
                    | Types.Array (n, elem) ->
                      if n <= 0 then note "array size must be positive";
                      if List.length es <> n
                      then note "array constructor arity does not match its size";
                      List.iter
                        (fun e ->
                           if Types.is_array (Expr.ty e)
                           then note "nested array elements are not supported"
                           else if
                             not
                               (Types.equal_any_typ
                                  (Types.Any (Expr.ty e))
                                  (Types.Any elem))
                           then note "array element type mismatch")
                        es
                    | _ -> note "Arr_make with a non-array type descriptor")
                 | Expr.Arr_get (d, a, _) ->
                   if not (Types.equal_any_typ (Types.Any d) (Types.Any (Expr.ty a)))
                   then note "Arr_get type descriptor does not match its array"
                 | _ -> ());
                false)
             e);
        (match !bad with
         | Some m -> err "%s" m
         | None -> Ok ())
    in
    let check_packed_args args =
      let rec go = function
        | [] -> Ok ()
        | pk :: rest ->
          (match check_any pk with
           | Error _ as e -> e
           | Ok () ->
             (match pk with
              | Expr.Pack e ->
                if Types.is_array (Expr.ty e)
                then err "array argument to a function"
                else go rest))
      in
      go args
    in
    let check_variable_scope ~label ~globals ~writable ~allow_frag_coord statements =
      let check_read reads e =
        let invalid = ref None in
        ignore
          (Expr.exists
             (fun (type a) (node : a Expr.t) ->
                (match node with
                 | Expr.Var (_, name) when not (String_set.mem name reads) ->
                   if !invalid = None then invalid := Some (`Variable name)
                 | Expr.Frag_coord when not allow_frag_coord ->
                   if !invalid = None then invalid := Some `Frag_coord
                 | _ -> ());
                false)
             e);
        match !invalid with
        | None -> Ok ()
        | Some (`Variable name) -> err "%s reads unavailable variable %S" label name
        | Some `Frag_coord -> err "%s reads unavailable built-in frag_coord" label
      in
      let check_write writes name =
        if String_set.mem name writes
        then Ok ()
        else err "%s writes unavailable or read-only variable %S" label name
      in
      let ( >>= ) = Result.bind in
      let rec sequence reads writes = function
        | [] -> Ok (reads, writes)
        | stmt :: rest ->
          statement reads writes stmt
          >>= fun (reads, writes) -> sequence reads writes rest
      and block reads writes stmts =
        match sequence reads writes stmts with
        | Error _ as e -> e
        | Ok _ -> Ok ()
      and branches reads writes branches =
        List.fold_left
          (fun acc body -> acc >>= fun () -> block reads writes body)
          (Ok ())
          branches
      and statement reads writes = function
        | Stmt.Assign ((_, name), e) ->
          check_write writes name
          >>= fun () -> check_read reads e >>= fun () -> Ok (reads, writes)
        | Stmt.Assign_index ((_, name), index, e) ->
          check_write writes name
          >>= fun () ->
          check_read reads index
          >>= fun () -> check_read reads e >>= fun () -> Ok (reads, writes)
        | Stmt.Let (_, name, e) ->
          check_read reads e
          >>= fun () -> Ok (String_set.add name reads, String_set.add name writes)
        | Stmt.Expr_stmt e -> check_read reads e >>= fun () -> Ok (reads, writes)
        | Stmt.If (condition, then_body, else_body) ->
          check_read reads condition
          >>= fun () ->
          branches reads writes [ then_body; else_body ] >>= fun () -> Ok (reads, writes)
        | Stmt.For ((_, name), start, stop, body) ->
          check_read reads start
          >>= fun () ->
          let loop_reads = String_set.add name reads
          and loop_writes = String_set.add name writes in
          check_read loop_reads stop
          >>= fun () -> block loop_reads loop_writes body >>= fun () -> Ok (reads, writes)
        | Stmt.While (condition, body) ->
          check_read reads condition
          >>= fun () -> block reads writes body >>= fun () -> Ok (reads, writes)
        | Stmt.DoWhile (body, condition) ->
          block reads writes body
          >>= fun () -> check_read reads condition >>= fun () -> Ok (reads, writes)
        | Stmt.Switch (value, cases, default) ->
          check_read reads value
          >>= fun () ->
          branches
            reads
            writes
            (List.map snd cases
             @
             match default with
             | None -> []
             | Some body -> [ body ])
          >>= fun () -> Ok (reads, writes)
        | Stmt.Block body -> block reads writes body >>= fun () -> Ok (reads, writes)
        | Stmt.Return e -> check_read reads e >>= fun () -> Ok (reads, writes)
        | Stmt.Fn_apply (_, args) ->
          check_packed_args args
          >>= fun () ->
          let rec check_args = function
            | [] -> Ok ()
            | Expr.Pack e :: rest -> check_read reads e >>= fun () -> check_args rest
          in
          check_args args >>= fun () -> Ok (reads, writes)
        | Stmt.Fn_def _ | Stmt.Break | Stmt.Continue | Stmt.Discard | Stmt.Return_unit ->
          Ok (reads, writes)
      in
      match sequence globals writable statements with
      | Error _ as e -> e
      | Ok _ -> Ok ()
    in
    let validate_variable_scopes () =
      let uniforms = String_set.of_list (List.map snd sh.unifs) in
      let helper_scopes =
        List.fold_left
          (fun acc fd ->
             match acc with
             | Error _ -> acc
             | Ok () ->
               let globals =
                 List.fold_left
                   (fun set (_, name) -> String_set.add name set)
                   uniforms
                   fd.Stmt.fd_params
               in
               check_variable_scope
                 ~label:(Printf.sprintf "helper %S" fd.Stmt.fd_name)
                 ~globals
                 ~writable:String_set.empty
                 ~allow_frag_coord:false
                 fd.Stmt.fd_body)
          (Ok ())
          fns
      in
      match helper_scopes with
      | Error _ as e -> e
      | Ok () ->
        let builtins = if is_vertex then [ "gl_Position" ] else [ "gl_FragCoord" ] in
        let main_globals =
          List.fold_left
            (fun set name -> String_set.add name set)
            (String_set.of_list names)
            builtins
        in
        let main_writable =
          if is_vertex
          then
            String_set.of_list
              (List.map snd sh.varys
               @
               match sh.position with
               | None -> []
               | Some (_, name) -> [ name ])
          else String_set.of_list (List.map snd sh.outs)
        in
        check_variable_scope
          ~label:"main"
          ~globals:main_globals
          ~writable:main_writable
          ~allow_frag_coord:(not is_vertex)
          top_body
    in
    let rec validate_stmts ~in_fn ~in_loop ~fn_ret stmts =
      match stmts with
      | [] -> Ok ()
      | s :: rest ->
        (match validate_stmt ~in_fn ~in_loop ~fn_ret s with
         | Error _ as e -> e
         | Ok () -> validate_stmts ~in_fn ~in_loop ~fn_ret rest)
    and validate_stmt ~in_fn ~in_loop ~fn_ret s =
      let cont stmts = validate_stmts ~in_fn ~in_loop ~fn_ret stmts in
      match s with
      | Stmt.Assign ((ty, _), e) ->
        if Types.is_array ty
        then err "whole-array assignment is not supported; use element assignment"
        else check_any (Expr.Pack e)
      | Stmt.Assign_index ((_, _), i, e) ->
        if Types.is_array (Expr.ty e)
        then err "nested array elements are not supported"
        else (
          match check_any (Expr.Pack i) with
          | Error _ as err' -> err'
          | Ok () -> check_any (Expr.Pack e))
      | Stmt.Let (ty, _name, e) ->
        if Types.is_array ty
        then (
          match e with
          | Expr.Arr_make (d, _) ->
            if Types.equal_any_typ (Types.Any ty) (Types.Any d)
            then check_any (Expr.Pack e)
            else err "array binding type does not match its initializer"
          | _ -> err "array local must be initialized with an array constructor")
        else if Types.is_array (Expr.ty e)
        then err "array-typed expression in non-array binding"
        else check_any (Expr.Pack e)
      | Stmt.Expr_stmt e ->
        if Types.is_array (Expr.ty e)
        then err "array-typed expression statement"
        else check_any (Expr.Pack e)
      | Stmt.If (c, thn, els) ->
        (match check_any (Expr.Pack c) with
         | Error _ as e -> e
         | Ok () ->
           (match cont thn with
            | Error _ as e -> e
            | Ok () -> cont els))
      | Stmt.For ((ty, _), start, stop, body) ->
        if Types.is_array ty
        then err "for-loop variable cannot be an array"
        else (
          match check_any (Expr.Pack start) with
          | Error _ as e -> e
          | Ok () ->
            (match check_any (Expr.Pack stop) with
             | Error _ as e -> e
             | Ok () -> validate_stmts ~in_fn ~in_loop:true ~fn_ret body))
      | Stmt.While (c, body) ->
        (match check_any (Expr.Pack c) with
         | Error _ as e -> e
         | Ok () -> validate_stmts ~in_fn ~in_loop:true ~fn_ret body)
      | Stmt.DoWhile (body, c) ->
        (match validate_stmts ~in_fn ~in_loop:true ~fn_ret body with
         | Error _ as e -> e
         | Ok () -> check_any (Expr.Pack c))
      | Stmt.Switch (e, cases, dflt) ->
        (match check_any (Expr.Pack e) with
         | Error _ as e -> e
         | Ok () ->
           let rec go_cases = function
             | [] ->
               (match dflt with
                | None -> Ok ()
                | Some b -> cont b)
             | (_, b) :: rest ->
               (match cont b with
                | Error _ as e -> e
                | Ok () -> go_cases rest)
           in
           go_cases cases)
      | Stmt.Block body -> cont body
      | Stmt.Fn_def _ -> err "function definitions must be top-level"
      | Stmt.Break -> if in_loop then Ok () else err "break outside a loop"
      | Stmt.Continue -> if in_loop then Ok () else err "continue outside a loop"
      | Stmt.Discard ->
        if is_vertex then err "discard is only valid in fragment shaders" else Ok ()
      | Stmt.Return e ->
        if not in_fn
        then err "return outside a function"
        else (
          match fn_ret with
          | None -> err "return value in a void function"
          | Some (Any rty) ->
            (match check_any (Expr.Pack e) with
             | Error _ as e -> e
             | Ok () ->
               if Types.equal_any_typ (Types.Any (Expr.ty e)) (Types.Any rty)
               then Ok ()
               else err "return type mismatch"))
      | Stmt.Return_unit ->
        if not in_fn
        then err "return outside a function"
        else (
          match fn_ret with
          | Some _ -> err "void return in a value-returning function"
          | None -> Ok ())
      | Stmt.Fn_apply (name, args) ->
        (match Hashtbl.find_opt fn_tbl name with
         | None -> err "call to undefined function %S" name
         | Some fd ->
           (match fd.Stmt.fd_ret with
            | Some _ -> err "%S returns a value; call it in an expression" name
            | None ->
              if List.length args <> List.length fd.Stmt.fd_params
              then
                err
                  "%S expects %d argument(s), got %d"
                  name
                  (List.length fd.Stmt.fd_params)
                  (List.length args)
              else check_packed_args args))
    in
    (* validate each top-level helper body, then the stage body *)
    match
      List.fold_left
        (fun acc fd ->
           match acc with
           | Error _ -> acc
           | Ok () ->
             validate_stmts
               ~in_fn:true
               ~in_loop:false
               ~fn_ret:fd.Stmt.fd_ret
               fd.Stmt.fd_body)
        (Ok ())
        fns
    with
    | Error _ as e -> e
    | Ok () ->
      (match validate_stmts ~in_fn:false ~in_loop:false ~fn_ret:None top_body with
       | Error _ as e -> e
       | Ok () -> validate_variable_scopes ()))
;;

let check_interface
      (v : (Shader.vertex_stage, _, _, _) Shader.t)
      (f : (Shader.fragment_stage, _, _, _) Shader.t)
  : (unit, string) result
  =
  let v_varys = v.varys in
  let f_varys = f.varys in
  let rec check_uniforms = function
    | [] -> Ok ()
    | (vt, vn) :: rest ->
      (match List.find_opt (fun (_, fn) -> fn = vn) f.unifs with
       | None -> check_uniforms rest
       | Some (ft, _) when Shader.equal_any_typ vt ft -> check_uniforms rest
       | Some (ft, _) ->
         Error
           (Printf.sprintf
              "uniform %S type mismatch: vertex declares %s, fragment declares %s"
              vn
              (Shader.string_of_any_typ vt)
              (Shader.string_of_any_typ ft)))
  in
  match check_uniforms v.unifs with
  | Error _ as err -> err
  | Ok () ->
    let rec go i vs fs =
      match vs, fs with
      | [], [] -> Ok ()
      | (vt, vn) :: vrest, (ft, fn) :: frest ->
        if vn <> fn
        then
          Error
            (Printf.sprintf
               "varying mismatch at location %d: vertex outputs %S, fragment expects %S"
               i
               vn
               fn)
        else if not (Shader.equal_any_typ vt ft)
        then
          Error
            (Printf.sprintf
               "varying %S type mismatch: vertex outputs %s, fragment expects %s"
               vn
               (Shader.string_of_any_typ vt)
               (Shader.string_of_any_typ ft))
        else go (i + 1) vrest frest
      | (_, vn) :: _, [] ->
        Error
          (Printf.sprintf
             "vertex shader outputs extra varying %S not consumed by fragment shader"
             vn)
      | [], (_, fn) :: _ ->
        Error
          (Printf.sprintf
             "fragment shader expects varying %S not provided by vertex shader"
             fn)
    in
    go 0 v_varys f_varys
;;

let compile_vertex ?(backend = GLSL) (sh : (Shader.vertex_stage, _, _, _) Shader.t)
  : string
  =
  match validate_shader true sh with
  | Error msg -> invalid_arg msg
  | Ok () ->
    (match backend with
     | GLSL -> Glsl.emit_vertex ~es:false sh
     | GLSL_ES -> Glsl.emit_vertex ~es:true sh
     | WGSL -> Wgsl.emit_vertex sh)
;;

let compile_fragment ?(backend = GLSL) (sh : (Shader.fragment_stage, _, _, _) Shader.t)
  : string
  =
  match validate_shader false sh with
  | Error msg -> invalid_arg msg
  | Ok () ->
    (match backend with
     | GLSL -> Glsl.emit_fragment ~es:false sh
     | GLSL_ES -> Glsl.emit_fragment ~es:true sh
     | WGSL -> Wgsl.emit_fragment sh)
;;

let compile_pair
      (backend : backend)
      (v : (Shader.vertex_stage, _, _, _) Shader.t)
      (f : (Shader.fragment_stage, _, _, _) Shader.t)
  : (string * string, string) result
  =
  match validate_shader true v, validate_shader false f with
  | Error msg, _ | _, Error msg -> Error msg
  | Ok (), Ok () ->
    (match check_interface v f with
     | Error _ as err -> err
     | Ok () -> Ok (compile_vertex ~backend v, compile_fragment ~backend f))
;;
