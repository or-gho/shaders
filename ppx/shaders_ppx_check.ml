(* ppx/shaders_ppx_check.ml *)

open Ppxlib
open Shaders_ppx_ast

(* ------------------------------------------------------------------ *)
(* Checker                                                            *)
(* ------------------------------------------------------------------ *)

type binding =
  { b_ty : ty
  ; b_kind : decl_kind
  }

let name_ok name =
  let n = String.length name in
  n > 0
  && is_letter name.[0]
  &&
  let rec loop i = i = n || (is_alnum name.[i] && loop (i + 1)) in
  loop 1
;;

(* ------------------------------------------------------------------ *)
(* Unified name validation                                             *)
(* ------------------------------------------------------------------ *)
(* Two-party airlock with [Shader.check_name] (lib/utils/shader.ml):
   every user-written name that can reach the generated shader is
   checked here at expansion time with a payload location, covering
   the full reserved set — gl_/__ prefixes, GLSL+WGSL keywords, and
   generated [_lN]/[_pN]/[_fN] prefixes — so misuse is a located PPX
   error rather than a runtime [Invalid_argument]. *)

let check_ident loc name =
  if not (name_ok name) then raise_err loc "shader: %S is not a valid identifier" name
;;

let check_reserved loc name =
  if is_reserved_name name then raise_err loc "shader: %S is reserved" name
;;

(* Interface declarations (uniform/attribute/varying/output). *)
let check_decl_name loc name =
  check_ident loc name;
  check_reserved loc name
;;

(* Local variables and for-loop binders; also excludes type names. *)
let check_local_name loc name =
  check_decl_name loc name;
  if is_type_name name then raise_err loc "shader: %S is a type name" name
;;

let build_table (payload : payload) =
  let tbl = Hashtbl.create 16 in
  if payload.s_kind = `Vertex
  then Hashtbl.add tbl "gl_Position" { b_ty = Vec4; b_kind = DOutput };
  List.iter
    (fun d ->
       check_ident d.d_loc d.d_name;
       (* [gl_Position] is pre-seeded for vertex shaders; a user decl of
          it falls through to the duplicate check below, preserving the
          historical diagnostic. *)
       if not (payload.s_kind = `Vertex && d.d_name = "gl_Position")
       then check_reserved d.d_loc d.d_name;
       if Hashtbl.mem tbl d.d_name
       then raise_err d.d_loc "shader: duplicate declaration %S" d.d_name;
       (match d.d_kind, payload.s_kind with
        | DAttribute, `Fragment ->
          raise_err d.d_loc "shader: 'attribute' is only valid in a vertex shader"
        | DOutput, `Vertex ->
          raise_err d.d_loc "shader: 'output' is only valid in a fragment shader"
        | _ -> ());
       Hashtbl.add tbl d.d_name { b_ty = d.d_ty; b_kind = d.d_kind })
    payload.s_decls;
  tbl
;;

(* ------------------------------------------------------------------ *)
(* AST builders                                                       *)
(* ------------------------------------------------------------------ *)

type typed = ty * expression

let rec longident_of s =
  match String.rindex_opt s '.' with
  | None -> Lident s
  | Some i ->
    Ldot (longident_of (String.sub s 0 i), String.sub s (i + 1) (String.length s - i - 1))
;;

let e_fun name =
  let loc = Location.none in
  Ast_builder.Default.pexp_ident ~loc { txt = longident_of name; loc }
;;

let e_apply fn args =
  Ast_builder.Default.pexp_apply
    ~loc:Location.none
    fn
    (List.map (fun a -> Nolabel, a) args)
;;

let e_var loc ty name = e_apply (e_fun "S.read") [ Ast_builder.Default.evar ~loc name ]

(* Build an ['a var] for a shader-side name (canonical for-loop vars). *)
let e_mkvar loc ty name =
  e_apply
    (e_fun "Private.S.mkvar")
    [ e_fun (types_path ty); Ast_builder.Default.estring ~loc name ]
;;

let e_float f =
  Ast_builder.Default.pexp_constant
    ~loc:Location.none
    (Pconst_float (Printf.sprintf "%h" f, None))
;;

let e_int i =
  Ast_builder.Default.pexp_constant
    ~loc:Location.none
    (Pconst_integer (string_of_int i, None))
;;

let e_bool b =
  Ast_builder.Default.pexp_construct
    ~loc:Location.none
    { txt = Lident (if b then "true" else "false"); loc = Location.none }
    None
;;

(* Map a user-written call like `vec4(x, 1.0)` to a façade function. *)
let fn_for_call _loc name arg_tys =
  match name, arg_tys with
  | "frag_coord", [] -> Some "E.frag_coord"
  | "vec2", [ Float; Float ] -> Some "E.vec2"
  | "vec2", [ Float ] -> Some "E.vec2_splat"
  | "vec3", [ Float; Float; Float ] -> Some "E.vec3"
  | "vec3", [ Float ] -> Some "E.vec3_splat"
  | "vec3", [ Vec2; Float ] -> Some "E.vec3_of_v2"
  | "vec4", [ Float; Float; Float; Float ] -> Some "E.vec4"
  | "vec4", [ Float ] -> Some "E.vec4_splat"
  | "vec4", [ Vec2; Float; Float ] -> Some "E.vec4_of_v2"
  | "vec4", [ Vec3; Float ] -> Some "E.vec4_of_vec3"
  | "abs", [ Float ] -> Some "E.abs_f"
  | "floor", [ Float ] -> Some "E.floor_f"
  | "fract", [ Float ] -> Some "E.fract_f"
  | "sqrt", [ Float ] -> Some "E.sqrt"
  | "pow", [ Float; Float ] -> Some "E.pow"
  | "sin", [ Float ] -> Some "E.sin"
  | "cos", [ Float ] -> Some "E.cos"
  | "min", [ Float; Float ] -> Some "E.min_f"
  | "max", [ Float; Float ] -> Some "E.max_f"
  | "clamp", [ Float; Float; Float ] -> Some "E.clamp_f"
  | "mix", [ Float; Float; Float ] -> Some "E.mix_f"
  | "step", [ Float; Float ] -> Some "E.step_f"
  | "smoothstep", [ Float; Float; Float ] -> Some "E.smoothstep_f"
  | "normalize", [ Vec3 ] -> Some "E.normalize3"
  | "dot", [ Vec3; Vec3 ] -> Some "E.dot3"
  | "cross", [ Vec3; Vec3 ] -> Some "E.cross3"
  | "length", [ Vec3 ] -> Some "E.length3"
  | "distance", [ Vec3; Vec3 ] -> Some "E.distance3"
  | "reflect", [ Vec3; Vec3 ] -> Some "E.reflect3"
  | "dpdx", [ Float ] -> Some "E.dpdx_f"
  | "dpdy", [ Float ] -> Some "E.dpdy_f"
  | "fwidth", [ Float ] -> Some "E.fwidth_f"
  | "float", [ Int ] -> Some "E.float_of_int"
  | "int", [ Float ] -> Some "E.int_of_float"
  | "texture", [ Sampler2d; Vec2 ] -> Some "E.texture2d"
  | _ -> None
;;

(* A local binding: user name, shader type, and either the OCaml handle
   bound by the enclosing S.let_ continuation (LLocal) or the generated
   shader-side parameter name (LParam). *)
type local =
  | LLocal of string * ty * string
  | LParam of string * ty * string
  | LForVar of string * ty * string

let find_local locals name =
  List.find_opt
    (fun l ->
       match l with
       | LLocal (n, _, _) | LParam (n, _, _) | LForVar (n, _, _) -> n = name)
    locals
;;

type fn_info =
  { fi_params : (ty * string) list
  ; fi_ret : ty option
  ; fi_loc : Location.t
  }

let build_fn_table (p : payload) =
  let tbl = Hashtbl.create 8 in
  List.iter
    (fun f ->
       if not (name_ok f.f_name)
       then raise_err f.f_loc "shader: %S is not a valid function name" f.f_name;
       check_reserved f.f_loc f.f_name;
       if is_type_name f.f_name
       then raise_err f.f_loc "shader: %S is a type name" f.f_name;
       if Hashtbl.mem tbl f.f_name
       then raise_err f.f_loc "shader: duplicate function %S" f.f_name;
       let param_names = List.map (fun (_, n, _) -> n) f.f_params in
       if List.length param_names <> List.length (List.sort_uniq compare param_names)
       then raise_err f.f_loc "shader: duplicate parameter name in %S" f.f_name;
       List.iter
         (fun (pt, pn, ploc) ->
            if not (name_ok pn)
            then raise_err ploc "shader: %S is not a valid parameter name" pn;
            check_reserved ploc pn;
            if is_type_name pn then raise_err ploc "shader: %S is a type name" pn;
            ignore pt)
         f.f_params;
       Hashtbl.add
         tbl
         f.f_name
         { fi_params = List.map (fun (t, n, _) -> t, n) f.f_params
         ; fi_ret = f.f_ret
         ; fi_loc = f.f_loc
         })
    p.s_fns;
  tbl
;;

let result_ty_of_fn = function
  | "E.vec2" | "E.vec2_splat" -> Vec2
  | "E.vec3"
  | "E.vec3_splat"
  | "E.vec3_of_v2"
  | "E.normalize3"
  | "E.cross3"
  | "E.reflect3" -> Vec3
  | "E.vec4"
  | "E.vec4_splat"
  | "E.vec4_of_v2"
  | "E.vec4_of_vec3"
  | "E.mat4_mul_vec4"
  | "E.frag_coord"
  | "E.texture2d" -> Vec4
  | "E.abs_f"
  | "E.floor_f"
  | "E.fract_f"
  | "E.sqrt"
  | "E.pow"
  | "E.sin"
  | "E.cos"
  | "E.min_f"
  | "E.max_f"
  | "E.clamp_f"
  | "E.mix_f"
  | "E.step_f"
  | "E.smoothstep_f"
  | "E.dot3"
  | "E.length3"
  | "E.distance3"
  | "E.float_of_int"
  | "E.dpdx_f"
  | "E.dpdy_f"
  | "E.fwidth_f"
  | "E.add_f"
  | "E.sub_f"
  | "E.mul_f"
  | "E.div_f" -> Float
  | "E.add_i" | "E.sub_i" | "E.mul_i" | "E.div_i" | "E.int_of_float" -> Int
  | "E.neg_i" -> Int
  | "E.add_v2" | "E.sub_v2" | "E.mul_v2" | "E.div_v2" | "E.neg_v2" -> Vec2
  | "E.add_v3" | "E.sub_v3" | "E.mul_v3" | "E.div_v3" | "E.neg_v3" -> Vec3
  | "E.add_v4" | "E.sub_v4" | "E.mul_v4" | "E.div_v4" | "E.neg_v4" -> Vec4
  | "E.eq_f" | "E.ne_f" | "E.le_i" | "E.gt_i" | "E.ge_i" | "E.ne_i" -> Bool
  | _ -> raise (Invalid_argument "unknown façade function")
;;

let packed_args arg_exprs =
  Ast_builder.Default.elist
    ~loc:Location.none
    (List.map (fun e -> e_apply (e_fun "Private.E.pack") [ e ]) arg_exprs)
;;

let check_fn_app loc name fi arg_tys =
  let n_params = List.length fi.fi_params in
  let n_args = List.length arg_tys in
  if n_args <> n_params
  then raise_err loc "shader: %s expects %d argument(s), got %d" name n_params n_args;
  List.iter2
    (fun (pt, _) at ->
       if pt <> at
       then
         raise_err
           loc
           "shader: %s: argument type mismatch: expected %s, got %s"
           name
           (ty_name pt)
           (ty_name at))
    fi.fi_params
    arg_tys
;;

let rec type_expr
          ?(handles = Hashtbl.create 0)
          ?(position_handle = "gl_position")
          ~kind
          ~locals
          ~fntbl
          ~in_helper
          tbl
          (e : expr)
  : typed
  =
  match e with
  | EFloat f -> Float, e_apply (e_fun "E.float") [ e_float f ]
  | EInt i -> Int, e_apply (e_fun "E.int") [ e_int i ]
  | EBool b -> Bool, e_apply (e_fun "E.bool") [ e_bool b ]
  | EVar (loc, name) ->
    (match find_local locals name with
     | Some (LLocal (_, l_ty, handle)) -> l_ty, e_var loc l_ty handle
     | Some (LForVar (_, l_ty, sname)) ->
       l_ty, e_apply (e_fun "S.read") [ e_mkvar loc l_ty sname ]
     | Some (LParam (_, l_ty, pname)) ->
       ( l_ty
       , e_apply
           (e_fun "Private.E.param")
           [ e_fun (types_path l_ty); Ast_builder.Default.estring ~loc pname ] )
     | None ->
       (match Hashtbl.find_opt tbl name with
        | Some { b_ty; b_kind } ->
          if
            in_helper
            &&
            match b_kind with
            | DUniform -> false
            | DAttribute | DVarying | DOutput -> true
          then
            raise_err
              loc
              "shader: %S cannot be read inside a helper function; pass it as a parameter"
              name;
          let handle =
            if name = "gl_Position"
            then position_handle
            else Option.value (Hashtbl.find_opt handles name) ~default:name
          in
          let is_writable_var =
            name = "gl_Position"
            ||
            match b_kind, kind with
            | DVarying, `Vertex | DOutput, _ -> true
            | DAttribute, _ | DUniform, _ | DVarying, `Fragment -> false
          in
          let expr =
            if is_writable_var
            then e_var loc b_ty handle
            else Ast_builder.Default.evar ~loc handle
          in
          b_ty, expr
        | None -> raise_err loc "shader: unbound identifier %S" name))
  | ECall (loc, name, args) ->
    let typed_args =
      List.map
        (type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl)
        args
    in
    let arg_tys = List.map fst typed_args in
    let arg_exprs = List.map snd typed_args in
    (match Hashtbl.find_opt fntbl name with
     | Some fi ->
       check_fn_app loc name fi arg_tys;
       (match fi.fi_ret with
        | None -> raise_err loc "shader: %s returns void; call it as a statement" name
        | Some rt ->
          ( rt
          , e_apply
              (e_fun "Private.E.call")
              [ e_fun (types_path rt)
              ; Ast_builder.Default.estring ~loc name
              ; packed_args arg_exprs
              ] ))
     | None ->
       (match fn_for_call loc name arg_tys with
        | Some "E.frag_coord" ->
          if kind = `Vertex
          then raise_err loc "shader: frag_coord() is only valid in a fragment shader";
          if in_helper
          then
            raise_err
              loc
              "shader: frag_coord() cannot be used inside a helper function; pass it as \
               a parameter";
          Vec4, e_apply (e_fun "E.frag_coord") [ Ast_builder.Default.eunit ~loc ]
        | Some fn ->
          if kind = `Vertex && List.mem fn [ "E.dpdx_f"; "E.dpdy_f"; "E.fwidth_f" ]
          then raise_err loc "shader: %s is only valid in a fragment shader" name;
          result_ty_of_fn fn, e_apply (e_fun fn) arg_exprs
        | None ->
          raise_err loc "shader: unsupported call %s/%d" name (List.length arg_tys)))
  | EIndex (loc, arr, idx) ->
    let aty, ae =
      type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl arr
    in
    let ity, ie =
      type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl idx
    in
    if ity <> Int
    then raise_err loc "shader: array index must have type int, got %s" (ty_name ity);
    (match aty with
     | TArray (elem, _) -> elem, e_apply (e_fun "E.index") [ ae; ie ]
     | _ -> raise_err loc "shader: cannot index value of type %s" (ty_name aty))
  | EArrMake (loc, arr_ty, args) ->
    let elem, n =
      match arr_ty with
      | TArray (e, n) -> e, n
      | _ -> assert false
    in
    let typed_args =
      List.map
        (type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl)
        args
    in
    if List.length typed_args <> n
    then
      raise_err
        loc
        "shader: array constructor expects %d argument(s), got %d"
        n
        (List.length typed_args);
    List.iter
      (fun (et, _) ->
         if et <> elem
         then
           raise_err
             loc
             "shader: array element type mismatch: expected %s, got %s"
             (ty_name elem)
             (ty_name et))
      typed_args;
    ( arr_ty
    , e_apply
        (e_fun "E.array")
        [ e_apply (e_fun "Ty.array") [ e_int n; e_fun (types_path elem) ]
        ; Ast_builder.Default.elist ~loc:Location.none (List.map snd typed_args)
        ] )
  | ESwizzle (loc, value, field) ->
    let value_ty, value_expr =
      type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl value
    in
    let fn, result_ty =
      match field, value_ty with
      | ("x" | "r"), Vec2 -> Some "E.v2x", Float
      | ("y" | "g"), Vec2 -> Some "E.v2y", Float
      | ("x" | "r"), Vec3 -> Some "E.v3x", Float
      | ("y" | "g"), Vec3 -> Some "E.v3y", Float
      | ("z" | "b"), Vec3 -> Some "E.v3z", Float
      | ("x" | "r"), Vec4 -> Some "E.v4x", Float
      | ("y" | "g"), Vec4 -> Some "E.v4y", Float
      | ("z" | "b"), Vec4 -> Some "E.v4z", Float
      | ("w" | "a"), Vec4 -> Some "E.v4w", Float
      | ("xy" | "rg"), Vec2 -> None, Vec2
      | ("xy" | "rg"), Vec3 -> Some "E.v3xy", Vec2
      | ("xy" | "rg"), Vec4 -> Some "E.v4xy", Vec2
      | ("xyz" | "rgb"), Vec3 -> None, Vec3
      | ("xyz" | "rgb"), Vec4 -> Some "E.v4xyz", Vec3
      | _ -> raise_err loc "shader: unsupported swizzle .%s on this type" field
    in
    let expr =
      match fn with
      | None -> value_expr
      | Some fn -> e_apply (e_fun fn) [ value_expr ]
    in
    result_ty, expr
  | EUnary (loc, op, a) ->
    let ta, ea =
      type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl a
    in
    (match op, ta with
     | "-", Float -> Float, e_apply (e_fun "E.neg_f") [ ea ]
     | "-", Int -> Int, e_apply (e_fun "E.neg_i") [ ea ]
     | "-", Vec2 -> Vec2, e_apply (e_fun "E.neg_v2") [ ea ]
     | "-", Vec3 -> Vec3, e_apply (e_fun "E.neg_v3") [ ea ]
     | "-", Vec4 -> Vec4, e_apply (e_fun "E.neg_v4") [ ea ]
     | "!", Bool -> Bool, e_apply (e_fun "E.not_") [ ea ]
     | _ -> raise_err loc "shader: unsupported unary operator %s on this type" op)
  | EBinop (loc, op, a, b) ->
    let ta, ea =
      type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl a
    in
    let tb, eb =
      type_expr ~handles ~position_handle ~kind ~locals ~fntbl ~in_helper tbl b
    in
    let args = [ ea; eb ] in
    (match op, ta, tb with
     | "*", Mat4, Vec4 -> Vec4, e_apply (e_fun "E.mat4_mul_vec4") args
     | "*", Float, Vec2 -> Vec2, e_apply (e_fun "E.scale_v2") args
     | "*", Vec2, Float -> Vec2, e_apply (e_fun "E.scale_v2") [ eb; ea ]
     | "*", Vec2, Vec2 -> Vec2, e_apply (e_fun "E.mul_v2") args
     | "*", Float, Vec3 -> Vec3, e_apply (e_fun "E.scale_v3") args
     | "*", Vec3, Float -> Vec3, e_apply (e_fun "E.scale_v3") [ eb; ea ]
     | "*", Vec3, Vec3 -> Vec3, e_apply (e_fun "E.mul_v3") args
     | "*", Float, Vec4 -> Vec4, e_apply (e_fun "E.scale_v4") args
     | "*", Vec4, Float -> Vec4, e_apply (e_fun "E.scale_v4") [ eb; ea ]
     | "*", Vec4, Vec4 -> Vec4, e_apply (e_fun "E.mul_v4") args
     | "/", Vec2, Vec2 -> Vec2, e_apply (e_fun "E.div_v2") args
     | "/", Vec2, Float -> Vec2, e_apply (e_fun "E.divs_v2") args
     | "/", Float, Vec2 -> Vec2, e_apply (e_fun "E.sdiv_v2") args
     | "/", Vec3, Vec3 -> Vec3, e_apply (e_fun "E.div_v3") args
     | "/", Vec3, Float -> Vec3, e_apply (e_fun "E.divs_v3") args
     | "/", Float, Vec3 -> Vec3, e_apply (e_fun "E.sdiv_v3") args
     | "/", Vec4, Vec4 -> Vec4, e_apply (e_fun "E.div_v4") args
     | "/", Vec4, Float -> Vec4, e_apply (e_fun "E.divs_v4") args
     | "/", Float, Vec4 -> Vec4, e_apply (e_fun "E.sdiv_v4") args
     | "+", Float, Float -> Float, e_apply (e_fun "E.add_f") args
     | "-", Float, Float -> Float, e_apply (e_fun "E.sub_f") args
     | "*", Float, Float -> Float, e_apply (e_fun "E.mul_f") args
     | "/", Float, Float -> Float, e_apply (e_fun "E.div_f") args
     | "+", Int, Int -> Int, e_apply (e_fun "E.add_i") args
     | "-", Int, Int -> Int, e_apply (e_fun "E.sub_i") args
     | "*", Int, Int -> Int, e_apply (e_fun "E.mul_i") args
     | "/", Int, Int -> Int, e_apply (e_fun "E.div_i") args
     | "+", Vec2, Vec2 -> Vec2, e_apply (e_fun "E.add_v2") args
     | "-", Vec2, Vec2 -> Vec2, e_apply (e_fun "E.sub_v2") args
     | "+", Vec3, Vec3 -> Vec3, e_apply (e_fun "E.add_v3") args
     | "-", Vec3, Vec3 -> Vec3, e_apply (e_fun "E.sub_v3") args
     | "+", Vec4, Vec4 -> Vec4, e_apply (e_fun "E.add_v4") args
     | "-", Vec4, Vec4 -> Vec4, e_apply (e_fun "E.sub_v4") args
     | "<", Float, Float -> Bool, e_apply (e_fun "E.lt_f") args
     | "<=", Float, Float -> Bool, e_apply (e_fun "E.le_f") args
     | ">", Float, Float -> Bool, e_apply (e_fun "E.gt_f") args
     | ">=", Float, Float -> Bool, e_apply (e_fun "E.ge_f") args
     | "==", Float, Float -> Bool, e_apply (e_fun "E.eq_f") args
     | "!=", Float, Float -> Bool, e_apply (e_fun "E.ne_f") args
     | "<", Int, Int -> Bool, e_apply (e_fun "E.lt_i") args
     | "<=", Int, Int -> Bool, e_apply (e_fun "E.le_i") args
     | ">", Int, Int -> Bool, e_apply (e_fun "E.gt_i") args
     | ">=", Int, Int -> Bool, e_apply (e_fun "E.ge_i") args
     | "==", Int, Int -> Bool, e_apply (e_fun "E.eq_i") args
     | "!=", Int, Int -> Bool, e_apply (e_fun "E.ne_i") args
     | "&&", Bool, Bool -> Bool, e_apply (e_fun "E.and_") args
     | "||", Bool, Bool -> Bool, e_apply (e_fun "E.or_") args
     | _ -> raise_err loc "shader: unsupported operator %s on these types" op)
;;
