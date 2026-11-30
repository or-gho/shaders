(* ppx/shaders_ppx_emit.ml *)

open Ppxlib
open Shaders_ppx_ast
open Shaders_ppx_check

let stage_qualify kind s =
  match kind with
  | `Vertex -> "Vertex." ^ s
  | `Fragment -> "Fragment." ^ s
;;

let emit_decls loc kind decls handles initial_acc body_emit =
  let used = Hashtbl.create 16 in
  List.iter (fun d -> Hashtbl.replace used d.d_name ()) decls;
  Hashtbl.replace used initial_acc ();
  let fresh () =
    let rec loop n =
      let x = "__shader_builder_" ^ string_of_int n in
      if Hashtbl.mem used x
      then loop (n + 1)
      else (
        Hashtbl.add used x ();
        x)
    in
    loop 0
  in
  let rec build acc = function
    | [] -> body_emit acc
    | d :: rest ->
      let fn =
        match d.d_kind with
        | DAttribute -> "Vertex.attribute"
        | DUniform -> stage_qualify kind "uniform"
        | DVarying -> stage_qualify kind "varying"
        | DOutput -> "Fragment.output"
      in
      let name_e = Ast_builder.Default.estring ~loc d.d_name in
      let ty_e = e_fun (types_path d.d_ty) in
      let call = e_apply (e_fun fn) [ name_e; ty_e; Ast_builder.Default.evar ~loc acc ] in
      let new_acc = fresh () in
      let pat =
        Ast_builder.Default.ppat_tuple
          ~loc
          [ Ast_builder.Default.pvar ~loc new_acc
          ; Ast_builder.Default.pvar ~loc (Hashtbl.find handles d.d_name)
          ]
      in
      Ast_builder.Default.pexp_let
        ~loc
        Asttypes.Nonrecursive
        [ Ast_builder.Default.value_binding ~loc ~pat ~expr:call ]
        (build new_acc rest)
  in
  build initial_acc decls
;;

(* Resolve an assignment target to (type, assign-expr, read-expr).
   Mirrors the EVar rules: locals are OCaml-bound vars, canonical for-vars
   are raw [(ty, name)] refs, and writable decls are stage vars. *)
let resolve_assign_target kind tbl handles locals position_handle ~in_helper loc name =
  match find_local locals name with
  | Some (LParam _) -> raise_err loc "shader: cannot assign to parameter %S" name
  | Some (LLocal (_, l_ty, handle)) ->
    l_ty, Ast_builder.Default.evar ~loc handle, e_var loc l_ty handle
  | Some (LForVar (_, l_ty, sname)) ->
    let ref_e = e_mkvar loc l_ty sname in
    l_ty, ref_e, e_apply (e_fun "S.read") [ ref_e ]
  | None ->
    (match Hashtbl.find_opt tbl name with
     | None -> raise_err loc "shader: assignment to undeclared %S" name
     | Some { b_ty; b_kind } ->
       (match b_kind, kind with
        | DUniform, _ -> raise_err loc "shader: cannot assign to uniform %S" name
        | DAttribute, _ -> raise_err loc "shader: cannot assign to attribute %S" name
        | DVarying, `Fragment ->
          raise_err loc "shader: cannot assign to fragment varying %S" name
        | DVarying, `Vertex -> ()
        | DOutput, _ -> ());
       if in_helper
       then
         raise_err
           loc
           "shader: cannot assign to %S inside a helper function; pass it as a parameter"
           name;
       let h =
         if name = "gl_Position" then position_handle else Hashtbl.find handles name
       in
       b_ty, Ast_builder.Default.evar ~loc h, e_var loc b_ty h)
;;

(* Resolve [name] in [name[idx] ...] to (element type, var-handle expr).
   Arrays are locals-only, so stage declarations are always rejected. *)
let resolve_array_local tbl locals loc name =
  match find_local locals name with
  | Some (LLocal (_, TArray (elem, _), handle)) ->
    elem, Ast_builder.Default.evar ~loc handle
  | Some (LLocal _) -> raise_err loc "shader: %S is not an array" name
  | Some (LForVar _) -> raise_err loc "shader: %S is not an array" name
  | Some (LParam _) -> raise_err loc "shader: cannot assign to parameter %S" name
  | None ->
    if Hashtbl.mem tbl name
    then raise_err loc "shader: %S is not a local array variable" name;
    raise_err loc "shader: unbound identifier %S" name
;;

(* Emission context: everything fixed for the whole payload — the stage
   kind, declaration/function tables, handle supply, and name generators.
   Bundled so emit_stmt/emit_seq/emit_swizzle_write/emit_fn don't thread
   a dozen positional arguments. *)
type emit_ctx =
  { ec_kind : [ `Vertex | `Fragment ]
  ; ec_tbl : (string, binding) Hashtbl.t
  ; ec_handles : (string, string) Hashtbl.t
  ; ec_position_handle : string
  ; ec_new_handle : unit -> string
  ; ec_new_for_name : unit -> string
  ; ec_fntbl : (string, fn_info) Hashtbl.t
  }

(* Scope-varying emission state: [es_locals] grows in nested blocks,
   [es_declared] tracks names declared in *this* block (same-scope
   duplicate diagnostics), [es_in_helper]/[es_fn_ret]/[es_in_loop] mark
   the enclosing context, and [es_loop_step] carries the pre-bound update
   for [continue] in a general for-loop. *)
type emit_scope =
  { es_locals : local list
  ; es_declared : string list
  ; es_in_helper : bool
  ; es_fn_ret : ty option
  ; es_in_loop : bool
  ; es_loop_step : expression option
  }

(* Emit one non-declaration statement. See [emit_scope] for the meaning of
   the scope fields. *)
let rec emit_stmt ctx scope s =
  let { ec_kind = kind
      ; ec_tbl = tbl
      ; ec_handles = handles
      ; ec_position_handle = position_handle
      ; ec_new_handle = new_handle
      ; ec_new_for_name = new_for_name
      ; ec_fntbl = fntbl
      }
    =
    ctx
  and { es_locals = locals
      ; es_in_helper = in_helper
      ; es_fn_ret = fn_ret
      ; es_in_loop = in_loop
      }
    =
    scope
  in
  match s with
  | SAssign (assign_loc, lhs_name, rhs) ->
    let target_ty, lhs, _ =
      resolve_assign_target
        kind
        tbl
        handles
        locals
        position_handle
        ~in_helper
        assign_loc
        lhs_name
    in
    (match target_ty with
     | TArray _ ->
       raise_err
         assign_loc
         "shader: whole-array assignment is not supported; use element assignment %S[i] \
          = ..."
         lhs_name
     | _ -> ());
    let rhs_ty, rhs_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl rhs
    in
    if rhs_ty <> target_ty
    then
      raise_err
        assign_loc
        "shader: assignment type mismatch for %S: expected %s, got %s"
        lhs_name
        (ty_name target_ty)
        (ty_name rhs_ty);
    e_apply (e_fun "S.assign") [ lhs; rhs_e ]
  | SIf (loc, condition, then_body, else_body) ->
    let condition_ty, condition_expr =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl condition
    in
    if condition_ty <> Bool then raise_err loc "shader: if condition must have type bool";
    let block body = emit_seq ctx { scope with es_declared = [] } body in
    Ast_builder.Default.pexp_apply
      ~loc
      (e_fun "S.if_")
      [ Nolabel, condition_expr
      ; Labelled "then_", block then_body
      ; Labelled "else_", block else_body
      ]
  | SLocal (_, _, _, _) ->
    invalid_arg "emit_stmt: local declarations are handled by emit_seq"
  | SDiscard loc ->
    if kind <> `Fragment
    then raise_err loc "shader: discard is only valid in a fragment shader";
    e_fun "S.discard"
  | SReturn (loc, e) ->
    if not in_helper
    then raise_err loc "shader: return is only valid inside a helper function";
    (match e, fn_ret with
     | None, None -> e_fun "S.return_unit"
     | Some ex, Some rt ->
       let ety, ee =
         type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl ex
       in
       if ety <> rt
       then
         raise_err
           loc
           "shader: return type mismatch: expected %s, got %s"
           (ty_name rt)
           (ty_name ety);
       e_apply (e_fun "S.return_") [ ee ]
     | None, Some _ -> raise_err loc "shader: return; is only valid in a void helper"
     | Some _, None -> raise_err loc "shader: cannot return a value from a void helper")
  | SCallStmt (loc, name, args) ->
    let typed_args =
      List.map
        (type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl)
        args
    in
    let arg_tys = List.map fst typed_args in
    let arg_exprs = List.map snd typed_args in
    (match Hashtbl.find_opt fntbl name with
     | None -> raise_err loc "shader: %S is not a declared helper function" name
     | Some fi ->
       check_fn_app loc name fi arg_tys;
       (match fi.fi_ret with
        | None ->
          e_apply
            (e_fun "Private.S.fcall")
            [ Ast_builder.Default.estring ~loc name; packed_args arg_exprs ]
        | Some rt ->
          e_apply
            (e_fun "S.eval")
            [ e_apply
                (e_fun "Private.E.call")
                [ e_fun (types_path rt)
                ; Ast_builder.Default.estring ~loc name
                ; packed_args arg_exprs
                ]
            ]))
  | SWhile (loc, condition, body) ->
    let condition_ty, condition_expr =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl condition
    in
    if condition_ty <> Bool
    then raise_err loc "shader: while condition must have type bool";
    let body_e =
      emit_seq
        ctx
        { scope with es_declared = []; es_in_loop = true; es_loop_step = None }
        body
    in
    e_apply (e_fun "S.while_") [ condition_expr; body_e ]
  | SFor (loc, name, init, stop, body) ->
    let init_ty, init_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl init
    in
    if init_ty <> Int then raise_err loc "shader: for-loop start must have type int";
    let sname = new_for_name () in
    let locals' = LForVar (name, Int, sname) :: locals in
    let stop_ty, stop_e =
      type_expr ~handles ~locals:locals' ~position_handle ~kind ~fntbl ~in_helper tbl stop
    in
    if stop_ty <> Int then raise_err loc "shader: for-loop bound must have type int";
    let body_e =
      emit_seq
        ctx
        { scope with
          es_locals = locals'
        ; es_declared = []
        ; es_in_loop = true
        ; es_loop_step = None
        }
        body
    in
    e_apply (e_fun "S.for_") [ e_mkvar loc Int sname; init_e; stop_e; body_e ]
  | SForGen _ -> invalid_arg "emit_stmt: general for-loops are handled by emit_seq"
  | SSwizzleAssign _ | SSwizzleCompound _ ->
    invalid_arg "emit_stmt: swizzle writes are handled by emit_seq"
  | SBreak loc ->
    if not in_loop then raise_err loc "shader: break is only valid inside a loop";
    e_fun "S.break_"
  | SContinue loc ->
    if not in_loop then raise_err loc "shader: continue is only valid inside a loop";
    e_fun "S.continue_"
  | SStep (loc, name, delta) ->
    let target_ty, lhs, read_e =
      resolve_assign_target kind tbl handles locals position_handle ~in_helper loc name
    in
    let lit_e, fn =
      match target_ty, delta > 0 with
      | Int, true -> e_apply (e_fun "E.int") [ e_int 1 ], "E.add_i"
      | Int, false -> e_apply (e_fun "E.int") [ e_int 1 ], "E.sub_i"
      | Float, true -> e_apply (e_fun "E.float") [ e_float 1.0 ], "E.add_f"
      | Float, false -> e_apply (e_fun "E.float") [ e_float 1.0 ], "E.sub_f"
      | _ ->
        raise_err
          loc
          "shader: ++/-- only valid on int or float variables, got %s"
          (ty_name target_ty)
    in
    e_apply (e_fun "S.assign") [ lhs; e_apply (e_fun fn) [ read_e; lit_e ] ]
  | SIndexAssign (loc, name, idx, rhs) ->
    let elem, handle_e = resolve_array_local tbl locals loc name in
    let idx_ty, idx_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl idx
    in
    if idx_ty <> Int
    then raise_err loc "shader: array index must have type int, got %s" (ty_name idx_ty);
    let rhs_ty, rhs_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl rhs
    in
    if rhs_ty <> elem
    then
      raise_err
        loc
        "shader: assignment type mismatch for %S[...]: expected %s, got %s"
        name
        (ty_name elem)
        (ty_name rhs_ty);
    e_apply (e_fun "S.assign_index") [ handle_e; idx_e; rhs_e ]
  | SIndexCompound (loc, name, idx, op, rhs) ->
    let elem, handle_e = resolve_array_local tbl locals loc name in
    let idx_ty, idx_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl idx
    in
    if idx_ty <> Int
    then raise_err loc "shader: array index must have type int, got %s" (ty_name idx_ty);
    (* Reuse the EBinop table for the read-modify-write so operator/type
       rules match ordinary expressions.  [idx] is emitted twice (pure,
       side-effect-free) — once as the assign index, once inside the read. *)
    let res_ty, combo_e =
      type_expr
        ~handles
        ~locals
        ~position_handle
        ~kind
        ~fntbl
        ~in_helper
        tbl
        (EBinop (loc, op, EIndex (loc, EVar (loc, name), idx), rhs))
    in
    if res_ty <> elem
    then
      raise_err
        loc
        "shader: compound assignment on %S[...] has incompatible result type %s"
        name
        (ty_name res_ty);
    e_apply (e_fun "S.assign_index") [ handle_e; idx_e; combo_e ]
  | SIndexStep (loc, name, idx, delta) ->
    let elem, handle_e = resolve_array_local tbl locals loc name in
    let lit_e, fn =
      match elem, delta > 0 with
      | Int, true -> e_apply (e_fun "E.int") [ e_int 1 ], "E.add_i"
      | Int, false -> e_apply (e_fun "E.int") [ e_int 1 ], "E.sub_i"
      | Float, true -> e_apply (e_fun "E.float") [ e_float 1.0 ], "E.add_f"
      | Float, false -> e_apply (e_fun "E.float") [ e_float 1.0 ], "E.sub_f"
      | _ ->
        raise_err
          loc
          "shader: ++/-- only valid on int or float array elements, got %s"
          (ty_name elem)
    in
    let idx_ty, idx_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl idx
    in
    if idx_ty <> Int
    then raise_err loc "shader: array index must have type int, got %s" (ty_name idx_ty);
    let read_e =
      e_apply (e_fun "E.index") [ e_apply (e_fun "S.read") [ handle_e ]; idx_e ]
    in
    e_apply
      (e_fun "S.assign_index")
      [ handle_e; idx_e; e_apply (e_fun fn) [ read_e; lit_e ] ]

(* Emit a whole block as an expression of type ['stage stmt list].
   Declaration-style statements (SLocal/SForGen/swizzle writes) are
   intercepted here because they extend [es_locals]/[es_declared]. *)
and emit_seq ctx scope stmts =
  let { ec_kind = kind
      ; ec_tbl = tbl
      ; ec_handles = handles
      ; ec_position_handle = position_handle
      ; ec_new_handle = new_handle
      ; ec_new_for_name = new_for_name
      ; ec_fntbl = fntbl
      }
    =
    ctx
  and { es_locals = locals
      ; es_declared = declared
      ; es_in_helper = in_helper
      ; es_fn_ret = fn_ret
      ; es_in_loop = in_loop
      ; es_loop_step = loop_step
      }
    =
    scope
  in
  let rec take acc = function
    | [] -> List.rev acc, []
    | (SContinue _ as stmt) :: rest ->
      let continue = emit_stmt ctx scope stmt in
      (match loop_step with
       | None -> take (continue :: acc) rest
       | Some step -> take (continue :: step :: acc) rest)
    | (SLocal _ :: _ | SForGen _ :: _ | SSwizzleAssign _ :: _ | SSwizzleCompound _ :: _)
      as rest -> List.rev acc, rest
    | s :: rest -> take (emit_stmt ctx scope s :: acc) rest
  in
  let prefix, rest = take [] stmts in
  match rest with
  | [] -> Ast_builder.Default.elist ~loc:Location.none prefix
  | SLocal (loc, d_ty, name, init) :: tail ->
    check_local_name loc name;
    if List.mem name declared
    then raise_err loc "shader: duplicate local variable %S" name;
    let init_ty, init_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl init
    in
    if init_ty <> d_ty
    then
      raise_err
        loc
        "shader: type mismatch in declaration of %S: declared %s, got %s"
        name
        (ty_name d_ty)
        (ty_name init_ty);
    (match d_ty, init with
     | TArray _, EArrMake _ -> ()
     | TArray _, _ ->
       raise_err
         loc
         "shader: array local %S must be initialized with an array constructor T[N](...)"
         name
     | _ -> ());
    let handle = new_handle () in
    let locals' = LLocal (name, d_ty, handle) :: locals in
    let cont =
      emit_seq ctx { scope with es_locals = locals'; es_declared = name :: declared } tail
    in
    let let_e =
      e_apply
        (e_fun "S.var")
        [ init_e
        ; Ast_builder.Default.pexp_fun
            ~loc
            Nolabel
            None
            (Ast_builder.Default.pvar ~loc handle)
            cont
        ]
    in
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix; let_e ]
  | SForGen (loc, d_ty, name, init, cond, step, body) :: tail ->
    check_local_name loc name;
    if List.mem name declared
    then raise_err loc "shader: duplicate local variable %S" name;
    let init_ty, init_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl init
    in
    if init_ty <> d_ty
    then
      raise_err
        loc
        "shader: type mismatch in declaration of %S: declared %s, got %s"
        name
        (ty_name d_ty)
        (ty_name init_ty);
    let handle = new_handle () in
    let locals' = LLocal (name, d_ty, handle) :: locals in
    let cond_ty, cond_e =
      type_expr ~handles ~locals:locals' ~position_handle ~kind ~fntbl ~in_helper tbl cond
    in
    if cond_ty <> Bool then raise_err loc "shader: for condition must have type bool";
    let step_e = emit_stmt ctx { scope with es_locals = locals' } step in
    let body_e =
      emit_seq
        ctx
        { scope with
          es_locals = locals'
        ; es_declared = []
        ; es_in_loop = true
        ; es_loop_step = Some step_e
        }
        body
    in
    let body_e =
      e_apply
        (e_fun "List.append")
        [ body_e; Ast_builder.Default.elist ~loc:Location.none [ step_e ] ]
    in
    let while_e = e_apply (e_fun "S.while_") [ cond_e; body_e ] in
    let loop_e =
      e_apply
        (e_fun "S.var")
        [ init_e
        ; Ast_builder.Default.pexp_fun
            ~loc
            Nolabel
            None
            (Ast_builder.Default.pvar ~loc handle)
            (Ast_builder.Default.elist ~loc [ while_e ])
        ]
    in
    let tail_e = emit_seq ctx scope tail in
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix
      ; e_apply (e_fun "List.append") [ loop_e; tail_e ]
      ]
  | SSwizzleAssign (loc, name, mask, rhs) :: tail ->
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix
      ; emit_swizzle_write ctx scope loc name mask None rhs tail
      ]
  | SSwizzleCompound (loc, name, mask, op, rhs) :: tail ->
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix
      ; emit_swizzle_write ctx scope loc name mask (Some op) rhs tail
      ]
  | _ :: _ -> invalid_arg "emit_seq: internal error"

and emit_swizzle_write ctx scope loc name mask compound rhs tail =
  let { ec_kind = kind
      ; ec_tbl = tbl
      ; ec_handles = handles
      ; ec_position_handle = position_handle
      ; ec_new_handle = new_handle
      ; ec_new_for_name = new_for_name
      ; ec_fntbl = fntbl
      }
    =
    ctx
  and { es_locals = locals
      ; es_declared = declared
      ; es_in_helper = in_helper
      ; es_fn_ret = fn_ret
      ; es_in_loop = in_loop
      }
    =
    scope
  in
  (* [v.<mask> = e] / [v.<mask> op= e] cannot be emitted natively: WGSL
     forbids swizzle assignment.  Lower to a whole-vector rebuild —
     [vecK _t = e; v = vecN(...)] — which is valid on every backend and
     snapshots the RHS so aliasing ([v.yx = v.xy]) cannot clobber. *)
  let target_ty, lhs_e, read_e =
    resolve_assign_target kind tbl handles locals position_handle ~in_helper loc name
  in
  let width =
    match target_ty with
    | Vec2 -> 2
    | Vec3 -> 3
    | Vec4 -> 4
    | _ ->
      raise_err
        loc
        "shader: swizzle assignment requires vec2/vec3/vec4, got %s"
        (ty_name target_ty)
  in
  let index_of = function
    | 'x' | 'r' -> Some 0
    | 'y' | 'g' -> Some 1
    | 'z' | 'b' -> Some 2
    | 'w' | 'a' -> Some 3
    | _ -> None
  in
  let indices =
    Array.init (String.length mask) (fun i ->
      match index_of mask.[i] with
      | Some idx when idx < width -> idx
      | Some _ ->
        raise_err loc "shader: .%c is out of range for %s" mask.[i] (ty_name target_ty)
      | None -> raise_err loc "shader: invalid swizzle component .%c" mask.[i])
  in
  let sorted = Array.to_list indices |> List.sort compare in
  if sorted <> List.sort_uniq compare sorted
  then raise_err loc "shader: swizzle .%s writes the same component twice" mask;
  let k = Array.length indices in
  let rhs_ty, rhs_e =
    type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl rhs
  in
  let rhs_vec_ty =
    match k with
    | 2 -> Vec2
    | 3 -> Vec3
    | _ -> Vec4
  in
  let rhs_ok =
    match compound with
    | None -> rhs_ty = if k = 1 then Float else rhs_vec_ty
    | Some op -> rhs_ty = rhs_vec_ty || (rhs_ty = Float && (k = 1 || op = "*" || op = "/"))
  in
  if not rhs_ok
  then
    raise_err
      loc
      "shader: swizzle .%s %s has incompatible operand type %s"
      mask
      (match compound with
       | None -> "="
       | Some op -> op ^ "=")
      (ty_name rhs_ty);
  let tail_e = emit_seq ctx scope tail in
  (* A mask covering every component in order is a plain whole-vector
     assignment; for compound forms reuse the EBinop table so type errors
     match ordinary vector compound assigns. *)
  if Array.to_list indices = List.init width (fun i -> i)
  then (
    let assign_e =
      match compound with
      | None -> e_apply (e_fun "S.assign") [ lhs_e; rhs_e ]
      | Some op ->
        let _, combo_e =
          type_expr
            ~handles
            ~locals
            ~position_handle
            ~kind
            ~fntbl
            ~in_helper
            tbl
            (EBinop (loc, op, EVar (loc, name), rhs))
        in
        e_apply (e_fun "S.assign") [ lhs_e; combo_e ]
    in
    e_apply (e_fun "List.append") [ Ast_builder.Default.elist ~loc [ assign_e ]; tail_e ])
  else (
    let rh = new_handle () in
    let rh_pat = Ast_builder.Default.pvar ~loc rh in
    let rh_e = Ast_builder.Default.evar ~loc rh in
    let rh_read = e_apply (e_fun "S.read") [ rh_e ] in
    let swz_fn w i =
      match w, i with
      | 2, 0 -> "E.v2x"
      | 2, _ -> "E.v2y"
      | 3, 0 -> "E.v3x"
      | 3, 1 -> "E.v3y"
      | 3, _ -> "E.v3z"
      | _, 0 -> "E.v4x"
      | _, 1 -> "E.v4y"
      | _, 2 -> "E.v4z"
      | _ -> "E.v4w"
    in
    let comp_read src_w src_e i = e_apply (e_fun (swz_fn src_w i)) [ src_e ] in
    let rhs_comp i =
      match rhs_ty with
      | Float -> rh_read
      | _ -> comp_read k rh_read i
    in
    let v_comp c = comp_read width read_e c in
    let op_fn = function
      | "+" -> "E.add_f"
      | "-" -> "E.sub_f"
      | "*" -> "E.mul_f"
      | _ -> "E.div_f"
    in
    (* pos_of_comp.(c) = position of component [c] in the mask, or -1. *)
    let pos_of_comp = Array.make width (-1) in
    Array.iteri (fun i c -> pos_of_comp.(c) <- i) indices;
    let args =
      Array.to_list
        (Array.init width (fun c ->
           match pos_of_comp.(c) with
           | -1 -> v_comp c
           | i ->
             let rv = rhs_comp i in
             (match compound with
              | None -> rv
              | Some op -> e_apply (e_fun (op_fn op)) [ v_comp c; rv ])))
    in
    let vec_e =
      e_apply
        (e_fun
           (match width with
            | 2 -> "E.vec2"
            | 3 -> "E.vec3"
            | _ -> "E.vec4"))
        args
    in
    let assign_e = e_apply (e_fun "S.assign") [ lhs_e; vec_e ] in
    e_apply
      (e_fun "S.var")
      [ rhs_e
      ; Ast_builder.Default.pexp_fun
          ~loc
          Nolabel
          None
          rh_pat
          (e_apply
             (e_fun "List.append")
             [ Ast_builder.Default.elist ~loc [ assign_e ]; tail_e ])
      ])
;;

(* Emit one helper function definition as an S.fn_def statement. *)
let emit_fn ctx (f : fndef) =
  let params_env =
    List.mapi (fun i (pt, pn, _) -> LParam (pn, pt, "_p" ^ string_of_int i)) f.f_params
  in
  let fd_params =
    Ast_builder.Default.elist
      ~loc:f.f_loc
      (List.mapi
         (fun i (pt, _, _) ->
            Ast_builder.Default.pexp_tuple
              ~loc:f.f_loc
              [ e_apply (e_fun "Private.any") [ e_fun (types_path pt) ]
              ; Ast_builder.Default.estring ~loc:f.f_loc ("_p" ^ string_of_int i)
              ])
         f.f_params)
  in
  let fd_ret =
    match f.f_ret with
    | None ->
      Ast_builder.Default.pexp_construct
        ~loc:f.f_loc
        { txt = Lident "None"; loc = f.f_loc }
        None
    | Some rt ->
      Ast_builder.Default.pexp_construct
        ~loc:f.f_loc
        { txt = Lident "Some"; loc = f.f_loc }
        (Some (e_apply (e_fun "Private.any") [ e_fun (types_path rt) ]))
  in
  let body =
    emit_seq
      ctx
      { es_locals = params_env
      ; es_declared = []
      ; es_in_helper = true
      ; es_fn_ret = f.f_ret
      ; es_in_loop = false
      ; es_loop_step = None
      }
      f.f_body
  in
  e_apply
    (e_fun "Private.S.fn_def")
    [ Ast_builder.Default.estring ~loc:f.f_loc f.f_name; fd_params; fd_ret; body ]
;;

let emit_payload (p : payload) =
  let loc = p.s_loc in
  let tbl = build_table p in
  let handles = Hashtbl.create 16 in
  List.iteri
    (fun i d -> Hashtbl.add handles d.d_name ("__shader_value_" ^ string_of_int i))
    p.s_decls;
  let position_handle = "__shader_position" in
  let initial_acc = "__shader_builder_start" in
  let local_count = ref 0 in
  let new_handle () =
    incr local_count;
    "__shader_local_" ^ string_of_int !local_count
  in
  let for_count = ref 0 in
  let new_for_name () =
    incr for_count;
    "_f" ^ string_of_int !for_count
  in
  let fntbl = build_fn_table p in
  List.iter
    (fun f ->
       if Hashtbl.mem tbl f.f_name
       then raise_err f.f_loc "shader: %S conflicts with a declaration" f.f_name)
    p.s_fns;
  let ctx =
    { ec_kind = p.s_kind
    ; ec_tbl = tbl
    ; ec_handles = handles
    ; ec_position_handle = position_handle
    ; ec_new_handle = new_handle
    ; ec_new_for_name = new_for_name
    ; ec_fntbl = fntbl
    }
  in
  let fn_exprs = List.map (emit_fn ctx) p.s_fns in
  let body_stmts =
    emit_seq
      ctx
      { es_locals = []
      ; es_declared = []
      ; es_in_helper = false
      ; es_fn_ret = None
      ; es_in_loop = false
      ; es_loop_step = None
      }
      p.s_body
  in
  let body =
    match fn_exprs with
    | [] -> body_stmts
    | _ ->
      e_apply
        (e_fun "List.append")
        [ Ast_builder.Default.elist ~loc:Location.none fn_exprs; body_stmts ]
  in
  let finalize acc =
    match p.s_kind with
    | `Fragment ->
      e_apply (e_fun "Fragment.body") [ Ast_builder.Default.evar ~loc acc; body ]
    | `Vertex ->
      let lam =
        Ast_builder.Default.pexp_fun
          ~loc
          Nolabel
          None
          (Ast_builder.Default.pvar ~loc position_handle)
          body
      in
      e_apply (e_fun "Vertex.body") [ Ast_builder.Default.evar ~loc acc; lam ]
  in
  let create =
    e_apply
      (e_fun
         (match p.s_kind with
          | `Vertex -> "Vertex.create"
          | `Fragment -> "Fragment.create"))
      [ Ast_builder.Default.eunit ~loc ]
  in
  Ast_builder.Default.pexp_let
    ~loc
    Asttypes.Nonrecursive
    [ Ast_builder.Default.value_binding
        ~loc
        ~pat:(Ast_builder.Default.pvar ~loc initial_acc)
        ~expr:create
    ]
    (emit_decls loc p.s_kind p.s_decls handles initial_acc finalize)
;;
