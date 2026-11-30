(* ppx/shaders_ppx_parse.ml *)

open Ppxlib
open Shaders_ppx_ast

(* ------------------------------------------------------------------ *)
(* Lexer                                                              *)
(* ------------------------------------------------------------------ *)

type token_kind =
  | TIdent of string
  | TInt of int
  | TFloat of float
  | TColon
  | TSemi
  | TLBrace
  | TRBrace
  | TLParen
  | TRParen
  | TDot
  | TEq
  | TEqEq
  | TNotEq
  | TLess
  | TLe
  | TGreater
  | TGe
  | TNot
  | TAndAnd
  | TOrOr
  | TPlus
  | TMinus
  | TStar
  | TSlash
  | TPlusPlus
  | TMinusMinus
  | TPlusEq
  | TMinusEq
  | TStarEq
  | TSlashEq
  | TComma
  | TLBrack
  | TRBrack
  | TEOF

type token =
  { tok : token_kind
  ; loc : Location.t
  }

let tokenize loc s =
  let n = String.length s in
  let toks = ref [] in
  let push tok start_pos end_pos =
    toks
    := { tok; loc = { loc_start = start_pos; loc_end = end_pos; loc_ghost = false } }
       :: !toks
  in
  let i = ref 0 in
  let pos = ref loc.loc_start in
  let peek () = if !i < n then Some s.[!i] else None in
  let advance () =
    match peek () with
    | Some '\n' ->
      pos
      := { !pos with
           pos_lnum = !pos.pos_lnum + 1
         ; pos_cnum = !pos.pos_cnum + 1
         ; pos_bol = !pos.pos_cnum + 1
         };
      incr i
    | Some _ ->
      pos := { !pos with pos_cnum = !pos.pos_cnum + 1 };
      incr i
    | None -> ()
  in
  let skip_ws () =
    while
      match peek () with
      | Some (' ' | '\t' | '\n' | '\r') -> true
      | _ -> false
    do
      advance ()
    done
  in
  skip_ws ();
  while !i < n do
    let start_pos = !pos in
    let tok =
      match peek () with
      | Some ':' ->
        advance ();
        TColon
      | Some ';' ->
        advance ();
        TSemi
      | Some '{' ->
        advance ();
        TLBrace
      | Some '}' ->
        advance ();
        TRBrace
      | Some '(' ->
        advance ();
        TLParen
      | Some ')' ->
        advance ();
        TRParen
      | Some '[' ->
        advance ();
        TLBrack
      | Some ']' ->
        advance ();
        TRBrack
      | Some ',' ->
        advance ();
        TComma
      | Some '.' ->
        advance ();
        TDot
      | Some '=' ->
        advance ();
        (match peek () with
         | Some '=' ->
           advance ();
           TEqEq
         | _ -> TEq)
      | Some '!' ->
        advance ();
        (match peek () with
         | Some '=' ->
           advance ();
           TNotEq
         | _ -> TNot)
      | Some '<' ->
        advance ();
        (match peek () with
         | Some '=' ->
           advance ();
           TLe
         | _ -> TLess)
      | Some '>' ->
        advance ();
        (match peek () with
         | Some '=' ->
           advance ();
           TGe
         | _ -> TGreater)
      | Some '&' ->
        advance ();
        (match peek () with
         | Some '&' ->
           advance ();
           TAndAnd
         | _ -> raise_err loc "shader: expected '&&'")
      | Some '|' ->
        advance ();
        (match peek () with
         | Some '|' ->
           advance ();
           TOrOr
         | _ -> raise_err loc "shader: expected '||'")
      | Some '+' ->
        advance ();
        (match peek () with
         | Some '+' ->
           advance ();
           TPlusPlus
         | Some '=' ->
           advance ();
           TPlusEq
         | _ -> TPlus)
      | Some '-' ->
        advance ();
        (match peek () with
         | Some '-' ->
           advance ();
           TMinusMinus
         | Some '=' ->
           advance ();
           TMinusEq
         | _ -> TMinus)
      | Some '*' ->
        advance ();
        (match peek () with
         | Some '=' ->
           advance ();
           TStarEq
         | _ -> TStar)
      | Some '/' ->
        advance ();
        (match peek () with
         | Some '=' ->
           advance ();
           TSlashEq
         | _ -> TSlash)
      | Some c when is_letter c ->
        let start = !i in
        while
          match peek () with
          | Some c when is_alnum c -> true
          | _ -> false
        do
          advance ()
        done;
        TIdent (String.sub s start (!i - start))
      | Some c when is_digit c ->
        let start = !i in
        while
          match peek () with
          | Some c when is_digit c -> true
          | _ -> false
        do
          advance ()
        done;
        let is_float =
          match peek () with
          | Some '.' ->
            let save = !i in
            advance ();
            (match peek () with
             | Some c when is_digit c ->
               while
                 match peek () with
                 | Some c when is_digit c -> true
                 | _ -> false
               do
                 advance ()
               done;
               true
             | _ ->
               i := save;
               false)
          | _ -> false
        in
        let text = String.sub s start (!i - start) in
        if is_float then TFloat (float_of_string text) else TInt (int_of_string text)
      | Some c -> raise_err loc "shader: unexpected character %C" c
      | None -> assert false
    in
    push tok start_pos !pos;
    skip_ws ()
  done;
  push TEOF !pos !pos;
  List.rev !toks
;;

(* ------------------------------------------------------------------ *)
(* Parser                                                             *)
(* ------------------------------------------------------------------ *)

type stream =
  { mutable toks : token list
  ; loc : Location.t
  }

let peek st =
  match st.toks with
  | t :: _ -> t
  | [] -> { tok = TEOF; loc = st.loc }
;;

let next st =
  match st.toks with
  | t :: r ->
    st.toks <- r;
    t
  | [] -> { tok = TEOF; loc = st.loc }
;;

let expect st (t : token_kind) what =
  let got = next st in
  if got.tok <> t then raise_err got.loc "shader: expected %s" what
;;

let parse_ty st =
  match next st with
  | { tok = TIdent s; loc } -> ty_of_name loc s
  | { loc } -> raise_err loc "shader: expected a type name"
;;

let parse_decl_kind st =
  match next st with
  | { tok = TIdent "attribute"; _ } -> DAttribute
  | { tok = TIdent "uniform"; _ } -> DUniform
  | { tok = TIdent "varying"; _ } -> DVarying
  | { tok = TIdent "output"; _ } -> DOutput
  | { loc } -> raise_err loc "shader: expected attribute/uniform/varying/output"
;;

let parse_ident st =
  match next st with
  | { tok = TIdent s; loc } -> s, loc
  | { loc } -> raise_err loc "shader: expected an identifier"
;;

let peek2 st =
  match st.toks with
  | _ :: t :: _ -> t
  | _ -> { tok = TEOF; loc = st.loc }
;;

let rec parse_expr st = parse_or st

and parse_or st =
  let lhs = parse_and st in
  let rec loop acc =
    match peek st with
    | { tok = TOrOr; loc } ->
      ignore (next st);
      loop (EBinop (loc, "||", acc, parse_and st))
    | _ -> acc
  in
  loop lhs

and parse_and st =
  let lhs = parse_eq st in
  let rec loop acc =
    match peek st with
    | { tok = TAndAnd; loc } ->
      ignore (next st);
      loop (EBinop (loc, "&&", acc, parse_eq st))
    | _ -> acc
  in
  loop lhs

and parse_eq st =
  let lhs = parse_rel st in
  let rec loop acc =
    match peek st with
    | { tok = TEqEq; loc } ->
      ignore (next st);
      loop (EBinop (loc, "==", acc, parse_rel st))
    | { tok = TNotEq; loc } ->
      ignore (next st);
      loop (EBinop (loc, "!=", acc, parse_rel st))
    | _ -> acc
  in
  loop lhs

and parse_rel st =
  let lhs = parse_add st in
  let rec loop acc =
    match peek st with
    | { tok = TLess; loc } ->
      ignore (next st);
      loop (EBinop (loc, "<", acc, parse_add st))
    | { tok = TLe; loc } ->
      ignore (next st);
      loop (EBinop (loc, "<=", acc, parse_add st))
    | { tok = TGreater; loc } ->
      ignore (next st);
      loop (EBinop (loc, ">", acc, parse_add st))
    | { tok = TGe; loc } ->
      ignore (next st);
      loop (EBinop (loc, ">=", acc, parse_add st))
    | _ -> acc
  in
  loop lhs

and parse_add st =
  let lhs = parse_term st in
  let rec loop acc =
    match peek st with
    | { tok = TPlus; loc } ->
      ignore (next st);
      loop (EBinop (loc, "+", acc, parse_term st))
    | { tok = TMinus; loc } ->
      ignore (next st);
      loop (EBinop (loc, "-", acc, parse_term st))
    | _ -> acc
  in
  loop lhs

and parse_term st =
  let lhs = parse_unary st in
  let rec loop acc =
    match peek st with
    | { tok = TStar; loc } ->
      ignore (next st);
      loop (EBinop (loc, "*", acc, parse_unary st))
    | { tok = TSlash; loc } ->
      ignore (next st);
      loop (EBinop (loc, "/", acc, parse_unary st))
    | _ -> acc
  in
  loop lhs

and parse_unary st =
  match peek st with
  | { tok = TMinus; loc } ->
    ignore (next st);
    EUnary (loc, "-", parse_unary st)
  | { tok = TNot; loc } ->
    ignore (next st);
    EUnary (loc, "!", parse_unary st)
  | _ -> parse_primary st

and parse_primary st =
  let base =
    match next st with
    | { tok = TInt i; _ } -> EInt i
    | { tok = TFloat f; _ } -> EFloat f
    | { tok = TIdent "true"; _ } -> EBool true
    | { tok = TIdent "false"; _ } -> EBool false
    | { tok = TIdent name; loc } ->
      (match peek st with
       | { tok = TLBrack; _ } when is_type_name name ->
         ignore (next st);
         let n =
           match next st with
           | { tok = TInt n; _ } -> n
           | { loc = nloc } -> raise_err nloc "shader: expected an array size"
         in
         if n <= 0 then raise_err loc "shader: array size must be positive";
         expect st TRBrack "]";
         expect st TLParen "(";
         let args = parse_args st in
         EArrMake (loc, TArray (ty_of_name loc name, n), args)
       | { tok = TLParen; _ } ->
         ignore (next st);
         let args = parse_args st in
         ECall (loc, name, args)
       | _ -> EVar (loc, name))
    | { tok = TLParen; _ } ->
      let e = parse_expr st in
      expect st TRParen ")";
      e
    | { loc } -> raise_err loc "shader: expected an expression"
  in
  parse_postfix st base

and parse_postfix st expr =
  match peek st with
  | { tok = TDot; loc } ->
    ignore (next st);
    let field, _ = parse_ident st in
    parse_postfix st (ESwizzle (loc, expr, field))
  | { tok = TLBrack; loc } ->
    ignore (next st);
    let idx = parse_expr st in
    expect st TRBrack "]";
    parse_postfix st (EIndex (loc, expr, idx))
  | _ -> expr

and parse_args st =
  match peek st with
  | { tok = TRParen; _ } ->
    ignore (next st);
    []
  | _ ->
    let a = parse_expr st in
    let rec loop acc =
      match peek st with
      | { tok = TRParen; _ } ->
        ignore (next st);
        List.rev acc
      | { tok = TComma; _ } ->
        ignore (next st);
        loop (parse_expr st :: acc)
      | { loc } -> raise_err loc "shader: expected ',' or ')'"
    in
    loop [ a ]
;;

let rec parse_block st =
  expect st TLBrace "{";
  let rec statements acc =
    match peek st with
    | { tok = TRBrace; _ } ->
      ignore (next st);
      List.rev acc
    | { tok = TEOF; loc } -> raise_err loc "shader: expected '}'"
    | _ -> statements (parse_stmt st :: acc)
  in
  statements []

and parse_stmt st =
  match peek st with
  | { tok = TIdent "if"; loc } ->
    ignore (next st);
    expect st TLParen "(";
    let condition = parse_expr st in
    expect st TRParen ")";
    let then_body = parse_block st in
    let else_body =
      match peek st with
      | { tok = TIdent "else"; _ } ->
        ignore (next st);
        parse_block st
      | _ -> []
    in
    SIf (loc, condition, then_body, else_body)
  | { tok = TIdent "discard"; loc } ->
    ignore (next st);
    expect st TSemi ";";
    SDiscard loc
  | { tok = TIdent "return"; loc } ->
    ignore (next st);
    (match peek st with
     | { tok = TSemi; _ } ->
       ignore (next st);
       SReturn (loc, None)
     | _ ->
       let e = parse_expr st in
       expect st TSemi ";";
       SReturn (loc, Some e))
  | { tok = TIdent "for"; loc } ->
    ignore (next st);
    parse_for st loc
  | { tok = TIdent "while"; loc } ->
    ignore (next st);
    expect st TLParen "(";
    let condition = parse_expr st in
    expect st TRParen ")";
    SWhile (loc, condition, parse_block st)
  | { tok = TIdent "break"; loc } ->
    ignore (next st);
    expect st TSemi ";";
    SBreak loc
  | { tok = TIdent "continue"; loc } ->
    ignore (next st);
    expect st TSemi ";";
    SContinue loc
  | { tok = TIdent s; _ } when is_type_name s ->
    (match peek2 st with
     | { tok = TIdent _; _ } ->
       let type_tok = next st in
       let base_ty = ty_of_name type_tok.loc s in
       let name, name_loc = parse_ident st in
       let d_ty =
         match peek st with
         | { tok = TLBrack; _ } ->
           ignore (next st);
           let n =
             match next st with
             | { tok = TInt n; _ } -> n
             | { loc = nloc } ->
               raise_err nloc "shader: expected an array size after %S[" name
           in
           if n <= 0 then raise_err name_loc "shader: array size must be positive";
           expect st TRBrack "]";
           TArray (base_ty, n)
         | _ -> base_ty
       in
       expect st TEq "=";
       let e = parse_expr st in
       expect st TSemi ";";
       SLocal (name_loc, d_ty, name, e)
     | _ -> parse_assign st)
  | { tok = TIdent name; loc } ->
    (match peek2 st with
     | { tok = TLParen; _ } ->
       ignore (next st);
       ignore (next st);
       let args = parse_args st in
       expect st TSemi ";";
       SCallStmt (loc, name, args)
     | { tok = TLBrack; _ } -> parse_index_stmt st loc name
     | { tok = TDot; _ } -> parse_swizzle_stmt st loc name
     | { tok = TPlusPlus; _ } ->
       ignore (next st);
       ignore (next st);
       expect st TSemi ";";
       SStep (loc, name, 1)
     | { tok = TMinusMinus; _ } ->
       ignore (next st);
       ignore (next st);
       expect st TSemi ";";
       SStep (loc, name, -1)
     | { tok = TPlusEq; _ } ->
       ignore (next st);
       ignore (next st);
       let e = parse_expr st in
       expect st TSemi ";";
       SAssign (loc, name, EBinop (loc, "+", EVar (loc, name), e))
     | { tok = TMinusEq; _ } ->
       ignore (next st);
       ignore (next st);
       let e = parse_expr st in
       expect st TSemi ";";
       SAssign (loc, name, EBinop (loc, "-", EVar (loc, name), e))
     | { tok = TStarEq; _ } ->
       ignore (next st);
       ignore (next st);
       let e = parse_expr st in
       expect st TSemi ";";
       SAssign (loc, name, EBinop (loc, "*", EVar (loc, name), e))
     | { tok = TSlashEq; _ } ->
       ignore (next st);
       ignore (next st);
       let e = parse_expr st in
       expect st TSemi ";";
       SAssign (loc, name, EBinop (loc, "/", EVar (loc, name), e))
     | _ -> parse_assign st)
  | _ -> parse_assign st

and parse_assign st =
  let name, loc = parse_ident st in
  expect st TEq "=";
  let e = parse_expr st in
  expect st TSemi ";";
  SAssign (loc, name, e)

(* [name[idx] ...] on the left of an assignment: [w[i] = e], [w[i] += e],
   [w[i]++]. *)
and parse_index_stmt st loc name =
  ignore (next st);
  ignore (next st);
  let idx = parse_expr st in
  expect st TRBrack "]";
  match peek st with
  | { tok = TEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SIndexAssign (loc, name, idx, e)
  | { tok = TPlusEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SIndexCompound (loc, name, idx, "+", e)
  | { tok = TMinusEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SIndexCompound (loc, name, idx, "-", e)
  | { tok = TStarEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SIndexCompound (loc, name, idx, "*", e)
  | { tok = TSlashEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SIndexCompound (loc, name, idx, "/", e)
  | { tok = TPlusPlus; _ } ->
    ignore (next st);
    expect st TSemi ";";
    SIndexStep (loc, name, idx, 1)
  | { tok = TMinusMinus; _ } ->
    ignore (next st);
    expect st TSemi ";";
    SIndexStep (loc, name, idx, -1)
  | { loc = tloc } ->
    raise_err
      tloc
      "shader: expected '=', '+=', '-=', '*=', '/=', '++' or '--' after index"

(* [name.mask] on the left of an assignment: [v.xy = e], [v.x += e],
   [v.z--].  The mask is a single identifier ([xy], [rgb], [w], ...). *)
and parse_swizzle_stmt st loc name =
  ignore (next st);
  ignore (next st);
  let mask, _ = parse_ident st in
  match peek st with
  | { tok = TEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SSwizzleAssign (loc, name, mask, e)
  | { tok = TPlusEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SSwizzleCompound (loc, name, mask, "+", e)
  | { tok = TMinusEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SSwizzleCompound (loc, name, mask, "-", e)
  | { tok = TStarEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SSwizzleCompound (loc, name, mask, "*", e)
  | { tok = TSlashEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    expect st TSemi ";";
    SSwizzleCompound (loc, name, mask, "/", e)
  | { tok = TPlusPlus; _ } ->
    ignore (next st);
    expect st TSemi ";";
    SSwizzleCompound (loc, name, mask, "+", EFloat 1.0)
  | { tok = TMinusMinus; _ } ->
    ignore (next st);
    expect st TSemi ";";
    SSwizzleCompound (loc, name, mask, "-", EFloat 1.0)
  | { loc = tloc } ->
    raise_err
      tloc
      "shader: expected '=', '+=', '-=', '*=', '/=', '++' or '--' after .%s"
      mask

and parse_for st loc =
  expect st TLParen "(";
  let d_ty =
    match next st with
    | { tok = TIdent s; loc = ty_loc } when is_type_name s -> ty_of_name ty_loc s
    | { loc = ty_loc } ->
      raise_err
        ty_loc
        "shader: for requires a declaration, e.g. 'for (int i = 0; i < n; i++)'"
  in
  if d_ty <> Int && d_ty <> Float
  then raise_err loc "shader: for-loop variable must be int or float";
  let name, _name_loc = parse_ident st in
  expect st TEq "=";
  let init = parse_expr st in
  expect st TSemi ";";
  let cond = parse_expr st in
  expect st TSemi ";";
  let step, step_plus_one = parse_for_step st name d_ty in
  expect st TRParen ")";
  let body = parse_block st in
  let canonical_stop =
    match cond with
    | EBinop (_, "<", EVar (_, n), e) when n = name && d_ty = Int -> Some e
    | EBinop (_, "<=", EVar (_, n), e) when n = name && d_ty = Int ->
      Some (EBinop (loc, "+", e, EInt 1))
    | EBinop (_, ">", e, EVar (_, n)) when n = name && d_ty = Int -> Some e
    | EBinop (_, ">=", e, EVar (_, n)) when n = name && d_ty = Int ->
      Some (EBinop (loc, "+", e, EInt 1))
    | _ -> None
  in
  match canonical_stop with
  | Some stop when step_plus_one -> SFor (loc, name, init, stop, body)
  | _ -> SForGen (loc, d_ty, name, init, cond, step, body)

and parse_for_step st loop_name d_ty =
  let sname, sloc = parse_ident st in
  let one = if d_ty = Float then EFloat 1.0 else EInt 1 in
  let is_loop_var () = sname = loop_name in
  match peek st with
  | { tok = TPlusPlus; _ } ->
    ignore (next st);
    SAssign (sloc, sname, EBinop (sloc, "+", EVar (sloc, sname), one)), is_loop_var ()
  | { tok = TMinusMinus; _ } ->
    ignore (next st);
    SAssign (sloc, sname, EBinop (sloc, "-", EVar (sloc, sname), one)), false
  | { tok = TPlusEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    let plus_one =
      match e with
      | EInt 1 -> d_ty = Int
      | _ -> false
    in
    ( SAssign (sloc, sname, EBinop (sloc, "+", EVar (sloc, sname), e))
    , is_loop_var () && plus_one )
  | { tok = TMinusEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    SAssign (sloc, sname, EBinop (sloc, "-", EVar (sloc, sname), e)), false
  | { tok = TEq; _ } ->
    ignore (next st);
    let e = parse_expr st in
    SAssign (sloc, sname, e), false
  | { loc } ->
    raise_err loc "shader: unsupported for-step; expected '++', '--', '+=', '-=', or '='"

and parse_params st =
  expect st TLParen "(";
  let rec loop acc =
    match peek st with
    | { tok = TRParen; _ } ->
      ignore (next st);
      List.rev acc
    | _ ->
      let p_ty = parse_ty st in
      let p_name, p_loc = parse_ident st in
      (match peek st with
       | { tok = TComma; _ } ->
         ignore (next st);
         loop ((p_ty, p_name, p_loc) :: acc)
       | { tok = TRParen; _ } ->
         ignore (next st);
         List.rev ((p_ty, p_name, p_loc) :: acc)
       | { loc } -> raise_err loc "shader: expected ',' or ')'")
  in
  loop []

and parse_fndef st =
  let f_ret =
    match next st with
    | { tok = TIdent "void"; _ } -> None
    | { tok = TIdent s; loc } -> Some (ty_of_name loc s)
    | { loc } -> raise_err loc "shader: expected a return type"
  in
  let f_name, f_loc = parse_ident st in
  let f_params = parse_params st in
  let f_body = parse_block st in
  { f_name; f_loc; f_params; f_ret; f_body }
;;

let parse_payload kind loc s =
  let st = { toks = tokenize loc s; loc } in
  let decls = ref [] in
  let rec decls_loop () =
    match peek st with
    | { tok = TIdent ("attribute" | "uniform" | "varying" | "output"); _ } ->
      let d_kind = parse_decl_kind st in
      let d_name, d_loc = parse_ident st in
      expect st TColon ":";
      let d_ty = parse_ty st in
      expect st TSemi ";";
      decls := { d_kind; d_name; d_ty; d_loc } :: !decls;
      decls_loop ()
    | _ -> ()
  in
  decls_loop ();
  let rec fns_loop acc =
    match peek st with
    | { tok = TIdent "void"; _ } ->
      (match peek2 st with
       | { tok = TIdent _; _ } -> fns_loop (parse_fndef st :: acc)
       | _ -> acc)
    | { tok = TIdent s; _ } when is_type_name s -> fns_loop (parse_fndef st :: acc)
    | _ -> acc
  in
  let fns = List.rev (fns_loop []) in
  expect st (TIdent "void") "void";
  let body = parse_block st in
  expect st TEOF "end of payload";
  let rec assigns_frag_color = function
    | [] -> false
    | SAssign (_, "frag_color", _) :: _ -> true
    | SSwizzleAssign (_, "frag_color", _, _) :: _ -> true
    | SSwizzleCompound (_, "frag_color", _, _, _) :: _ -> true
    | SIf (_, _, then_body, else_body) :: rest ->
      assigns_frag_color then_body
      || assigns_frag_color else_body
      || assigns_frag_color rest
    | SFor (_, _, _, _, body) :: rest | SWhile (_, _, body) :: rest ->
      assigns_frag_color body || assigns_frag_color rest
    | SForGen (_, _, _, _, _, _, body) :: rest ->
      assigns_frag_color body || assigns_frag_color rest
    | _ :: rest -> assigns_frag_color rest
  in
  let body_assigns_frag_color = kind = `Fragment && assigns_frag_color body in
  let decls = List.rev !decls in
  let decls =
    if
      body_assigns_frag_color
      && not (List.exists (fun d -> d.d_name = "frag_color") decls)
    then { d_kind = DOutput; d_name = "frag_color"; d_ty = Vec4; d_loc = loc } :: decls
    else decls
  in
  { s_kind = kind; s_decls = decls; s_fns = fns; s_body = body; s_loc = loc }
;;
