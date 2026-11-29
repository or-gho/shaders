(* ppx/shaders_ppx.ml *)

open Ppxlib

(* ------------------------------------------------------------------ *)
(* Internal ty representation                                         *)
(* ------------------------------------------------------------------ *)

type ty =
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
  | TArray of ty * int

type expr =
  | EVar of Location.t * string
  | EFloat of float
  | EInt of int
  | EBool of bool
  | ECall of Location.t * string * expr list
  | EBinop of Location.t * string * expr * expr
  | EUnary of Location.t * string * expr
  | ESwizzle of Location.t * expr * string
  | EIndex of Location.t * expr * expr
  | EArrMake of Location.t * ty * expr list

type stmt =
  | SAssign of Location.t * string * expr
  | SLocal of Location.t * ty * string * expr
  | SIf of Location.t * expr * stmt list * stmt list
  | SDiscard of Location.t
  | SReturn of Location.t * expr option
  | SCallStmt of Location.t * string * expr list
  | SFor of Location.t * string * expr * expr * stmt list
  | SForGen of Location.t * ty * string * expr * expr * stmt * stmt list
  | SWhile of Location.t * expr * stmt list
  | SBreak of Location.t
  | SContinue of Location.t
  | SStep of Location.t * string * int
  | SSwizzleAssign of Location.t * string * string * expr
  | SSwizzleCompound of Location.t * string * string * string * expr
  | SIndexAssign of Location.t * string * expr * expr
  | SIndexCompound of Location.t * string * expr * string * expr
  | SIndexStep of Location.t * string * expr * int

type fndef =
  { f_name : string
  ; f_loc : Location.t
  ; f_params : (ty * string * Location.t) list
  ; f_ret : ty option
  ; f_body : stmt list
  }

type decl_kind =
  | DAttribute
  | DUniform
  | DVarying
  | DOutput

type decl =
  { d_kind : decl_kind
  ; d_name : string
  ; d_ty : ty
  ; d_loc : Location.t
  }

type payload =
  { s_kind : [ `Vertex | `Fragment ]
  ; s_decls : decl list
  ; s_fns : fndef list
  ; s_body : stmt list
  ; s_loc : Location.t
  }

let raise_err loc fmt = Location.raise_errorf ~loc fmt

(* ------------------------------------------------------------------ *)
(* Type names                                                         *)
(* ------------------------------------------------------------------ *)

let ty_of_name loc = function
  | "float" -> Float
  | "int" -> Int
  | "uint" -> UInt
  | "bool" -> Bool
  | "vec2" -> Vec2
  | "vec3" -> Vec3
  | "vec4" -> Vec4
  | "ivec2" -> IVec2
  | "ivec3" -> IVec3
  | "ivec4" -> IVec4
  | "uvec2" -> UVec2
  | "uvec3" -> UVec3
  | "uvec4" -> UVec4
  | "bvec2" -> BVec2
  | "bvec3" -> BVec3
  | "bvec4" -> BVec4
  | "mat2" -> Mat2
  | "mat3" -> Mat3
  | "mat4" -> Mat4
  | "sampler2D" -> Sampler2d
  | s -> raise_err loc "shader: unknown type %S" s
;;

let is_type_name s =
  List.mem
    s
    [ "float"
    ; "int"
    ; "uint"
    ; "bool"
    ; "vec2"
    ; "vec3"
    ; "vec4"
    ; "ivec2"
    ; "ivec3"
    ; "ivec4"
    ; "uvec2"
    ; "uvec3"
    ; "uvec4"
    ; "bvec2"
    ; "bvec3"
    ; "bvec4"
    ; "mat2"
    ; "mat3"
    ; "mat4"
    ; "sampler2D"
    ]
;;

(* Path into the Shaders_of_ocaml façade *)
let types_path = function
  | Float -> "Ty.float"
  | Int -> "Ty.int"
  | UInt -> "Ty.uint"
  | Bool -> "Ty.bool"
  | Vec2 -> "Ty.vec2"
  | Vec3 -> "Ty.vec3"
  | Vec4 -> "Ty.vec4"
  | IVec2 -> "Ty.ivec2"
  | IVec3 -> "Ty.ivec3"
  | IVec4 -> "Ty.ivec4"
  | UVec2 -> "Ty.uvec2"
  | UVec3 -> "Ty.uvec3"
  | UVec4 -> "Ty.uvec4"
  | BVec2 -> "Ty.bvec2"
  | BVec3 -> "Ty.bvec3"
  | BVec4 -> "Ty.bvec4"
  | Mat2 -> "Ty.mat2"
  | Mat3 -> "Ty.mat3"
  | Mat4 -> "Ty.mat4"
  | Sampler2d -> "Ty.sampler2d"
  | TArray _ -> invalid_arg "types_path: array types are only valid for local variables"
;;

let rec ty_name = function
  | Float -> "float"
  | Int -> "int"
  | UInt -> "uint"
  | Bool -> "bool"
  | Vec2 -> "vec2"
  | Vec3 -> "vec3"
  | Vec4 -> "vec4"
  | IVec2 -> "ivec2"
  | IVec3 -> "ivec3"
  | IVec4 -> "ivec4"
  | UVec2 -> "uvec2"
  | UVec3 -> "uvec3"
  | UVec4 -> "uvec4"
  | BVec2 -> "bvec2"
  | BVec3 -> "bvec3"
  | BVec4 -> "bvec4"
  | Mat2 -> "mat2"
  | Mat3 -> "mat3"
  | Mat4 -> "mat4"
  | Sampler2d -> "sampler2D"
  | TArray (e, n) -> ty_name e ^ "[" ^ string_of_int n ^ "]"
;;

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

let is_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'
let is_alnum c = is_letter c || is_digit c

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

let build_table (payload : payload) =
  let tbl = Hashtbl.create 16 in
  if payload.s_kind = `Vertex
  then Hashtbl.add tbl "gl_Position" { b_ty = Vec4; b_kind = DOutput };
  List.iter
    (fun d ->
       if not (name_ok d.d_name)
       then raise_err d.d_loc "shader: %S is not a valid identifier" d.d_name;
       if
         String.starts_with ~prefix:"gl_" d.d_name
         && not (payload.s_kind = `Vertex && d.d_name = "gl_Position")
       then raise_err d.d_loc "shader: %S is reserved" d.d_name;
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
       if
         String.starts_with ~prefix:"gl_" f.f_name
         || String.starts_with ~prefix:"__" f.f_name
       then raise_err f.f_loc "shader: %S is reserved" f.f_name;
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
            if
              String.starts_with ~prefix:"gl_" pn
              || String.starts_with ~prefix:"__" pn
              || (String.length pn >= 2
                  && String.sub pn 0 2 = "_p"
                  && String.for_all
                       (fun c -> c >= '0' && c <= '9')
                       (String.sub pn 2 (String.length pn - 2)))
            then raise_err ploc "shader: %S is reserved" pn;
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
          if in_helper
          then
            raise_err
              loc
              "shader: frag_coord() cannot be used inside a helper function; pass it as \
               a parameter";
          Vec4, e_apply (e_fun "E.frag_coord") [ Ast_builder.Default.eunit ~loc ]
        | Some fn -> result_ty_of_fn fn, e_apply (e_fun fn) arg_exprs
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

(* ------------------------------------------------------------------ *)
(* Emitter                                                            *)
(* ------------------------------------------------------------------ *)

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

(* Rewrite [continue]s belonging to a general for-loop (while-lowered)
   into [step; continue] so the step still runs, matching C semantics.
   Does not descend into nested loops. *)
let rec rewrite_loop_continues step stmts =
  List.concat_map
    (function
      | SContinue cloc -> [ step; SContinue cloc ]
      | SIf (l, c, t, e) ->
        [ SIf (l, c, rewrite_loop_continues step t, rewrite_loop_continues step e) ]
      | (SFor _ | SForGen _ | SWhile _) as s -> [ s ]
      | s -> [ s ])
    stmts
;;

(* Emit one non-declaration statement.  [locals] is the list of in-scope
   local bindings; [fntbl] maps helper names to their signatures;
   [in_helper] marks emission inside a helper body (no stage I/O);
   [fn_ret] is the enclosing helper's return type; [in_loop] marks
   emission inside a loop body (break/continue allowed); [new_handle]
   allocates fresh OCaml identifiers for local var handles and
   [new_for_name] fresh shader-side names for canonical for-vars. *)
let rec emit_stmt
          kind
          tbl
          handles
          locals
          position_handle
          new_handle
          ~fntbl
          ~in_helper
          ~fn_ret
          ~in_loop
          ~new_for_name
  = function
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
    let block body =
      emit_seq
        kind
        tbl
        handles
        locals
        position_handle
        ~declared:[]
        new_handle
        ~fntbl
        ~in_helper
        ~fn_ret
        ~in_loop
        ~new_for_name
        body
    in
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
        kind
        tbl
        handles
        locals
        position_handle
        ~declared:[]
        new_handle
        ~fntbl
        ~in_helper
        ~fn_ret
        ~in_loop:true
        ~new_for_name
        body
    in
    e_apply (e_fun "S.while_") [ condition_expr; body_e ]
  | SFor (loc, name, init, stop, body) ->
    let init_ty, init_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl init
    in
    if init_ty <> Int then raise_err loc "shader: for-loop start must have type int";
    let stop_ty, stop_e =
      type_expr ~handles ~locals ~position_handle ~kind ~fntbl ~in_helper tbl stop
    in
    if stop_ty <> Int then raise_err loc "shader: for-loop bound must have type int";
    let sname = new_for_name () in
    let locals' = LForVar (name, Int, sname) :: locals in
    let body_e =
      emit_seq
        kind
        tbl
        handles
        locals'
        position_handle
        ~declared:[]
        new_handle
        ~fntbl
        ~in_helper
        ~fn_ret
        ~in_loop:true
        ~new_for_name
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
   [locals] is the in-scope local environment; [declared] tracks the names
   declared in *this* block so far (for same-scope duplicate diagnostics).
   [new_handle] allocates fresh OCaml identifiers for local var handles. *)
and emit_seq
      kind
      tbl
      handles
      locals
      position_handle
      ~declared
      new_handle
      ~fntbl
      ~in_helper
      ~fn_ret
      ~in_loop
      ~new_for_name
      stmts
  =
  let rec take acc = function
    | [] -> List.rev acc, []
    | (SLocal _ :: _ | SForGen _ :: _ | SSwizzleAssign _ :: _ | SSwizzleCompound _ :: _)
      as rest -> List.rev acc, rest
    | s :: rest ->
      take
        (emit_stmt
           kind
           tbl
           handles
           locals
           position_handle
           new_handle
           ~fntbl
           ~in_helper
           ~fn_ret
           ~in_loop
           ~new_for_name
           s
         :: acc)
        rest
  in
  let prefix, rest = take [] stmts in
  match rest with
  | [] -> Ast_builder.Default.elist ~loc:Location.none prefix
  | SLocal (loc, d_ty, name, init) :: tail ->
    if not (name_ok name) then raise_err loc "shader: %S is not a valid identifier" name;
    if
      String.starts_with ~prefix:"gl_" name
      || String.starts_with ~prefix:"__" name
      || (String.length name >= 2
          && String.sub name 0 2 = "_p"
          && String.length name > 2
          && String.for_all
               (fun c -> c >= '0' && c <= '9')
               (String.sub name 2 (String.length name - 2)))
    then raise_err loc "shader: %S is reserved" name;
    if is_type_name name then raise_err loc "shader: %S is a type name" name;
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
      emit_seq
        kind
        tbl
        handles
        locals'
        position_handle
        ~declared:(name :: declared)
        new_handle
        ~fntbl
        ~in_helper
        ~fn_ret
        ~in_loop
        ~new_for_name
        tail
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
    if not (name_ok name) then raise_err loc "shader: %S is not a valid identifier" name;
    if
      String.starts_with ~prefix:"gl_" name
      || String.starts_with ~prefix:"__" name
      || (String.length name >= 2
          && String.sub name 0 2 = "_p"
          && String.length name > 2
          && String.for_all
               (fun c -> c >= '0' && c <= '9')
               (String.sub name 2 (String.length name - 2)))
    then raise_err loc "shader: %S is reserved" name;
    if is_type_name name then raise_err loc "shader: %S is a type name" name;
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
    let body_e =
      emit_seq
        kind
        tbl
        handles
        locals'
        position_handle
        ~declared:[]
        new_handle
        ~fntbl
        ~in_helper
        ~fn_ret
        ~in_loop:true
        ~new_for_name
        (rewrite_loop_continues step body @ [ step ])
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
    let tail_e =
      emit_seq
        kind
        tbl
        handles
        locals
        position_handle
        ~declared
        new_handle
        ~fntbl
        ~in_helper
        ~fn_ret
        ~in_loop
        ~new_for_name
        tail
    in
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix
      ; e_apply (e_fun "List.append") [ loop_e; tail_e ]
      ]
  | SSwizzleAssign (loc, name, mask, rhs) :: tail ->
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix
      ; emit_swizzle_write
          kind
          tbl
          handles
          locals
          position_handle
          ~declared
          new_handle
          ~fntbl
          ~in_helper
          ~fn_ret
          ~in_loop
          ~new_for_name
          loc
          name
          mask
          None
          rhs
          tail
      ]
  | SSwizzleCompound (loc, name, mask, op, rhs) :: tail ->
    e_apply
      (e_fun "List.append")
      [ Ast_builder.Default.elist ~loc:Location.none prefix
      ; emit_swizzle_write
          kind
          tbl
          handles
          locals
          position_handle
          ~declared
          new_handle
          ~fntbl
          ~in_helper
          ~fn_ret
          ~in_loop
          ~new_for_name
          loc
          name
          mask
          (Some op)
          rhs
          tail
      ]
  | _ :: _ -> invalid_arg "emit_seq: internal error"

and emit_swizzle_write
      kind
      tbl
      handles
      locals
      position_handle
      ~declared
      new_handle
      ~fntbl
      ~in_helper
      ~fn_ret
      ~in_loop
      ~new_for_name
      loc
      name
      mask
      compound
      rhs
      tail
  =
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
  let tail_e =
    emit_seq
      kind
      tbl
      handles
      locals
      position_handle
      ~declared
      new_handle
      ~fntbl
      ~in_helper
      ~fn_ret
      ~in_loop
      ~new_for_name
      tail
  in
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
let emit_fn kind tbl fntbl handles position_handle new_handle new_for_name (f : fndef) =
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
      kind
      tbl
      handles
      params_env
      position_handle
      ~declared:[]
      new_handle
      ~fntbl
      ~in_helper:true
      ~fn_ret:f.f_ret
      ~in_loop:false
      ~new_for_name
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
  let fn_exprs =
    List.map
      (emit_fn p.s_kind tbl fntbl handles position_handle new_handle new_for_name)
      p.s_fns
  in
  let body_stmts =
    emit_seq
      p.s_kind
      tbl
      handles
      []
      position_handle
      ~declared:[]
      new_handle
      ~fntbl
      ~in_helper:false
      ~fn_ret:None
      ~in_loop:false
      ~new_for_name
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

(* ------------------------------------------------------------------ *)
(* Extension entry points                                             *)
(* ------------------------------------------------------------------ *)

let expand ~kind ~ctxt ~loc payload_str =
  let payload = parse_payload kind loc payload_str in
  emit_payload payload
;;

let payload_location str_loc s _delim =
  let start_pos = str_loc.loc_start in
  let pos = ref start_pos in
  String.iter
    (fun c ->
       match c with
       | '\n' ->
         pos
         := { !pos with
              pos_lnum = !pos.pos_lnum + 1
            ; pos_cnum = !pos.pos_cnum + 1
            ; pos_bol = !pos.pos_cnum + 1
            }
       | _ -> pos := { !pos with pos_cnum = !pos.pos_cnum + 1 })
    s;
  { loc_start = start_pos; loc_end = !pos; loc_ghost = false }
;;

let extension_vertex =
  Extension.V3.declare
    "shader.vertex"
    Extension.Context.expression
    Ast_pattern.(pstr (pstr_eval (pexp_constant (pconst_string __ __ __)) nil ^:: nil))
    (fun ~ctxt s str_loc delim ->
       let loc = payload_location str_loc s delim in
       expand ~kind:`Vertex ~ctxt ~loc s)
;;

let extension_fragment =
  Extension.V3.declare
    "shader.fragment"
    Extension.Context.expression
    Ast_pattern.(pstr (pstr_eval (pexp_constant (pconst_string __ __ __)) nil ^:: nil))
    (fun ~ctxt s str_loc delim ->
       let loc = payload_location str_loc s delim in
       expand ~kind:`Fragment ~ctxt ~loc s)
;;

let () =
  Driver.register_transformation
    "shaders_ppx"
    ~rules:
      [ Context_free.Rule.extension extension_vertex
      ; Context_free.Rule.extension extension_fragment
      ]
;;
