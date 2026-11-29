open Types

(* A mutable variable reference: the type is fixed at declaration time. *)
type 'a ref_ = 'a Types.t * string

(* A user-defined shader function.  [fd_ret = None] marks a void helper.
   Bodies are ordinary stage statements; emitters hoist the definition
   ahead of [main]. *)
type 'stage fn_decl =
  { fd_name : string
  ; fd_params : (Types.any_typ * string) list
  ; fd_ret : Types.any_typ option
  ; fd_body : 'stage stmt list
  }

(* Statements carry a stage phantom parameter. *)
and 'stage stmt =
  (* imperative *)
  | Assign : 'a ref_ * 'a Expr.t -> 'stage stmt
  | Assign_index : 'a farray ref_ * int_s Expr.t * 'a Expr.t -> 'stage stmt
  | Let : 'a Types.t * string * 'a Expr.t -> 'stage stmt
  | Decl_var : 'a Types.t * string * 'a Expr.t -> 'stage stmt
  | Expr_stmt : _ Expr.t -> 'stage stmt
  | If : bool_s Expr.t * 'stage stmt list * 'stage stmt list -> 'stage stmt
  | For : 'a ref_ * 'a Expr.t * 'a Expr.t * 'stage stmt list -> 'stage stmt
  | While : bool_s Expr.t * 'stage stmt list -> 'stage stmt
  | DoWhile : 'stage stmt list * bool_s Expr.t -> 'stage stmt
  | Switch :
      int_s Expr.t * (int * 'stage stmt list) list * 'stage stmt list option
      -> 'stage stmt
  | Break : 'stage stmt
  | Continue : 'stage stmt
  | Discard : 'stage stmt
  | Block : 'stage stmt list -> 'stage stmt
  | Fn_def : 'stage fn_decl -> 'stage stmt
  | Fn_apply : string * Expr.packed list -> 'stage stmt
  (* terminal *)
  | Return : 'a Expr.t -> 'stage stmt
  | Return_unit : 'stage stmt

(* Generic depth-first traversal over a statement list, sharing the
   [Expr.exists] predicate for embedded expressions.  [exists ep sp ss]
   applies [ep] to every expression node and [sp] to every statement
   node (including nested blocks, branches, loops, switch arms, and
   [Fn_def] bodies); [Call]/[Fn_apply] arguments are unwrapped through
   [Expr.packed]. *)
let rec exists
  : type c. ('a. 'a Expr.t -> bool) -> ('b. 'b stmt -> bool) -> c stmt list -> bool
  =
  fun ep sp ss -> List.exists (stmt ep sp) ss

and stmt : type d. ('a. 'a Expr.t -> bool) -> ('b. 'b stmt -> bool) -> d stmt -> bool =
  fun ep sp s ->
  sp s
  ||
  match s with
  | Assign (_, e) -> Expr.exists ep e
  | Assign_index (_, i, e) -> Expr.exists ep i || Expr.exists ep e
  | Let (_, _, e) -> Expr.exists ep e
  | Decl_var (_, _, e) -> Expr.exists ep e
  | Expr_stmt e -> Expr.exists ep e
  | Return e -> Expr.exists ep e
  | If (c, thn, els) -> Expr.exists ep c || exists ep sp thn || exists ep sp els
  | For (_, init, bound, body) ->
    Expr.exists ep init || Expr.exists ep bound || exists ep sp body
  | While (c, body) -> Expr.exists ep c || exists ep sp body
  | DoWhile (body, c) -> exists ep sp body || Expr.exists ep c
  | Switch (e, cases, dflt) ->
    Expr.exists ep e
    || List.exists (fun (_, b) -> exists ep sp b) cases
    ||
      (match dflt with
      | None -> false
      | Some b -> exists ep sp b)
  | Block body -> exists ep sp body
  | Fn_def d -> exists ep sp d.fd_body
  | Fn_apply (_, args) ->
    List.exists
      (fun pk ->
         match pk with
         | Expr.Pack e -> Expr.exists ep e)
      args
  | Break | Continue | Discard | Return_unit -> false
;;
