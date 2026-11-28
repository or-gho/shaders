
open Types
open Expr

(* A mutable variable reference: the type is fixed at declaration time. *)
type 'a ref_ = 'a Types.t * string

(* Statements carry a stage phantom parameter. *)
type 'stage stmt =
  (* imperative *)
  | Assign   : 'a ref_ * 'a Expr.t -> 'stage stmt
  | Let      : 'a Types.t * string * 'a Expr.t -> 'stage stmt
  | Decl_var : 'a Types.t * string * 'a Expr.t -> 'stage stmt
  | Expr_stmt: _ Expr.t -> 'stage stmt
  | If       : bool_s Expr.t * 'stage stmt list * 'stage stmt list -> 'stage stmt
  | For      : 'a ref_ * 'a Expr.t * 'a Expr.t * 'stage stmt list -> 'stage stmt
  | While    : bool_s Expr.t * 'stage stmt list -> 'stage stmt
  | DoWhile  : 'stage stmt list * bool_s Expr.t -> 'stage stmt
  | Switch   : int_s Expr.t * (int * 'stage stmt list) list * 'stage stmt list option -> 'stage stmt
  | Break    : 'stage stmt
  | Continue : 'stage stmt
  | Discard  : 'stage stmt
  | Block    : 'stage stmt list -> 'stage stmt
  (* terminal *)
  | Return   : 'a Expr.t -> 'stage stmt
