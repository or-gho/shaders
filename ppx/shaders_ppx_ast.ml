(* ppx/shaders_ppx_ast.ml *)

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
let is_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'
let is_alnum c = is_letter c || is_digit c

(* ------------------------------------------------------------------ *)
(* Reserved names — mirror of Shader.check_name in lib/utils/shader.ml *)
(* ------------------------------------------------------------------ *)
(* The PPX is a standalone ppxlib library and cannot depend on
   shaders_utils, so the keyword tables are duplicated here.  Keep them
   in sync with [glsl_keywords]/[wgsl_keywords] in shader.ml: the PPX
   must reject reserved names at expansion time (with payload locations)
   instead of letting them detonate as runtime [Invalid_argument] in the
   façade. *)

let glsl_keywords =
  [ "attribute"
  ; "const"
  ; "uniform"
  ; "varying"
  ; "buffer"
  ; "shared"
  ; "coherent"
  ; "volatile"
  ; "restrict"
  ; "readonly"
  ; "writeonly"
  ; "atomic_uint"
  ; "layout"
  ; "centroid"
  ; "flat"
  ; "smooth"
  ; "noperspective"
  ; "patch"
  ; "sample"
  ; "break"
  ; "continue"
  ; "do"
  ; "for"
  ; "while"
  ; "switch"
  ; "case"
  ; "default"
  ; "if"
  ; "else"
  ; "subroutine"
  ; "in"
  ; "out"
  ; "inout"
  ; "float"
  ; "double"
  ; "int"
  ; "void"
  ; "bool"
  ; "true"
  ; "false"
  ; "invariant"
  ; "precise"
  ; "discard"
  ; "return"
  ; "mat2"
  ; "mat3"
  ; "mat4"
  ; "vec2"
  ; "vec3"
  ; "vec4"
  ; "ivec2"
  ; "ivec3"
  ; "ivec4"
  ; "bvec2"
  ; "bvec3"
  ; "bvec4"
  ; "uint"
  ; "uvec2"
  ; "uvec3"
  ; "uvec4"
  ; "sampler2D"
  ; "samplerCube"
  ]
;;

let wgsl_keywords =
  [ "alias"
  ; "and"
  ; "array"
  ; "asm"
  ; "atomic"
  ; "bitcast"
  ; "const_assert"
  ; "continuing"
  ; "diagnostic"
  ; "enable"
  ; "enum"
  ; "export"
  ; "extends"
  ; "extern"
  ; "fn"
  ; "function"
  ; "impl"
  ; "import"
  ; "let"
  ; "let_assert"
  ; "loop"
  ; "module"
  ; "null"
  ; "override"
  ; "package"
  ; "premerge"
  ; "ptr"
  ; "read"
  ; "read_write"
  ; "readable"
  ; "requires"
  ; "resource"
  ; "restrict"
  ; "self"
  ; "static"
  ; "storage"
  ; "struct"
  ; "target"
  ; "type"
  ; "using"
  ; "var"
  ; "vertex"
  ; "fragment"
  ; "while"
  ; "workgroup"
  ; "write"
  ; "writeable"
  ; "sampler"
  ; "texture"
  ; "uniform"
  ; "regardless"
  ; "phoney"
  ; "abstract"
  ; "active"
  ; "address"
  ; "builtin"
  ; "compute"
  ; "ray_query"
  ]
;;

(* Names the compiler generates for its own bindings: [_lN] local
   variables, [_pN] helper parameters, [_fN] canonical for-loop
   variables, and [_fn_<name>] helper functions — same rule as
   [Shader.is_generated_prefix]. *)
let is_generated_prefix name =
  String.length name >= 2
  && (String.sub name 0 2 = "_l"
      || String.sub name 0 2 = "_p"
      || String.sub name 0 2 = "_f")
  &&
  let rec digits i =
    i = String.length name || (name.[i] >= '0' && name.[i] <= '9' && digits (i + 1))
  in
  digits 2 || String.starts_with ~prefix:"_fn_" name
;;

let is_reserved_name name =
  String.starts_with ~prefix:"gl_" name
  || String.starts_with ~prefix:"__" name
  || List.mem name glsl_keywords
  || List.mem name wgsl_keywords
  || is_generated_prefix name
;;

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
