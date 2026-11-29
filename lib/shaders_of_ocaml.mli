type float_s
type int_s
type uint_s
type bool_s
type vec2
type vec3
type vec4
type ivec2
type ivec3
type ivec4
type uvec2
type uvec3
type uvec4
type bvec2
type bvec3
type bvec4
type mat2
type mat3
type mat4
type sampler2d
type sampler3d
type sampler_cube
type sampler2d_shadow

(** {1 Core types} *)

(** Runtime descriptor of a shader type. *)
type 'a ty

(** An expression of shader type ['a]. *)
type 'a expr

(** A declared local variable of shader type ['a]. Reads and writes go
      through {!S.read} and {!S.assign}; the user never types its name. *)
type 'a var

(** Phantom for a fixed-size array of shader type ['a]. Arrays are only
    valid as function-local variables — not attributes, uniforms,
    varyings, outputs, or helper parameters/returns. *)
type 'a farray

(** A statement, indexed by the stage in which it is valid. *)
type 'stage stmt

(** A sequence of statements. *)
type 'stage block = 'stage stmt list

type backend =
  | GLSL
  | GLSL_ES
  | WGSL

(** Compiled sources and their typed host reflection. Attribute locations
    match the GLSL vertex layout; matrix attributes consume multiple
    consecutive locations. Uniforms are unique by name, and their [stages]
    are listed in vertex-then-fragment order. *)
type program =
  { vertex : string (** GLSL or WGSL source for the vertex stage. *)
  ; fragment : string (** GLSL or WGSL source for the fragment stage. *)
  ; attributes : attribute list (** Vertex attributes and assigned locations. *)
  ; uniforms : uniform list (** Declared uniforms and the stages using them. *)
  ; bindings : resource_binding list
    (** Per-uniform WGSL [@group]/[@binding] layout (see {!resource_binding}). *)
  }

and shader_type =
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

and attribute =
  { attribute_name : string
  ; attribute_type : shader_type
  ; location : int
  }

and shader_stage =
  | Vertex_stage
  | Fragment_stage

and uniform =
  { uniform_name : string
  ; uniform_type : shader_type
  ; stages : shader_stage list
  }

(** One uniform's resource binding, computed once by the compiler and
    shared by WGSL emission and host bind-group setup.  [resource_group]
    and [resource_binding] are the explicit [@group]/[@binding] layout
    used by WGSL; GLSL/GLSL ES assigns uniform locations dynamically at
    link time and ignores them.  For sampler uniforms
    [resource_binding] is the texture object's binding and
    [resource_sampler_binding] is [Some] of the paired sampler object's
    binding; for data uniforms [resource_binding] is the shared
    [Uniforms] buffer binding and [resource_sampler_binding] is [None]. *)
and resource_binding =
  { resource_name : string
  ; resource_type : shader_type
  ; resource_stage : shader_stage
  ; resource_group : int
  ; resource_binding : int
  ; resource_sampler_binding : int option
  }

type error =
  | Interface_mismatch of string
  (** The two stages disagree: a uniform has different types in each
        stage, or a varying has a different name in each stage. *)

val string_of_error : error -> string

type vertex_stage
type fragment_stage

(** A shader under construction. *)
type ('stage, 'inputs, 'varyings, 'outputs) builder

(** A finished shader. Only the body functions produce values of this type. *)
type ('stage, 'inputs, 'varyings, 'outputs) shader

(** A typed varying handle linking a vertex output to a fragment input.
    Created by {!Vertex.Build.varying}; consumed by
    {!Fragment.Build.varying}. Because the fragment receives the very
    same handle, the varying's name and type cannot drift between
    stages. *)
type 'a varying

(** {1 Type descriptors} *)

module Ty : sig
  val float : float_s ty
  val int : int_s ty
  val uint : uint_s ty
  val bool : bool_s ty
  val vec2 : vec2 ty
  val vec3 : vec3 ty
  val vec4 : vec4 ty
  val ivec2 : ivec2 ty
  val ivec3 : ivec3 ty
  val ivec4 : ivec4 ty
  val uvec2 : uvec2 ty
  val uvec3 : uvec3 ty
  val uvec4 : uvec4 ty
  val bvec2 : bvec2 ty
  val bvec3 : bvec3 ty
  val bvec4 : bvec4 ty
  val mat2 : mat2 ty
  val mat3 : mat3 ty
  val mat4 : mat4 ty
  val sampler2d : sampler2d ty
  val sampler3d : sampler3d ty
  val sampler_cube : sampler_cube ty
  val sampler2d_shadow : sampler2d_shadow ty

  (** [array n elem] is the type of a fixed-size array of [n] elements of
      type [elem]. [n] must be positive and [elem] must not itself be an
      array (nested arrays are not supported). Arrays are only valid as
      function-local variables. *)
  val array : int -> 'a ty -> 'a farray ty
end

(** {1 Expressions} *)

module E : sig
  (** {2 Constants} *)

  val float : float -> float_s expr
  val int : int -> int_s expr
  val uint : int -> uint_s expr
  val bool : bool -> bool_s expr
  val frag_coord : unit -> vec4 expr

  (** {2 Scalar arithmetic} *)

  val add_f : float_s expr -> float_s expr -> float_s expr
  val sub_f : float_s expr -> float_s expr -> float_s expr
  val mul_f : float_s expr -> float_s expr -> float_s expr
  val div_f : float_s expr -> float_s expr -> float_s expr
  val neg_f : float_s expr -> float_s expr
  val add_i : int_s expr -> int_s expr -> int_s expr
  val sub_i : int_s expr -> int_s expr -> int_s expr
  val mul_i : int_s expr -> int_s expr -> int_s expr
  val div_i : int_s expr -> int_s expr -> int_s expr
  val neg_i : int_s expr -> int_s expr

  (** {2 Comparison and logic} *)

  val lt_f : float_s expr -> float_s expr -> bool_s expr
  val le_f : float_s expr -> float_s expr -> bool_s expr
  val gt_f : float_s expr -> float_s expr -> bool_s expr
  val ge_f : float_s expr -> float_s expr -> bool_s expr
  val eq_f : float_s expr -> float_s expr -> bool_s expr
  val ne_f : float_s expr -> float_s expr -> bool_s expr
  val lt_i : int_s expr -> int_s expr -> bool_s expr
  val le_i : int_s expr -> int_s expr -> bool_s expr
  val gt_i : int_s expr -> int_s expr -> bool_s expr
  val ge_i : int_s expr -> int_s expr -> bool_s expr
  val eq_i : int_s expr -> int_s expr -> bool_s expr
  val ne_i : int_s expr -> int_s expr -> bool_s expr
  val and_ : bool_s expr -> bool_s expr -> bool_s expr
  val or_ : bool_s expr -> bool_s expr -> bool_s expr
  val not_ : bool_s expr -> bool_s expr

  (** {2 Vector construction} *)

  val vec2 : float_s expr -> float_s expr -> vec2 expr
  val vec3 : float_s expr -> float_s expr -> float_s expr -> vec3 expr
  val vec4 : float_s expr -> float_s expr -> float_s expr -> float_s expr -> vec4 expr
  val vec2_splat : float_s expr -> vec2 expr
  val vec3_splat : float_s expr -> vec3 expr
  val vec4_splat : float_s expr -> vec4 expr
  val vec3_of_v2 : vec2 expr -> float_s expr -> vec3 expr
  val vec4_of_v2 : vec2 expr -> float_s expr -> float_s expr -> vec4 expr
  val vec4_of_vec3 : vec3 expr -> float_s expr -> vec4 expr

  (** {2 Vector arithmetic} *)

  val add_v2 : vec2 expr -> vec2 expr -> vec2 expr
  val sub_v2 : vec2 expr -> vec2 expr -> vec2 expr
  val mul_v2 : vec2 expr -> vec2 expr -> vec2 expr
  val div_v2 : vec2 expr -> vec2 expr -> vec2 expr
  val divs_v2 : vec2 expr -> float_s expr -> vec2 expr
  val sdiv_v2 : float_s expr -> vec2 expr -> vec2 expr
  val scale_v2 : float_s expr -> vec2 expr -> vec2 expr
  val neg_v2 : vec2 expr -> vec2 expr
  val add_v3 : vec3 expr -> vec3 expr -> vec3 expr
  val sub_v3 : vec3 expr -> vec3 expr -> vec3 expr
  val mul_v3 : vec3 expr -> vec3 expr -> vec3 expr
  val div_v3 : vec3 expr -> vec3 expr -> vec3 expr
  val divs_v3 : vec3 expr -> float_s expr -> vec3 expr
  val sdiv_v3 : float_s expr -> vec3 expr -> vec3 expr
  val scale_v3 : float_s expr -> vec3 expr -> vec3 expr
  val neg_v3 : vec3 expr -> vec3 expr
  val add_v4 : vec4 expr -> vec4 expr -> vec4 expr
  val sub_v4 : vec4 expr -> vec4 expr -> vec4 expr
  val mul_v4 : vec4 expr -> vec4 expr -> vec4 expr
  val div_v4 : vec4 expr -> vec4 expr -> vec4 expr
  val divs_v4 : vec4 expr -> float_s expr -> vec4 expr
  val sdiv_v4 : float_s expr -> vec4 expr -> vec4 expr
  val scale_v4 : float_s expr -> vec4 expr -> vec4 expr
  val neg_v4 : vec4 expr -> vec4 expr

  (** {2 Swizzles} *)

  val v2x : vec2 expr -> float_s expr
  val v2y : vec2 expr -> float_s expr
  val v3x : vec3 expr -> float_s expr
  val v3y : vec3 expr -> float_s expr
  val v3z : vec3 expr -> float_s expr
  val v3xy : vec3 expr -> vec2 expr
  val v4x : vec4 expr -> float_s expr
  val v4y : vec4 expr -> float_s expr
  val v4z : vec4 expr -> float_s expr
  val v4w : vec4 expr -> float_s expr
  val v4xy : vec4 expr -> vec2 expr
  val v4xyz : vec4 expr -> vec3 expr

  (** {2 Geometry and matrices} *)

  val dot3 : vec3 expr -> vec3 expr -> float_s expr
  val cross3 : vec3 expr -> vec3 expr -> vec3 expr
  val length3 : vec3 expr -> float_s expr
  val normalize3 : vec3 expr -> vec3 expr
  val distance3 : vec3 expr -> vec3 expr -> float_s expr
  val reflect3 : vec3 expr -> vec3 expr -> vec3 expr
  val dpdx_f : float_s expr -> float_s expr
  val dpdy_f : float_s expr -> float_s expr
  val fwidth_f : float_s expr -> float_s expr
  val mat4_mul_vec4 : mat4 expr -> vec4 expr -> vec4 expr

  (** {2 Math} *)

  val abs_f : float_s expr -> float_s expr
  val floor_f : float_s expr -> float_s expr
  val fract_f : float_s expr -> float_s expr
  val sqrt : float_s expr -> float_s expr
  val pow : float_s expr -> float_s expr -> float_s expr
  val sin : float_s expr -> float_s expr
  val cos : float_s expr -> float_s expr
  val min_f : float_s expr -> float_s expr -> float_s expr
  val max_f : float_s expr -> float_s expr -> float_s expr
  val clamp_f : float_s expr -> float_s expr -> float_s expr -> float_s expr
  val mix_f : float_s expr -> float_s expr -> float_s expr -> float_s expr
  val step_f : float_s expr -> float_s expr -> float_s expr
  val smoothstep_f : float_s expr -> float_s expr -> float_s expr -> float_s expr

  (** {2 Conversions} *)

  val float_of_int : int_s expr -> float_s expr
  val int_of_float : float_s expr -> int_s expr

  (** {2 Texture sampling} *)

  val texture2d : sampler2d expr -> vec2 expr -> vec4 expr
  val texture2d_lod : sampler2d expr -> vec2 expr -> float_s expr -> vec4 expr
  val texture_cube : sampler_cube expr -> vec3 expr -> vec4 expr

  (** {2 Fixed-size arrays}

      [array (Ty.array n elem) es] builds an array literal; the number of
      elements must equal [n]. [index a i] reads element [i] of array
      [a]. *)

  val array : 'a farray ty -> 'a expr list -> 'a farray expr
  val index : 'a farray expr -> int_s expr -> 'a expr

  (** {2 Scoped math operators}

      Open a submodule locally for GLSL-like math: [E.V3.( ... )].
      Operators are per-domain — {!F} for float scalars, {!V2} / {!V3}
      / {!V4} for vectors; the same surface also exists as named
      functions on {!E} (e.g. {!add_v3}, {!scale_v3}) for callers that
      prefer them. Scalar-vector ops take the vector on the left
      ([v *. s], [v /. s]); scalar-left multiply is identical by
      commutativity, and scalar-left division remains {!sdiv_v*}. *)

  module F : sig
    (** Float scalar arithmetic and math. *)
    val ( + ) : float_s expr -> float_s expr -> float_s expr

    val ( - ) : float_s expr -> float_s expr -> float_s expr
    val ( * ) : float_s expr -> float_s expr -> float_s expr
    val ( / ) : float_s expr -> float_s expr -> float_s expr
    val ( ~- ) : float_s expr -> float_s expr
    val min : float_s expr -> float_s expr -> float_s expr
    val max : float_s expr -> float_s expr -> float_s expr
    val clamp : float_s expr -> float_s expr -> float_s expr -> float_s expr
    val mix : float_s expr -> float_s expr -> float_s expr -> float_s expr
    val abs : float_s expr -> float_s expr
    val floor : float_s expr -> float_s expr
    val fract : float_s expr -> float_s expr
    val smoothstep : float_s expr -> float_s expr -> float_s expr -> float_s expr
  end

  module V2 : sig
    (** vec2 component-wise arithmetic. [*.]/[/.] scale by a scalar. *)
    val ( + ) : vec2 expr -> vec2 expr -> vec2 expr

    val ( - ) : vec2 expr -> vec2 expr -> vec2 expr
    val ( * ) : vec2 expr -> vec2 expr -> vec2 expr
    val ( / ) : vec2 expr -> vec2 expr -> vec2 expr
    val ( ~- ) : vec2 expr -> vec2 expr
    val ( *. ) : vec2 expr -> float_s expr -> vec2 expr
    val ( /. ) : vec2 expr -> float_s expr -> vec2 expr
    val dot : vec2 expr -> vec2 expr -> float_s expr
    val normalize : vec2 expr -> vec2 expr
    val length : vec2 expr -> float_s expr
    val splat : float_s expr -> vec2 expr
    val min : vec2 expr -> vec2 expr -> vec2 expr
    val max : vec2 expr -> vec2 expr -> vec2 expr
    val clamp : vec2 expr -> vec2 expr -> vec2 expr -> vec2 expr
    val mix : vec2 expr -> vec2 expr -> float_s expr -> vec2 expr
  end

  module V3 : sig
    (** vec3 component-wise arithmetic. [*.]/[/.] scale by a scalar. *)
    val ( + ) : vec3 expr -> vec3 expr -> vec3 expr

    val ( - ) : vec3 expr -> vec3 expr -> vec3 expr
    val ( * ) : vec3 expr -> vec3 expr -> vec3 expr
    val ( / ) : vec3 expr -> vec3 expr -> vec3 expr
    val ( ~- ) : vec3 expr -> vec3 expr
    val ( *. ) : vec3 expr -> float_s expr -> vec3 expr
    val ( /. ) : vec3 expr -> float_s expr -> vec3 expr
    val dot : vec3 expr -> vec3 expr -> float_s expr
    val cross : vec3 expr -> vec3 expr -> vec3 expr
    val normalize : vec3 expr -> vec3 expr
    val length : vec3 expr -> float_s expr
    val splat : float_s expr -> vec3 expr
    val min : vec3 expr -> vec3 expr -> vec3 expr
    val max : vec3 expr -> vec3 expr -> vec3 expr
    val clamp : vec3 expr -> vec3 expr -> vec3 expr -> vec3 expr
    val mix : vec3 expr -> vec3 expr -> float_s expr -> vec3 expr
  end

  module V4 : sig
    (** vec4 component-wise arithmetic. [*.]/[/.] scale by a scalar. *)
    val ( + ) : vec4 expr -> vec4 expr -> vec4 expr

    val ( - ) : vec4 expr -> vec4 expr -> vec4 expr
    val ( * ) : vec4 expr -> vec4 expr -> vec4 expr
    val ( / ) : vec4 expr -> vec4 expr -> vec4 expr
    val ( ~- ) : vec4 expr -> vec4 expr
    val ( *. ) : vec4 expr -> float_s expr -> vec4 expr
    val ( /. ) : vec4 expr -> float_s expr -> vec4 expr
    val dot : vec4 expr -> vec4 expr -> float_s expr
    val normalize : vec4 expr -> vec4 expr
    val length : vec4 expr -> float_s expr
    val splat : float_s expr -> vec4 expr
    val min : vec4 expr -> vec4 expr -> vec4 expr
    val max : vec4 expr -> vec4 expr -> vec4 expr
    val clamp : vec4 expr -> vec4 expr -> vec4 expr -> vec4 expr
    val mix : vec4 expr -> vec4 expr -> float_s expr -> vec4 expr
  end
end

(** {1 Statements}

      Blocks are ordinary lists, so statements compose freely. *)

module S : sig
  (** [let_ init k] declares an immutable local initialised to [init];
        the type is inferred from [init]. [k] receives the bound
        expression directly — no {!read} needed.

        {i Invariant} Array-typed [init] must be built with {!E.array};
        whole-array copies are not expressible in GLSL/WGSL and raise
        [Invalid_argument]. Local names are minted as provisional [_lN]
        from a monotonic counter — never reused, even across prebuilt
        blocks or concurrent builds — and are renumbered sequentially
        per shader at emission, so generated sources are deterministic.
        Users cannot choose them. *)
  val let_ : 'a expr -> ('a expr -> 'stage block) -> 'stage block

  (** [var init k] declares a mutable local initialised to [init];
        the type is inferred from [init]. [k] receives the variable
        handle for {!read}/{!assign} (or {!for_}).

        {i Invariant} Same array-initializer rule as {!let_}. *)
  val var : 'a expr -> ('a var -> 'stage block) -> 'stage block

  val read : 'a var -> 'a expr

  (** [assign v e] writes [e] to mutable variable [v].

        {i Precondition} [v] must not be array-typed — GLSL/WGSL have no
        whole-array assignment; use {!assign_index} per element.
        Violations raise [Invalid_argument]. *)
  val assign : 'a var -> 'a expr -> 'stage stmt

  (** [assign_index a i e] writes [e] to element [i] of the mutable array
        variable [a]. *)
  val assign_index : 'a farray var -> int_s expr -> 'a expr -> 'stage stmt

  val if_ : bool_s expr -> then_:'stage block -> else_:'stage block -> 'stage stmt
  val while_ : bool_s expr -> 'stage block -> 'stage stmt

  (** [for_ i start stop body] runs [body] while [i < stop], incrementing [i]
        by one. [stop] is exclusive. *)
  val for_ : int_s var -> int_s expr -> int_s expr -> 'stage block -> 'stage stmt

  val break_ : 'stage stmt
  val continue_ : 'stage stmt
  val discard : fragment_stage stmt

  (** Evaluate an expression for its side effects. *)
  val eval : 'a expr -> 'stage stmt

  (** [return_ e] returns [e] from the enclosing function. Only valid
        inside a {!Fn} helper body or a PPX helper; meaningless in a
        stage [body]. *)
  val return_ : 'a expr -> 'stage stmt

  (** [return_unit] returns from a [void] helper. *)
  val return_unit : 'stage stmt

  (** {2 Syntax helpers}

      Optional operators for terser shader bodies. [let*]/[>>=] are
      {!let_}; [let+] is {!var}; [<--] is {!assign}; [!.] is {!read}.
      Binding operators work in [let* x = e in ...] position. *)

  module Syntax : sig
    val ( let* ) : 'a expr -> ('a expr -> 'stage block) -> 'stage block
    val ( let+ ) : 'a expr -> ('a var -> 'stage block) -> 'stage block
    val ( >>= ) : 'a expr -> ('a expr -> 'stage block) -> 'stage block
    val ( <-- ) : 'a var -> 'a expr -> 'stage stmt
    val ( !. ) : 'a var -> 'a expr
  end
end

(** {1 User-defined functions}

      Each [def*] declares a shader helper and passes the caller-side
      function that emits a call to it to its continuation [k]. The
      caller function is fully typed, so argument counts and types are
      checked by OCaml. Helper parameters and return values must be
      non-sampler, non-array types. A helper may read only its parameters,
      locals declared in its own body, and module-scope uniforms; it
      cannot capture outer locals or read stage attributes, varyings,
      outputs, or built-ins such as [frag_coord] and [gl_Position]. Pass
      stage values as helper parameters instead. Names beginning with
      [_fn_] are reserved for emitted helper functions.

      {[
        let vb = Vertex.create () in
        let vb, position = Vertex.attribute "position" Ty.vec3 vb in
        Vertex.body vb (fun glpos ->
          Fn.def1 "x_of" Ty.vec3 Ty.float E.v3x (fun x_of ->
            [ S.assign glpos
                (E.vec4_of_vec3 (E.vec3_splat (x_of position)) (E.float 1.0))
            ]))
      ]}

      The stage [main] body may read its stage declarations and its own
      local binders; helpers do not inherit that scope. *)

module Fn : sig
  (** [def0 name ret body k] defines a nullary helper returning [ret]
        whose body is the expression [body]. *)
  val def0
    :  string
    -> 'r ty
    -> 'r expr
    -> ((unit -> 'r expr) -> 'stage block)
    -> 'stage block

  (** Block-bodied variant: [body] returns the full statement list and
        must end with {!S.return_}. *)
  val def0_block
    :  string
    -> 'r ty
    -> (unit -> 'stage block)
    -> ((unit -> 'r expr) -> 'stage block)
    -> 'stage block

  (** Void helper: [body] returns statements (ending in {!S.return_unit}
        or falling off the end); the caller receives a statement
        emitter. *)
  val def0_void
    :  string
    -> (unit -> 'stage block)
    -> ((unit -> 'stage stmt) -> 'stage block)
    -> 'stage block

  val def1
    :  string
    -> 'a ty
    -> 'r ty
    -> ('a expr -> 'r expr)
    -> (('a expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def1_block
    :  string
    -> 'a ty
    -> 'r ty
    -> ('a expr -> 'stage block)
    -> (('a expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def1_void
    :  string
    -> 'a ty
    -> ('a expr -> 'stage block)
    -> (('a expr -> 'stage stmt) -> 'stage block)
    -> 'stage block

  val def2
    :  string
    -> 'a ty
    -> 'b ty
    -> 'r ty
    -> ('a expr -> 'b expr -> 'r expr)
    -> (('a expr -> 'b expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def2_block
    :  string
    -> 'a ty
    -> 'b ty
    -> 'r ty
    -> ('a expr -> 'b expr -> 'stage block)
    -> (('a expr -> 'b expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def2_void
    :  string
    -> 'a ty
    -> 'b ty
    -> ('a expr -> 'b expr -> 'stage block)
    -> (('a expr -> 'b expr -> 'stage stmt) -> 'stage block)
    -> 'stage block

  val def3
    :  string
    -> 'a ty
    -> 'b ty
    -> 'c ty
    -> 'r ty
    -> ('a expr -> 'b expr -> 'c expr -> 'r expr)
    -> (('a expr -> 'b expr -> 'c expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def3_block
    :  string
    -> 'a ty
    -> 'b ty
    -> 'c ty
    -> 'r ty
    -> ('a expr -> 'b expr -> 'c expr -> 'stage block)
    -> (('a expr -> 'b expr -> 'c expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def3_void
    :  string
    -> 'a ty
    -> 'b ty
    -> 'c ty
    -> ('a expr -> 'b expr -> 'c expr -> 'stage block)
    -> (('a expr -> 'b expr -> 'c expr -> 'stage stmt) -> 'stage block)
    -> 'stage block

  val def4
    :  string
    -> 'a ty
    -> 'b ty
    -> 'c ty
    -> 'd ty
    -> 'r ty
    -> ('a expr -> 'b expr -> 'c expr -> 'd expr -> 'r expr)
    -> (('a expr -> 'b expr -> 'c expr -> 'd expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def4_block
    :  string
    -> 'a ty
    -> 'b ty
    -> 'c ty
    -> 'd ty
    -> 'r ty
    -> ('a expr -> 'b expr -> 'c expr -> 'd expr -> 'stage block)
    -> (('a expr -> 'b expr -> 'c expr -> 'd expr -> 'r expr) -> 'stage block)
    -> 'stage block

  val def4_void
    :  string
    -> 'a ty
    -> 'b ty
    -> 'c ty
    -> 'd ty
    -> ('a expr -> 'b expr -> 'c expr -> 'd expr -> 'stage block)
    -> (('a expr -> 'b expr -> 'c expr -> 'd expr -> 'stage stmt) -> 'stage block)
    -> 'stage block
end

(** {1 PPX / Fn plumbing}

    Untyped helpers used by the PPX expander and {!Fn.def*}. Not part of
    the ergonomic surface; prefer the typed APIs above. *)

module Private : sig
  (** Existential wrapper for a shader type, used in heterogeneous
        parameter lists. *)
  type any_typ

  val any : 'a ty -> any_typ

  module E : sig
    type packed_expr

    (** {i Contract} [call]'s [ty] argument must be the same descriptor the
          matching {!S.fn_def} declares as its return type; a mismatch
          produces a wrongly-typed ['r expr] and fails later at compile
          time. Helper names must be unique and valid shader identifiers. *)
    val pack : 'a expr -> packed_expr

    val call : 'r ty -> string -> packed_expr list -> 'r expr

    (** [param ty name] reads a function parameter by name. [name] must be
          one of the canonical [_pN] names declared by {!S.fn_def}. *)
    val param : 'a ty -> string -> 'a expr
  end

  module S : sig
    (** [fn_def name params ret body] declares a top-level helper
          function. [params] pairs each parameter's type with its shader
          name; [ret] is [None] for [void].

          {i Contract} [name] must be a unique, valid shader identifier
          (not a GLSL/WGSL keyword, not [_gl_]/[__]/[_lN]/[_pN]/[_fN],
          or [_fn_] prefixed). Parameter names must likewise be valid and
          unique within the function; parameter and return types must not
          be arrays or samplers. A helper may read only its parameters,
          body-local binders, and module-scope uniforms. Definitions must
          appear at the top level of a shader body — nesting inside
          control flow is rejected at compile time. *)
    val fn_def
      :  string
      -> (any_typ * string) list
      -> any_typ option
      -> 'stage block
      -> 'stage stmt

    (** [mkvar ty name] builds a raw variable reference by shader name.
          Used by the PPX for canonical for-loop variables; [name] must be
          a generated [_lN]/[_fN]-style name that cannot collide with user
          declarations. *)
    val mkvar : 'a ty -> string -> 'a var

    (** [fcall name args] calls a [void] helper as a statement. *)
    val fcall : string -> E.packed_expr list -> 'stage stmt
  end
end

(** {1 Stages}

      Each builder function adds one declaration. Attributes and uniforms
      accumulate in ['inputs]; varyings in ['varyings]; fragment outputs in
      ['outputs].

      [body] is terminal. Vertex bodies receive the [gl_Position] output
      variable; fragment bodies receive the statements to emit. Vertex
      attributes and uniforms, and fragment uniforms and varyings, are
      expressions. Vertex varyings and fragment outputs are writable
      variables. *)

module Vertex : sig
  val create : unit -> (vertex_stage, unit, unit, unit) builder

  val attribute
    :  string
    -> 'a ty
    -> (vertex_stage, 'i, 'v, unit) builder
    -> (vertex_stage, 'a * 'i, 'v, unit) builder * 'a expr

  val uniform
    :  string
    -> 'a ty
    -> (vertex_stage, 'i, 'v, unit) builder
    -> (vertex_stage, 'i, 'v, unit) builder * 'a expr

  val varying
    :  string
    -> 'a ty
    -> (vertex_stage, 'i, 'v, unit) builder
    -> (vertex_stage, 'i, 'a * 'v, unit) builder * 'a var

  (** [body b main] finishes the shader. [main] receives the
        [gl_Position] output variable and returns the body statements. *)
  val body
    :  (vertex_stage, 'i, 'v, unit) builder
    -> (vec4 var -> vertex_stage block)
    -> (vertex_stage, 'i, 'v, unit) shader

  (** {2 Monadic builder}

      [Build] hides the manual [let b, x = ... b in] threading behind
      [let*] / [let+] / [return]. The computation produces an
      environment record of handles; [body] runs it, emits the
      declarations, and returns the environment alongside the shader so
      the fragment stage can consume the same varying handles.

      Shaders finished with [Build.body] carry no phantom interface
      indices, so they can only be paired with other [Build] shaders via
      {!Compile.pair} — the interface is still validated there. *)

  module Build : sig
    type 'a t

    (** Sequencing. Use [Vertex.Build.( let* x = ... in ... )] or
        [open Vertex.Build]. *)
    val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t

    (** Map: [let+ x = m in f x] is [( let+ ) m (fun x -> f x)]. *)
    val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t

    (** Produce the environment record consumed by {!body}. *)
    val return : 'a -> 'a t

    val attribute : string -> 'a ty -> 'a expr t
    val uniform : string -> 'a ty -> 'a expr t

    (** Declares a writable varying and returns its typed handle. The
        handle is shared with {!Fragment.Build.varying}. *)
    val varying : string -> 'a ty -> 'a varying t

    (** The writable handle for [S.assign] / [S.Syntax.( <-- )] inside
        the vertex body. *)
    val write_varying : 'a varying -> 'a var

    (** [v <-- e] assigns [e] to the varying [v] — shorthand for
        [S.assign] on [write_varying v]. *)
    val ( <-- ) : 'a varying -> 'a expr -> vertex_stage stmt

    (** [body prog main] runs [prog], emits its declarations, and
        finishes the shader. [main] receives the environment and the
        [gl_Position] output; returns [env * shader]. *)
    val body
      :  'a t
      -> ('a -> vec4 var -> vertex_stage block)
      -> 'a * (vertex_stage, unit, unit, unit) shader
  end
end

module Fragment : sig
  val create : unit -> (fragment_stage, unit, unit, unit) builder

  val uniform
    :  string
    -> 'a ty
    -> (fragment_stage, unit, 'v, 'o) builder
    -> (fragment_stage, unit, 'v, 'o) builder * 'a expr

  val varying
    :  string
    -> 'a ty
    -> (fragment_stage, unit, 'v, 'o) builder
    -> (fragment_stage, unit, 'a * 'v, 'o) builder * 'a expr

  val output
    :  string
    -> 'a ty
    -> (fragment_stage, unit, 'v, 'o) builder
    -> (fragment_stage, unit, 'v, 'a * 'o) builder * 'a var

  val body
    :  (fragment_stage, unit, 'v, 'o) builder
    -> fragment_stage block
    -> (fragment_stage, unit, 'v, 'o) shader

  (** {2 Monadic builder} — see {!Vertex.Build}.

      Varyings are declared by passing the handle produced by
      {!Vertex.Build.varying}, so name and type always match the vertex
      output. *)

  module Build : sig
    type 'a t

    val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t
    val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
    val return : 'a -> 'a t
    val uniform : string -> 'a ty -> 'a expr t

    (** Links a varying declared by {!Vertex.Build.varying} and returns
        it as a readable expression. *)
    val varying : 'a varying -> 'a expr t

    val output : string -> 'a ty -> 'a var t

    (** [body prog main] runs [prog], emits its declarations, and
        finishes the shader. [main] receives the environment; returns
        [env * shader]. *)
    val body
      :  'a t
      -> ('a -> fragment_stage block)
      -> 'a * (fragment_stage, unit, unit, unit) shader
  end
end

(** {1 Compilation} *)

module Compile : sig
  (** Generates a vertex and fragment program. The varying types are checked
        by the type system. Uniform types and varying names are checked at
        compile time, and mismatches are reported as {!Interface_mismatch}.
        The default backend is [GLSL].

        {i Invariant} Both shaders are validated at this boundary
        (declaration uniqueness/validity, stage structure, top-level
        helper placement, control-flow placement, call targets) —
        malformed IR is rejected with [Invalid_argument] rather than
        emitting broken shader source. [program.bindings] is the single
        source of truth for WGSL uniform layout: it is computed by the
        same [Transpile.Layout] pass that emits the [@group]/[@binding]
        headers, so reflection and emitted code cannot diverge. *)
  val pair
    :  ?backend:backend
    -> (vertex_stage, 'vi, 'v, unit) shader
    -> (fragment_stage, 'fi, 'v, 'o) shader
    -> (program, error) result
end
