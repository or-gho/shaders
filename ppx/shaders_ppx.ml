(* ppx/shaders_ppx.ml — PPX entrypoint *)

open Ppxlib
open Shaders_ppx_parse
open Shaders_ppx_emit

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
