(* PPX driver executable used by the cram tests in ppx_errors.t. *)
let () = Ppxlib.Driver.run_as_ppx_rewriter ()
