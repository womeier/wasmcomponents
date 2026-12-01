From mathcomp Require Import ssreflect ssrfun eqtype.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Export component_execution component_memory.
#[export] Existing Instance component_memory.
#[export] Instance stateful_host : host.
Proof.
  refine {| host_state := unit; host_application _ _ _ _ _ _ _ := False |};
    intros; contradiction.
Defined.
Definition stateful_no_call (_ : host_state) (_ : store_record)
    (_ : function_type) (f : host_function) (_ : list value) :
    host_state * option (store_record * result) := match f with end.
Lemma stateful_no_call_correct :
  forall hs s ft hf vs hs' res, stateful_no_call hs s ft hf vs = (hs',res) ->
    host_application hs s ft hf vs hs' res.
Proof. intros hs s ft hf; destruct hf. Qed.
Definition empty_stateful_store : store_record :=
  {| s_funcs := nil; s_mems := nil; s_tables := nil; s_globals := nil;
     s_elems := nil; s_datas := nil |}.
