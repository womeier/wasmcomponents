(** WasmCert's [run_ctx_return] uses last_ind to construct its *data*.
    Keep right induction in Prop instead, and pop the leading frame directly. *)
From mathcomp Require Import ssreflect ssrfun ssrnat ssrbool eqtype seq.
From Wasm Require Import interpreter_ctx.
From Stdlib Require Import NArith.
From wasmcomponents Require Import stateful_host.
Set Implicit Arguments.

Lemma return_reduce hs s lvs lk lf les lcs parent rest vs es :
  is_true (ssrnat.leq lk (length vs)) ->
  reduce_ctx hs hs
    (s, ((Build_frame_ctx lvs lk lf les,lcs)::parent::rest)%list,
     (vs,es), Some (AI_basic BI_return))
    (s, (parent::rest)%list, (take lk vs ++ lvs,les), None).
Proof.
  move=> Hlen.
  have H : (parent :: rest)%list <> nil by discriminate.
  move: H. generalize (parent :: rest)%list => stack.
  destruct stack as [|prefix last] using last_ind; first by [].
  move=> _. unfold reduce_ctx => /=.
  rewrite rev_cons rev_rcons rcons_cons.
  destruct last as [[fvs0 fk0 ff0 fes0] lcs0].
  rewrite revK rev_rcons revK.
  apply (list_label_ctx_eval.(ctx_reduce)) => //=.
  apply (list_closure_ctx_eval.(ctx_reduce)) => //.
  unfold vs_to_es. rewrite rev_cat -v_to_e_cat -catA.
  eapply r_label with (lh := LH_base (rev lvs) les)
    (es := [:: AI_frame lk lf (foldl label_ctx_fill
      (v_to_e_list (rev vs) ++ AI_basic BI_return :: es) lcs)])
    (es' := v_to_e_list (rev (take lk vs))); try reflexivity.
  apply r_simple; eapply rs_return.
  - by apply v_to_e_const.
  - by rewrite v_to_e_length length_is_size size_rev size_takel.
  - apply lh_ctx_fill_aux with (acc := (LH_base (rev (drop lk vs)) es))
      (lcs := lcs) => /=.
    repeat rewrite catA => /=.
    rewrite v_to_e_cat rev_drop rev_take cat_take_drop.
    by repeat rewrite -catA.
Qed.

Definition checked_core_step hs (cfg : cfg_tuple_ctx) d :
    run_step_ctx_result hs cfg d.
Proof.
  destruct cfg as [[[s stack] [vs es]] focus].
  refine (match focus as o return
    run_step_ctx_result hs (s,stack,(vs,es),o) d with
    | Some (AI_basic BI_return) => _
    | _ => run_one_step_ctx stateful_no_call_correct hs _ d end).
  destruct stack as [|[[lvs lk lf les] lcs] [|parent rest]].
  1,2: exact (run_one_step_ctx stateful_no_call_correct hs _ d).
  destruct (ssrnat.leq lk (length vs)) eqn:Hlen.
  - apply (@RSC_normal _ _ _ hs _ d hs
      (s,parent::rest,(take lk vs ++ lvs,les),None) (N.sub d 1)).
    + apply return_reduce. exact Hlen.
    + discriminate.
  - exact (run_one_step_ctx stateful_no_call_correct hs _ d).
Defined.
