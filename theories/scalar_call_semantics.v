(** Synchronous call of an already linked scalar export. The boundary relates
    component integers to bit patterns; the callee is interpreted by WasmCert.
    Spec: design/mvp/CanonicalABI.md (flattening, canon lift, canon lower). *)
From Stdlib Require Import List NArith ZArith Lia Relations.Relation_Operators.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Import component_execution component_ast.
Import ListNotations.

Inductive represents_u32 : N -> value -> Prop :=
| represents_bits i :
    represents_u32 (Z.to_N (Wasm_int.Int32.unsigned i)) (VAL_num (VAL_int32 i)).

Lemma lower_rep n v : lower_u32 n = Some v -> represents_u32 n v.
Proof.
  unfold lower_u32. destruct (N.ltb n _) eqn:E; [|discriminate].
  intro H. inversion H; subst. apply N.ltb_lt in E.
  pose proof (Wasm_int.Int32.unsigned_repr (Z.of_N n)) as R.
  assert (W : Wasm_int.Int32.unsigned (Wasm_int.Int32.repr (Z.of_N n)) = Z.of_N n).
  { apply R. change (0 <= Z.of_N n <= 4294967295)%Z. lia. }
  pose proof (represents_bits (Wasm_int.Int32.repr (Z.of_N n))) as Hrep.
  now rewrite W, N2Z.id in Hrep.
Qed.

Lemma lift_rep v n : lift_u32 v = Some n -> represents_u32 n v.
Proof.
  destruct v as [i| |]; try discriminate; destruct i; try discriminate.
  intro H. inversion H; constructor.
Qed.

Lemma traverse_relation {A B} (p : A -> option B) (R : A -> B -> Prop)
    (sound : forall a b, p a = Some b -> R a b) xs ys :
  traverse p xs = Some ys -> Forall2 R xs ys.
Proof.
  revert ys. induction xs as [|x xs IH]; intros ys H; simpl in H.
  - inversion H; constructor.
  - destruct (p x) eqn:E; [|discriminate].
    destruct (traverse p xs); [|discriminate]. inversion H; subst.
    constructor; [eapply sound; exact E|apply IH; reflexivity].
Qed.

Definition scalar_call s f args results : Prop :=
  List.length args = List.length (cf_params (scalar_signature f)) /\
  exists vs outs final_store final_frame,
    Forall2 represents_u32 args vs /\
    reduce_trans (tt,s,empty_frame,(v_to_e_list vs ++ [AI_invoke (scalar_address f)]))
                 (tt,final_store,final_frame,v_to_e_list outs) /\
    List.length outs = List.length (cf_results (scalar_signature f)) /\
    Forall2 (fun v n => represents_u32 n v) outs results.

Lemma values_reachable fuel hs cfg d s f es outs :
  ctx_to_cfg cfg = Some (s,(f,es)) ->
  run_multi_step_ctx no_host_call_correct fuel hs cfg d = inr outs ->
  exists s' f', reduce_trans (hs,s,f,es) (tt,s',f',v_to_e_list outs).
Proof.
  revert hs cfg d s f es. induction fuel as [|fuel IH]; intros hs cfg d s f es C H;
    cbn [run_multi_step_ctx] in H; [discriminate|].
  destruct (run_one_step no_host_call_correct hs cfg d)
    as [h next depth step valid|st fr vs terminal| | |]; try discriminate.
  - unfold reduce_ctx in step. rewrite C in step.
    destruct (ctx_to_cfg next) as [[s1 [f1 es1]]|] eqn:E; [|contradiction].
    destruct (IH h next depth s1 f1 es1 E H) as [s' [f' steps]].
    exists s',f'. eapply rt_trans with (y := (h,s1,f1,es1)); [apply rt_step; exact step|exact steps].
  - inversion H; subst. rewrite C in terminal. inversion terminal; subst.
    exists st,fr. destruct hs. apply rt_refl.
Qed.

Theorem invoke_scalar_sound fuel s f args results :
  invoke_scalar fuel s f args = Some results -> scalar_call s f args results.
Proof.
  unfold invoke_scalar, scalar_call.
  destruct (Nat.eqb _ _) eqn:A; [|discriminate].
  destruct (traverse lower_u32 args) as [vs|] eqn:L; cbn [obind]; [|discriminate].
  unfold run_multi_step_raw. destruct (interp_cfg_of_wasm _) as [cfg [C V]].
  destruct (run_multi_step_ctx _ _ _ _ _) as [|outs] eqn:X; [discriminate|].
  destruct (Nat.eqb (List.length outs) (List.length (cf_results (scalar_signature f)))) eqn:B;
    [|discriminate]. intro H.
  destruct (values_reachable _ _ _ _ _ _ _ _ C X) as [st [fr steps]].
  split; [now apply Nat.eqb_eq|]. exists vs,outs,st,fr.
  split; [exact (traverse_relation _ _ lower_rep _ _ L)|].
  split; [exact steps|]. split; [now apply Nat.eqb_eq|].
  exact (traverse_relation _ _ lift_rep _ _ H).
Qed.

(** Follow a successful public call through its actual instance and export.
    The instantiation premise still uses the executable linker. *)
Corollary component_export_call_sound fuel c name args results :
  run_component_export fuel c name args = Some results ->
  exists s exports f, instantiate_component fuel c = Some (s,exports) /\
    named name exports = Some f /\ scalar_call s f args results.
Proof.
  unfold run_component_export. destruct (instantiate_component fuel c)
    as [[s exports]|] eqn:E; cbn [obind]; [|discriminate].
  destruct (named name exports) as [f|] eqn:F; cbn [obind]; [|discriminate].
  intros H. exists s,exports,f. split; [reflexivity|].
  split; [exact F|now apply invoke_scalar_sound in H].
Qed.
