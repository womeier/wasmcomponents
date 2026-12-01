(** Core execution for canonical lifts with an indirect result. The pointer
    returned by the core function must be interpreted in its FINAL store. *)
From Stdlib Require Import List NArith Relations.Relation_Operators.
From Wasm Require Import interpreter_ctx.
From Wasm Require Import instantiation_func.
From wasmcomponents Require Import stateful_host.
From wasmcomponents Require Import return_step.

Fixpoint run_stateful_ctx fuel hs cfg depth :
    option (store_record * frame * list value) :=
  match fuel with
  | O => None
  | S n =>
      match run_one_step stateful_no_call_correct hs cfg depth with
      | RSC_normal hs' cfg' d' _ _ => run_stateful_ctx n hs' cfg' d'
      | RSC_value s f vs _ => Some (s,f,vs)
      | _ => None
      end
  end.

Definition run_stateful fuel s f es :=
  run_stateful_ctx fuel tt (proj1_sig (interp_cfg_of_wasm (s,(f,es)))) 0%N.

Fixpoint checked_run fuel hs cfg depth : option (store_record * frame * list value) :=
  match fuel with
  | O => None
  | S n => match checked_core_step hs cfg depth with
    | RSC_normal hs' cfg' d' _ _ =>
      match run_step_cfg_ctx_reform cfg' with
      | Some next => checked_run n hs' next d'
      | None => None end
    | RSC_value s f vs _ => Some (s,f,vs)
    | _ => None end
  end.

Lemma checked_run_sound fuel hs cfg d s f es final_s final_f vs :
  ctx_to_cfg cfg = Some (s,(f,es)) ->
  checked_run fuel hs cfg d = Some (final_s,final_f,vs) ->
  reduce_trans (hs,s,f,es) (tt,final_s,final_f,v_to_e_list vs).
Proof.
  revert hs cfg d s f es. induction fuel as [|fuel IH];
    intros hs cfg d s f es Hcfg Hrun; cbn [checked_run] in Hrun;
    [discriminate|].
  destruct (checked_core_step hs cfg d)
    as [hs' [[[s' ccs] sc] oe] d' Hstep Hv|s' f' vs' Hval| | |]; try discriminate.
  - assert (Hvalid : is_true (valid_ccs ccs)) by (destruct ccs; [contradiction|reflexivity]).
    destruct (run_step_reform_valid s' sc oe Hvalid) as [next [Hr [Heq _]]].
    rewrite Hr in Hrun. unfold reduce_ctx in Hstep. rewrite Hcfg, Heq in Hstep.
    destruct (ctx_to_cfg next) as [[s1 [f1 es1]]|] eqn:E; [|contradiction].
    eapply rt_trans with (y := (hs',s1,f1,es1)).
    + apply rt_step. exact Hstep.
    + exact (IH hs' next d' s1 f1 es1 E Hrun).
  - inversion Hrun; subst. rewrite Hcfg in Hval. inversion Hval; subst.
    destruct hs. apply rt_refl.
Qed.

(** Compute reformation without evaluating the opaque success certificate
    inside [run_one_step]. Retain the final store and frame on value steps. *)
Fixpoint eval_stateful_ctx fuel hs cfg depth : option (store_record * frame * list value) :=
  match fuel with
  | O => None
  | S n => match run_one_step_ctx stateful_no_call_correct hs cfg depth with
    | RSC_normal hs' cfg' d' _ _ =>
      match run_step_cfg_ctx_reform cfg' with
      | Some next => eval_stateful_ctx n hs' next d'
      | None => None end
    | RSC_value s f vs _ => Some (s,f,vs)
    | _ => None end
  end.

Lemma eval_stateful_ctx_eq fuel hs cfg d :
  eval_stateful_ctx fuel hs cfg d = run_stateful_ctx fuel hs cfg d.
Proof.
  revert hs cfg d. induction fuel; intros; [reflexivity|].
  cbn [eval_stateful_ctx run_stateful_ctx]. unfold run_one_step.
  destruct (run_one_step_ctx stateful_no_call_correct hs cfg d)
    as [hs' [[[s ccs] sc] oe] d' Hstep Hv| | | |]; try reflexivity.
  match goal with |- context [run_step_reform_valid s sc oe ?H] =>
    destruct (run_step_reform_valid s sc oe H) as [next [Heq [Hequiv Hvalid]]] end.
  rewrite Heq. apply IHfuel.
Qed.

Lemma run_stateful_ctx_sound fuel hs cfg d s f es final_s final_f vs :
  ctx_to_cfg cfg = Some (s,(f,es)) ->
  run_stateful_ctx fuel hs cfg d = Some (final_s,final_f,vs) ->
  reduce_trans (hs,s,f,es) (tt,final_s,final_f,v_to_e_list vs).
Proof.
  revert hs cfg d s f es. induction fuel as [|fuel IH];
    intros hs cfg d s f es Hcfg Hrun; cbn [run_stateful_ctx] in Hrun;
    [discriminate|].
  destruct (run_one_step stateful_no_call_correct hs cfg d)
    as [hs' cfg' d' Hstep Hv|s' f' vs' Hval| | |]; try discriminate.
  - unfold reduce_ctx in Hstep. rewrite Hcfg in Hstep.
    destruct (ctx_to_cfg cfg') as [[s' [f' es']]|] eqn:Heq; [|contradiction].
    eapply rt_trans with (y := (hs',s',f',es')).
    + apply rt_step. exact Hstep.
    + eapply IH; eauto.
  - inversion Hrun; subst. rewrite Hcfg in Hval. inversion Hval; subst.
    destruct hs. apply rt_refl.
Qed.

Theorem run_stateful_sound fuel s f es final_s final_f vs :
  run_stateful fuel s f es = Some (final_s,final_f,vs) ->
  reduce_trans (tt,s,f,es) (tt,final_s,final_f,v_to_e_list vs).
Proof.
  intro Hrun. eapply run_stateful_ctx_sound; [|exact Hrun].
  exact (proj1 (proj2_sig (interp_cfg_of_wasm (s,(f,es))))).
Qed.

(** Active element and data segments produce initialization instructions.
    The initialized store, rather than just the allocated store, is used for
    subsequent indirect calls. *)
Definition instantiate_stateful fuel s m imports : option (store_record * frame) :=
  match fst (interp_instantiate tt s m imports) with
  | Some (_,allocated,f,init) =>
      match eval_stateful_ctx fuel tt (proj1_sig
        (interp_cfg_of_wasm (allocated,(f,List.map AI_basic init)))) 0%N with
      | Some (initialized,final_f,nil) => Some (initialized,final_f)
      | _ => None
      end
  | None => None
  end.

Lemma instantiate_stateful_initializes fuel s m imports s' f' :
  instantiate_stateful fuel s m imports = Some (s',f') ->
  exists allocated f init,
    fst (interp_instantiate (ho:=stateful_host) tt s m imports) = Some (tt,allocated,f,init) /\
    reduce_trans (tt,allocated,f,List.map AI_basic init) (tt,s',f',nil).
Proof.
  unfold instantiate_stateful.
  destruct (fst (interp_instantiate (ho:=stateful_host) tt s m imports))
    as [[[[[] allocated] f] init]|]; [|discriminate].
  rewrite eval_stateful_ctx_eq. fold (run_stateful fuel allocated f (List.map AI_basic init)).
  destruct (run_stateful fuel allocated f (List.map AI_basic init))
    as [[[initialized final_f] [|v vs]]|] eqn:Hrun; try discriminate.
  intro H. inversion H; subst. exists allocated,f,init. split; [reflexivity|].
  exact (run_stateful_sound _ _ _ _ _ _ _ Hrun).
Qed.
