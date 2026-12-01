(** Synchronous memory32 canon lift of result<u64,enum{out-of-memory,out-of-range}>.
    CanonicalABI.md: alignment/size of variants, load_variant and load_int.
    The discriminant occupies byte 0; the payload starts at aligned offset 8.
    Padding is unconstrained. WasmCert supplies memory reads and little-endian
    numeric interpretation. *)
From Stdlib Require Import List NArith ZArith.
From compcert Require Import Integers.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Import stateful_host stateful_execution.
From wasmcomponents.examples Require Import certirocq_provider.
Import ListNotations.

Inductive area_value : list byte -> abi_answer -> Prop :=
| area_ok (tag : byte) (rest : list byte) i :
    Byte.unsigned tag = 0%Z ->
    wasm_deserialise (skipn 8 (tag::rest)) T_i64 = VAL_int64 i ->
    area_value (tag::rest) (OkU64 (Z.to_N (Wasm_int.Int64.unsigned i)))
| area_error (tag : byte) (rest : list byte) (e : byte) answer :
    Byte.unsigned tag = 1%Z -> nth_error (tag::rest) 8 = Some e ->
    ((Byte.unsigned e = 0%Z /\ answer = OutOfMemory) \/
     (Byte.unsigned e = 1%Z /\ answer = OutOfRange)) ->
    area_value (tag::rest) answer.

Definition lifts_answer s mem ptr answer :=
  exists m bytes, lookup_N (s_mems s) mem = Some m /\ (ptr mod 8 = 0)%N /\
    read_bytes m ptr 16 = Some bytes /\ area_value bytes answer.

Lemma read_answer_spec s mem ptr ans :
  read_answer s mem ptr = Some ans <-> lifts_answer s mem ptr ans.
Proof.
  split.
  - unfold read_answer, lift_at. cbn [byte_alignment byte_size].
    destruct (lookup_N _ _) eqn:M; try discriminate.
    destruct (N.eqb _ _) eqn:A; try discriminate. apply N.eqb_eq in A.
    destruct (read_bytes _ _ _) as [[|tag rest]|] eqn:R; cbn [decode_area]; try discriminate.
    intro H. do 2 eexists. split; [exact M|]. split; [exact A|]. split; [exact R|].
    destruct (Byte.unsigned tag) as [|[p|p|]|p] eqn:T; try discriminate.
    + destruct (wasm_deserialise _ _) eqn:D; inversion H; subst. econstructor; eauto.
    + destruct (nth_error _ _) as [err|] eqn:E; try discriminate.
      unfold lift_error in H. destruct (Byte.unsigned err) as [|[p|p|]|p] eqn:B; inversion H; subst;
        eapply area_error; eauto.
  - intros (memory & bytes & M & A & R & V). unfold read_answer, lift_at.
    rewrite M. change ((if N.eqb (ptr mod 8) 0 then
      match read_bytes memory ptr 16 with Some bs => decode_area BAnswer bs | None => None end
      else None) = Some ans).
    rewrite A, N.eqb_refl, R.
    destruct V as [tag rest i T D|tag rest e a T E [[B ->]|[B ->]]];
      cbn [decode_area]; change (N.to_nat LayoutABI.result_payload) with 8%nat; rewrite T.
    + destruct (wasm_deserialise _ _) eqn:DD; inversion D; reflexivity.
    + rewrite E. unfold lift_error. now rewrite B.
    + rewrite E. unfold lift_error. now rewrite B.
Qed.

(** Changes elsewhere in the store cannot affect lifting if the selected
    result area reads the same. This also covers unsuccessful reads. *)
Lemma read_answer_frame s s' mem ptr m m' :
  lookup_N (s_mems s) mem = Some m ->
  lookup_N (s_mems s') mem = Some m' ->
  read_bytes m ptr 16 = read_bytes m' ptr 16 ->
  read_answer s mem ptr = read_answer s' mem ptr.
Proof.
  intros M M' R. unfold read_answer, lift_at. rewrite M,M'.
  change (N.to_nat (byte_size BAnswer)) with 16%nat. now rewrite R.
Qed.

Corollary read_answer_failure s mem ptr :
  read_answer s mem ptr = None <-> forall a, ~ lifts_answer s mem ptr a.
Proof.
  split; intros H.
  - intros a V. apply read_answer_spec in V. congruence.
  - destruct (read_answer s mem ptr) as [a|] eqn:E; auto.
    exfalso. apply (H a). exact (proj1 (read_answer_spec _ _ _ _) E).
Qed.

Corollary lifted_call_abi fuel s addr mem a b ans :
  invoke_lifted fuel s addr mem a b = Some ans ->
  exists st fr ptr,
    reduce_trans (tt,s,empty_frame,
      [AI_basic (BI_const_num (VAL_int64 (Wasm_int.Int64.repr (Z.of_N a))));
       AI_basic (BI_const_num (VAL_int64 (Wasm_int.Int64.repr (Z.of_N b))));
       AI_invoke addr])
      (tt,st,fr,v_to_e_list [VAL_num (VAL_int32 ptr)]) /\
    lifts_answer st mem (Z.to_N (Wasm_int.Int32.unsigned ptr)) ans.
Proof.
  intro H. apply invoke_lifted_sound in H. destruct H as (st & fr & ptr & S & R).
  exists st,fr,ptr. split; [exact S|now apply read_answer_spec].
Qed.

(** Positive rules for synchronous [lift_flat_values] at MAX_FLAT_RESULTS=1,
    specialized to the resolved boundary types. [area_value] implements the
    two [load_variant] branches; read from the canonical option's memory.
    No fuel, executable lifter or test for executor success in these rules. *)
Inductive result_representation (s : store_record) (mem : N) :
    forall t, list value -> lifted_type t -> Prop :=
| flat_u32 i : result_representation s mem BU32 [VAL_num (VAL_int32 i)]
    (Z.to_N (Wasm_int.Int32.unsigned i))
| flat_u64 i : result_representation s mem BU64 [VAL_num (VAL_int64 i)]
    (Z.to_N (Wasm_int.Int64.unsigned i))
| flat_enum i e :
    ((Wasm_int.Int32.unsigned i = 0%Z /\ e = ErrorMemory) \/
     (Wasm_int.Int32.unsigned i = 1%Z /\ e = ErrorRange)) ->
    result_representation s mem BError [VAL_num (VAL_int32 i)] e
| indirect_result i a :
    lifts_answer s mem (Z.to_N (Wasm_int.Int32.unsigned i)) a ->
    result_representation s mem BAnswer [VAL_num (VAL_int32 i)] a.

Theorem lift_result_correct s mem t vs x :
  lift_result t s mem vs = Some x <-> result_representation s mem t vs x.
Proof.
  split.
  - destruct vs as [|v [|v' vs]]; try discriminate.
    destruct t; destruct v as [n| |]; try discriminate; destruct n;
      cbn [lift_result lift_u32 lift_u64]; try discriminate.
    + intro E. inversion E. constructor.
    + intro E. inversion E. constructor.
    + rewrite Z2N.id by apply Wasm_int.Int32.unsigned_range.
      intro E. constructor. now apply lift_error_exact.
    + intro E. constructor. now apply read_answer_spec.
  - intro R. destruct R; try reflexivity.
    + cbn [lift_result lift_u32]. rewrite Z2N.id by apply Wasm_int.Int32.unsigned_range.
      now apply lift_error_exact.
    + now apply read_answer_spec.
Qed.
