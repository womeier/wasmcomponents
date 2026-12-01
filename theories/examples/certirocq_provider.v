(** Execute the generated provider backend and its generated core adapter.
    This layer starts at the core modules of the parsed provider. *)
From Stdlib Require Import List String NArith ZArith.
From compcert Require Import Integers.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Import component_ast component_binary_parser
  stateful_host stateful_execution.
From wasmcomponents.examples Require Import certirocq_bytes certirocq_parse.
Import ListNotations.
Open Scope string_scope.
Open Scope N_scope.

Fixpoint module_list ds : list module :=
  match ds with
  | DeclCoreModule m :: rest => m :: module_list rest
  | _ :: rest => module_list rest | [] => [] end.

Definition frame_export (f : frame) name :=
  named name (List.map (fun e =>
    (String.string_of_list_byte (exportinst_name e), exportinst_val e))
    (inst_exports (f_inst f))).

Definition provider_ready :=
  match run_parse_component certirocq_bytes with
  | inl (Build_component ds) =>
    let? provider := first_nested ds in
    match module_list provider with
    | [backend; adapter] =>
      let? (s,f) := instantiate_stateful 100 empty_stateful_store backend [] in
      let? imports := traverse (fun i =>
        if String.eqb (String.string_of_list_byte (imp_module i)) "rocq"
        then frame_export f (String.string_of_list_byte (imp_name i)) else None)
        (mod_imports adapter) in
      let? (s',fa) := instantiate_stateful 100 s adapter imports in
      match frame_export fa "subtract", frame_export f "memory" with
      | Some (EV_func addr), Some (EV_mem mem) => Some (s',addr,mem)
      | _,_ => None end
    | _ => None end
  | _ => None end.

Definition read_answer (s : store_record) (mem addr : N) :=
  lift_at BAnswer s mem addr.

Definition invoke_lifted fuel s addr mem a b :=
  let arg n := AI_basic (BI_const_num (VAL_int64 (Wasm_int.Int64.repr (Z.of_N n)))) in
  let es := [arg a; arg b; AI_invoke addr] in
  let? (s',_,vs) := checked_run fuel tt
    (proj1_sig (interp_cfg_of_wasm (s,(empty_frame,es)))) 0 in
  lift_result BAnswer s' mem vs.

Definition call_provider fuel a b :=
  let? (s,addr,mem) := provider_ready in invoke_lifted fuel s addr mem a b.

Lemma invoke_lifted_sound fuel s addr mem a b ans :
  invoke_lifted fuel s addr mem a b = Some ans ->
  exists final_s final_f ptr,
    reduce_trans (tt,s,empty_frame,
      [AI_basic (BI_const_num (VAL_int64 (Wasm_int.Int64.repr (Z.of_N a))));
       AI_basic (BI_const_num (VAL_int64 (Wasm_int.Int64.repr (Z.of_N b))));
       AI_invoke addr])
      (tt,final_s,final_f,v_to_e_list [VAL_num (VAL_int32 ptr)]) /\
    read_answer final_s mem (Z.to_N (Wasm_int.Int32.unsigned ptr)) = Some ans.
Proof.
  unfold invoke_lifted.
  match goal with |- context [checked_run _ _ ?cfg _] =>
    destruct (checked_run fuel tt cfg 0) as [[[s' f'] vs]|] eqn:E end;
    cbn [obind]; try discriminate.
  destruct vs as [|v [|v' vs]]; try discriminate;
    destruct v as [n| |]; try discriminate; destruct n; try discriminate.
  intro Hr. do 3 eexists. split; [|exact Hr].
  eapply checked_run_sound; [|exact E].
  apply (proj1 (proj2_sig (interp_cfg_of_wasm _))).
Qed.

(** Project the addresses so the statement does not embed a 64 KiB store.
    This checks that linking succeeds, including WasmCert's import checks. *)
Example provider_linked :
  (match provider_ready with
   | Some (_,addr,mem) => Some (addr,mem) | None => None end) = Some (6,0).
Proof. vm_compute. reflexivity. Qed.

Example provider_wraps : call_provider 500 0 1 = Some (OkU64 9223372036854775807).
Proof. vm_compute. reflexivity. Qed.
Example provider_rejects_high_bit :
  call_provider 500 0 9223372036854775808 = Some OutOfRange.
Proof. vm_compute. reflexivity. Qed.
