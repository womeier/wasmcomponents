(** Native core realization of the indirect result transfer for this fixture.
    Each helper has access to exactly one memory. The provider pointer remains
    in the source instance; the lower takes the destination pointer as its
    third argument. *)
From Stdlib Require Import String List NArith.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Import component_ast component_binary_parser
  stateful_host stateful_execution.
From wasmcomponents.examples Require Import certirocq_parse certirocq_bytes certirocq_provider.
Import ListNotations.
Open Scope string_scope.
Open Scope N_scope.

Definition i32t := T_num T_i32.
Definition i64t := T_num T_i64.
Definition ctor_native ft funcs mem locals body :=
  FC_func_native ft (Build_moduleinst [ft] funcs [] [mem] [] [] [] [])
    {| modfunc_type := 0; modfunc_locals := locals; modfunc_body := body |}.
Definition append_native (s : store_record) fs :=
  {| s_funcs := (s_funcs s ++ fs)%list; s_tables := s_tables s;
     s_mems := s_mems s; s_globals := s_globals s;
     s_elems := s_elems s; s_datas := s_datas s |}.

Definition indirect_lower s provider source dest :=
  let first := N.of_nat (List.length (s_funcs s)) in
  let byte_at off := BI_load T_i32 (Some (Tp_i8,SX_U)) (Build_memarg off 0) in
  let load_at t i := ctor_native (Tf [i32t] [t]) [] source [] [BI_local_get 0;i] in
  let read_tag := load_at i32t (byte_at 0) in
  let payload := LayoutABI.result_payload in
  let read_error := load_at i32t (byte_at payload) in
  let read_ok := load_at i64t (BI_load T_i64 None (Build_memarg payload 3)) in
  let store_byte off := BI_store T_i32 (Some Tp_i8) (Build_memarg off 0) in
  let lower := ctor_native (Tf [i64t;i64t;i32t] []) [provider;first;first+1;first+2]
    dest [i32t;i32t]
    [BI_local_get 0; BI_local_get 1; BI_call 0; BI_local_set 3;
     BI_local_get 2; BI_local_get 3; BI_call 1; BI_local_tee 4; store_byte 0;
     BI_local_get 4; BI_if (BT_valtype None)
       [BI_local_get 2; BI_local_get 3; BI_call 2; store_byte payload]
       [BI_local_get 2; BI_local_get 3; BI_call 3; BI_store T_i64 None (Build_memarg payload 3)]] in
  (append_native s [read_tag;read_error;read_ok;lower],first+3).

Fixpoint nested_components ds :=
  match ds with
  | DeclComponent (Build_component c) :: more => c :: nested_components more
  | _ :: more => nested_components more | [] => [] end.

Definition caller_ready :=
  let? (s,provider,source) := provider_ready in
  match run_parse_component certirocq_bytes with
  | inl (Build_component ds) =>
    match nested_components ds with
    | [_;caller] =>
      match module_list caller with
      | [storage;forward] =>
        let? (s1,f) := instantiate_stateful 100 s storage [] in
        match frame_export f "memory" with
        | Some (EV_mem dest) =>
          let '(s2,lower) := indirect_lower s1 provider source dest in
          let? args := traverse (fun i =>
            let n := String.string_of_list_byte (imp_name i) in
            match String.string_of_list_byte (imp_module i) with
            | "storage" => frame_export f n
            | "provider" => if String.eqb n "subtract" then Some (EV_func lower) else None
            | _ => None end) (mod_imports forward) in
          let? (s3,ff) := instantiate_stateful 100 s2 forward args in
          match frame_export ff "run" with
          | Some (EV_func addr) => Some (s3,addr,dest)
          | _ => None end
        | _ => None end
      | _ => None end
    | _ => None end
  | _ => None end.

Definition call_composed fuel a b :=
  let? (s,addr,mem) := caller_ready in invoke_lifted fuel s addr mem a b.

Example caller_wraps : call_composed 600 0 1 = Some (OkU64 9223372036854775807).
Proof. vm_compute. reflexivity. Qed.
Example caller_order : call_composed 600 10 3 = Some (OkU64 7).
Proof. vm_compute. reflexivity. Qed.
Theorem caller_range_l b : call_composed 600 9223372036854775808 b = Some OutOfRange.
Proof. vm_compute. reflexivity. Qed.
Example caller_range_r : call_composed 600 0 9223372036854775808 = Some OutOfRange.
Proof. vm_compute. reflexivity. Qed.
