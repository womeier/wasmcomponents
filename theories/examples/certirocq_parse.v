(** Parsing the complete artifact, including both nested components and their
    embedded core modules. *)
From Stdlib Require Import List String NArith.
From wasmcomponents Require Import component_ast component_binary_parser.
From wasmcomponents.examples Require Import certirocq_bytes.

Theorem certirocq_binary_parses :
  exists c, run_parse_component certirocq_bytes = inl c.
Proof.
  eexists. vm_compute. reflexivity.
Qed.

From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Import stateful_host stateful_execution.
Import ListNotations.

Fixpoint first_nested ds :=
  match ds with
  | DeclComponent (Build_component inner) :: _ => Some inner
  | _ :: rest => first_nested rest | [] => None end.
Fixpoint first_module ds :=
  match ds with
  | DeclCoreModule m :: _ => Some m
  | _ :: rest => first_module rest | [] => None end.
Definition initialized_backend :=
  match run_parse_component certirocq_bytes with
  | inl (Build_component ds) =>
    let? provider := first_nested ds in
    let? backend := first_module provider in
    instantiate_stateful 100 empty_stateful_store backend []
  | _ => None end.

(** Check the indirect-call table is populated by active element initialization
    of the compiled backend, not by manually installing function pointers. *)
Definition backend_table_entries :=
  let? (s, f) := initialized_backend in
  let? addr := List.nth_error (inst_tables (f_inst f)) 0 in
  let? tab := List.nth_error (s_tables s) (BinNat.N.to_nat addr) in
  Some (tableinst_elem tab).

Example backend_table_initialized :
  backend_table_entries = Some (List.map VAL_ref_func [0%N;1%N;2%N;3%N]).
Proof. vm_compute. reflexivity. Qed.
