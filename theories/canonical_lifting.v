(** Synchronous memory32 value lifting for the executable boundary types.
    Spec: component-model/design/mvp/CanonicalABI.md (lift_flat, load,
    load_variant). WasmCert provides the core values and little-endian loads.
    The error enum below is the subtraction interface's declared case order. *)
From Stdlib Require Import List NArith ZArith.
From compcert Require Import Integers.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require canonical_layout.
Module LayoutABI := canonical_layout.
Import ListNotations.

Definition lift_u32 (v : value) : option N :=
  match v with
  | VAL_num (VAL_int32 n) => Some (Z.to_N (Wasm_int.Int32.unsigned n))
  | _ => None end.
Definition lift_u64 (v : value) : option N :=
  match v with
  | VAL_num (VAL_int64 n) => Some (Z.to_N (Wasm_int.Int64.unsigned n))
  | _ => None end.

Inductive abi_error := ErrorMemory | ErrorRange.
Definition lift_error (discriminant : Z) :=
  match discriminant with 0%Z => Some ErrorMemory | 1%Z => Some ErrorRange
  | _ => None end.
Inductive abi_answer := OkU64 (v : N) | OutOfMemory | OutOfRange.
Definition error_answer e :=
  match e with ErrorMemory => OutOfMemory | ErrorRange => OutOfRange end.

(** Coverage of the parsed [component_valtype] grammar:
    - Bool, signed and narrow integers, floats and char: no corresponding
      scalar signatures in the current executor. These need their own ABI
      conversions (e.g. Unicode scalar validation for char).
    - Strings need encoding options and pointer/length validation.
    - Lists, tuples, records, flags, options, other enums, variants and
      results need type-directed layouts; the two concrete tagged types
      below have fixed case order and layout.
    - Indexed types require resolution in the instance's type environment.
    - Owned/borrowed handles require resource tables and lifetime tracking.
    - Maps and fixed lists are proposal types without runtime layouts here.
    - Streams, futures and error-context need async runtime state, outside
      the synchronous profile. Error-context is distinct from [BError]. *)
Inductive boundary_type := BU32 | BU64 | BError | BAnswer.
Definition lifted_type t : Type :=
  match t with BU32 | BU64 => N | BError => abi_error | BAnswer => abi_answer end.
Definition boundary_layout t :=
  match t with BU32 => LayoutABI.word32 | BU64 => LayoutABI.word64
  | BError => LayoutABI.error_layout | BAnswer => LayoutABI.result_layout end.
Definition byte_size t := LayoutABI.size (boundary_layout t).
Definition byte_alignment t := LayoutABI.alignment (boundary_layout t).

(** Called only after a checked read of exactly [byte_size t] bytes. *)
Definition decode_area t : list byte -> option (lifted_type t) :=
  match t return list byte -> option (lifted_type t) with
  | BU32 => fun bs => lift_u32 (VAL_num (wasm_deserialise bs T_i32))
  | BU64 => fun bs => lift_u64 (VAL_num (wasm_deserialise bs T_i64))
  | BError => fun bs => match bs with
      | b::_ => lift_error (Byte.unsigned b) | [] => None end
  | BAnswer => fun bs => match bs with
      | tag::_ => match Byte.unsigned tag with
        | 0%Z => option_map OkU64
            (lift_u64 (VAL_num (wasm_deserialise (skipn (N.to_nat LayoutABI.result_payload) bs) T_i64)))
        | 1%Z => match nth_error bs (N.to_nat LayoutABI.result_payload) with
          | Some b => option_map error_answer (lift_error (Byte.unsigned b))
          | None => None end
        | _ => None end
      | [] => None end
  end.

Section Memory.
Context `{host_function_class} `{Memory}.
Definition lift_at t (s : store_record) mem ptr : option (lifted_type t) :=
  match lookup_N (s_mems s) mem with
  | Some m => if N.eqb (ptr mod byte_alignment t) 0 then
      match read_bytes m ptr (N.to_nat (byte_size t)) with
      | Some bs => decode_area t bs | None => None end
    else None
  | None => None end.

(** The synchronous ABI permits one flat result. A result variant with an
    i64 payload needs two slots, so the returned i32 is a memory32 address. *)
Definition lift_result t (s : store_record) mem (vs : list value) :
    option (lifted_type t) :=
  match vs with
  | [v] => if LayoutABI.indirect (boundary_layout t) then
      match lift_u32 v with Some ptr => lift_at t s mem ptr | None => None end
    else match t return option (lifted_type t) with
    | BU32 => lift_u32 v | BU64 => lift_u64 v
    | BError => match lift_u32 v with
      | Some n => lift_error (Z.of_N n) | None => None end
    | BAnswer => None (* unreachable by [subtraction_layout] *)
    end
  | _ => None end.
End Memory.

Lemma lift_u64_exact v n : lift_u64 v = Some n <->
  exists i, v = VAL_num (VAL_int64 i) /\ n = Z.to_N (Wasm_int.Int64.unsigned i).
Proof.
  split; [destruct v as [i| |]; try discriminate; destruct i; try discriminate;
          intro E; inversion E; eauto | intros (i & -> & ->); reflexivity].
Qed.
Lemma lift_error_exact z e : lift_error z = Some e <->
  (z = 0%Z /\ e = ErrorMemory) \/ (z = 1%Z /\ e = ErrorRange).
Proof.
  destruct z as [|[p|p|]|p], e; simpl; intuition congruence.
Qed.
