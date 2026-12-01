(** Translation of the integer/binary-variant fragment of the pinned
    design/mvp/canonical-abi/definitions.py. Names below correspond to
    align_to, alignment_variant, elem_size_variant, flatten_variant, join
    and MAX_FLAT_RESULTS. Both resolved variants have exactly two cases,
    hence discriminant_type returns u8 (flattened as i32). *)
From Stdlib Require Import List NArith.
Import ListNotations.
Open Scope N_scope.

Inductive slot := Slot32 | Slot64.
Record layout := Layout { size : N; alignment : N; flat : list slot }.
Definition align_to p a := ((p + a - 1) / a) * a.
Definition absent := Layout 0 1 [].
Definition word32 := Layout 4 4 [Slot32].
Definition word64 := Layout 8 8 [Slot64].
Definition disc8 := Layout 1 1 [Slot32].

Fixpoint join_payload (xs ys : list slot) :=
  match xs,ys with
  | [],_ => ys | _,[] => xs
  | x::xs',y::ys' =>
      (match x,y with Slot32,Slot32 => Slot32 | _,_ => Slot64 end) ::
      join_payload xs' ys'
  end.
Definition payload_offset a b :=
  align_to (size disc8) (N.max (alignment a) (alignment b)).
Definition binary_variant a b :=
  let align := N.max (alignment disc8) (N.max (alignment a) (alignment b)) in
  Layout (align_to (payload_offset a b + N.max (size a) (size b)) align)
         align (flat disc8 ++ join_payload (flat a) (flat b)).

(** despecialize(EnumType(labels)) = variant of payload-free cases;
    despecialize(ResultType(ok,error)) = variant [ok; error]. *)
Definition error_layout := binary_variant absent absent.
Definition result_layout := binary_variant word64 error_layout.
Definition result_payload := payload_offset word64 error_layout.
Definition max_flat_results := 1%nat.
Definition indirect l := Nat.ltb max_flat_results (length (flat l)).

Example subtraction_layout :
  (result_payload, result_layout, indirect result_layout) =
  (8, Layout 16 8 [Slot32;Slot64], true).
Proof. reflexivity. Qed.
