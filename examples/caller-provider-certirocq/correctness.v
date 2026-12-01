(** Source arithmetic only. This is not a proof of the generated adapter or of
    component execution; see README.md for the precise verification boundary. *)
From Stdlib Require Import Uint63 ZArith.
Require Import impl.

Theorem subtract_correct (a b : int) :
  Uint63.to_Z (Impl.subtract a b) =
  ((Uint63.to_Z a - Uint63.to_Z b) mod 9223372036854775808)%Z.
Proof. apply Uint63.sub_spec. Qed.
