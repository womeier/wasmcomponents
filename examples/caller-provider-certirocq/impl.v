From Stdlib Require Import Uint63.
Require Import interface.

Module Impl <: WrapperWorld.
  Definition subtract (a b : int) : int := (a - b)%uint63.
End Impl.
