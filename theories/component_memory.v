(** A bounded address space with a default byte and functional updates.
    Growing a page does not materialize 65536 copies of the default. *)
From Stdlib Require Import NArith Lia.
From Wasm Require Import memory bytes.
Open Scope N_scope.

Record sparse_mem := { extent : N; contents : N -> byte }.
Definition make_mem b n := Build_sparse_mem (N.min n byte_limit) (fun _ => b).
Definition get_mem i m := if i <? extent m then Some (contents m i) else None.
Definition put_mem i b m :=
  if i <? extent m then Some (Build_sparse_mem (extent m)
    (fun j => if N.eqb i j then b else contents m j)) else None.
Definition grow_mem n m :=
  if extent m + n <=? byte_limit
  then Some (Build_sparse_mem (extent m + n) (contents m)) else None.

Definition component_memory : Memory.
Proof.
  apply (@Build_Memory sparse_mem make_mem extent get_mem grow_mem put_mem).
  - intros m i H. unfold get_mem. rewrite (proj2 (N.ltb_lt _ _) H). discriminate.
  - intros m i H. unfold get_mem. rewrite (proj2 (N.ltb_ge i (extent m)) ltac:(lia)). reflexivity.
  - reflexivity.
  - intros i n b H. unfold get_mem,make_mem; simpl. rewrite (proj2 (N.ltb_lt _ _) H). reflexivity.
  - intros m m' i b. unfold put_mem,get_mem. destruct (i <? extent m) eqn:E;
      intro H; inversion H; subst; simpl. now rewrite E,N.eqb_refl.
  - intros m m' i j b Hne. unfold put_mem,get_mem. destruct (j <? extent m);
      intro H; inversion H; subst; simpl. rewrite (proj2 (N.eqb_neq _ _) (not_eq_sym Hne)). reflexivity.
  - intros i b m m'. unfold put_mem. destruct (i <? extent m); congruence || (intro H; inversion H; reflexivity).
  - intros m i b H. unfold put_mem. rewrite (proj2 (N.ltb_lt _ _) H). discriminate.
  - intros m i b H. unfold put_mem. rewrite (proj2 (N.ltb_ge i (extent m)) ltac:(lia)). reflexivity.
  - intros i n m m' Hi. unfold grow_mem,get_mem. destruct (extent m + n <=? byte_limit);
      intro H; inversion H; subst; simpl.
    rewrite (proj2 (N.ltb_lt _ _) Hi), (proj2 (N.ltb_lt i (extent m + n)) ltac:(lia)). reflexivity.
  - intros n m m'. unfold grow_mem. destruct (extent m + n <=? byte_limit);
      intro H; inversion H; reflexivity.
Defined.
