(** Big-step instantiation for the synchronous scalar executor. Declarations
    extend ordered, sort-indexed environments. Nested components start with a
    fresh environment but inherit the store and their explicit arguments.
    See component-model/design/mvp/{Explainer,CanonicalABI}.md and
    wasmtime/crates/environ/src/component/translate/. *)
From Stdlib Require Import List String NArith.
From Wasm Require Import instantiation_spec instantiation_func interp_instantiate_sound interpreter_ctx.
From wasmcomponents Require Import component_ast component_execution scalar_call_semantics.
From wasmcomponents Require Import component_binary_parser.
Import ListNotations.

Definition resolve_core_export env (entry : string * sort * N) :=
  let '(name,k,i) := entry in
  match k,index_item SortCoreFunc i env with
  | SortCoreFunc,Some (RCoreFunc a) => Some (name,a)
  | _,_ => None end.

Inductive core_instance_eval s env : core_instance -> store_record -> core_exports -> Prop :=
| core_module_instance i args m vs s' f es :
    index_item SortCoreModule i env = Some (RModule m) ->
    memory_free_module m = true ->
    traverse (import_core env args) (mod_imports m) = Some vs ->
    instantiate s m vs (s',f,[]) ->
    exports_core f = Some es ->
    core_instance_eval s env (CoreInstantiate i args) s' es
| core_instance_exports xs es :
    traverse (resolve_core_export env) xs = Some es ->
    core_instance_eval s env (CoreFromExports xs) s es.

Lemma instantiate_core_sound s env d s' es :
  instantiate_core s env d = Some (s',es) -> core_instance_eval s env d s' es.
Proof.
  destruct d as [i args|xs]; cbn [instantiate_core].
  - destruct (index_item _ _ _) as [[m| | | | | |]|] eqn:J; try discriminate.
    destruct (memory_free_module m) eqn:M; try discriminate.
    destruct (traverse _ _) as [vs|] eqn:V; cbn [obind]; try discriminate.
    destruct (interp_instantiate (ho:=component_host) tt s m vs) as [[[[[h st] f] init]|] msg] eqn:I;
      try discriminate. destruct init; try discriminate.
    destruct (exports_core f) eqn:F; cbn [obind]; intro H; inversion H; subst.
    eapply core_module_instance; eauto using interp_instantiate_imp_instantiate.
  - fold (resolve_core_export env).
    destruct (traverse _ _) eqn:E; cbn [obind]; intro H; inversion H; subst.
    now constructor.
Qed.

(** Scalar lift binds a typed core address. Lower allocates one fresh native
    forwarding function; this executor restricts its target to imported addresses. *)
Lemma scalar_fields_match_sound xs ys : scalar_fields_match xs ys = true -> xs = ys.
Proof.
  revert ys. induction xs as [|[n t] xs IH]; intros [|[m u] ys].
  - reflexivity.
  - discriminate.
  - destruct t; discriminate.
  - destruct t; try discriminate; destruct u; simpl; try discriminate.
  rewrite Bool.andb_true_iff, String.eqb_eq. intros [-> E]. now rewrite (IH ys E).
Qed.

Lemma scalar_signature_matches_sound a b : scalar_signature_matches a b = true -> a = b.
Proof.
  destruct a,b. unfold scalar_signature_matches; simpl. rewrite Bool.andb_true_iff.
  intros [P R]. apply scalar_fields_match_sound in P,R. now subst.
Qed.

Inductive binds s env (imports : function_exports) : component_decl -> store_record -> sort -> runtime_item -> Prop :=
| b_module m : binds s env imports (DeclCoreModule m) s SortCoreModule (RModule m)
| b_component c : binds s env imports (DeclComponent c) s SortComponent (RComponent c)
| b_core d s' es : core_instance_eval s env d s' es ->
    binds s env imports (DeclCoreInstance d) s' SortCoreInstance (RCoreInstance es)
| b_type ft : scalar_type ft = true ->
    binds s env imports (DeclType (CTFunc ft)) s SortType (RType ft)
| b_import n i f ft : named n imports = Some f ->
    index_item SortType i env = Some (RType ft) ->
    ft = scalar_signature f ->
    binds s env imports (DeclImport (n,CTR SortFunc i)) s SortFunc (RFunc f)
| b_instance xs fs : resolve_component_args env xs = Some fs ->
    binds s env imports (DeclInstance (ComponentFromExports xs)) s SortInstance (RInstance fs)
| b_alias_core i n es a : index_item SortCoreInstance i env = Some (RCoreInstance es) ->
    named n es = Some a ->
    binds s env imports (DeclAlias (AliasCoreExport SortCoreFunc i n)) s SortCoreFunc (RCoreFunc a)
| b_alias i n es f : index_item SortInstance i env = Some (RInstance es) ->
    named n es = Some f ->
    binds s env imports (DeclAlias (AliasExport SortFunc i n)) s SortFunc (RFunc f)
| b_lift i t a ft ty : index_item SortCoreFunc i env = Some (RCoreFunc a) ->
    index_item SortType t env = Some (RType ft) -> core_function_type s a = Some ty ->
    function_type_eqb ty (flatten_type ft) = true ->
    binds s env imports (DeclCanon (CanonLift i [] t)) s SortFunc (RFunc (Build_scalar_func ft a))
| b_lower i f : index_item SortFunc i env = Some (RFunc f) ->
    List.existsb (fun p => N.eqb (scalar_address (snd p)) (scalar_address f)) imports = true ->
    binds s env imports (DeclCanon (CanonLower i [])) (fst (allocate_lower s f))
      SortCoreFunc (RCoreFunc (snd (allocate_lower s f))).

Inductive evaluates : store_record -> runtime_env -> function_exports -> function_exports ->
    list component_decl -> store_record -> function_exports -> Prop :=
| done s e x im : evaluates s e x im [] s x
| bind_decl s e x im d s1 k v ds s2 y :
    binds s e im d s1 k v -> evaluates s1 (add_item k v e) x im ds s2 y ->
    evaluates s e x im (d::ds) s2 y
| custom s e x im n bytes ds s2 y : evaluates s e x im ds s2 y ->
    evaluates s e x im (DeclCustom n bytes::ds) s2 y
| export_func s e x im n i f ds s2 y :
    index_item SortFunc i e = Some (RFunc f) ->
    evaluates s (add_item SortFunc (RFunc f) e) (x ++ [(n,f)])%list im ds s2 y ->
    evaluates s e x im (DeclExport (n,SortFunc,i,None)::ds) s2 y
| nested s e x im i args inner supplied s1 exports ds s2 y :
    index_item SortComponent i e = Some (RComponent (Build_component inner)) ->
    resolve_component_args e args = Some supplied ->
    evaluates s [] [] supplied inner s1 exports ->
    evaluates s1 (add_item SortInstance (RInstance exports) e) x im ds s2 y ->
    evaluates s e x im (DeclInstance (ComponentInstantiate i args)::ds) s2 y.

(** Fuel is an implementation bound, absent from the judgment. *)
Theorem instantiate_decls_sound fuel s e x im ds st y :
  instantiate_decls fuel s e x im ds = Some (st,y) ->
  evaluates s e x im ds st y.
Proof.
  revert s e x im ds st y. induction fuel as [|fuel IH];
    intros s e x im [|d ds] st y H; cbn [instantiate_decls] in H;
    try (inversion H; subst; constructor; fail); try discriminate.
  destruct d; cbn [obind] in H;
    repeat (match type of H with
    | context [obind ?v _] => is_var v; destruct v eqn:?; cbn [obind] in H
    | context [obind (?g ?a) _] => lazymatch g with @obind _ _ _ => fail | _ => destruct (g a) eqn:?; cbn [obind] in H end
    | context [match ?v with _ => _ end] =>
      destruct v eqn:?; cbn [obind] in H
    end; try discriminate); try discriminate.
  all: apply IH in H.
  all: try solve [eapply custom; exact H | eapply export_func; eassumption |
    eapply nested; [eassumption|eassumption|eapply IH; eassumption|exact H]].
  all: eapply bind_decl; [|exact H]; try solve [econstructor; eauto using instantiate_core_sound, scalar_signature_matches_sound].
  pose proof (b_lower s e im f s0 Heqo Heqb) as L. now rewrite Heqp in L.
Qed.

Corollary component_call_derivation fuel ds name args results :
  run_component_export fuel (Build_component ds) name args = Some results ->
  exists s exports f, evaluates empty_component_store [] [] [] ds s exports /\
    named name exports = Some f /\ scalar_call s f args results.
Proof.
  intro H. apply component_export_call_sound in H.
  destruct H as (s & exports & f & E & F & C).
  exists s,exports,f. split; [eapply instantiate_decls_sound; exact E|auto].
Qed.

(** Observable synchronous execution. Export selection is first by name in
    declaration order. The judgment is independent of parsing and fuel. *)
Inductive component_returns ds name args results : Prop :=
| returns_export s exports before f after :
    evaluates empty_component_store [] [] [] ds s exports ->
    exports = (before ++ (name,f)::after)%list ->
    Forall (fun p => fst p <> name) before ->
    scalar_call s f args results ->
    component_returns ds name args results.

Lemma named_selection {A} n xs (v : A) : named n xs = Some v ->
  exists before after, xs = (before ++ (n,v)::after)%list /\
    Forall (fun p => fst p <> n) before.
Proof.
  induction xs as [|[k w] xs IH]; simpl; [discriminate|].
  destruct (String.eqb n k) eqn:E.
  - apply String.eqb_eq in E. intro H. inversion H; subst. exists [],xs. split; constructor.
  - intro H. destruct (IH H) as (b & a & -> & B).
    exists ((k,w)::b),a. split; [reflexivity|constructor; auto].
    simpl. apply String.eqb_neq in E. congruence.
Qed.

Theorem binary_execution_conformance fuel bytes name args results :
  run_component_binary fuel bytes name args = Some results ->
  exists ds, run_parse_component_str bytes = inl (Build_component ds) /\
    component_returns ds name args results.
Proof.
  unfold run_component_binary. destruct (run_parse_component_str bytes) as [[ds]|msg];
    [|discriminate]. intro H. exists ds. split; [reflexivity|].
  apply component_call_derivation in H. destruct H as (s & es & f & I & N & C).
  apply named_selection in N. destruct N as (b & a & E & B). econstructor; eauto.
Qed.
