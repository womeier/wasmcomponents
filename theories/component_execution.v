(** Executable memory-free, synchronous u32 component subset.

    Original core modules are instantiated and evaluated by WasmCert. A scalar
    canonical lower allocates a fresh native trampoline; it never rewrites or
    merges the imported module. This is NOT a full component validator or a
    semantics for resources, memory, async, or arbitrary canonical options.

    Rust: wasmtime/crates/environ/src/component/
    Spec: component-model/design/mvp/{Explainer,CanonicalABI}.md *)
From Stdlib Require Import String List NArith ZArith.
From mathcomp Require Import ssreflect ssrfun eqtype.
From Wasm Require Import datatypes numerics operations memory_list host
  instantiation_func interpreter_ctx.
From wasmcomponents Require Import component_ast component_binary_parser.
From wasmcomponents Require Export canonical_lifting.
Import ListNotations.
Open Scope string_scope.
Open Scope N_scope.

(** No foreign/axiomatized host calls occur in this executable subset. *)
#[export] Instance component_hfc : host_function_class :=
  {| host_function := Empty_set;
     host_function_eq_dec := fun f => match f with end |}.
#[export] Existing Instance Memory_list.
#[export] Instance component_host : host.
Proof.
  refine {| host_state := unit;
            host_application _ _ _ _ _ _ _ := False |};
    intros; contradiction.
Defined.
Definition no_host_call (_ : host_state) (_ : store_record)
  (_ : function_type) (f : host_function) (_ : list value) :
  host_state * option (store_record * result) := match f with end.
Lemma no_host_call_correct :
  forall hs s ft hf vs hs' res,
    no_host_call hs s ft hf vs = (hs',res) ->
    host_application hs s ft hf vs hs' res.
Proof. intros hs s ft hf; destruct hf. Qed.

(** Canonical u32 values use the unsigned i32 bit pattern.
    Spec: CanonicalABI.md#flattening *)
Definition lower_u32 (n : N) : option value :=
  if n <? 4294967296 then
    Some (VAL_num (VAL_int32 (Wasm_int.Int32.repr (Z.of_N n))))
  else None.
Definition scalar_type (t : component_functype) : bool :=
  Nat.leb (List.length t.(cf_params)) 16 &&
  Nat.leb (List.length t.(cf_results)) 1 &&
  List.forallb (fun p => match snd p with CVU32 => true | _ => false end)
    (t.(cf_params) ++ t.(cf_results))%list.
(** Component imports in the scalar profile require identical ordered,
    named u32 fields. Flattening erases the names and cannot witness this. *)
Fixpoint scalar_fields_match (xs ys : list (string * component_valtype)) : bool :=
  match xs, ys with
  | [], [] => true
  | (n,CVU32)::xs', (m,CVU32)::ys' =>
      String.eqb n m && scalar_fields_match xs' ys'
  | _, _ => false end.
Definition scalar_signature_matches (a b : component_functype) : bool :=
  scalar_fields_match a.(cf_params) b.(cf_params) &&
  scalar_fields_match a.(cf_results) b.(cf_results).

Definition flatten_type (t : component_functype) : function_type :=
  Tf (List.map (fun _ => T_num T_i32) t.(cf_params))
     (List.map (fun _ => T_num T_i32) t.(cf_results)).

(** A scalar component function retains its type and underlying core address. *)
Record scalar_func := {
  scalar_signature : component_functype;
  scalar_address : N
}.
Definition function_exports := list (string * scalar_func).
Definition core_exports := list (string * N).
Inductive runtime_item :=
  | RModule : module -> runtime_item
  | RCoreInstance : core_exports -> runtime_item
  | RCoreFunc : N -> runtime_item
  | RComponent : component -> runtime_item
  | RInstance : function_exports -> runtime_item
  | RType : component_functype -> runtime_item
  | RFunc : scalar_func -> runtime_item.
Definition runtime_env := list (sort * runtime_item).
Definition sort_eq_dec (a b : sort) : {a = b} + {a <> b}.
Proof. decide equality. Defined.
Definition sort_eqb (a b : sort) : bool :=
  match sort_eq_dec a b with left _ => true | right _ => false end.
Fixpoint index_item (kind : sort) (idx : N) (env : runtime_env) : option runtime_item :=
  match env with
  | [] => None
  | (k,v) :: rest =>
      if sort_eqb k kind then
        if N.eqb idx 0 then Some v else index_item kind (idx-1) rest
      else index_item kind idx rest
  end.
Definition add_item (kind : sort) (v : runtime_item) (env : runtime_env) :=
  (env ++ [(kind,v)])%list.
Fixpoint named {A} (name : string) (xs : list (string * A)) : option A :=
  match xs with
  | [] => None
  | (k,v) :: rest => if String.eqb name k then Some v else named name rest end.
Fixpoint traverse {A B} (f : A -> option B) (xs : list A) : option (list B) :=
  match xs with
  | [] => Some []
  | x :: rest => match f x, traverse f rest with
    | Some y, Some ys => Some (y :: ys) | _, _ => None end
  end.
Definition obind {A B} (x : option A) (f : A -> option B) : option B :=
  match x with Some v => f v | None => None end.
Notation "'let?' x ':=' p 'in' q" := (obind p (fun x => q))
  (at level 200, x pattern, p at level 100, q at level 200).
Definition empty_component_store : store_record :=
  {| s_funcs := []; s_tables := []; s_mems := [];
     s_globals := []; s_elems := []; s_datas := [] |}.
Definition core_function_type (s : store_record) (addr : N) : option function_type :=
  match List.nth_error s.(s_funcs) (N.to_nat addr) with
  | Some (FC_func_native ft _ _) => Some ft | _ => None end.
Definition function_type_eqb (a b : function_type) : bool :=
  eqtype.eq_op a b.

(** Scalar canonical lowering is executable as a core trampoline. Each argument
    is passed in order, and WasmCert's return handling preserves result order.
    Spec: CanonicalABI.md#canon-lower *)
Definition lower_trampoline (f : scalar_func) : funcinst :=
  let ft := flatten_type f.(scalar_signature) in
  let inst := Build_moduleinst [ft] [f.(scalar_address)] [] [] [] [] [] [] in
  FC_func_native ft inst
    {| modfunc_type := 0; modfunc_locals := [];
       modfunc_body :=
         (List.map (fun i => BI_local_get (N.of_nat i))
           (List.seq 0 (List.length f.(scalar_signature).(cf_params))) ++ [BI_call 0])%list |}.
Definition allocate_lower (s : store_record) (f : scalar_func) : store_record * N :=
  ({| s_funcs := (s.(s_funcs) ++ [lower_trampoline f])%list;
      s_tables := s.(s_tables); s_mems := s.(s_mems);
      s_globals := s.(s_globals); s_elems := s.(s_elems); s_datas := s.(s_datas) |},
   N.of_nat (List.length s.(s_funcs))).

(** Only function-only, memory-free modules without start/data/element effects
    are admitted. WasmCert still validates their bodies and import types. *)
Definition memory_free_module (m : module) : bool :=
  match m.(mod_tables), m.(mod_mems), m.(mod_globals), m.(mod_elems),
        m.(mod_datas), m.(mod_start) with
  | [], [], [], [], [], None =>
      List.forallb (fun f => List.forallb (fun i => match i with
        | BI_local_get _ | BI_call _ | BI_const_num (VAL_int32 _)
        | BI_binop T_i32 (Binop_i _) => true
        | _ => false end) f.(modfunc_body)) m.(mod_funcs) &&
      List.forallb (fun i => match i.(imp_desc) with MID_func _ => true | _ => false end)
        m.(mod_imports) &&
      List.forallb (fun e => match e.(modexp_desc) with MED_func _ => true | _ => false end)
        m.(mod_exports)
  | _, _, _, _, _, _ => false end.
Definition import_core (env : runtime_env) (args : list (string * N))
  (i : module_import) : option extern_value :=
  let name := String.string_of_list_byte i.(imp_module) in
  let field := String.string_of_list_byte i.(imp_name) in
  let? idx := named name args in
  match index_item SortCoreInstance idx env, i.(imp_desc) with
  | Some (RCoreInstance es), MID_func _ =>
      let? addr := named field es in Some (EV_func addr)
  | _, _ => None end.
Definition exports_core (f : frame) : option core_exports :=
  traverse (fun e => match e.(exportinst_val) with
    | EV_func addr => Some (String.string_of_list_byte e.(exportinst_name),addr)
    | _ => None end) f.(f_inst).(inst_exports).
Definition instantiate_core (s : store_record) (env : runtime_env)
  (d : core_instance) : option (store_record * core_exports) :=
       match d with
  | CoreInstantiate idx args =>
      match index_item SortCoreModule idx env with
      | Some (RModule m) =>
          if memory_free_module m then
          let? imps := traverse (import_core env args) m.(mod_imports) in
          match interp_instantiate tt s m imps with
          | (Some (_,s',f,[]),_) =>
              let? es := exports_core f in Some (s',es)
          | _ => None end
          else None
      | _ => None end
  | CoreFromExports es =>
      let? fs := traverse (fun '(name,k,idx) =>
        match k,index_item SortCoreFunc idx env with
        | SortCoreFunc,Some (RCoreFunc addr) => Some (name,addr)
        | _,_ => None end) es in Some (s,fs)
  end.
Definition resolve_component_args (env : runtime_env)
  (args : list (string * sort * N)) : option function_exports :=
  traverse (fun '(name,k,idx) =>
    match k,index_item SortFunc idx env with
    | SortFunc,Some (RFunc f) => Some (name,f)
    | _,_ => None end) args.

(** Fuel bounds both nested instantiation and declaration traversal.
    This is an executor for the stated subset, not a full validator: full
    name/type uniqueness and canonical reentrancy validation remain separate. *)
Fixpoint instantiate_decls (fuel : nat) (s : store_record)
  (env : runtime_env) (exports imports : function_exports)
  (ds : list component_decl) : option (store_record * function_exports) :=
  match fuel,ds with
  | _,[] => Some (s,exports)
  | O,_ => None
  | S fuel',d :: rest =>
    let step : option (store_record * runtime_env * function_exports) :=
      match d with
       | DeclCoreModule m => Some (s,add_item SortCoreModule (RModule m) env,exports)
       | DeclCustom _ _ => Some (s,env,exports)
      | DeclCoreInstance ci =>
          let? (s',es) := instantiate_core s env ci in
          Some (s',add_item SortCoreInstance (RCoreInstance es) env,exports)
      | DeclComponent c => Some (s,add_item SortComponent (RComponent c) env,exports)
      | DeclType (CTFunc ft) =>
          if scalar_type ft then Some (s,add_item SortType (RType ft) env,exports) else None
      | DeclImport (name,CTR SortFunc idx) =>
          let? f := named name imports in
          match index_item SortType idx env with
          | Some (RType ft) =>
              if scalar_signature_matches ft f.(scalar_signature)
              then Some (s,add_item SortFunc (RFunc f) env,exports) else None
          | _ => None end
      | DeclInstance (ComponentInstantiate idx args) =>
          match index_item SortComponent idx env with
          | Some (RComponent (Build_component inner)) =>
              let? args' := resolve_component_args env args in
              let? (s',es) := instantiate_decls fuel' s [] [] args' inner in
              Some (s',add_item SortInstance (RInstance es) env,exports)
          | _ => None end
      | DeclInstance (ComponentFromExports es) =>
          let? fs := resolve_component_args env es in
          Some (s,add_item SortInstance (RInstance fs) env,exports)
      | DeclAlias (AliasCoreExport SortCoreFunc idx name) =>
          match index_item SortCoreInstance idx env with
          | Some (RCoreInstance es) =>
              let? addr := named name es in
              Some (s,add_item SortCoreFunc (RCoreFunc addr) env,exports)
          | _ => None end
      | DeclAlias (AliasExport SortFunc idx name) =>
          match index_item SortInstance idx env with
          | Some (RInstance es) =>
              let? f := named name es in Some (s,add_item SortFunc (RFunc f) env,exports)
          | _ => None end
      | DeclCanon (CanonLift idx [] t) =>
          match index_item SortCoreFunc idx env,index_item SortType t env with
          | Some (RCoreFunc addr),Some (RType ft) =>
              let? coreft := core_function_type s addr in
              if function_type_eqb coreft (flatten_type ft) then
                Some (s,add_item SortFunc
                  (RFunc {| scalar_signature := ft; scalar_address := addr |}) env,exports)
              else None
          | _,_ => None end
      | DeclCanon (CanonLower idx []) =>
          match index_item SortFunc idx env with
          | Some (RFunc f) =>
              (* Only imported functions can be lowered in this acyclic subset.
                 Lowering a local lift can create component reentry, which
                 needs the full canonical ABI instance flags. *)
              if List.existsb (fun p => N.eqb (snd p).(scalar_address) f.(scalar_address)) imports then
                let '(s',addr) := allocate_lower s f in
                Some (s',add_item SortCoreFunc (RCoreFunc addr) env,exports)
              else None
          | _ => None end
      | DeclExport (name,SortFunc,idx,None) =>
          match index_item SortFunc idx env with
          | Some (RFunc f) =>
              Some (s,add_item SortFunc (RFunc f) env,(exports ++ [(name,f)])%list)
          | _ => None end
      | _ => None end in
    let? (s',env',exports') := step in
    instantiate_decls fuel' s' env' exports' imports rest
  end.
Definition instantiate_component (fuel : nat) (c : component) :=
  let '(Build_component ds) := c in
  instantiate_decls fuel empty_component_store [] [] [] ds.

(** Calls run actual WasmCert configurations, with checked u32 inputs/results.
    This memory-free subset cannot mutate a store. *)
Definition invoke_scalar (fuel : nat) (s : store_record)
  (f : scalar_func) (args : list N) : option (list N) :=
  if Nat.eqb (List.length args) (List.length f.(scalar_signature).(cf_params)) then
  let? vs := traverse lower_u32 args in
  match run_multi_step_raw no_host_call_correct tt fuel s empty_frame
    (operations.v_to_e_list vs ++ [AI_invoke f.(scalar_address)])%list with
  | inl _ => None
  | inr results =>
      if Nat.eqb (List.length results) (List.length f.(scalar_signature).(cf_results))
      then traverse lift_u32 results else None
  end else None.
Definition run_component_export (fuel : nat) (c : component)
  (name : string) (args : list N) : option (list N) :=
  let? (s,es) := instantiate_component fuel c in
  let? f := named name es in invoke_scalar fuel s f args.
Definition run_component_binary (fuel : nat) (input name : string)
  (args : list N) : option (list N) :=
  match run_parse_component_str input with
  | inl c => run_component_export fuel c name args
  | inr _ => None end.
