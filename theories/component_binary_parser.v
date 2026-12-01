(** Ordered component binary parsing for the pinned component-model grammar.
    Unsupported syntax is an error; no declaration is replaced by a placeholder.
    Rust: wasm-tools@cdc92a8/crates/wasmparser/src/readers/component/
    Spec: component-model@9a183e5/design/mvp/Binary.md *)
From Stdlib Require Import String List NArith ZArith DecimalString.
From compcert Require Import Integers.
From Wasm Require Import datatypes binary_format_parser pp utf8.
From wasmcomponents Require Import component_ast.
Import ListNotations.
Open Scope N_scope.
Open Scope string_scope.
Open Scope N_scope.

Definition component_result (A : Type) : Type := A + string.
Definition component_ok {A} (x : A) : component_result A := inl x.
Definition component_err {A} (msg : string) : component_result A := inr msg.
Definition parser (A : Type) := list byte -> option (A * list byte).
Definition bind {A B} (p : parser A) (f : A -> parser B) : parser B :=
  fun bs => match p bs with Some (x, rest) => f x rest | None => None end.
Definition pure {A} (x : A) : parser A := fun bs => Some (x, bs).
Notation "'letp' x ':=' p 'in' q" := (bind p (fun x => q))
  (at level 200, x pattern, p at level 100, q at level 200).

(** u32 LEB128: reject overflow in the fifth byte, including overlong encodings.
    Non-minimal but in-range encodings remain legal.
    Rust: wasmparser/src/binary_reader.rs *)
Fixpoint parse_u32leb_aux (fuel : nat) (shift acc : N) : parser N :=
  fun bs =>
    match fuel, bs with
    | S fuel', b :: rest =>
        let v := Z.to_N (Byte.unsigned b) in
        if (N.eqb shift 28 && N.leb 16 v)%bool then None else
        let acc' := acc + N.shiftl (v mod 128) shift in
        if v <? 128 then Some (acc', rest)
        else parse_u32leb_aux fuel' (shift + 7) acc' rest
    | _, _ => None
    end.
Definition parse_u32leb : parser N := parse_u32leb_aux 5 0 0.
Definition parse_byte : parser N :=
  fun bs => match bs with
  | b :: rest => Some (Z.to_N (Byte.unsigned b), rest)
  | [] => None end.
Definition expect (n : N) : parser unit :=
  letp b := parse_byte in fun rest =>
    if N.eqb b n then Some (tt, rest) else None.
Definition split_bytes (n : N) (bs : list byte) :=
  if Nat.leb (N.to_nat n) (List.length bs)
  then Some (List.firstn (N.to_nat n) bs, List.skipn (N.to_nat n) bs)
  else None.

(** Vectors are bounded by remaining bytes before recursion. Every element
    parser used here consumes at least one byte, so huge truncated counts fail
    without allocating a count-sized list. *)
Fixpoint parse_items {A} (p : parser A) (n : nat) : parser (list A) :=
  match n with
  | O => pure []
  | S n' => letp x := p in letp xs := parse_items p n' in pure (x :: xs)
  end.
Definition parse_vector {A} (p : parser A) : parser (list A) :=
  letp count := parse_u32leb in fun bs =>
    if Nat.leb (N.to_nat count) (List.length bs)
    then parse_items p (N.to_nat count) bs else None.

(** Names use WasmCert's UTF-8 validity predicate.
    Rust: wasmparser/src/binary_reader.rs#read_string *)
Definition parse_string : parser string :=
  letp len := parse_u32leb in
  letp bytes := split_bytes len in
  fun rest =>
    let chars := List.map byte_of_compcert_byte bytes in
    if utf8_valid chars then Some (String.string_of_list_byte chars, rest) else None.

(** Discriminated external names accept both historical discriminants, as does
    the pinned upstream reader. *)
Definition parse_extern_name : parser string :=
  letp tag := parse_byte in
  if (N.eqb tag 0 || N.eqb tag 1)%bool then parse_string else fun _ => None.

Definition parse_core_sort : parser sort :=
  letp b := parse_byte in
  match b with
  | 0 => pure SortCoreFunc | 1 => pure SortCoreTable
  | 4 => pure SortCoreTag | 32 => pure SortCoreFuncExact
   | 2 => pure SortCoreMemory | 3 => pure SortCoreGlobal
  | _ => fun _ => None end.
Definition parse_component_sort : parser sort :=
  letp b := parse_byte in
  match b with
  | 0 => letp _ := expect 17 in pure SortCoreModule
  | 1 => pure SortFunc | 2 => pure SortValue | 3 => pure SortType
  | 4 => pure SortComponent | 5 => pure SortInstance
  | _ => fun _ => None end.
Definition parse_core_arg : parser (string * N) :=
  letp name := parse_string in letp _ := expect 18 in
  letp idx := parse_u32leb in pure (name, idx).
Definition parse_core_export : parser (string * sort * N) :=
  letp name := parse_string in letp kind := parse_core_sort in
  letp idx := parse_u32leb in pure (name, kind, idx).
Definition parse_component_arg : parser (string * sort * N) :=
  letp name := parse_string in letp kind := parse_component_sort in
  letp idx := parse_u32leb in pure (name, kind, idx).
Definition parse_instance_export : parser (string * sort * N) :=
  letp name := parse_extern_name in letp kind := parse_component_sort in
  letp idx := parse_u32leb in pure (name, kind, idx).
Definition parse_core_instance : parser core_instance :=
  letp tag := parse_byte in
  match tag with
  | 0 => letp idx := parse_u32leb in
         letp args := parse_vector parse_core_arg in pure (CoreInstantiate idx args)
  | 1 => letp es := parse_vector parse_core_export in pure (CoreFromExports es)
  | _ => fun _ => None end.
Definition parse_instance : parser instance :=
  letp tag := parse_byte in
  match tag with
  | 0 => letp idx := parse_u32leb in
         letp args := parse_vector parse_component_arg in pure (ComponentInstantiate idx args)
  | 1 => letp es := parse_vector parse_instance_export in pure (ComponentFromExports es)
  | _ => fun _ => None end.

(** Alias sort interpretation depends on its target (core, component, outer).
    Rust: wasmparser/src/readers/component/aliases.rs *)
Definition parse_alias : parser alias :=
  letp b := parse_byte in
  letp second := (if N.eqb b 0 then parse_byte else pure 256) in
  letp target := parse_byte in
  let kind :=
    match b, second, target with
    | 0, 0, 1 => Some SortCoreFunc | 0, 1, 1 => Some SortCoreTable
    | 0, 2, 1 => Some SortCoreMemory | 0, 3, 1 => Some SortCoreGlobal
    | 0, 4, 1 => Some SortCoreTag | 0, 32, 1 => Some SortCoreFuncExact
    | 0, 17, 0 => Some SortCoreModule
    | 1, _, 0 => Some SortFunc | 2, _, 0 => Some SortValue
    | 3, _, 0 => Some SortType | 4, _, 0 => Some SortComponent
    | 5, _, 0 => Some SortInstance
    | 0, 16, 2 => Some SortCoreType | 0, 17, 2 => Some SortCoreModule
    | 3, _, 2 => Some SortType | 4, _, 2 => Some SortComponent
    | _, _, _ => None end in
  match kind with
  | None => fun _ => None
  | Some k =>
      letp idx := parse_u32leb in
      match target with
      | 0 => letp name := parse_string in pure (AliasExport k idx name)
      | 1 => letp name := parse_string in pure (AliasCoreExport k idx name)
      | 2 => letp item := parse_u32leb in pure (AliasOuter k idx item)
      | _ => fun _ => None end
  end.

(** Embedded interface types, including recursive groups. See
    submodules/wasm-tools/crates/wasmparser/src/readers/core/types.rs and
    component/types.rs. A module type is a declaration, not a core module. *)
Definition failp {A} : parser A := fun _ => None.
Definition peek : parser N := fun bs => match parse_byte bs with
  | Some (x,_) => Some (x,bs) | None => None end.
Definition parse_bool : parser bool := letp x := parse_byte in
  match x with 0 => pure false | 1 => pure true | _ => failp end.
Definition optional {A} (p : parser A) : parser (option A) :=
  letp yes := parse_bool in if yes then letp x := p in pure (Some x) else pure None.
Definition after_tag {A} (tag : N) (p : parser A) : parser (option A) :=
  letp b := peek in if N.eqb b tag then letp _ := parse_byte in letp x := p in pure (Some x) else pure None.
(** Nonnegative s33 type index: a final sign bit must be clear. *)
Fixpoint index_leb (fuel : nat) (shift acc : N) : parser N :=
  match fuel with O => failp | S f => letp b := parse_byte in
    if (N.eqb shift 28 && N.leb 16 b)%bool then failp else
    let n := acc + N.shiftl (b mod 128) shift in
    if b <? 64 then pure n else if b <? 128 then failp else index_leb f (shift+7) n end.
Definition type_index := index_leb 5 0 0.
Definition abstract_type : parser abstract_heap := letp x := parse_byte in match x with
 | 112 => pure HFunc | 111 => pure HExtern | 110 => pure HAny | 113 => pure HNone
 | 114 => pure HNoExtern | 115 => pure HNoFunc | 109 => pure HEq | 107 => pure HStruct
 | 106 => pure HArray | 108 => pure HI31 | 105 => pure HExn | 116 => pure HNoExn
 | 104 => pure HCont | 117 => pure HNoCont | _ => failp end.
Definition parse_heap : parser heap := letp x := peek in match x with
 | 101 => letp _ := parse_byte in letp t := abstract_type in pure (HAbstract true t)
 | 98 => letp _ := parse_byte in letp i := parse_u32leb in pure (HExact i)
 | _ => if (N.leb 104 x && N.leb x 117)%bool then letp t := abstract_type in pure (HAbstract false t)
        else letp i := type_index in pure (HConcrete i) end.
Definition parse_ref : parser ref_type := letp x := peek in match x with
 | 99 | 100 => letp _ := parse_byte in letp h := parse_heap in pure (RefType (N.eqb x 99) h)
 | 98 => failp | _ => letp h := parse_heap in pure (RefType true h) end.
Definition parse_core_val : parser val_type := letp x := peek in match x with
 | 127 => letp _ := parse_byte in pure VI32 | 126 => letp _ := parse_byte in pure VI64
 | 125 => letp _ := parse_byte in pure VF32 | 124 => letp _ := parse_byte in pure VF64
 | 123 => letp _ := parse_byte in pure VV128 | _ => letp r := parse_ref in pure (VRef r) end.
Definition parse_field : parser field := letp x := peek in
 letp t := (match x with 120 => letp _ := parse_byte in pure Packed8
 | 119 => letp _ := parse_byte in pure Packed16 | _ => letp v := parse_core_val in pure (Unpacked v) end) in
 letp m := parse_bool in pure (Field t m).
Definition parse_subtype : parser subtype := letp tag := peek in
 let sub := (N.eqb tag 79 || N.eqb tag 80)%bool in
 letp sup := (if sub then letp _ := parse_byte in letp xs := parse_vector parse_u32leb in
   match xs with [] => pure None | [i] => pure (Some i) | _ => failp end else pure None) in
 letp shared := after_tag 101 (pure tt) in letp describes := after_tag 76 parse_u32leb in
 letp descriptor := after_tag 77 parse_u32leb in letp kind := parse_byte in
 letp body := (match kind with
 | 96 => letp ps := parse_vector parse_core_val in letp rs := parse_vector parse_core_val in pure (CFunction ps rs)
 | 94 => letp f := parse_field in pure (CArray f) | 95 => letp fs := parse_vector parse_field in pure (CStruct fs)
 | 93 => letp i := type_index in pure (CContinuation i) | _ => failp end) in
 pure (SubType (negb (N.eqb tag 80)) sup (if shared then true else false) describes descriptor body).
Definition parse_group : parser rec_group := letp b := peek in if N.eqb b 78
 then letp _ := parse_byte in letp ts := parse_vector parse_subtype in pure (Explicit ts)
 else letp t := parse_subtype in pure (Implicit t).
Fixpoint u64leb (fuel : nat) (shift acc : N) : parser N := match fuel with O => failp
 | S f => letp b := parse_byte in if (N.eqb shift 63 && N.leb 2 b)%bool then failp else
 let n := acc + N.shiftl (b mod 128) shift in if b <? 128 then pure n else u64leb f (shift+7) n end.
Definition limits_of flags : parser core_limits :=
 let size := if N.testbit flags 2 then u64leb 10 0 0 else parse_u32leb in
 letp lo := size in letp hi := (if N.testbit flags 0 then letp n := size in pure (Some n) else pure None) in
 pure (CoreLimits (N.testbit flags 2) (N.testbit flags 1) lo hi).
Definition parse_extern_type : parser extern_type := letp b := parse_byte in match b with
 | 0 | 32 => letp i := parse_u32leb in pure (EFunction (N.eqb b 32) i)
 | 1 => letp r := parse_ref in letp flags := parse_byte in if flags <? 8 then letp lim := limits_of flags in pure (ETable r lim) else failp
 | 2 => letp flags := parse_byte in if flags <? 16 then letp lim := limits_of flags in
   letp page := (if N.testbit flags 3 then letp n := parse_u32leb in if n <? 64 then pure (Some n) else failp else pure None) in pure (EMemory lim page) else failp
 | 3 => letp t := parse_core_val in letp flags := parse_byte in if flags <? 4 then pure (EGlobal t (N.testbit flags 0) (N.testbit flags 1)) else failp
 | 4 => letp _ := expect 0 in letp i := parse_u32leb in pure (ETag i) | _ => failp end.
Definition parse_module_member : parser module_member := letp b := parse_byte in match b with
 | 0 => letp m := parse_string in letp n := parse_string in letp t := parse_extern_type in pure (MImport m n t)
 | 1 => letp g := parse_group in pure (MType g)
 | 2 => letp _ := expect 16 in letp _ := expect 1 in letp d := parse_u32leb in letp i := parse_u32leb in pure (MOuterType d i)
 | 3 => letp n := parse_string in letp t := parse_extern_type in pure (MExport n t) | _ => failp end.
Definition parse_core_type : parser core_type := letp b := peek in match b with
 | 80 => letp _ := parse_byte in letp ms := parse_vector parse_module_member in pure (CoreModuleType ms)
 | 0 => letp _ := parse_byte in letp t := peek in if N.eqb t 80 then letp g := parse_group in pure (CoreRec g) else failp
 | _ => letp g := parse_group in pure (CoreRec g) end.

(** Component value and defined type syntax, including signed-LEB indices.
    Rust: wasmparser/src/readers/component/types.rs *)
Definition primitive_valtype tag : parser component_valtype :=
  match tag with
  | 127 => pure CVBool | 126 => pure CVS8 | 125 => pure CVU8
  | 124 => pure CVS16 | 123 => pure CVU16 | 122 => pure CVS32
  | 121 => pure CVU32 | 120 => pure CVS64 | 119 => pure CVU64
  | 118 => pure CVF32 | 117 => pure CVF64 | 116 => pure CVChar
   | 115 => pure CVString
   | 100 => pure CVErrorContext | _ => failp end.
Definition parse_valtype : parser component_valtype := letp tag := peek in
  if (N.eqb tag 100 || (N.leb 115 tag && N.leb tag 127))%bool
  then letp _ := parse_byte in primitive_valtype tag
  else letp i := type_index in pure (CVIndex i).
Definition parse_param : parser (string * component_valtype) :=
  letp name := parse_string in letp t := parse_valtype in pure (name, t).
Definition parse_results : parser (list (string * component_valtype)) :=
  letp tag := parse_byte in
  match tag with
  | 0 => letp t := parse_valtype in pure [("", t)]
  | 1 => letp _ := expect 0 in pure []
  | _ => fun _ => None end.
Definition parse_optional_valtype : parser (option component_valtype) :=
  letp tag := parse_byte in match tag with
  | 0 => pure None | 1 => letp t := parse_valtype in pure (Some t)
  | _ => fun _ => None end.
Definition parse_defined_type (tag : N) : parser component_type :=
  match tag with
  | 109 => letp cases := parse_vector parse_string in pure (CTDefined (CVEnum cases))
  | 106 => letp ok := parse_optional_valtype in letp err := parse_optional_valtype in
           pure (CTDefined (CVResult ok err))
  | 114 => letp fields := parse_vector parse_param in pure (CTDefined (CVRecord fields))
  | 113 => letp cases := parse_vector (letp n := parse_string in letp t := parse_optional_valtype in letp _ := expect 0 in pure (n,t)) in pure (CTDefined (CVVariant cases))
  | 112 => letp t := parse_valtype in pure (CTDefined (CVList t))
  | 99 => letp k := parse_valtype in letp v := parse_valtype in pure (CTDefined (CVMap k v))
  | 111 => letp ts := parse_vector parse_valtype in pure (CTDefined (CVTuple ts))
  | 110 => letp ns := parse_vector parse_string in pure (CTDefined (CVFlags ns))
  | 107 => letp t := parse_valtype in pure (CTDefined (CVOption t))
  | 105 => letp i := parse_u32leb in pure (CTDefined (CVOwn i))
  | 104 => letp i := parse_u32leb in pure (CTDefined (CVBorrow i))
  | 103 => letp t := parse_valtype in letp n := parse_u32leb in pure (CTDefined (CVFixedList t n))
  | 102 => letp t := parse_optional_valtype in pure (CTDefined (CVStream t))
  | 101 => letp t := parse_optional_valtype in pure (CTDefined (CVFuture t))
  | _ => letp t := primitive_valtype tag in pure (CTDefined t) end.
Definition parse_typeref : parser component_typeref :=
  letp kind := parse_component_sort in
  match kind with
  | SortCoreModule | SortFunc | SortInstance | SortComponent =>
       letp idx := parse_u32leb in pure (CTR kind idx)
  | SortType => letp bound := parse_byte in match bound with
    | 0 => letp i := parse_u32leb in pure (CTR SortType i) | 1 => pure CTRSubResource | _ => failp end
  | SortValue => letp t := parse_valtype in pure (CTRValue t) | _ => failp end.
Definition parse_import : parser import :=
  letp name := parse_extern_name in letp t := parse_typeref in pure (name, t).
Fixpoint parse_type_depth (fuel : nat) : parser component_type := match fuel with
 | O => failp | S f => letp tag := parse_byte in match tag with
 | 63 => letp rep := parse_core_val in letp d := optional parse_u32leb in pure (CTResource rep d)
 | 64 | 67 => letp ps := parse_vector parse_param in letp rs := parse_results in
   let ft := {| cf_params := ps; cf_results := rs |} in pure (if N.eqb tag 64 then CTFunc ft else CTAsyncFunc ft)
 | 65 | 66 => letp members := parse_vector (letp k := parse_byte in match k with
   | 0 => letp t := parse_core_type in pure (CTDCore t)
   | 1 => letp t := parse_type_depth f in pure (CTDDefine t)
   | 2 => letp a := parse_alias in pure (CTDAlias a)
   | 3 => if N.eqb tag 65 then letp imp := parse_import in pure (CTDImport (fst imp) (snd imp)) else failp
   | 4 => letp n := parse_extern_name in letp t := parse_typeref in pure (CTDExport n t)
   | _ => failp end) in pure (if N.eqb tag 65 then CTComponent members else CTInstance members)
 | _ => parse_defined_type tag end end.
Definition parse_component_type : parser component_type := fun bs => parse_type_depth (List.length bs) bs.
Definition parse_export : parser export :=
  letp name := parse_extern_name in letp kind := parse_component_sort in
  letp idx := parse_u32leb in letp tag := parse_byte in
  match tag with
  | 0 => pure (name, kind, idx, None)
  | 1 => letp t := parse_typeref in pure (name, kind, idx, Some t)
  | _ => fun _ => None end.
Definition parse_canonopt : parser canonopt :=
  letp tag := parse_byte in
  match tag with
  | 0 => pure (CanonOptStringEncoding StringEncodingUtf8)
  | 1 => pure (CanonOptStringEncoding StringEncodingUtf16)
  | 2 => pure (CanonOptStringEncoding StringEncodingCompactUtf16)
  | 3 => letp idx := parse_u32leb in pure (CanonOptMemory idx)
  | 4 => letp idx := parse_u32leb in pure (CanonOptRealloc idx)
  | 5 => letp idx := parse_u32leb in pure (CanonOptPostReturn idx)
  | 6 => pure CanonOptAsync | 7 => letp idx := parse_u32leb in pure (CanonOptCallback idx)
  | 8 => letp idx := parse_u32leb in pure (CanonOptCoreType idx) | 9 => pure CanonOptGc
  | _ => fun _ => None end.
Definition parse_result_option : parser (option component_valtype) := letp rs := parse_results in
  match rs with [] => pure None | [(_,t)] => pure (Some t) | _ => failp end.
Definition parse_canon : parser canon :=
  letp tag := parse_byte in
  match tag with
  | 0 => letp _ := expect 0 in letp idx := parse_u32leb in
         letp opts := parse_vector parse_canonopt in
         letp t := parse_u32leb in pure (CanonLift idx opts t)
  | 1 => letp _ := expect 0 in letp idx := parse_u32leb in
         letp opts := parse_vector parse_canonopt in pure (CanonLower idx opts)
  | 2 => letp idx := parse_u32leb in pure (CanonResourceNew idx)
  | 3 => letp idx := parse_u32leb in pure (CanonResourceDrop idx)
  | 4 => letp idx := parse_u32leb in pure (CanonResourceRep idx)
  | 7 => letp resource := parse_u32leb in pure (CanonResourceDropAsync resource)
  | 64 => letp func_ty_index := parse_u32leb in pure (CanonThreadSpawnRef func_ty_index)
  | 65 => letp func_ty_index := parse_u32leb in letp table_index := parse_u32leb in pure (CanonThreadSpawnIndirect func_ty_index table_index)
  | 66 => pure (CanonThreadAvailableParallelism)
  | 36 => pure (CanonBackpressureInc)
  | 37 => pure (CanonBackpressureDec)
  | 9 => letp result := parse_result_option in letp options := parse_vector parse_canonopt in pure (CanonTaskReturn result options)
  | 5 => pure (CanonTaskCancel)
  | 10 => letp _ := expect 127 in letp slot := parse_u32leb in pure (CanonContextGet slot)
  | 11 => letp _ := expect 127 in letp slot := parse_u32leb in pure (CanonContextSet slot)
  | 12 => letp cancellable := parse_bool in pure (CanonThreadYield cancellable)
  | 13 => pure (CanonSubtaskDrop)
  | 6 => letp asynchronous := parse_bool in pure (CanonSubtaskCancel asynchronous)
  | 14 => letp ty := parse_u32leb in pure (CanonStreamNew ty)
  | 15 => letp ty := parse_u32leb in letp options := parse_vector parse_canonopt in pure (CanonStreamRead ty options)
  | 16 => letp ty := parse_u32leb in letp options := parse_vector parse_canonopt in pure (CanonStreamWrite ty options)
  | 17 => letp ty := parse_u32leb in letp asynchronous := parse_bool in pure (CanonStreamCancelRead ty asynchronous)
  | 18 => letp ty := parse_u32leb in letp asynchronous := parse_bool in pure (CanonStreamCancelWrite ty asynchronous)
  | 19 => letp ty := parse_u32leb in pure (CanonStreamDropReadable ty)
  | 20 => letp ty := parse_u32leb in pure (CanonStreamDropWritable ty)
  | 21 => letp ty := parse_u32leb in pure (CanonFutureNew ty)
  | 22 => letp ty := parse_u32leb in letp options := parse_vector parse_canonopt in pure (CanonFutureRead ty options)
  | 23 => letp ty := parse_u32leb in letp options := parse_vector parse_canonopt in pure (CanonFutureWrite ty options)
  | 24 => letp ty := parse_u32leb in letp asynchronous := parse_bool in pure (CanonFutureCancelRead ty asynchronous)
  | 25 => letp ty := parse_u32leb in letp asynchronous := parse_bool in pure (CanonFutureCancelWrite ty asynchronous)
  | 26 => letp ty := parse_u32leb in pure (CanonFutureDropReadable ty)
  | 27 => letp ty := parse_u32leb in pure (CanonFutureDropWritable ty)
  | 28 => letp options := parse_vector parse_canonopt in pure (CanonErrorContextNew options)
  | 29 => letp options := parse_vector parse_canonopt in pure (CanonErrorContextDebugMessage options)
  | 30 => pure (CanonErrorContextDrop)
  | 31 => pure (CanonWaitableSetNew)
  | 32 => letp cancellable := parse_bool in letp memory := parse_u32leb in pure (CanonWaitableSetWait cancellable memory)
  | 33 => letp cancellable := parse_bool in letp memory := parse_u32leb in pure (CanonWaitableSetPoll cancellable memory)
  | 34 => pure (CanonWaitableSetDrop)
  | 35 => pure (CanonWaitableJoin)
  | 38 => pure (CanonThreadIndex)
  | 39 => letp func_ty_index := parse_u32leb in letp table_index := parse_u32leb in pure (CanonThreadNewIndirect func_ty_index table_index)
  | 40 => letp cancellable := parse_bool in pure (CanonThreadSuspendToSuspended cancellable)
  | 41 => letp cancellable := parse_bool in pure (CanonThreadSuspend cancellable)
  | 44 => letp cancellable := parse_bool in pure (CanonThreadSuspendTo cancellable)
  | 42 => pure (CanonThreadUnsuspend)
  | 43 => letp cancellable := parse_bool in pure (CanonThreadYieldToSuspended cancellable)
  | _ => fun _ => None end.
Definition parse_start : parser start :=
  letp f := parse_u32leb in letp args := parse_vector parse_u32leb in
  letp results := parse_u32leb in
  pure {| start_func := f; start_args := args; start_results := results |}.

(** A section must be consumed completely. *)
Definition finish {A} (p : parser A) (bs : list byte) : component_result A :=
  match p bs with
  | Some (x, []) => inl x
  | _ => inr "malformed or unsupported component declaration"
  end.
Definition parse_preamble (bs : list byte) : component_result (list byte) :=
  match parse_items parse_byte 8 bs with
  | Some ([0;97;115;109;13;0;1;0], rest) => inl rest
  | _ => inr "invalid preamble: expected 00 61 73 6d 0d 00 01 00" end.

(** [end_pos] is the absolute exclusive end of the enclosing component. This
    lets a diagnostic identify the exact core binary even inside nested components. *)
Fixpoint parse_sections_aux (fuel : nat) (bs : list byte)
  (seen_start : bool) (end_pos : N) : component_result (list component_decl) :=
  match bs, fuel with
  | [], _ => inl []
  | _, O => inr "component parser fuel exhausted"
  | sid :: tail, S fuel' =>
      match parse_u32leb tail with
      | None => inr "malformed u32 LEB128 section length"
      | Some (len, after_len) =>
        match split_bytes len after_len with
        | None => inr "section length exceeds remaining bytes"
        | Some (payload, rest) =>
          let tag := Z.to_N (Byte.unsigned sid) in
          let parsed :=
            match tag with
            | 0 => match parse_string payload with
                   | Some (name,data) => inl [DeclCustom name data]
                   | None => inr "malformed custom section" end
            | 1 => match run (List.map byte_of_compcert_byte payload) (fun _ => parse_module) with
                   | Some m => inl [DeclCoreModule m]
                   | None =>
                     let show n := NilZero.string_of_uint (N.to_uint n) in
                     inr ("embedded core module at byte " ++ show (end_pos - N.of_nat (List.length rest) - len) ++
                       " (length " ++ show len ++ "): malformed binary or feature outside WasmCert's WebAssembly 2.0 + tail-call profile; check the extracted module with wasm-tools validate --features=wasm2,tail-call")%string end
            | 2 => finish (letp xs := parse_vector parse_core_instance in
                           pure (List.map DeclCoreInstance xs)) payload
            | 3 => finish (letp xs := parse_vector parse_core_type in pure (List.map DeclCoreType xs)) payload
            | 4 => match parse_preamble payload with
                   | inr e => inr e
                   | inl inner => match parse_sections_aux fuel' inner false (end_pos - N.of_nat (List.length rest)) with
                     | inl ds => inl [DeclComponent (Build_component ds)]
                     | inr e => inr e end end
            | 5 => finish (letp xs := parse_vector parse_instance in pure (List.map DeclInstance xs)) payload
            | 6 => finish (letp xs := parse_vector parse_alias in pure (List.map DeclAlias xs)) payload
            | 7 => finish (letp xs := parse_vector parse_component_type in pure (List.map DeclType xs)) payload
            | 8 => finish (letp xs := parse_vector parse_canon in pure (List.map DeclCanon xs)) payload
            | 9 => if seen_start then inr "duplicate component start" else
                   finish (letp s := parse_start in pure [DeclStart s]) payload
            | 10 => finish (letp xs := parse_vector parse_import in pure (List.map DeclImport xs)) payload
            | 11 => finish (letp xs := parse_vector parse_export in pure (List.map DeclExport xs)) payload
            | _ => inr "unsupported component section" end in
          match parsed with
          | inr e => inr e
          | inl ds => match parse_sections_aux fuel' rest (seen_start || N.eqb tag 9)%bool end_pos with
                     | inr e => inr e | inl more => inl (ds ++ more)%list end
          end
        end
      end
  end.
Definition run_parse_component (bs : list byte) : component_result component :=
  match parse_preamble bs with
  | inr e => inr e
  | inl rest => match parse_sections_aux (List.length rest) rest false (N.of_nat (List.length rest) + 8) with
                | inl ds => inl (Build_component ds) | inr e => inr e end
  end.
Definition run_parse_component_str (s : string) : component_result component :=
  run_parse_component (List.map compcert_byte_of_byte (String.list_byte_of_string s)).
