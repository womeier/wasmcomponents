(** Core type declarations *in a component interface*. Embedded core modules
    still use WasmCert's [module]. The interface grammar also includes newer
    core proposals (GC, typed references, continuations, shared types).
    Spec: https://github.com/WebAssembly/component-model/blob/9a183e56/design/mvp/Binary.md
    Readers: submodules/wasm-tools/crates/wasmparser/src/readers/{component,core}/types.rs *)
From Stdlib Require Import List String NArith.

Inductive abstract_heap :=
  | HFunc | HExtern | HAny | HNone | HNoExtern | HNoFunc | HEq | HStruct
  | HArray | HI31 | HExn | HNoExn | HCont | HNoCont.
Inductive heap :=
  | HAbstract (shared : bool) (t : abstract_heap)
  | HConcrete (idx : N) | HExact (idx : N).
Record ref_type := RefType { nullable : bool; heap_type : heap }.
Inductive val_type :=
  | VI32 | VI64 | VF32 | VF64 | VV128 | VRef (r : ref_type).
Inductive storage_type := Packed8 | Packed16 | Unpacked (v : val_type).
Record field := Field { storage : storage_type; mutable_field : bool }.
Inductive composite :=
  | CFunction (params results : list val_type) | CArray (f : field)
  | CStruct (fields : list field) | CContinuation (idx : N).
Record subtype := SubType {
  final_type : bool; supertype : option N; shared_type : bool;
  describes : option N; descriptor : option N; body : composite
}.
Inductive rec_group := Implicit (t : subtype) | Explicit (types : list subtype).
Record core_limits := CoreLimits {
  wide : bool; shared_limit : bool; minimum : N; maximum : option N
}.
Inductive extern_type :=
  | EFunction (exact : bool) (idx : N)
  | ETable (element : ref_type) (limits : core_limits)
  | EMemory (limits : core_limits) (page_log2 : option N)
  | EGlobal (ty : val_type) (mutable shared : bool)
  | ETag (signature : N).
Inductive module_member :=
  | MImport (modname name : string) (ty : extern_type)
  | MType (group : rec_group) | MOuterType (depth idx : N)
  | MExport (name : string) (ty : extern_type).
Inductive core_type := CoreRec (group : rec_group) | CoreModuleType (members : list module_member).
