(** * Component Abstract Syntax

    Defines the core component syntax tree used by the binary parser and later
    lowering/lifting passes.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wasmparser/src/readers/component/types.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Explainer.md#values}}
    *)

From Stdlib Require Import String List NArith.
Import ListNotations.
From Wasm Require Import datatypes.

From wasmcomponents Require Export component_core_types.

(** ** Canonical string encodings

    The three synchronous canonical string encoding options.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wit-component/src/ast.rs#L1}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Explainer.md#canonical-abi}}
    *)
Inductive string_encoding :=
  | StringEncodingUtf8 | StringEncodingUtf16 | StringEncodingCompactUtf16.

(** ** Component Value Types

    The value type universe for component functions and aggregate types.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wasmparser/src/readers/component/types.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Explainer.md#types}}
    *)
Inductive component_valtype :=
  | CVIndex : N -> component_valtype
  | CVErrorContext
  | CVMap : component_valtype -> component_valtype -> component_valtype
  | CVFixedList : component_valtype -> N -> component_valtype
  | CVStream : option component_valtype -> component_valtype
  | CVFuture : option component_valtype -> component_valtype
  | CVBool
  | CVS8 | CVU8 | CVS16 | CVU16 | CVS32 | CVU32 | CVS64 | CVU64
  | CVF32 | CVF64
  | CVChar | CVString
  | CVList : component_valtype -> component_valtype
  | CVRecord : list (string * component_valtype) -> component_valtype
  | CVTuple : list component_valtype -> component_valtype
  | CVVariant : list (string * option component_valtype) -> component_valtype
  | CVEnum : list string -> component_valtype
  | CVOption : component_valtype -> component_valtype
  | CVResult : option component_valtype -> option component_valtype -> component_valtype
  | CVFlags : list string -> component_valtype
  | CVOwn : typeidx -> component_valtype
  | CVBorrow : typeidx -> component_valtype.

(** ** Component function types

    Function signatures in components, with named parameters and named results.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wit-component/src/ast.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Explainer.md#functions}}
    *)
Record component_functype := {
  cf_params : list (string * component_valtype);
  cf_results : list (string * component_valtype);
}.

(** ** Import/export sort

    Sort tags for the component import/export and aliasing operations.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wit-component/src/ast.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Explainer.md#component-imports-and-exports}}
    *)
Inductive sort :=
  | SortCoreTag | SortCoreFuncExact | SortCoreFunc | SortCoreTable | SortCoreMemory | SortCoreGlobal
  | SortCoreType | SortCoreModule | SortCoreInstance
  | SortFunc | SortValue | SortType | SortComponent | SortInstance.

(** ** Canonical ABI options and operations

    Synchronous and async canonical operations. The pinned reader's proposal
    opcodes each have a separate constructor with the decoded immediates.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wasmparser/src/readers/component/canonicals.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/CanonicalABI.md}}
    *)
Inductive canon :=
  | CanonLift : funcidx -> list canonopt -> typeidx -> canon
  | CanonLower : funcidx -> list canonopt -> canon
  | CanonResourceDropAsync : N -> canon
  | CanonThreadSpawnRef : N -> canon
  | CanonThreadSpawnIndirect : N -> N -> canon
  | CanonThreadAvailableParallelism : canon
  | CanonBackpressureInc : canon
  | CanonBackpressureDec : canon
  | CanonTaskReturn : option component_valtype -> list canonopt -> canon
  | CanonTaskCancel : canon
  | CanonContextGet : N -> canon
  | CanonContextSet : N -> canon
  | CanonThreadYield : bool -> canon
  | CanonSubtaskDrop : canon
  | CanonSubtaskCancel : bool -> canon
  | CanonStreamNew : N -> canon
  | CanonStreamRead : N -> list canonopt -> canon
  | CanonStreamWrite : N -> list canonopt -> canon
  | CanonStreamCancelRead : N -> bool -> canon
  | CanonStreamCancelWrite : N -> bool -> canon
  | CanonStreamDropReadable : N -> canon
  | CanonStreamDropWritable : N -> canon
  | CanonFutureNew : N -> canon
  | CanonFutureRead : N -> list canonopt -> canon
  | CanonFutureWrite : N -> list canonopt -> canon
  | CanonFutureCancelRead : N -> bool -> canon
  | CanonFutureCancelWrite : N -> bool -> canon
  | CanonFutureDropReadable : N -> canon
  | CanonFutureDropWritable : N -> canon
  | CanonErrorContextNew : list canonopt -> canon
  | CanonErrorContextDebugMessage : list canonopt -> canon
  | CanonErrorContextDrop : canon
  | CanonWaitableSetNew : canon
  | CanonWaitableSetWait : bool -> N -> canon
  | CanonWaitableSetPoll : bool -> N -> canon
  | CanonWaitableSetDrop : canon
  | CanonWaitableJoin : canon
  | CanonThreadIndex : canon
  | CanonThreadNewIndirect : N -> N -> canon
  | CanonThreadSuspendToSuspended : bool -> canon
  | CanonThreadSuspend : bool -> canon
  | CanonThreadSuspendTo : bool -> canon
  | CanonThreadUnsuspend : canon
  | CanonThreadYieldToSuspended : bool -> canon
  | CanonResourceNew : typeidx -> canon
  | CanonResourceDrop : typeidx -> canon
  | CanonResourceRep : typeidx -> canon
with canonopt :=
  | CanonOptAsync | CanonOptGc | CanonOptCallback : N -> canonopt
  | CanonOptCoreType : N -> canonopt
  | CanonOptMemory : memidx -> canonopt
  | CanonOptRealloc : funcidx -> canonopt
  | CanonOptPostReturn : funcidx -> canonopt
  | CanonOptStringEncoding : string_encoding -> canonopt.

(** Syntax of core instances, not WasmCert runtime module instances.
    Rust: wasmparser/src/readers/component/instances.rs
    Spec: design/mvp/Binary.md#instance-definitions *)
Inductive core_instance :=
  | CoreInstantiate : N -> list (string * N) -> core_instance
  | CoreFromExports : list (string * sort * N) -> core_instance.

(** Component external type references, including value imports and abstract
    resource bounds. [CTR SortType i] is an equality bound.
    Rust: wasmparser/src/readers/component/imports.rs
    Spec: design/mvp/Binary.md#import-definitions *)
Inductive component_typeref :=
  | CTRSubResource | CTRValue : component_valtype -> component_typeref
  | CTR : sort -> N -> component_typeref.

(** Component instance definitions retain their argument names, sorts and indices.
    Rust: wasmparser/src/readers/component/instances.rs
    Spec: design/mvp/Binary.md#instance-definitions *)
Inductive instance :=
  | ComponentInstantiate : N -> list (string * sort * N) -> instance
  | ComponentFromExports : list (string * sort * N) -> instance.

(** Alias targets preserve index spaces and outer depth.
    Rust: wasmparser/src/readers/component/aliases.rs
    Spec: design/mvp/Binary.md#alias-definitions *)
Inductive alias :=
  | AliasCoreExport : sort -> N -> string -> alias
  | AliasExport : sort -> N -> string -> alias
  | AliasOuter : sort -> N -> N -> alias.

(** ** Component type members

    Named type declarations used in nested component and instance type graphs.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wasmparser/src/readers/component/types.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Binary.md}}
    *)
Inductive component_typedef :=
  | CTDDefine : component_type -> component_typedef
  | CTDCore : core_type -> component_typedef
  | CTDAlias : alias -> component_typedef
  | CTDImport : string -> component_typeref -> component_typedef
  | CTDExport : string -> component_typeref -> component_typedef

with component_type :=
  | CTDefined : component_valtype -> component_type
  | CTAsyncFunc : component_functype -> component_type
  | CTFunc : component_functype -> component_type
  | CTComponent : list component_typedef -> component_type
  | CTInstance : list component_typedef -> component_type
  | CTResource : val_type -> option funcidx -> component_type.

(** Imports, exports and start use component syntax, not core module syntax.
    Rust: wasmparser/src/readers/component/{imports,exports,start}.rs
    Spec: design/mvp/Binary.md *)
Definition import := (string * component_typeref)%type.
Definition export := (string * sort * N * option component_typeref)%type.
Record start := {
  start_func : N;
  start_args : list N;
  start_results : N
}.

(** ** Component definition

    A complete component, including embedded core modules, nested components,
    core instances, and canonical ABI entries.

    Rust: {{https://github.com/bytecodealliance/wasm-tools/blob/cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c/crates/wit-component/src/ast.rs}}
    Spec: {{https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/Explainer.md#components}}
    *)
Inductive component : Type :=
  | Build_component : list component_decl -> component
with component_decl : Type :=
  | DeclCustom : string -> list byte -> component_decl
  | DeclCoreModule : module -> component_decl
  | DeclCoreInstance : core_instance -> component_decl
  | DeclCoreType : core_type -> component_decl
  | DeclComponent : component -> component_decl
  | DeclInstance : instance -> component_decl
  | DeclAlias : alias -> component_decl
  | DeclType : component_type -> component_decl
  | DeclCanon : canon -> component_decl
  | DeclStart : start -> component_decl
  | DeclImport : import -> component_decl
  | DeclExport : export -> component_decl.
