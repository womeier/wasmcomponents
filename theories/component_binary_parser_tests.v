(** Executable parser regressions: exact ASTs, ordering, and rejection.
    Encodings follow wasmparser@cdc92a8's component readers. *)
From Stdlib Require Import String List NArith ZArith.
From compcert Require Import Integers.
From Wasm Require Import datatypes binary_format_printer pp.
From wasmcomponents Require Import component_ast component_binary_parser.
Import ListNotations.
Open Scope string_scope.
Open Scope N_scope.

Definition bytes (ns : list N) : list byte :=
  List.map (fun n => Byte.repr (Z.of_N n)) ns.
Definition cbp_preamble := bytes [0;97;115;109;13;0;1;0].
Definition mk_section (sid : N) (payload : list byte) : list byte :=
  Byte.repr (Z.of_N sid) ::
    List.map compcert_byte_of_byte (with_length (List.map byte_of_compcert_byte payload)).

Example parse_empty :
  run_parse_component cbp_preamble = inl (Build_component []).
Proof. reflexivity. Qed.
Example reject_bad_preamble :
  run_parse_component (bytes [0;97;115;109;13;0;1;1]) =
    inr "invalid preamble: expected 00 61 73 6d 0d 00 01 00".
Proof. reflexivity. Qed.
Example leb_reject_overflow :
  parse_u32leb (bytes [255;255;255;255;16]) = None.
Proof. reflexivity. Qed.
Example leb_max :
  parse_u32leb (bytes [255;255;255;255;15]) = Some (4294967295, []).
Proof. reflexivity. Qed.
Example leb_nonminimal :
  parse_u32leb (bytes [128;0]) = Some (0, []).
Proof. reflexivity. Qed.
Example leb_reject_six_bytes :
  parse_u32leb (bytes [128;128;128;128;128;0]) = None.
Proof. reflexivity. Qed.
Example instance_module_and_args :
  finish (parse_vector parse_core_instance)
    (bytes [1;0;7;1;1;112;18;3]) =
    inl [CoreInstantiate 7 [("p",3)]].
Proof. reflexivity. Qed.
Example instance_exports :
  finish (parse_vector parse_core_instance) (bytes [1;1;1;1;102;0;9]) =
    inl [CoreFromExports [("f",SortCoreFunc,9)]].
Proof. reflexivity. Qed.
Example component_instance_args :
  finish (parse_vector parse_instance) (bytes [1;0;2;1;1;102;1;8]) =
    inl [ComponentInstantiate 2 [("f",SortFunc,8)]].
Proof. reflexivity. Qed.
Example component_instance_exports :
  finish (parse_vector parse_instance) (bytes [1;1;1;0;1;102;1;8]) =
    inl [ComponentFromExports [("f",SortFunc,8)]].
Proof. reflexivity. Qed.
Example core_alias :
  finish parse_alias (bytes [0;0;1;3;1;102]) =
    inl (AliasCoreExport SortCoreFunc 3 "f").
Proof. reflexivity. Qed.
Example component_alias :
  finish parse_alias (bytes [1;0;4;1;102]) =
    inl (AliasExport SortFunc 4 "f").
Proof. reflexivity. Qed.
Example outer_alias :
  finish parse_alias (bytes [0;17;2;2;7]) =
    inl (AliasOuter SortCoreModule 2 7).
Proof. reflexivity. Qed.
Example lift_keeps_indices :
  finish parse_canon (bytes [0;0;3;0;4]) = inl (CanonLift 3 [] 4).
Proof. reflexivity. Qed.
Example lower_keeps_options :
  finish parse_canon (bytes [1;0;5;3;1;3;2;4;7]) =
    inl (CanonLower 5 [CanonOptStringEncoding StringEncodingUtf16;
      CanonOptMemory 2; CanonOptRealloc 7]).
Proof. reflexivity. Qed.
Example scalar_functype :
  finish parse_component_type (bytes [64;2;1;97;121;1;98;121;0;121]) =
    inl (CTFunc {| cf_params := [("a",CVU32);("b",CVU32)];
                  cf_results := [("",CVU32)] |}).
Proof. reflexivity. Qed.
Example function_import :
  finish parse_import (bytes [0;1;102;1;2]) = inl ("f",CTR SortFunc 2).
Proof. reflexivity. Qed.
Example function_export :
  finish parse_export (bytes [0;1;102;1;7;0]) =
    inl ("f",SortFunc,7,None).
Proof. reflexivity. Qed.
Example typed_export :
  finish parse_export (bytes [0;1;102;1;7;1;1;2]) =
    inl ("f",SortFunc,7,Some (CTR SortFunc 2)).
Proof. reflexivity. Qed.
Example component_start :
  finish parse_start (bytes [3;2;5;7;1]) =
    inl {| start_func := 3; start_args := [5;7]; start_results := 1 |}.
Proof. reflexivity. Qed.
Example preserve_interleaving :
  run_parse_component (cbp_preamble ++
    mk_section 8 (bytes [1;1;0;5;0]) ++
    mk_section 6 (bytes [1;1;0;4;1;102]) ++
    mk_section 8 (bytes [1;0;0;3;0;4]))%list =
    inl (Build_component [DeclCanon (CanonLower 5 []);
      DeclAlias (AliasExport SortFunc 4 "f"); DeclCanon (CanonLift 3 [] 4)]).
Proof. vm_compute. reflexivity. Qed.
Example nested_component :
  run_parse_component (cbp_preamble ++ mk_section 4 cbp_preamble)%list =
    inl (Build_component [DeclComponent (Build_component [])]).
Proof. vm_compute. reflexivity. Qed.
Example reject_count_only :
  finish (parse_vector parse_core_instance) (bytes [1]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_huge_count :
  finish (parse_vector parse_canon) (bytes [255;255;255;255;15]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_trailing_bytes :
  finish (parse_vector parse_canon) (bytes [0;0]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_bad_arg_kind :
  finish parse_core_instance (bytes [0;0;1;1;102;1;0]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_bad_utf8 :
  parse_string (bytes [2;192;128]) = None.
Proof. reflexivity. Qed.
Example reject_unknown_canon :
  finish parse_canon (bytes [255]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_unknown_option :
  finish parse_canon (bytes [1;0;0;1;255]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example record_field :
  finish parse_component_type (bytes [114;1;1;120;121]) =
    inl (CTDefined (CVRecord [("x",CVU32)])).
Proof. reflexivity. Qed.
Example truncated_record :
  finish parse_component_type (bytes [114;1;1;120]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_truncated_import :
  finish (parse_vector parse_import) (bytes [1]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_truncated_export :
  finish (parse_vector parse_export) (bytes [1]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example reject_duplicate_start :
  run_parse_component (cbp_preamble ++
    mk_section 9 (bytes [0;0;0]) ++ mk_section 9 (bytes [0;0;0]))%list =
    inr "duplicate component start".
Proof. vm_compute. reflexivity. Qed.

Example nested_import_and_alias :
  finish parse_component_type (bytes [65;2;3;0;1;114;3;1;2;3;2;1;64]) =
  inl (CTComponent [CTDImport "r" CTRSubResource; CTDAlias (AliasOuter SortType 1 64)]).
Proof. reflexivity. Qed.
Example multibyte_index :
  finish parse_component_type (bytes [112;192;0]) = inl (CTDefined (CVList (CVIndex 64))).
Proof. reflexivity. Qed.
Example reject_reserved_variant_byte :
  finish parse_component_type (bytes [113;1;1;120;0;1]) =
    inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example future_read_options :
  finish parse_canon (bytes [22;9;3;6;7;2;3;1]) =
    inl (CanonFutureRead 9 [CanonOptAsync; CanonOptCallback 2; CanonOptMemory 1]).
Proof. reflexivity. Qed.
Example reject_bad_async_bool :
  finish parse_canon (bytes [6;2]) = inr "malformed or unsupported component declaration".
Proof. reflexivity. Qed.
Example module_type_export :
  finish parse_core_type (bytes [80;1;3;1;109;2;5;1;3]) =
  inl (CoreModuleType [MExport "m" (EMemory (CoreLimits true false 1 (Some 3)) None)]).
Proof. reflexivity. Qed.
Example preserve_custom_payload :
  run_parse_component (cbp_preamble ++ mk_section 0 (bytes [1;120;255;1]))%list =
    inl (Build_component [DeclCustom "x" (bytes [255;1])]).
Proof. vm_compute. reflexivity. Qed.
