# Concrete component interaction: scope and evidence

## CertiRocq example

`lift_result_correct` relates the executable synchronous result lifter to
the inductive `result_representation` in both directions. Its rules correspond
to `lift_flat_unsigned`, `lift_flat_variant` and the indirect branch of
`lift_flat_values` (with `load_variant`) in the [pinned Canonical ABI](https://github.com/WebAssembly/component-model/blob/9a183e56f5c6cc3217895adf54cc4f62de4fa5c9/design/mvp/CanonicalABI.md).
The indirect rule is specialized to the subtraction result layout.

`binary_execution_conformance` is successful-execution soundness for the
scalar profile: the input decodes to declarations admitting a `component_returns`
derivation (instantiation, first matching export, boundary conversions and
WasmCert reduction). Its import rule requires equality of component signatures.
The theorem neither certifies the decoder against the binary grammar nor
identifies executor failure with a spec trap.

`lifted_call_abi` gives each successful `invoke_lifted` call a WasmCert
reduction and a layout witness in the **final** store. `read_answer_spec`
proves both directions for the 8-aligned, 16-byte result area: byte 0 selects
the case and offset 8 holds either a little-endian `u64` or an error enum.
`read_answer_failure` characterizes rejection by absence of a witness;
`read_answer_frame` proves that preserving the selected bytes preserves the
outcome. These statements describe the result reader, not the native copy
between provider and caller memories.

For the separate memory-free scalar executor, `component_call_derivation`
combines fuel-independent instantiation rules with the scalar call judgment.
Nested instances share a store but receive fresh environments. Core modules
use WasmCert's `instantiate` relation via `interp_instantiate_imp_instantiate`.
The rules share lookup, import matching and trampoline construction with the
executor; the soundness theorem does not establish component validation or
completeness. The stateful CertiRocq linker is outside this theorem.

`examples/caller-provider-certirocq` uses a real CertiRocq-compiled subtraction
provider with `componentize-formal`-generated interface, adapter, and component
shell, connected to a separate forwarding caller. Its Rocq source arithmetic
theorem proves subtraction modulo `2^63`; the boundary uses `u64`/core `i64`
and returns `result<u64, error>`, rejecting inputs at least `2^63`.

`testing/test_certirocq_execution.py` rebuilds the generated provider and checks
the complete composed binary against `certirocq_bytes.v`.
`certirocq_binary_parses` proves that `run_parse_component` succeeds on those
bytes. `run_stateful_sound` proves that a successful fuel-bounded **core** call
returns a store, frame and values reachable under WasmCert reduction. Retaining
the final store is necessary because the result pointer refers to data written
during the call. This theorem does not assert that `run` succeeds.

The same test checks
the direct and composed functions against a Python oracle. This is runtime
evidence, **not** a compiled-code or component-composition proof. Its memory,
globals, table, and indirect calls remain outside the restricted executor.

Separately, `certirocq_caller.v` now contains four kernel-checked execution
equations for `call_composed`, at fuel 600: `10 - 3`, `0 - 1`, a first
argument of `2^63` with any second argument, and `(0, 2^63)`. It instantiates the parsed core modules with a
fixture-specific linker and native indirect-result transfer helpers.
`invoke_lifted_sound` connects a successful invocation to WasmCert reductions
and a read from the final store. These equations do not cover all input
pairs or establish that interpreting the component declarations produces that
linker and transfer code.

## Implemented

- Ordered component declaration syntax, distinct from WasmCert runtime instances.
- Binary parsing of the component declarations in the pinned wasm-tools corpus,
  including nested type declarations, resources, async functions and canonical
  builtins. Core interface types are represented separately from embedded core
  modules, which still use WasmCert. Parsing is not semantic validation.
- A restricted component executor with separate index spaces, named import/export
  resolution, shared-store core instantiation, and executable canonical `u32`
  lift/lower. Lowering allocates a separate WasmCert native trampoline.
- Execution of original parsed core modules by WasmCert's proof-carrying
  interpreter. No `wasm-merge`, core-module rewriting, or multi-memory.

The executor accepts only direct scalar signatures (at most 16 `u32` parameters
and one `u32` result), no canonical options, and function-only core modules.
Core bodies are currently restricted to `local.get`, `call`, `i32.const`, and
integer binary operations. Tables, memories, globals, starts, data, elements,
SIMD, and other instructions are rejected before instantiation.
Only imported component functions may be lowered: local lift/lower cycles that
need canonical instance reentry flags are outside this initial acyclic profile.

## What is proved

`theories/examples/caller_provider_example.v` parses a reference binary, computes
its actual component instantiation, and identifies the three allocated closures:
the original subtracting provider, the separate canonical lower trampoline, and
the original forwarding caller.

`caller_provider_correct` establishes, for all `0 <= a,b < 2^32`:

1. Successful instantiation of that concrete parsed component.
2. Resolution of its exported `run` function.
3. Checked canonical lowering of its arguments.
4. A concrete multi-step WasmCert core reduction through all three closures.
5. Canonical lifting of the result to `(a - b) mod 2^32`.

The proof uses reusable `native_call_composition`, context, forwarding, and
canonical roundtrip lemmas in `theories/component_execution_proofs.v`.
`core_steps_wasmcert` embeds its restricted reduction closure in WasmCert's
`reduce_trans`. There is no hypothesis assigning subtraction behavior to an
abstract imported function.

The proof fixture is assembled from `examples/caller-provider/component.wat`.
The differential test compares its stripped bytes with the committed Rocq byte
literal, so source/proof drift is a test failure.
`caller_provider_binary_correct` explicitly composes binary parsing with the
interaction theorem.
After intentionally changing the fixture, regenerate its bytes with
`python3 testing/generate_fixture.py --update`, then rebuild the proofs. The
generator checks for drift without writing when called without `--update`.

`caller_provider_executor_correct` additionally proves that the actual
`run_component_export` function returns that result at fuel **100**, for every
pair of valid `u32` arguments. `caller_provider_binary_executor_correct` proves
the same equality for `run_component_binary` on the reference bytes encoded as
its string input. These are universal-input equations, not sampled evaluations.

The core executor lemma keeps subtraction symbolic and steps the existing
WasmCert interpreter through the concrete closures. The reusable
`scalar_interpreter_unfold` lemma exposes its configuration reform independently
of opaque correctness certificates; it proves an equation for that interpreter,
not correctness of a separate replacement evaluator.

## Assumptions and gaps

No new `Axiom` or `Admitted` is introduced. `Print Assumptions
caller_provider_correct` nevertheless reports inherited WasmCert dependencies:
classical real decision principles, classical excluded middle, dependent
functional extensionality, and the five abstract SIMD operation constants
appearing in the full core reduction relation. This is not an axiom-free
formalization. The concrete derivation never uses SIMD rules; runtime SIMD
instructions are rejected, and extraction stubs fail rather than invent results.

The original `caller_provider_correct` theorem concerns operational reduction.
The additional executor theorems establish termination and the returned value
at fuel 100 for this concrete fixture. They do not establish a general
operational-to-executable completeness theorem for arbitrary components, nor
verify OCaml extraction, the CLI argument parser, or Wasmtime.

Also still missing:

- A general component-standard operational semantics/refinement theorem,
  including canonical instance flags, traps, reentry and arbitrary call graphs.
- Full component validation, name uniqueness, type identity/subtyping and
  indexed/aggregate/resource types.
- Parser soundness/completeness against the binary grammar. Parsing is not
  validation; syntactically well-formed invalid components may parse.
- General canonical ABI memory allocation, strings/lists, resources, post-return,
  async and effectful stores.
- A general proof that every accepted scalar component composition refines the
  standard (the present universal-input theorem is for the concrete fixture).
- A general interpreter completeness/fuel theorem beyond this fixture.
- Authentikate adapters and componentize-formal glue verification.

Multi-memory remains intentionally out of scope.

## Reproduction

```sh
make src/wc-tools
make test-runners
nix develop .#test-shell --command python3 testing/test_execution.py
nix develop .#test-shell --command python3 testing/test_component_subset.py
rocq check -silent -Q theories wasmcomponents wasmcomponents.examples.caller_provider_example
```

The first command compiles the proofs and extracts/builds the executor.
`test_execution.py` compares baseline, random-input and changed-code variants
against Wasmtime, rejects bad calls/unsupported modules, and checks proof-byte
drift. `test_component_subset.py` selects upstream commands by fixed source
locations in wasm-tools `cdc92a8f2eb1ef8ec9dbc78fd09f80b96dee282c`; it does not
silently select only tests the implementation happens to pass.
It also executes that checkout's applicable scalar `assert_return.wast`
assertion in both the extracted executor and Wasmtime.
