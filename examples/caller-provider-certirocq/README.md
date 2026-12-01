# CertiRocq caller/provider subtraction

The same separate-component caller/provider topology as `../caller-provider`,
but with a **real CertiRocq-compiled provider** and `i64` core arguments:

```text
Rocq:       Uint63.int -> Uint63.int -> Uint63.int
Component:  subtract(a: u64, b: u64) -> result<u64, error>
Caller:     run(a: u64, b: u64) -> result<u64, error>
```

Arithmetic is `(a - b) mod 2^63`, **not** modulo `2^64`. Inputs at least `2^63`
produce `err(out-of-range)`. Core `i64` is the carrier, not a signed Rocq type.
The generated adapter also reports `out-of-memory`.

## Generation and build

Hand-written inputs are `wit/world.wit`, `component.toml`, and `impl.v`.
`componentize-formal generate --config component.toml` generated `interface.v`,
`extraction.v`, `adapter.wat`, `component.wat`, `Makefile`, and the ABI WIT
dependency. Do not hand-edit these generated files.

`build.py` regenerates those files into the output directory, checks them
against the committed versions, and uses the **generated Makefile** to compile
and assemble the provider. It then nests that entire provider in
`composition.wat`, which supplies the separate forwarding caller.
No backend stub, hand-written subtraction, module merge, or optimizer is used.

With `componentize-formal`, a Wasm-enabled CertiRocq/Rocq installation,
`wasm-tools`, `wasmtime`, GNU make, and Python on `PATH`, from the repository root:

```sh
python3 examples/caller-provider-certirocq/build.py
make test-certirocq-execution
wasmtime run --invoke 'run(3, 10)' \
  examples/caller-provider-certirocq/build/caller-provider.wasm
# ok(9223372036854775801)
```

`COMPONENTIZE_FORMAL` selects a particular generator executable. For the sibling
checkout, its Nix development shell provides the matching compiler and tools:

```sh
nix build ../componentize-formal#componentize-formal --no-link --print-out-paths
# Use the printed path for COMPONENTIZE_FORMAL below:
COMPONENTIZE_FORMAL=/path/from/above/bin/componentize-formal \
  nix develop ../componentize-formal --command \
  python3 testing/test_certirocq_execution.py
```

Generation uses `componentize-formal` revision `499326e`; its flake pins CertiRocq
at `ab66e0164e7ecb63e5af95c90c8e479068bf95c2`. An older locally installed
CertiRocq may not support `CertiRocq Compile Wasm` or export the closure table.

## Boundary behavior and validation

The caller imports the provider's **component function**, canonically lowers it
into a core import, calls it, and lifts its result back out. `result<u64, error>`
has an indirect canonical result: the lower writes into the caller's memory,
while the provider adapter returns a pointer into the provider's own memory.
There is one memory per module, not a multi-memory module. Validation explicitly
disables multi-memory.

The test rebuilds the real backend in a temporary directory and checks fixed,
wrapping, high-bit, asymmetric, and seeded random cases, plus range errors,
against an independent Python arithmetic oracle. It invokes both the generated
provider directly and the composed caller, including both operand orders.

## Proof scope

`correctness.v` proves the **Rocq source arithmetic** modulo `2^63` using
`Uint63.sub_spec`, and the build kernel-checks it. The compiler, generated glue,
canonical indirect-result transfer, and component composition are exercised by
runtime tests; this example does **not** add an end-to-end component proof.

Unlike the original memory-free `u32` fixture, this backend uses memory, globals,
closures, a table, and indirect calls. The current restricted component executor
does not admit it. Its existing rejection checks remain intact; supporting and
proving this example in that executor is separate work.
