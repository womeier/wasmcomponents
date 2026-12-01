# Component parser benchmark failure inventory (before parser expansion)

After the AST and decoder expansion, all 312 component-level blockers listed
below were investigated; the current corpus has **345 accepted components and
14 embedded core-module rejections**, with no crashes. The core-module byte
ranges reported for those 14 were independently extracted and all failed
`wasm-tools validate --features=wasm2,tail-call`: custom page sizes (#101–104),
GC (#141, #143), memory64/table64 (#234–235), shared memory/references (#298–299,
#694–695), and exception tags (#300–301). See [current counts](results.md).

Snapshot: `wasmcomponents@89e723e`, `wasm-tools@cdc92a8`, 3,327 inputs.
Of 359 components, 47 were accepted and 312 rejected. Of 2,968 core modules,
2,966 returned the expected wrong-preamble diagnostic; the other two crashed.

## First blocker per component

| Decoder gap | Inputs |
|---|---:|
| Defined value type | 84 |
| Core type section | 60 |
| Canonical operation / option | 44 |
| Component type definition | 36 |
| Instance type member | 31 |
| Resource type definition | 23 |
| Import type reference | 23 |
| Embedded core module | 11 |

The original diagnostics were “malformed or unsupported component declaration”
(241), “unsupported component section” (60), and “malformed core module” (11).
To narrow these down, the rejected binaries from the benchmark run were replayed
section-by-section with `wc-tools --component`, recursing into nested components
and embedded core modules. For declaration vectors, individual entries were
replayed in single-entry sections (or the section contained only one entry).
The first rejection was compared with the Rocq decoder and pinned upstream opcode
reader. This checks syntax without requiring the reduced binary to type-check.
Later blockers in the same binary may surface after the first one is fixed.

## Core-module process failures

| Input in `crates/wasmparser/benches/` | Outcome |
|---|---|
| `pulldown-cmark.wasm` | OCaml stack overflow, exit 2. With a larger stack it returned the expected component-preamble rejection. |
| `spidermonkey.wasm` | OCaml stack overflow, exit 2. A larger-stack retry did not finish within 25 seconds. |

Both have a core module header. `run_parse_component_str` converts the full input
to byte lists before `parse_preamble`; the observed backtrace points to the call
from `Main.parse_component_file`, not a specific recursive function. Checking
the eight-byte header before full conversion would avoid that work for both.

## All 312 rejected components

Paths are relative to the upstream checkout. `#` is the input ID from the runner;
SHA is the first 12 hex digits of SHA-256 of the **encoded binary**. Offsets refer
to the beginning of the isolated declaration or section in that binary.

| # | Source | Offset | First reason for rejection | SHA |
|---:|---|---:|---|---|
| 24 | `tests/cli/component-model/alias.wast` | `0x15` | Unsupported instance type member: Func type definition | `ba7a4ce3687f` |
| 25 | `tests/cli/component-model/alias.wast` | `0x15` | Component type declaration (0x41) has no decoder | `5fadfc4110b0` |
| 26 | `tests/cli/component-model/alias.wast` | `0x8` | No decoder for section 3 (core type definitions) | `2303c21de772` |
| 27 | `tests/cli/component-model/alias.wast` | `0x8` | No decoder for section 3 (core type definitions) | `f01f0a040981` |
| 28 | `tests/cli/component-model/alias.wast` | `0x16` | Unsupported instance type member: Func type definition | `adced672270c` |
| 29 | `tests/cli/component-model/alias.wast` | `0x8` | No decoder for section 3 (core type definitions) | `e607a03e0d50` |
| 31 | `tests/cli/component-model/alias.wast` | `0x6e` | Component type declaration (0x41) has no decoder | `763310aa836f` |
| 32 | `tests/cli/component-model/alias.wast` | `0x16` | Unsupported instance type member: Instance type definition | `46da85c7dea8` |
| 33 | `tests/cli/component-model/alias.wast` | `0x15` | Unsupported instance type member: Component type definition | `6bc4fa83b682` |
| 34 | `tests/cli/component-model/alias.wast` | `0xb` | Unsupported instance type member: core type member | `bd9e7bfee5b2` |
| 35 | `tests/cli/component-model/alias.wast` | `0x8` | No decoder for section 3 (core type definitions) | `a8b0b2cb79d9` |
| 38 | `tests/cli/component-model/alias.wast` | `0xb` | Unsupported instance type member: core type member | `939ed1f7cdec` |
| 39 | `tests/cli/component-model/alias.wast` | `0x15` | Unsupported instance type member: Component type definition | `d9457d31c736` |
| 41 | `tests/cli/component-model/async/abi.wast` | `0x4a` | canon lower with unsupported async option | `7a05fbddcdc3` |
| 42 | `tests/cli/component-model/async/abi.wast` | `0x68` | canon lift with unsupported async option | `ad6014acfb9c` |
| 43 | `tests/cli/component-model/async/async-builtins.wast` | `0x58` | Unsupported standalone Stream type definition (0x66) | `09f3d763341b` |
| 44 | `tests/cli/component-model/async/async-builtins.wast` | `0x5a` | Unsupported standalone Stream type definition (0x66) | `90cf37c84523` |
| 45 | `tests/cli/component-model/async/async-builtins.wast` | `0xb` | No decoder for SubtaskCancel (0x06) | `578cd8b8a70d` |
| 46 | `tests/cli/component-model/async/async-builtins.wast` | `0x58` | Unsupported standalone Future type definition (0x65) | `a20456de102b` |
| 47 | `tests/cli/component-model/async/async-builtins.wast` | `0x5a` | Unsupported standalone Future type definition (0x65) | `c30e05dec708` |
| 48 | `tests/cli/component-model/async/futures.wast` | `0x47` | Unsupported standalone Future type definition (0x65) | `35be224c1104` |
| 49 | `tests/cli/component-model/async/futures.wast` | `0x7a` | Unsupported standalone Future type definition (0x65) | `26be67947a40` |
| 50 | `tests/cli/component-model/async/futures.wast` | `0x4b` | Unsupported standalone Future type definition (0x65) | `f7dcf24833cd` |
| 51 | `tests/cli/component-model/async/futures.wast` | `0x9a` | Unsupported standalone Future type definition (0x65) | `39639c74f08e` |
| 52 | `tests/cli/component-model/async/futures.wast` | `0x7c` | Unsupported standalone Future type definition (0x65) | `b4a7a6125c13` |
| 53 | `tests/cli/component-model/async/futures.wast` | `0x4d` | Unsupported standalone Future type definition (0x65) | `22f51a7c23ed` |
| 54 | `tests/cli/component-model/async/futures.wast` | `0x58` | Unsupported standalone Future type definition (0x65) | `e16d00d4a96f` |
| 55 | `tests/cli/component-model/async/futures.wast` | `0x5a` | Unsupported standalone Future type definition (0x65) | `cd3bda3f9151` |
| 56 | `tests/cli/component-model/async/futures.wast` | `0x5b` | Unsupported standalone Future type definition (0x65) | `37afe43fb17e` |
| 57 | `tests/cli/component-model/async/futures.wast` | `0x5b` | Unsupported standalone Future type definition (0x65) | `96ba86cf2906` |
| 58 | `tests/cli/component-model/async/lift.wast` | `0x7c` | canon lift with unsupported async option | `2117a77f92ff` |
| 59 | `tests/cli/component-model/async/lower.wast` | `0x5d` | canon lower with unsupported async option | `c35da1540633` |
| 60 | `tests/cli/component-model/async/stackful.wast` | `0x91` | No decoder for WaitableSetWait (0x20) | `42d721b635c1` |
| 61 | `tests/cli/component-model/async/stackful.wast` | `0x91` | No decoder for WaitableSetPoll (0x21) | `946828d336d4` |
| 62 | `tests/cli/component-model/async/stackful.wast` | `0x48` | No decoder for ThreadYield (0x0c) | `1b8a0b4f3318` |
| 63 | `tests/cli/component-model/async/stackful.wast` | `0x4f` | canon lift with unsupported async option | `43658d2181fa` |
| 64 | `tests/cli/component-model/async/stackful.wast` | `0x57` | canon lift with unsupported async option | `ab3f30d826d9` |
| 65 | `tests/cli/component-model/async/streams.wast` | `0x47` | Unsupported standalone Stream type definition (0x66) | `3fd1179b9817` |
| 66 | `tests/cli/component-model/async/streams.wast` | `0x7b` | Unsupported standalone Stream type definition (0x66) | `0e6b82aa0ffd` |
| 67 | `tests/cli/component-model/async/streams.wast` | `0x4c` | Unsupported standalone Stream type definition (0x66) | `be294e8db512` |
| 68 | `tests/cli/component-model/async/streams.wast` | `0x9b` | Unsupported standalone Stream type definition (0x66) | `6858178fefab` |
| 69 | `tests/cli/component-model/async/streams.wast` | `0x7d` | Unsupported standalone Stream type definition (0x66) | `6676114ee6c8` |
| 70 | `tests/cli/component-model/async/streams.wast` | `0x4e` | Unsupported standalone Stream type definition (0x66) | `433eea93aa71` |
| 71 | `tests/cli/component-model/async/streams.wast` | `0x5b` | Unsupported standalone Stream type definition (0x66) | `8623f6743a93` |
| 72 | `tests/cli/component-model/async/streams.wast` | `0x5b` | Unsupported standalone Stream type definition (0x66) | `fc58ce7c8190` |
| 73 | `tests/cli/component-model/async/task-builtins.wast` | `0x52` | No decoder for BackpressureInc (0x24) | `33be180b1ce1` |
| 74 | `tests/cli/component-model/async/task-builtins.wast` | `0x52` | No decoder for BackpressureDec (0x25) | `20aea4689b20` |
| 75 | `tests/cli/component-model/async/task-builtins.wast` | `0x49` | No decoder for TaskReturn (0x09) | `22aabee09eae` |
| 76 | `tests/cli/component-model/async/task-builtins.wast` | `0x32` | No decoder for TaskReturn (0x09) | `eb3138b35cdc` |
| 77 | `tests/cli/component-model/async/task-builtins.wast` | `0x48` | No decoder for TaskCancel (0x05) | `2c45565767f7` |
| 78 | `tests/cli/component-model/async/task-builtins.wast` | `0x3e` | No decoder for WaitableSetNew (0x1f) | `8f27795c5e0f` |
| 79 | `tests/cli/component-model/async/task-builtins.wast` | `0x94` | No decoder for WaitableSetWait (0x20) | `7454eaf5abee` |
| 80 | `tests/cli/component-model/async/task-builtins.wast` | `0x91` | No decoder for WaitableSetWait (0x20) | `42d721b635c1` |
| 81 | `tests/cli/component-model/async/task-builtins.wast` | `0x94` | No decoder for WaitableSetPoll (0x21) | `0d26883775ae` |
| 82 | `tests/cli/component-model/async/task-builtins.wast` | `0x91` | No decoder for WaitableSetPoll (0x21) | `946828d336d4` |
| 83 | `tests/cli/component-model/async/task-builtins.wast` | `0x3f` | No decoder for WaitableSetDrop (0x22) | `697aece57903` |
| 84 | `tests/cli/component-model/async/task-builtins.wast` | `0x3c` | No decoder for WaitableJoin (0x23) | `a136c137650a` |
| 85 | `tests/cli/component-model/async/task-builtins.wast` | `0x4b` | No decoder for SubtaskDrop (0x0d) | `4859ea2e8641` |
| 86 | `tests/cli/component-model/async/task-builtins.wast` | `0x50` | No decoder for SubtaskCancel (0x06) | `8439b986f986` |
| 87 | `tests/cli/component-model/async/task-builtins.wast` | `0xb` | No decoder for ContextGet (0x0a) | `98c988748177` |
| 88 | `tests/cli/component-model/async/task-builtins.wast` | `0x4b` | No decoder for ThreadYield (0x0c) | `31a28c78f7b0` |
| 89 | `tests/cli/component-model/async/task-builtins.wast` | `0x48` | No decoder for ThreadYield (0x0c) | `1b8a0b4f3318` |
| 90 | `tests/cli/component-model/async/task-builtins.wast` | `0xb` | No decoder for BackpressureInc (0x24) | `6b4d5e2b023f` |
| 91 | `tests/cli/component-model/async/task-builtins.wast` | `0xb` | Unsupported standalone Stream type definition (0x66) | `965278ca7e27` |
| 92 | `tests/cli/component-model/async/threading.wast` | `0xb` | No decoder for ContextGet (0x0a) | `a5771aebc0f7` |
| 93 | `tests/cli/component-model/async/threading.wast` | `0x8` | No decoder for section 3 (core type definitions) | `c6b0a8441efb` |
| 94 | `tests/cli/component-model/async/threading.wast` | `0x8` | No decoder for section 3 (core type definitions) | `ad26193955c8` |
| 95 | `tests/cli/component-model/async/threading.wast` | `0x4b` | No decoder for ThreadIndex (0x26) | `40525061f929` |
| 96 | `tests/cli/component-model/async/threading.wast` | `0x6a` | No decoder for ThreadSuspendToSuspended (0x28) | `523f7cea62be` |
| 97 | `tests/cli/component-model/async/threading.wast` | `0x53` | No decoder for ThreadSuspendTo (0x2c) | `5c77fbfc92cf` |
| 98 | `tests/cli/component-model/async/threading.wast` | `0x50` | No decoder for ContextGet (0x0a) | `7573d86122df` |
| 99 | `tests/cli/component-model/async/threading.wast` | `0xb` | Unsupported standalone Stream type definition (0x66) | `965278ca7e27` |
| 100 | `tests/cli/component-model/big.wast` | `0xb` | Unsupported instance type member: Func type definition | `c86c3a066a8d` |
| 101 | `tests/cli/component-model/custom-page-sizes.wast` | `0x24` | WasmCert core decoder rejects explicit custom page size | `dfc483d19d0a` |
| 102 | `tests/cli/component-model/custom-page-sizes.wast` | `0x12` | WasmCert core decoder rejects explicit custom page size | `732dfb12a3fe` |
| 103 | `tests/cli/component-model/custom-page-sizes.wast` | `0x12` | WasmCert core decoder rejects explicit custom page size | `5c212bdee427` |
| 104 | `tests/cli/component-model/custom-page-sizes.wast` | `0x33` | WasmCert core decoder rejects explicit custom page size | `821ac0e069cd` |
| 105 | `tests/cli/component-model/definedtypes.wast` | `0xb` | Unsupported standalone Primitive(Bool) type definition (0x7f) | `a56e3a1094d0` |
| 107 | `tests/cli/component-model/error-context/error-context.wast` | `0x94` | No decoder for ErrorContextNew (0x1c) | `115f8ff26bab` |
| 108 | `tests/cli/component-model/error-context/error-context.wast` | `0xd3` | No decoder for ErrorContextDebugMessage (0x1d) | `14c98ecf94ef` |
| 109 | `tests/cli/component-model/error-context/error-context.wast` | `0x57` | No decoder for ErrorContextDrop (0x1e) | `3c4fb4de648c` |
| 110 | `tests/cli/component-model/error-context/error-context.wast` | `0xb` | Unsupported standalone Primitive(ErrorContext) type definition (0x64) | `d2ddfe04c3d7` |
| 111 | `tests/cli/component-model/error-context/error-context.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `b2b6134b9be6` |
| 112 | `tests/cli/component-model/error-context/error-context.wast` | `0x5b` | No decoder for ErrorContextNew (0x1c) | `9b2ea214902f` |
| 115 | `tests/cli/component-model/export-ascription.wast` | `0x15` | Unsupported instance type member: Func type definition | `a875b4363e75` |
| 117 | `tests/cli/component-model/export-introduces-alias.wast` | `0xb` | Component type declaration (0x41) has no decoder | `dd26c87438a3` |
| 118 | `tests/cli/component-model/export-introduces-alias.wast` | `0xb` | Component type declaration (0x41) has no decoder | `bceae6eeab82` |
| 119 | `tests/cli/component-model/export-introduces-alias.wast` | `0xb` | Unsupported instance type member: Primitive type definition | `2a6d0eba7f32` |
| 120 | `tests/cli/component-model/export.wast` | `0x20` | No decoder for section 3 (core type definitions) | `b3a90e54f653` |
| 123 | `tests/cli/component-model/fixed-length-lists.wast` | `0x54` | Unsupported standalone FixedLengthList type definition (0x67) | `4ad9d2e7c7b4` |
| 124 | `tests/cli/component-model/fixed-length-lists.wast` | `0x4b` | Unsupported standalone FixedLengthList type definition (0x67) | `e5f512a8247a` |
| 125 | `tests/cli/component-model/func.wast` | `0x3d` | Unsupported standalone Tuple type definition (0x6f) | `daac65982492` |
| 128 | `tests/cli/component-model/func.wast` | `0x54` | Unsupported standalone List type definition (0x70) | `cf3db14e1541` |
| 130 | `tests/cli/component-model/gc/enum-types.wast` | `0x13` | No decoder for section 3 (core type definitions) | `390ca0ecdcf8` |
| 131 | `tests/cli/component-model/gc/error-context.wast` | `0x8` | No decoder for section 3 (core type definitions) | `451b2cb8a9ce` |
| 132 | `tests/cli/component-model/gc/flag-types.wast` | `0xb` | Unsupported standalone Flags type definition (0x6e) | `d6be40d0bea1` |
| 133 | `tests/cli/component-model/gc/futures.wast` | `0xb` | Unsupported standalone Future type definition (0x65) | `347b66b69f68` |
| 134 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `56b5f11e2b84` |
| 135 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `56b5f11e2b84` |
| 136 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `3f830ace18b6` |
| 137 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `3f830ace18b6` |
| 138 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `447212727970` |
| 139 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `447212727970` |
| 140 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `27758e6554af` |
| 141 | `tests/cli/component-model/gc/gc.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `6aa78fdb7566` |
| 142 | `tests/cli/component-model/gc/gc.wast` | `0x8` | No decoder for section 3 (core type definitions) | `628da8e282ce` |
| 143 | `tests/cli/component-model/gc/lift-func-many-params.wast` | `0x12` | WasmCert core decoder rejects GC array type | `774b3d617512` |
| 144 | `tests/cli/component-model/gc/lift-func-no-params.wast` | `0x4d` | canon lift with unsupported GC option | `d48fc493bb34` |
| 145 | `tests/cli/component-model/gc/list-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `4d70a335a7f5` |
| 146 | `tests/cli/component-model/gc/option-types.wast` | `0xb` | Unsupported standalone Option type definition (0x6b) | `e48cdd2a8a03` |
| 147 | `tests/cli/component-model/gc/option-types.wast` | `0xb` | Unsupported standalone Option type definition (0x6b) | `077a86fd03d6` |
| 148 | `tests/cli/component-model/gc/option-types.wast` | `0xb` | Unsupported standalone Option type definition (0x6b) | `b616994a6527` |
| 149 | `tests/cli/component-model/gc/option-types.wast` | `0xb` | Unsupported standalone Option type definition (0x6b) | `55c9d4bac5e2` |
| 150 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `756fd50d04ce` |
| 151 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `2e59e2100b0c` |
| 152 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `adfb6ca79105` |
| 153 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `f2a0af3a01ce` |
| 154 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `d6e781e4fdbc` |
| 155 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `c753bc0a98ae` |
| 156 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `b9a7cbe245e5` |
| 157 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `f87dec2b5271` |
| 158 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `6619c015ac78` |
| 159 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `949d30ca5119` |
| 160 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `38b61031729f` |
| 161 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `4504df1655c6` |
| 162 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `038a2ac8083e` |
| 163 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `858fbde5df28` |
| 164 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `4baa99a15d43` |
| 165 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `aeaf1e027833` |
| 166 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `9b731bb425a6` |
| 167 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `9e5f15db128d` |
| 168 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `b6c6e24dfa69` |
| 169 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `4ff82bfde116` |
| 170 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `aa7713a8a178` |
| 171 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `0e22dcb13bc5` |
| 172 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `4b6ec3fcd0fb` |
| 173 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `7eaeeb3584ee` |
| 174 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `279b83de22f1` |
| 175 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `bbf74741e7b3` |
| 176 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `ba0a4177b1af` |
| 177 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `0f4083d602a0` |
| 178 | `tests/cli/component-model/gc/primitive-types.wast` | `0x1a` | No decoder for section 3 (core type definitions) | `72a02dfa2251` |
| 179 | `tests/cli/component-model/gc/primitive-types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `bb1484ea482b` |
| 180 | `tests/cli/component-model/gc/record-types.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `05d7dce3e406` |
| 181 | `tests/cli/component-model/gc/resource-types.wast` | `0x8` | No decoder for section 3 (core type definitions) | `ca065c1b6129` |
| 182 | `tests/cli/component-model/gc/resource-types.wast` | `0x8` | No decoder for section 3 (core type definitions) | `9c78ab435693` |
| 183 | `tests/cli/component-model/gc/result-types.wast` | `0x10` | No decoder for section 3 (core type definitions) | `b5778e2ada65` |
| 184 | `tests/cli/component-model/gc/result-types.wast` | `0x10` | No decoder for section 3 (core type definitions) | `e769eef2177e` |
| 185 | `tests/cli/component-model/gc/result-types.wast` | `0x10` | No decoder for section 3 (core type definitions) | `e983396939e0` |
| 186 | `tests/cli/component-model/gc/result-types.wast` | `0x10` | No decoder for section 3 (core type definitions) | `f0d072ea25f7` |
| 187 | `tests/cli/component-model/gc/tuple-types.wast` | `0xb` | Unsupported standalone Tuple type definition (0x6f) | `d9ac7fb664ee` |
| 188 | `tests/cli/component-model/gc/variant-types.wast` | `0xb` | Unsupported standalone Variant type definition (0x71) | `c81574c52486` |
| 189 | `tests/cli/component-model/gc/variant-types.wast` | `0xb` | Unsupported standalone Variant type definition (0x71) | `eb9420cd5078` |
| 190 | `tests/cli/component-model/gc/variant-types.wast` | `0xb` | Unsupported standalone Variant type definition (0x71) | `ecf7df5401ff` |
| 191 | `tests/cli/component-model/gc/variant-types.wast` | `0xb` | Unsupported standalone Variant type definition (0x71) | `d6a53dc42f4e` |
| 192 | `tests/cli/component-model/import.wast` | `0x32` | Unsupported instance type member: Func type definition | `00d7796ffabc` |
| 200 | `tests/cli/component-model/imports-exports.wast` | `0x16` | Unsupported instance type member: Func type definition | `2844408a7b13` |
| 201 | `tests/cli/component-model/inline-exports.wast` | `0xb` | Unsupported standalone Primitive(U8) type definition (0x7d) | `47b00036d7a1` |
| 202 | `tests/cli/component-model/instance-type.wast` | `0x15` | No decoder for section 3 (core type definitions) | `8ebd469bf7e6` |
| 203 | `tests/cli/component-model/instance-type.wast` | `0xb` | Unsupported instance type member: Instance type definition | `c1a7b5104b25` |
| 204 | `tests/cli/component-model/instance-type.wast` | `0xb` | Unsupported instance type member: Instance type definition | `5053994507af` |
| 205 | `tests/cli/component-model/instance-type.wast` | `0xb` | Unsupported instance type member: core type member | `e40dcd158fb9` |
| 206 | `tests/cli/component-model/instance-type.wast` | `0x8` | No decoder for section 3 (core type definitions) | `66baa18f5fad` |
| 207 | `tests/cli/component-model/instantiate.wast` | `0x8` | No decoder for section 3 (core type definitions) | `0f0253d9fa8e` |
| 208 | `tests/cli/component-model/instantiate.wast` | `0x24` | Component type declaration (0x41) has no decoder | `c2caea4a2fe2` |
| 209 | `tests/cli/component-model/instantiate.wast` | `0x15` | Component type declaration (0x41) has no decoder | `b4c73d4b6016` |
| 210 | `tests/cli/component-model/instantiate.wast` | `0x12` | No decoder for section 3 (core type definitions) | `4238af2787c8` |
| 211 | `tests/cli/component-model/instantiate.wast` | `0x22` | Component type declaration (0x41) has no decoder | `063146a97a10` |
| 212 | `tests/cli/component-model/instantiate.wast` | `0x8` | No decoder for section 3 (core type definitions) | `57a41332600c` |
| 213 | `tests/cli/component-model/instantiate.wast` | `0x8` | No decoder for section 3 (core type definitions) | `e69637391877` |
| 214 | `tests/cli/component-model/instantiate.wast` | `0x16` | Component type declaration (0x41) has no decoder | `ba1d2726df55` |
| 215 | `tests/cli/component-model/instantiate.wast` | `0x16` | Component type declaration (0x41) has no decoder | `71286e2370d9` |
| 216 | `tests/cli/component-model/instantiate.wast` | `0x24` | Component type declaration (0x41) has no decoder | `cf0567720c47` |
| 217 | `tests/cli/component-model/instantiate.wast` | `0x15` | Component type declaration (0x41) has no decoder | `ffeef3e69691` |
| 218 | `tests/cli/component-model/instantiate.wast` | `0x15` | Component type declaration (0x41) has no decoder | `cb3fb6cc36c7` |
| 219 | `tests/cli/component-model/instantiate.wast` | `0x15` | Component type declaration (0x41) has no decoder | `be74959be610` |
| 221 | `tests/cli/component-model/instantiate.wast` | `0x32` | Component type declaration (0x41) has no decoder | `2d0b192a8db7` |
| 223 | `tests/cli/component-model/instantiate.wast` | `0xb` | Unsupported standalone Tuple type definition (0x6f) | `8ccbf2857506` |
| 224 | `tests/cli/component-model/instantiate.wast` | `0x3d` | No decoder for section 3 (core type definitions) | `b6419f4be17e` |
| 225 | `tests/cli/component-model/instantiate.wast` | `0x52` | No decoder for section 3 (core type definitions) | `bd788eee9e22` |
| 228 | `tests/cli/component-model/map.wast` | `0x53` | Unsupported standalone Map type definition (0x63) | `c94bb2cf7aff` |
| 229 | `tests/cli/component-model/map.wast` | `0x6d` | Unsupported standalone Map type definition (0x63) | `5aa381dd4501` |
| 230 | `tests/cli/component-model/map.wast` | `0xb` | Unsupported standalone Map type definition (0x63) | `a7b1a1565373` |
| 231 | `tests/cli/component-model/map.wast` | `0xb` | Unsupported standalone Map type definition (0x63) | `b2de13102b01` |
| 232 | `tests/cli/component-model/map.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `bf3bb6845c72` |
| 233 | `tests/cli/component-model/map.wast` | `0xb` | Unsupported standalone Option type definition (0x6b) | `ea4c6ebd5991` |
| 234 | `tests/cli/component-model/memory64.wast` | `0x12` | WasmCert core decoder rejects 64-bit memory limits | `c07d53a217aa` |
| 235 | `tests/cli/component-model/memory64.wast` | `0x12` | WasmCert core decoder rejects 64-bit table limits | `e01fb13cfe0e` |
| 237 | `tests/cli/component-model/module-link.wast` | `0xd3` | Component type declaration (0x41) has no decoder | `ce83fc234f87` |
| 240 | `tests/cli/component-model/naming.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `fd30d72956d1` |
| 241 | `tests/cli/component-model/naming.wast` | `0xb` | Unsupported standalone Flags type definition (0x6e) | `b7a620271423` |
| 242 | `tests/cli/component-model/nested-modules.wast` | `0x8` | No decoder for section 3 (core type definitions) | `545a3f35b6cd` |
| 243 | `tests/cli/component-model/nested-modules.wast` | `0x8` | No decoder for section 3 (core type definitions) | `fef2905492dc` |
| 244 | `tests/cli/component-model/nested-modules.wast` | `0x28` | No decoder for section 3 (core type definitions) | `e1ef84791c20` |
| 248 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `2d69ef8bcca6` |
| 249 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `dd5ac23938f4` |
| 250 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `2c42839f0346` |
| 251 | `tests/cli/component-model/resources.wast` | `0x4d` | Resource type declaration (0x3f) has no decoder | `435ed670607a` |
| 252 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `019a647aa874` |
| 253 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `282bbc7e7375` |
| 254 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `c8ae7cfc858f` |
| 255 | `tests/cli/component-model/resources.wast` | `0xb` | Unsupported instance type member: Instance type definition | `46f97832dc72` |
| 256 | `tests/cli/component-model/resources.wast` | `0xc` | Unsupported standalone Tuple type definition (0x6f) | `18772b696869` |
| 257 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `61b8d2c25ce1` |
| 258 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `ef02ac538ae7` |
| 259 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `5b15f4403b5c` |
| 260 | `tests/cli/component-model/resources.wast` | `0x15` | Component type declaration (0x41) has no decoder | `7eb354b7354c` |
| 261 | `tests/cli/component-model/resources.wast` | `0x15` | Resource type declaration (0x3f) has no decoder | `33ba1b13c67d` |
| 262 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `333f09ff0b75` |
| 263 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `89b38ec7161b` |
| 264 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `b5a7a0e429d9` |
| 265 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `32a7a2d9e388` |
| 266 | `tests/cli/component-model/resources.wast` | `0x16` | Component type declaration (0x41) has no decoder | `4211e7cf8757` |
| 267 | `tests/cli/component-model/resources.wast` | `0x16` | Component type declaration (0x41) has no decoder | `817bf4de15f1` |
| 268 | `tests/cli/component-model/resources.wast` | `0x15` | Resource type declaration (0x3f) has no decoder | `c7934ffc0485` |
| 269 | `tests/cli/component-model/resources.wast` | `0x15` | Resource subtype bound (sub resource); only equality is decoded | `120821294be7` |
| 270 | `tests/cli/component-model/resources.wast` | `0x15` | Resource subtype bound (sub resource); only equality is decoded | `4a238aa16654` |
| 271 | `tests/cli/component-model/resources.wast` | `0x15` | Resource type declaration (0x3f) has no decoder | `e39d74fc0b08` |
| 272 | `tests/cli/component-model/resources.wast` | `0x16` | Resource type declaration (0x3f) has no decoder | `bcc3a6fc58c9` |
| 273 | `tests/cli/component-model/resources.wast` | `0x16` | Resource type declaration (0x3f) has no decoder | `f345857ebc67` |
| 274 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `8974ce08e262` |
| 275 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `d8903b7cc44f` |
| 276 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `32f5884c9be2` |
| 277 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `3c69cf0ed746` |
| 278 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `f60aff7dec43` |
| 279 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `d55a73cd8ffd` |
| 280 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `22ea397389fd` |
| 281 | `tests/cli/component-model/resources.wast` | `0xb` | Unsupported instance type member: export with (sub resource) bound | `3e626142c744` |
| 282 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `549a1f59e837` |
| 283 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `585a552d5a6d` |
| 284 | `tests/cli/component-model/resources.wast` | `0x15` | Resource type declaration (0x3f) has no decoder | `f05637e77600` |
| 285 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `fd30d72956d1` |
| 286 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `f54ff9062698` |
| 287 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `95a1bec60655` |
| 288 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `62d35754b67e` |
| 289 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `bb097ad7564c` |
| 290 | `tests/cli/component-model/resources.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `46c74b0c5ea2` |
| 291 | `tests/cli/component-model/resources.wast` | `0x15` | Resource subtype bound (sub resource); only equality is decoded | `2a863c125d30` |
| 294 | `tests/cli/component-model/resources.wast` | `0x15` | Resource subtype bound (sub resource); only equality is decoded | `558ccd2a680d` |
| 295 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `f4f5e5f16124` |
| 296 | `tests/cli/component-model/resources.wast` | `0xb` | Component type declaration (0x41) has no decoder | `d14fa63cfa8f` |
| 297 | `tests/cli/component-model/resources.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `9b10bc2086db` |
| 298 | `tests/cli/component-model/shared-everything-threads/not-accepted.wast` | `0x12` | WasmCert core decoder rejects shared memory limits | `3ad2caedf594` |
| 299 | `tests/cli/component-model/shared-everything-threads/not-accepted.wast` | `0x12` | WasmCert core decoder rejects shared table / shared funcref | `fd400d51e329` |
| 300 | `tests/cli/component-model/tags.wast` | `0x18` | WasmCert core decoder rejects exception tag section | `ed535d44c709` |
| 301 | `tests/cli/component-model/tags.wast` | `0x18` | WasmCert core decoder rejects exception tag section | `2fc4d6c9d660` |
| 302 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Tuple type definition (0x6f) | `e9e001718b9f` |
| 303 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `e046915c9942` |
| 304 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `930fa3e85976` |
| 305 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `004f20f99165` |
| 306 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `e06e9186dbeb` |
| 307 | `tests/cli/component-model/type-export-restrictions.wast` | `0x15` | Unsupported standalone Record type definition (0x72) | `ded805e9ce56` |
| 308 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `af18c60701bc` |
| 309 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `d3d63cfe989b` |
| 310 | `tests/cli/component-model/type-export-restrictions.wast` | `0x15` | Unsupported standalone Record type definition (0x72) | `3fb1e82b1bde` |
| 311 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Component type declaration (0x41) has no decoder | `a7734f86e717` |
| 313 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `0ab5b473a90c` |
| 315 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Resource subtype bound (sub resource); only equality is decoded | `91390c268c47` |
| 316 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported instance type member: Record type definition | `5d2e1a294e7e` |
| 317 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported instance type member: Record type definition | `7909541dba64` |
| 318 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported standalone Record type definition (0x72) | `49b154f6494a` |
| 319 | `tests/cli/component-model/type-export-restrictions.wast` | `0xb` | Unsupported instance type member: record definition following supported enum and equality export | `f09c09f2fbf8` |
| 320 | `tests/cli/component-model/types.wast` | `0x8` | No decoder for section 3 (core type definitions) | `6062dc5369ad` |
| 321 | `tests/cli/component-model/types.wast` | `0xb` | Unsupported standalone List type definition (0x70) | `445cc8974af5` |
| 322 | `tests/cli/component-model/types.wast` | `0x8` | No decoder for section 3 (core type definitions) | `1ab970fd0408` |
| 323 | `tests/cli/component-model/types.wast` | `0x12` | No decoder for section 3 (core type definitions) | `1166b2cb51d9` |
| 324 | `tests/cli/component-model/types.wast` | `0x8` | No decoder for section 3 (core type definitions) | `fd7f5790a1f5` |
| 325 | `tests/cli/component-model/types.wast` | `0xb` | Unsupported instance type member: Primitive type definition | `afa38055a5ed` |
| 326 | `tests/cli/component-model/types.wast` | `0xb` | Component type declaration (0x41) has no decoder | `32672451d96b` |
| 327 | `tests/cli/component-model/types.wast` | `0x8` | No decoder for section 3 (core type definitions) | `b44a894a21e9` |
| 328 | `tests/cli/component-model/values/start.wast` | `0x1d` | Value import; no value type-reference decoder | `a6ce141473e4` |
| 330 | `tests/cli/component-model/values/values.wast` | `0x19` | Value import; no value type-reference decoder | `89adfac25a5e` |
| 331 | `tests/cli/component-model/values/values.wast` | `0x15` | Unsupported instance type member: export of value | `953efec07223` |
| 332 | `tests/cli/component-model/values/values.wast` | `0x15` | Value import; no value type-reference decoder | `8ea5e73750f8` |
| 333 | `tests/cli/component-model/values/values.wast` | `0x15` | Value import; no value type-reference decoder | `c435efa276ec` |
| 334 | `tests/cli/component-model/values/values.wast` | `0x15` | Value import; no value type-reference decoder | `134651f132b7` |
| 335 | `tests/cli/component-model/values/values.wast` | `0xb` | Unsupported standalone Primitive(String) type definition (0x73) | `8e96251d7d84` |
| 336 | `tests/cli/component-model/values/values.wast` | `0x15` | Component type declaration (0x41) has no decoder | `5be1a4584ca7` |
| 337 | `tests/cli/component-model/values/values.wast` | `0x15` | Value import; no value type-reference decoder | `f2c904226d7a` |
| 338 | `tests/cli/component-model/values/values.wast` | `0xb` | Value import; no value type-reference decoder | `dc14d537a5bc` |
| 339 | `tests/cli/component-model/virtualize.wast` | `0x62` | Unsupported instance type member: List type definition | `b6a9143e6d7a` |
| 355 | `tests/cli/dump/alias.wat` | `0xb` | Unsupported instance type member: Func type definition | `eca84a0332d4` |
| 356 | `tests/cli/dump/alias2.wat` | `0xb` | Unsupported instance type member: core type member | `77eb1d0b83f9` |
| 358 | `tests/cli/dump/bundled.wat` | `0xb` | Unsupported instance type member: List type definition | `7c8e0caceebe` |
| 360 | `tests/cli/dump/component-expand-bundle2.wat` | `0x48` | Component type declaration (0x41) has no decoder | `15c1bc806e91` |
| 361 | `tests/cli/dump/component-inline-export-import.wat` | `0xb` | Component type declaration (0x41) has no decoder | `55c41dc8398a` |
| 362 | `tests/cli/dump/component-inline-type.wat` | `0xb` | Component type declaration (0x41) has no decoder | `4d6cb80bd6ba` |
| 363 | `tests/cli/dump/component-instance-type.wat` | `0xb` | Unsupported instance type member: Func type definition | `38a8b77cf94f` |
| 364 | `tests/cli/dump/component-linking.wat` | `0xb` | Unsupported instance type member: core type member | `a43505a192b4` |
| 365 | `tests/cli/dump/component-outer-alias.wat` | `0xb` | Unsupported standalone Primitive(String) type definition (0x73) | `80292a73d99c` |
| 366 | `tests/cli/dump/import-modules.wat` | `0x8` | No decoder for section 3 (core type definitions) | `ce83b201b265` |
| 367 | `tests/cli/dump/instance-expand.wat` | `0xb` | Unsupported instance type member: Func type definition | `c4dd8bacb6a2` |
| 368 | `tests/cli/dump/instance-type.wat` | `0xb` | Unsupported instance type member: Func type definition | `18f40bd6a951` |
| 369 | `tests/cli/dump/instance-type2.wat` | `0xd` | Unsupported instance type member: export of instance | `d0fa80be3597` |
| 370 | `tests/cli/dump/instantiate.wat` | `0xb` | Component type declaration (0x41) has no decoder | `3256ab22066a` |
| 371 | `tests/cli/dump/instantiate2.wat` | `0xb` | Component type declaration (0x41) has no decoder | `57df8445faed` |
| 372 | `tests/cli/dump/module-types.wat` | `0x8` | No decoder for section 3 (core type definitions) | `5bdc0dc9c139` |
| 374 | `tests/cli/dump/nested-component.wat` | `0xb` | Component type declaration (0x41) has no decoder | `162ad20a36fd` |
| 580 | `tests/cli/missing-features/component-model/async-builtins.wast` | `0xb` | Unsupported standalone Future type definition (0x65) | `46268749c0d1` |
| 581 | `tests/cli/missing-features/component-model/async-builtins.wast` | `0xb` | Resource type declaration (0x3f) has no decoder | `31e22c9b7dd6` |
| 582 | `tests/cli/missing-features/component-model/async-stackful.wast` | `0x45` | No decoder for WaitableSetWait (0x20) | `5f76d322cb12` |
| 583 | `tests/cli/missing-features/component-model/async-stackful.wast` | `0x48` | No decoder for WaitableSetWait (0x20) | `b9275a5aae90` |
| 584 | `tests/cli/missing-features/component-model/async-stackful.wast` | `0x45` | No decoder for WaitableSetPoll (0x21) | `0b4b5220a205` |
| 585 | `tests/cli/missing-features/component-model/async-stackful.wast` | `0x48` | No decoder for WaitableSetPoll (0x21) | `0e85c0db4a1c` |
| 586 | `tests/cli/missing-features/component-model/async-stackful.wast` | `0x8` | No decoder for ThreadYield (0x0c) | `5110e898ebbf` |
| 587 | `tests/cli/missing-features/component-model/async-stackful.wast` | `0xb` | No decoder for ThreadYield (0x0c) | `f39a8a9196e5` |
| 631 | `tests/cli/semver-check-bump-version-add-function.wat` | `0xb` | Component type declaration (0x41) has no decoder | `6056072e93f1` |
| 632 | `tests/cli/semver-check-bump-version.wat` | `0xb` | Component type declaration (0x41) has no decoder | `6ff0c1b525e7` |
| 694 | `tests/cli/shared-everything-threads/builtins.wast` | `0x8` | No decoder for section 3 (core type definitions) | `59b62c2e8e11` |
| 695 | `tests/cli/shared-everything-threads/builtins.wast` | `0x8` | No decoder for section 3 (core type definitions) | `3c275895ee92` |
| 852 | `tests/cli/unbundle-fix-core-type-indices.wat` | `0x8` | No decoder for section 3 (core type definitions) | `072c49ca9c69` |
| 853 | `tests/cli/unbundle-fixup-outer-aliases.wat` | `0x8` | No decoder for section 3 (core type definitions) | `9d1ad712b4b5` |
