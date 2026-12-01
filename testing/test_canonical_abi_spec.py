"""Use the pinned executable specification to generate checked Rocq equations."""
from pathlib import Path
import subprocess
import sys
import tempfile
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[1]
SPEC = ROOT / "submodules/component-model/design/mvp/canonical-abi"
if not (SPEC / "definitions.py").is_file():
    sys.exit("Run git submodule update --init submodules/component-model")
sys.path.insert(0, str(SPEC))
import definitions as abi

HEADER = """
From Stdlib Require Import List NArith ZArith.
From compcert Require Import Integers.
From Wasm Require Import interpreter_ctx.
From wasmcomponents Require Import stateful_host component_memory.
Import ListNotations.
Open Scope N_scope.
Definition store_bytes (xs : list N) : store_record :=
  let m := Build_sparse_mem (N.of_nat (length xs))
    (fun i => Byte.repr (Z.of_N (nth (N.to_nat i) xs 0))) in
  {| s_funcs := []; s_tables := []; s_globals := []; s_elems := []; s_datas := [];
     s_mems := [{| meminst_type := Build_limits 0 None; meminst_data := m |}] |}.
"""


def main():
    subprocess.run([sys.executable, "run_tests.py"], cwd=SPEC, check=True)
    error = abi.EnumType(["out-of-memory", "out-of-range"])
    types = dict(BU32=abi.U32Type(), BU64=abi.U64Type(), BError=error,
                 BAnswer=abi.ResultType(abi.U64Type(), error))
    equations = []

    def check(lhs, rhs):
        equations.append(f"Example case_{len(equations)} : {lhs} = {rhs}.\n"
                         "Proof. vm_compute. reflexivity. Qed.\n")

    for kind, t in types.items():
        slots = ";".join({"i32": "LayoutABI.Slot32", "i64": "LayoutABI.Slot64"}[slot]
                         for slot in abi.flatten_type(t))
        check(f"boundary_layout {kind}",
              f"LayoutABI.Layout {abi.elem_size(t)} {abi.alignment(t)} [{slots}]")

    def compare(kind, raw, memory=b""):
        cx = SimpleNamespace(opts=SimpleNamespace(memory=memory))
        try:
            v, = abi.lift_flat_values(cx, abi.MAX_FLAT_RESULTS,
                                      abi.CoreValueIter([raw]), [types[kind]])
        except abi.Trap:
            rhs = "None"
        else:
            if kind == "BAnswer":
                rhs = (f"Some (OkU64 {v['ok']})" if "ok" in v else
                       "Some " + {"out-of-memory": "OutOfMemory",
                                  "out-of-range": "OutOfRange"}[next(iter(v["error"]))])
            elif kind == "BError":
                rhs = "Some " + {"out-of-memory": "ErrorMemory",
                                 "out-of-range": "ErrorRange"}[next(iter(v))]
            else:
                rhs = f"Some {v}"
        width = 64 if kind == "BU64" else 32
        bs = ";".join(map(str, memory))
        check(f"lift_result {kind} (store_bytes [{bs}]) 0 "
              f"[VAL_num (VAL_int{width} (Wasm_int.Int{width}.repr {raw}%Z))]", rhs)

    for width in (32, 64):
        for n in (0, 1, 1 << (width - 1), (1 << width) - 1):
            compare(f"BU{width}", n)
    for tag in (0, 1, 2, 255, 2**32-1):
        compare("BError", tag)
    for tag, payload in [(0, 0), (0, 0x0807060504030201), (0, 2**64-1),
                         (1, 0), (1, 1), (1, 2), (2, 1), (255, 1)]:
        area = bytes([tag]) + b"\xa5" * 7 + payload.to_bytes(8, "little")
        for ptr, memory in [(0, area), (8, b"\xff"*8 + area), (0, area[:-1]),
                            (1, b"\0" + area), (2**32-8, area)]:
            compare("BAnswer", ptr, memory)
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "SpecOracle.v"
        path.write_text(HEADER + "\n".join(equations))
        subprocess.run(["rocq", "compile", "-Q", ROOT/"theories", "wasmcomponents",
                        path], check=True)
    print(f"{len(equations)} pinned Canonical ABI / Rocq comparisons passed")


if __name__ == "__main__":
    main()
