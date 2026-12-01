#!/usr/bin/env python3
"""Pinned upstream parser/execution profile, not full conformance.

The manifest identifies WAST commands by source line in wasm-tools@cdc92a8.
No case is selected by whether our parser happens to accept it.
"""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent.parent
UPSTREAM = ROOT / "submodules/wasm-tools/tests/cli/component-model"
# (source file, WAST command line, expected parse success)
CASES = [
    ("empty.wast", 4, True),
    ("func.wast", 9, True),
    ("export-introduces-alias.wast", 3, True),
    ("alias.wast", 162, True),
    ("func.wast", 127, False),
    ("func.wast", 138, False),
    ("func.wast", 3, True),
    ("instantiate.wast", 3, True),
]


def main():
    local = ROOT / "src/wc-tools"
    parser = os.environ.get("WC_TOOLS") or (
        str(local) if local.exists() else shutil.which("wc-tools")
    )
    if not parser:
        raise SystemExit("Build src/wc-tools first, or set WC_TOOLS.")
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        for file in sorted({file for file, _, _ in CASES}):
            output = tmp / f"{file}.json"
            subprocess.run(
                ["wasm-tools", "json-from-wast", str(UPSTREAM / file),
                 "--wasm-dir", str(tmp), "-o", str(output)], check=True,
            )
            commands = {cmd["line"]: cmd for cmd in
                        json.loads(output.read_text())["commands"]}
            for _, line, expected in (case for case in CASES if case[0] == file):
                cmd = commands[line]  # Missing cases are errors, not skips.
                if cmd["module_type"] != "binary":
                    raise SystemExit(f"{file}:{line} is not a binary test")
                binary = tmp / cmd["filename"]
                if expected:
                    subprocess.run(["wasm-tools", "validate", str(binary)], check=True)
                result = subprocess.run(
                    [parser, "--component", str(binary)],
                    capture_output=True, text=True,
                )
                if result.returncode != (0 if expected else 1):
                    raise SystemExit(
                        f"{file}:{line}: expected parse={expected}: "
                        f"{result.stdout}{result.stderr}"
                    )
        # Execute the applicable scalar component's official assert_return,
        # rather than counting parsing alone as execution conformance.
        output = tmp / "assert_return.json"
        subprocess.run(
            ["wasm-tools", "json-from-wast", str(UPSTREAM / "assert_return.wast"),
             "--wasm-dir", str(tmp), "-o", str(output)], check=True,
        )
        commands = json.loads(output.read_text())["commands"]
        if [cmd["type"] for cmd in commands] != ["module", "assert_return"]:
            raise SystemExit("Upstream assert_return profile changed")
        binary = tmp / commands[0]["filename"]
        subprocess.run(["wasm-tools", "validate", str(binary)], check=True)
        assertion = commands[1]
        action = assertion["action"]
        if action["type"] != "invoke" or action["args"] or any(
            value["type"] != "u32" for value in assertion["expected"]
        ):
            raise SystemExit("Upstream assert_return is outside scalar profile")
        expected = " ".join(value["value"] for value in assertion["expected"])
        rocq = subprocess.run(
            [parser, "--run-component", str(binary), action["field"]],
            capture_output=True, text=True, check=True,
        )
        reference = subprocess.run(
            ["wasmtime", "run", "--invoke", f'{action["field"]}()', str(binary)],
            capture_output=True, text=True, check=True,
        )
        if rocq.stdout.strip() != expected or reference.stdout.strip() != expected:
            raise SystemExit("Upstream scalar assert_return failed")
    print(f"{len(CASES)} pinned upstream parser cases + 1 official execution assertion passed")


if __name__ == "__main__":
    main()
