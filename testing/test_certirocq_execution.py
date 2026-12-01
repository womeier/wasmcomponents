#!/usr/bin/env python3
"""Compile the real provider and test its separate component caller."""
import os
from pathlib import Path
import random
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent.parent
EXAMPLE = ROOT / "examples/caller-provider-certirocq"
LIMIT = 1 << 63


def invoke(binary, export, a, b):
    result = subprocess.run(
        ["wasmtime", "run", "--invoke", f"{export}({a}, {b})", str(binary)],
        check=True, capture_output=True, text=True,
    )
    return result.stdout.strip()


def main():
    # TMPDIR permits a caller-selected build location; no generated artifacts
    # or compiler output are written into the source example.
    with tempfile.TemporaryDirectory(
        prefix="certirocq-caller-provider-", dir=os.environ.get("TMPDIR")
    ) as temp:
        subprocess.run(
            ["python3", str(EXAMPLE / "build.py"), "--out", temp], check=True
        )
        binary = Path(temp) / "caller-provider.wasm"
        subprocess.run(["python3", str(ROOT / "testing/generate_certirocq_bytes.py"),
                        str(binary)], check=True)
        provider = Path(temp) / "rocq-subtract.comp.wasm"
        fixed = [
            (10, 3), (3, 10), (0, 1), (0, 0), (1, 0),
            (LIMIT - 1, 0), (0, LIMIT - 1), (LIMIT - 1, LIMIT - 1),
            (1 << 32, 1), (1, 1 << 32), (LIMIT - 1, 1), (1, LIMIT - 1),
        ]
        rng = random.Random(2026)
        cases = fixed + [(rng.randrange(LIMIT), rng.randrange(LIMIT)) for _ in range(32)]
        for a, b in cases:
            expected = f"ok({(a - b) % LIMIT})"
            for artifact, export in [(provider, "subtract"), (binary, "run")]:
                actual = invoke(artifact, export, a, b)
                if actual != expected:
                    raise AssertionError(f"{export}({a}, {b}): {actual!r} != {expected!r}")
        invalid = [(LIMIT, 0), (0, LIMIT), ((1 << 64) - 1, 0),
                   (0, (1 << 64) - 1), (LIMIT, LIMIT)]
        for a, b in invalid:
            for artifact, export in [(provider, "subtract"), (binary, "run")]:
                actual = invoke(artifact, export, a, b)
                if actual != "err(out-of-range)":
                    raise AssertionError(f"{export}({a}, {b}): {actual!r}")
        print(f"{len(cases)} subtraction cases and {len(invalid)} range errors "
              "passed through both the generated provider and component caller")


if __name__ == "__main__":
    main()
