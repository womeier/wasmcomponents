#!/usr/bin/env python3
"""Regenerate with componentize-formal, compile with CertiRocq, and compose."""
import argparse
import os
from pathlib import Path
import shutil
import subprocess

ROOT = Path(__file__).resolve().parent
GENERATED = (
    "interface.v", "extraction.v", "adapter.wat", "component.wat", "Makefile",
    "wit/deps/certirocq-abi/errors.wit",
)


def run(*args, cwd=None):
    return subprocess.run(args, cwd=cwd, check=True, text=True, capture_output=True).stdout


def build(out):
    out = out.resolve()
    if out == ROOT or ROOT in out.parents and out.name != "build":
        raise ValueError("Use build/ or a directory outside the example for output")
    out.mkdir(parents=True, exist_ok=True)
    shutil.copy2(ROOT / "impl.v", out / "impl.v")
    shutil.copy2(ROOT / "component.toml", out / "component.toml")
    (out / "wit").mkdir(exist_ok=True)
    shutil.copy2(ROOT / "wit/world.wit", out / "wit/world.wit")
    generator = os.environ.get("COMPONENTIZE_FORMAL", "componentize-formal")
    run(generator, "generate", "--config", str(out / "component.toml"))
    for name in GENERATED:
        if (out / name).read_bytes() != (ROOT / name).read_bytes():
            raise RuntimeError(f"Generated file drift: {name}; regenerate with componentize-formal")
    # Use the generator's build rules, not a hand-written backend/adapter link.
    # Rebuild even if an earlier compiler left files in the output directory.
    run("make", "-B", cwd=out)
    shutil.copy2(ROOT / "correctness.v", out / "correctness.v")
    run("rocq", "compile", "correctness.v", cwd=out)
    run("rocq", "check", "-silent", "correctness", cwd=out)
    provider = run("wasm-tools", "print", str(out / "rocq-subtract.comp.wasm"))
    if not provider.startswith("(component"):
        raise RuntimeError("Expected a generated component")
    provider = provider.replace("(component", "(component $provider", 1)
    shell = (ROOT / "composition.wat").read_text()
    if shell.count(";; @PROVIDER@") != 1:
        raise RuntimeError("Expected exactly one provider placeholder")
    linked = out / "caller-provider.wat"
    linked.write_text(shell.replace(";; @PROVIDER@", provider))
    binary = out / "caller-provider.wasm"
    run("wasm-tools", "parse", str(linked), "-o", str(binary))
    run("wasm-tools", "validate", "--features=-multi-memory", str(binary))
    # Printing/reassembling may change encoding, but must preserve the entire
    # generated backend module, not replace it with hand-written arithmetic.
    run("wasm-tools", "validate", "--features=-multi-memory",
        str(out / "rocq-subtract.comp.wasm"))
    return binary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, default=ROOT / "build")
    args = parser.parse_args()
    try:
        print(build(args.out))
    except subprocess.CalledProcessError as error:
        raise SystemExit(error.stdout + error.stderr) from error


if __name__ == "__main__":
    main()
