use anyhow::{Context, Result, ensure};
use std::{env, fs, path::PathBuf, process::Command};

// Use exactly the upstream input selection, WAST directive encoder and
// parse/tests filter. Criterion itself is not run.
#[allow(dead_code)]
mod upstream {
    include!("../../../submodules/wasm-tools/crates/wasmparser/benches/benchmark.rs");

    pub fn inputs() -> Result<Vec<BenchmarkInput>> {
        let mut inputs = collect_benchmark_inputs();
        inputs.retain(|i| read_all_wasm(&i.wasm).is_ok());
        for file in fs::read_dir("benches")? {
            let path = file?.path();
            if path.extension().is_some_and(|ext| ext == "wasm") {
                inputs.push(BenchmarkInput::new(path.clone(), fs::read(path)?));
            }
        }
        Ok(inputs)
    }
}

fn main() -> Result<()> {
    let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let parser = env::var_os("WC_TOOLS").map(PathBuf::from)
        .unwrap_or_else(|| repo.join("src/wc-tools")).canonicalize()
        .context("build src/wc-tools or set WC_TOOLS")?;
    let upstream = repo.join("submodules/wasm-tools");
    ensure!(upstream.join("tests/testsuite/linking.wast").is_file(),
            "initialize submodules/wasm-tools recursively first");
    env::set_current_dir(upstream.join("crates/wasmparser"))?;
    let dir = tempfile::tempdir()?;
    let binary = dir.path().join("input.wasm");
    let report = env::args().skip(1).eq(["--report"]);
    ensure!(report || env::args().len() == 1, "usage: component-parser-corpus [--report]");
    let mut counts = [[0usize; 3]; 2]; // core/component × accepted/rejected/error
    for (i, input) in upstream::inputs()?.into_iter().enumerate() {
        fs::write(&binary, &input.wasm)?;
        let out = Command::new(&parser).arg("--component").arg(&binary).output()?;
        let diagnostic = String::from_utf8_lossy(&out.stdout);
        let component = input.wasm.starts_with(b"\0asm\x0d\0\x01\0");
        ensure!(component || input.wasm.starts_with(b"\0asm\x01\0\0\0"),
                "unknown binary header: {}", input.path.display());
        let outcome = match out.status.code() {
            Some(0) => 0,
            Some(1) if diagnostic.starts_with("Parse error:") => {
                if component {
                    eprintln!("reject #{i} {}: {}", input.path.display(), diagnostic.trim());
                }
                1
            }
            _ => {
                eprintln!("unexpected #{i} {}: {} {diagnostic} {}", input.path.display(),
                          out.status, String::from_utf8_lossy(&out.stderr));
                2
            }
        };
        counts[component as usize][outcome] += 1;
    }
    ensure!(counts.iter().all(|row| row.iter().sum::<usize>() > 0), "empty corpus category");
    println!("# Component parser results\n\n| Input | Accepted | Rejected | Errors | Total |\n\
              |---|---:|---:|---:|---:|");
    for (name, row) in ["Core modules", "Component binaries"].iter().zip(counts) {
        println!("| {name} | {} | {} | {} | {} |", row[0], row[1], row[2], row.iter().sum::<usize>());
    }
    ensure!(report || (counts[1][1..] == [0, 0] && counts[0][0] + counts[0][2] == 0),
            "incomplete parser coverage");
    Ok(())
}
