use std::env;
use std::fs;
use std::path::{Path, PathBuf};

fn stems(dir: &Path, extension: &str) -> Vec<String> {
    let mut stems: Vec<String> = fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().and_then(|e| e.to_str()) == Some(extension))
        .map(|path| path.file_stem().unwrap().to_str().unwrap().to_string())
        .collect();
    stems.sort();
    stems
}

fn module(dir: &Path, name: &str, visibility: &str) -> String {
    let path = dir.join(format!("{name}.rs"));
    assert!(path.is_file(), "missing {}", path.display());
    format!(
        "#[path = {:?}]\n{visibility}mod {name};\n",
        path.to_str().unwrap()
    )
}

fn main() {
    let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    let programs = manifest.join("programs");
    let complexity = manifest.join("tests").join("complexity");
    let benches = manifest.join("benches").join("programs");
    let out = PathBuf::from(env::var("OUT_DIR").unwrap());
    println!("cargo:rerun-if-changed=programs");
    println!("cargo:rerun-if-changed=src");
    println!("cargo:rerun-if-changed=tests/complexity");
    println!("cargo:rerun-if-changed=benches/programs");
    println!("cargo:rerun-if-changed=build.rs");

    let names = stems(&programs, "marigold");
    for name in &names {
        let path = programs.join(format!("{name}.marigold"));
        let source = fs::read_to_string(&path).unwrap();
        let generated = marigold_grammar::marigold_parse(&source)
            .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        fs::write(
            out.join(format!("{name}.rs")),
            format!("{{\n{generated}\n}}\n"),
        )
        .unwrap();
    }

    let discovered = out.join("discovered");
    fs::create_dir_all(&discovered).unwrap();

    let src = manifest.join("src");
    let modules: String = names
        .iter()
        .map(|name| module(&src, name, "pub "))
        .collect();
    fs::write(discovered.join("programs.rs"), modules).unwrap();

    let tests: String = stems(&complexity, "rs")
        .iter()
        .map(|name| module(&complexity, name, ""))
        .collect();
    fs::write(discovered.join("complexity.rs"), tests).unwrap();

    let bench_names = stems(&benches, "rs");
    let mut bench: String = bench_names
        .iter()
        .map(|name| module(&benches, name, ""))
        .collect();
    bench.push_str("fn all(c: &mut criterion::Criterion) {\n");
    for name in &bench_names {
        bench.push_str(&format!("    {name}::bench(c);\n"));
    }
    bench.push_str("}\n");
    fs::write(discovered.join("benches.rs"), bench).unwrap();
}
