#![cfg(feature = "cli")]

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

struct Sandbox {
    root: PathBuf,
    home: PathBuf,
}

impl Sandbox {
    fn new(name: &str) -> Self {
        let root =
            std::env::temp_dir().join(format!("marigold-run-cli-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let home = root.join("home");
        std::fs::create_dir_all(&home).unwrap();
        Sandbox { root, home }
    }

    fn write(&self, name: &str, contents: &str) -> PathBuf {
        let path = self.root.join(name);
        std::fs::write(&path, contents).unwrap();
        path
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

impl Drop for Sandbox {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

fn literal(path: &Path) -> String {
    path.display().to_string().replace('\\', "/")
}

fn real_home() -> PathBuf {
    home_from_env().expect("HOME must be set to locate the cargo and rustup homes")
}

fn home_from_env() -> Option<PathBuf> {
    std::env::var_os("HOME").map(PathBuf::from)
}

fn marigold_run(sandbox: &Sandbox, program: &Path) -> Output {
    let cargo_home = std::env::var_os("CARGO_HOME")
        .map(PathBuf::from)
        .unwrap_or_else(|| real_home().join(".cargo"));
    let rustup_home = std::env::var_os("RUSTUP_HOME")
        .map(PathBuf::from)
        .unwrap_or_else(|| real_home().join(".rustup"));
    let shared_target = Path::new(env!("CARGO_TARGET_TMPDIR")).join("run-cli-target");
    Command::new(env!("CARGO_BIN_EXE_marigold"))
        .arg("run")
        .arg("--unoptimized")
        .arg(program)
        .env("HOME", &sandbox.home)
        .env("USERPROFILE", &sandbox.home)
        .env("CARGO_HOME", cargo_home)
        .env("RUSTUP_HOME", rustup_home)
        .env("CARGO_TARGET_DIR", shared_target)
        .env("MARIGOLD_WORKSPACE_PATH", env!("CARGO_MANIFEST_DIR"))
        .output()
        .unwrap()
}

fn stdout(out: &Output) -> String {
    String::from_utf8_lossy(&out.stdout).into_owned()
}

fn stderr(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

#[cfg(target_os = "linux")]
#[test]
fn run_handles_skip_and_take() {
    let sandbox = Sandbox::new("skip");
    let cases = [
        ("skip_three", "range(0, 6).skip(3)", "3\n4\n5\n"),
        ("skip_zero", "range(0, 3).skip(0)", "0\n1\n2\n"),
        ("skip_past_end", "range(0, 3).skip(10)", ""),
        (
            "skip_negative_range",
            "range(-5, 0).skip(2)",
            "-3\n-2\n-1\n",
        ),
        ("skip_take_window", "range(0, 10).skip(3).take(2)", "3\n4\n"),
    ];
    for (name, stream, expected) in cases {
        let program = sandbox.write(
            &format!("{name}.marigold"),
            &format!("{stream}.write_file(\"/dev/stdout\", csv)"),
        );
        let out = marigold_run(&sandbox, &program);
        assert!(out.status.success(), "{name}: {}", stderr(&out));
        assert_eq!(stdout(&out), expected, "{name}");
    }
}

#[test]
fn run_handles_returning_writing_and_mixed_programs() {
    let sandbox = Sandbox::new("shapes");

    let returning = sandbox.write(
        "returning_program.marigold",
        "fn double(x: i32) -> i32 { x * 2 }\nrange(0, 4).map(double).return",
    );
    let out = marigold_run(&sandbox, &returning);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(stdout(&out), "0\n2\n4\n6\n");

    let arrays = sandbox.write(
        "returning_arrays.marigold",
        "range(0, 3).permutations(2).return",
    );
    let out = marigold_run(&sandbox, &arrays);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(stdout(&out), "[0,1]\n[0,2]\n[1,0]\n[1,2]\n[2,0]\n[2,1]\n");

    let structs = sandbox.write(
        "returning_structs.marigold",
        "struct Pt { x: i32, y: i32 }\nfn to_pt(i: i32) -> Pt { Pt { x: i, y: i + 1 } }\nrange(0, 2).map(to_pt).return",
    );
    let out = marigold_run(&sandbox, &structs);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(stdout(&out), "{\"x\":0,\"y\":1}\n{\"x\":1,\"y\":2}\n");

    let wide = sandbox.write(
        "returning_wide_arrays.marigold",
        "fn wide(i: u32) -> [u32; 40] { [i; 40] }\nfn nested(i: u32) -> [[u32; 40]; 2] { [[i; 40]; 2] }\nrange(0, 2).map(wide).return",
    );
    let out = marigold_run(&sandbox, &wide);
    assert!(out.status.success(), "{}", stderr(&out));
    let expected = format!(
        "[{}]\n[{}]\n",
        vec!["0"; 40].join(","),
        vec!["1"; 40].join(",")
    );
    assert_eq!(stdout(&out), expected);

    let nested = sandbox.write(
        "returning_nested_arrays.marigold",
        "fn nested(i: u32) -> [[u32; 40]; 2] { [[i; 40]; 2] }\nrange(0, 1).map(nested).return",
    );
    let out = marigold_run(&sandbox, &nested);
    assert!(out.status.success(), "{}", stderr(&out));
    let row = format!("[{}]", vec!["0"; 40].join(","));
    assert_eq!(stdout(&out), format!("[{row},{row}]\n"));

    let written = sandbox.path("written.csv");
    let writing = sandbox.write(
        "writing_program.marigold",
        &format!("range(0, 3).write_file(\"{}\", csv)", literal(&written)),
    );
    let out = marigold_run(&sandbox, &writing);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(stdout(&out), "");
    assert_eq!(std::fs::read_to_string(&written).unwrap(), "0\n1\n2\n");

    let mixed_written = sandbox.path("mixed.csv");
    let mixed = sandbox.write(
        "mixed_program.marigold",
        &format!(
            "range(0, 3).return\nrange(10, 12).write_file(\"{}\", csv)",
            literal(&mixed_written)
        ),
    );
    let out = marigold_run(&sandbox, &mixed);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(stdout(&out), "0\n1\n2\n");
    assert_eq!(std::fs::read_to_string(&mixed_written).unwrap(), "10\n11\n");
}

#[cfg(target_os = "linux")]
#[test]
fn run_take_while_programs() {
    let sandbox = Sandbox::new("take-while");

    for (name, predicate, body, range, expected) in [
        (
            "basic",
            "less_than_4",
            "*i < 4",
            "range(0, 10)",
            "0\n1\n2\n3\n",
        ),
        (
            "negative",
            "is_negative",
            "*i < 0",
            "range(-3, 3)",
            "-3\n-2\n-1\n",
        ),
        ("no_resume", "is_even", "*i % 2 == 0", "range(0, 5)", "0\n"),
        (
            "always_true",
            "always_true",
            "true",
            "range(0, 5)",
            "0\n1\n2\n3\n4\n",
        ),
        ("always_false", "always_false", "false", "range(0, 5)", ""),
    ] {
        let argument = if body.contains('i') && body.contains('*') {
            "i"
        } else {
            "_i"
        };
        let program = sandbox.write(
            &format!("take_while_{name}.marigold"),
            &format!(
                "fn {predicate}({argument}: &i32) -> bool {{\n  {body}\n}}\n\n{range}.take_while({predicate}).write_file(\"/dev/stdout\", csv)\n"
            ),
        );
        let out = marigold_run(&sandbox, &program);
        assert!(out.status.success(), "{name}: {}", stderr(&out));
        assert_eq!(stdout(&out), expected, "{name}");
    }
}
