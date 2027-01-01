//! Helpers shared by `build_cli.rs`, `build_e2e.rs` and `claims_cli.rs` (issue #400, task T6).
//!
//! Oracle policy: positions are computed here by counting characters of the SOURCE (or of the
//! generated Rust the test obtained from `marigold_generate`), never by `LineIndex`, `Remapper`
//! or the renderer. The only wall-clock use is the plain 60 s hang guard of `guarded`.
#![allow(dead_code)]

use serde_json::{json, Value};
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};

pub const HANG_GUARD_SECONDS: u64 = 60;

pub struct Sandbox {
    pub root: PathBuf,
    pub home: PathBuf,
    pub tmp: PathBuf,
}

impl Sandbox {
    pub fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("marigold-t6-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let home = root.join("home");
        let tmp = root.join("tmp");
        std::fs::create_dir_all(&home).unwrap();
        std::fs::create_dir_all(&tmp).unwrap();
        Sandbox { root, home, tmp }
    }

    pub fn write(&self, name: &str, contents: impl AsRef<[u8]>) -> PathBuf {
        let path = self.root.join(name);
        std::fs::write(&path, contents).unwrap();
        path
    }

    pub fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    pub fn project(&self, program_name: &str) -> PathBuf {
        self.home.join(".marigold").join(program_name)
    }

    pub fn read_project_file(&self, program_name: &str, rel: &str) -> Vec<u8> {
        std::fs::read(self.project(program_name).join(rel)).unwrap()
    }
}

impl Drop for Sandbox {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

pub fn marigold(sb: &Sandbox) -> Command {
    let mut c = Command::new(env!("CARGO_BIN_EXE_marigold"));
    c.current_dir(&sb.root)
        .env("HOME", &sb.home)
        .env("USERPROFILE", &sb.home)
        .env("TMPDIR", &sb.tmp)
        .env("TEMP", &sb.tmp)
        .env("TMP", &sb.tmp)
        .env("MARIGOLD_WORKSPACE_PATH", env!("CARGO_MANIFEST_DIR"))
        .env_remove("NO_COLOR")
        .env_remove("COLUMNS")
        .env_remove("CLICOLOR_FORCE")
        .env_remove("CARGO_TERM_COLOR")
        .env("TERM", "xterm");
    c
}

/// A `sh -c SCRIPT` with the environment of [`marigold`] and `$MG` naming the binary, for
/// pipelines that use the tool the way a script does.
#[cfg(unix)]
pub fn sh(sb: &Sandbox, script: &str) -> Command {
    let template = marigold(sb);
    let mut c = Command::new("sh");
    c.current_dir(&sb.root);
    for (key, value) in template.get_envs() {
        match value {
            Some(value) => c.env(key, value),
            None => c.env_remove(key),
        };
    }
    c.env("MG", env!("CARGO_BIN_EXE_marigold"))
        .arg("-c")
        .arg(script);
    c
}

/// Run `cmd` to completion with a plain hang guard; `stdin` is written and closed.
pub fn guarded(mut cmd: Command, stdin: Option<&[u8]>) -> Output {
    cmd.stdout(Stdio::piped()).stderr(Stdio::piped());
    cmd.stdin(if stdin.is_some() {
        Stdio::piped()
    } else {
        Stdio::null()
    });
    let mut child: Child = cmd.spawn().unwrap();
    let writer = stdin.map(|bytes| {
        let mut pipe = child.stdin.take().unwrap();
        let bytes = bytes.to_vec();
        std::thread::spawn(move || {
            let _ = pipe.write_all(&bytes);
        })
    });
    let mut out = child.stdout.take().unwrap();
    let mut err = child.stderr.take().unwrap();
    let out_thread = std::thread::spawn(move || {
        let mut v = Vec::new();
        let _ = out.read_to_end(&mut v);
        v
    });
    let err_thread = std::thread::spawn(move || {
        let mut v = Vec::new();
        let _ = err.read_to_end(&mut v);
        v
    });
    let mut waited = 0u64;
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if waited >= HANG_GUARD_SECONDS * 1000 {
            let _ = child.kill();
            let _ = child.wait();
            panic!("subprocess hung for {HANG_GUARD_SECONDS} s and was killed");
        }
        std::thread::sleep(std::time::Duration::from_millis(10));
        waited += 10;
    };
    if let Some(w) = writer {
        let _ = w.join();
    }
    Output {
        status,
        stdout: out_thread.join().unwrap(),
        stderr: err_thread.join().unwrap(),
    }
}

pub fn text(bytes: &[u8]) -> &str {
    std::str::from_utf8(bytes).expect("output is UTF-8")
}

pub fn code(out: &Output) -> i32 {
    out.status.code().expect("exited by a signal")
}

/// 1-based (line, column in scalar values) of the first occurrence of `needle` in `text`,
/// counted character by character.
pub fn line_col(text: &str, needle: &str) -> (usize, usize) {
    let at = text
        .find(needle)
        .unwrap_or_else(|| panic!("{needle:?} not in {text:?}"));
    let (mut line, mut col) = (1, 1);
    for (i, c) in text.char_indices() {
        if i == at {
            return (line, col);
        }
        if c == '\n' {
            line += 1;
            col = 1;
        } else {
            col += 1;
        }
    }
    unreachable!()
}

/// A rustc span of the first occurrence of `needle` in `rust` (file `file`), every number
/// derived by counting characters of `rust`.
pub fn span_of(file: &str, rust: &str, needle: &str, primary: bool, label: Option<&str>) -> Value {
    let start = rust
        .find(needle)
        .unwrap_or_else(|| panic!("{needle:?} not in the generated Rust"));
    span_at(file, rust, start, start + needle.len(), primary, label)
}

pub fn span_at(
    file: &str,
    rust: &str,
    start: usize,
    end: usize,
    primary: bool,
    label: Option<&str>,
) -> Value {
    let col_of = |at: usize| {
        let line_start = rust[..at].rfind('\n').map_or(0, |i| i + 1);
        rust[line_start..at].chars().count() + 1
    };
    let line_of = |at: usize| rust[..at].matches('\n').count() + 1;
    let (ls, le) = (line_of(start), line_of(end));
    let lines: Vec<&str> = rust.split('\n').collect();
    let texts: Vec<Value> = (ls..=le)
        .map(|n| {
            let t = lines[n - 1].strip_suffix('\r').unwrap_or(lines[n - 1]);
            let from = if n == ls { col_of(start) } else { 1 };
            let to = if n == le {
                col_of(end)
            } else {
                t.chars().count() + 1
            };
            json!({"text": t, "highlight_start": from, "highlight_end": to})
        })
        .collect();
    json!({
        "file_name": file, "byte_start": start, "byte_end": end,
        "line_start": ls, "line_end": le, "column_start": col_of(start), "column_end": col_of(end),
        "is_primary": primary, "label": label, "text": texts,
        "suggested_replacement": null, "suggestion_applicability": null, "expansion": null,
    })
}

pub fn diagnostic(level: &str, code: Option<&str>, message: &str, spans: Vec<Value>) -> Value {
    json!({
        "$message_type": "diagnostic", "message": message,
        "code": code.map(|c| json!({"code": c, "explanation": null})),
        "level": level, "spans": spans, "children": [],
        "rendered": format!("{level}: {message}\n  --> machine/path.rs:1:1\n"),
    })
}

pub fn message_line(manifest: &str, d: &Value) -> String {
    json!({
        "reason": "compiler-message", "package_id": "path+file:///x#prog@0.0.1",
        "manifest_path": manifest,
        "target": {"kind": ["bin"], "crate_types": ["bin"], "name": "prog", "src_path": "/x/src/main.rs", "edition": "2021"},
        "message": d,
    })
    .to_string()
}

pub fn artifact_line(manifest: &str, exe: Option<&Path>) -> String {
    json!({
        "reason": "compiler-artifact", "package_id": "path+file:///x#prog@0.0.1",
        "manifest_path": manifest,
        "target": {"kind": ["bin"], "crate_types": ["bin"], "name": "prog", "src_path": "/x/src/main.rs", "edition": "2021"},
        "profile": {"opt_level": "0"}, "features": [], "filenames": [],
        "executable": exe.map(|e| e.to_str().unwrap()), "fresh": false,
    })
    .to_string()
}

pub fn finished_line(success: bool) -> String {
    json!({"reason": "build-finished", "success": success}).to_string()
}

#[cfg(unix)]
pub mod shim {
    use super::*;
    use std::os::unix::fs::PermissionsExt;

    /// A stand-in for `cargo`: records its arguments, prints a canned JSON stream with the
    /// manifest path substituted the way cargo prints it (canonical), and exits as told.
    pub struct Shim {
        pub script: PathBuf,
        log: PathBuf,
        stdout: PathBuf,
        stderr: PathBuf,
        exit: PathBuf,
    }

    impl Shim {
        pub fn new(sb: &Sandbox) -> Shim {
            let dir = sb.root.join("shim");
            std::fs::create_dir_all(&dir).unwrap();
            let s = Shim {
                script: dir.join("cargo"),
                log: dir.join("log.txt"),
                stdout: dir.join("stdout.template"),
                stderr: dir.join("stderr.txt"),
                exit: dir.join("exit.txt"),
            };
            std::fs::write(&s.exit, "0").unwrap();
            std::fs::write(&s.stdout, "").unwrap();
            let script = format!(
                r#"#!/bin/sh
{{
  echo "--invocation"
  for a in "$@"; do printf 'arg=%s\n' "$a"; done
  echo "cwd=$(pwd -P)"
  echo "offline=${{CARGO_NET_OFFLINE:-}}"
}} >> '{log}'
if [ -e '{stdin_log}' ]; then cat >> '{stdin_log}'; fi
manifest=""
prev=""
for a in "$@"; do
  if [ "$prev" = "--manifest-path" ]; then manifest="$a"; fi
  prev="$a"
done
real=$(cd "$(dirname "$manifest")" && pwd -P)
LC_ALL=C sed -e "s|@MANIFEST@|$real/Cargo.toml|g" -e "s|@DIR@|$real|g" '{stdout}'
if [ -s '{stderr}' ]; then cat '{stderr}' >&2; fi
exit "$(cat '{exit}')"
"#,
                log = s.log.display(),
                stdin_log = dir.join("stdin.txt").display(),
                stdout = s.stdout.display(),
                stderr = s.stderr.display(),
                exit = s.exit.display()
            );
            write_executable(&s.script, &script);
            s
        }

        /// Make the stand-in record what it reads from its standard input. Off by default: with
        /// an inherited, never-closed stdin the read would not return.
        pub fn record_stdin(&self) {
            std::fs::write(self.script.parent().unwrap().join("stdin.txt"), "").unwrap();
        }

        /// Everything the stand-in read from its standard input over all invocations.
        pub fn stdin_seen(&self) -> Vec<u8> {
            std::fs::read(self.script.parent().unwrap().join("stdin.txt")).unwrap_or_default()
        }

        pub fn stdout_template(&self, lines: &[String]) {
            let mut text = lines.join("\n");
            text.push('\n');
            std::fs::write(&self.stdout, text).unwrap();
        }

        pub fn raw_stdout_template(&self, text: &str) {
            std::fs::write(&self.stdout, text).unwrap();
        }

        pub fn stderr_text(&self, text: &str) {
            std::fs::write(&self.stderr, text).unwrap();
        }

        pub fn exit_with(&self, code: i32) {
            std::fs::write(&self.exit, code.to_string()).unwrap();
        }

        /// One entry per invocation: its arguments (without the `arg=` prefix), cwd, offline.
        pub fn invocations(&self) -> Vec<Vec<String>> {
            let log = std::fs::read_to_string(&self.log).unwrap_or_default();
            let mut all: Vec<Vec<String>> = Vec::new();
            for line in log.lines() {
                if line == "--invocation" {
                    all.push(Vec::new());
                } else if let Some(v) = all.last_mut() {
                    v.push(line.to_string());
                }
            }
            all
        }

        pub fn command(&self, sb: &Sandbox) -> Command {
            let mut c = marigold(sb);
            c.env("CARGO", &self.script);
            c
        }
    }

    pub fn write_executable(path: &Path, script: &str) {
        std::fs::write(path, script).unwrap();
        let mut perms = std::fs::metadata(path).unwrap().permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(path, perms).unwrap();
    }
}

/// Environment for tests that run the real cargo: the user's cargo and rustup homes, one
/// target directory shared by every test of the workspace run, the workspace as the
/// `marigold` dependency, and no network once the warm-up has succeeded.
pub mod real {
    use super::*;
    use std::sync::OnceLock;

    pub fn skipped() -> bool {
        let skip = std::env::var("MARIGOLD_TEST_NO_CARGO").is_ok_and(|v| v == "1");
        if skip {
            eprintln!("SKIPPED: MARIGOLD_TEST_NO_CARGO=1");
        }
        skip
    }

    pub fn shared_target() -> PathBuf {
        Path::new(env!("CARGO_TARGET_TMPDIR")).join("cli-target")
    }

    fn home_dir_var() -> PathBuf {
        std::env::var_os("HOME")
            .or_else(|| std::env::var_os("USERPROFILE"))
            .map(PathBuf::from)
            .expect("HOME or USERPROFILE must locate the cargo and rustup homes")
    }

    pub fn apply(c: &mut Command, offline: bool) {
        let cargo_home = std::env::var_os("CARGO_HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| home_dir_var().join(".cargo"));
        let rustup_home = std::env::var_os("RUSTUP_HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| home_dir_var().join(".rustup"));
        c.env("CARGO_HOME", cargo_home)
            .env("RUSTUP_HOME", rustup_home)
            .env("CARGO_TARGET_DIR", shared_target())
            .env("CARGO_TERM_COLOR", "never")
            .env_remove("CARGO");
        if offline {
            c.env("CARGO_NET_OFFLINE", "true");
        }
    }

    static WARM: OnceLock<()> = OnceLock::new();

    /// Build a trivial program once per test process, with the network allowed and without
    /// a hang guard (a cold build of the dependencies takes minutes). Everything after it
    /// runs offline and under the hang guard.
    pub fn warm_up() {
        WARM.get_or_init(|| {
            let sb = Sandbox::new("warmup");
            let program = sb.write("warm_up.marigold", "range(0, 1).return");
            let mut c = marigold(&sb);
            apply(&mut c, false);
            let out = c
                .args(["build", "--unoptimized"])
                .arg(&program)
                .output()
                .unwrap();
            assert!(
                out.status.success(),
                "warm-up build failed (set MARIGOLD_TEST_NO_CARGO=1 to skip the real-cargo tests): {}",
                String::from_utf8_lossy(&out.stderr)
            );
        });
    }

    /// [`super::sh`] with the environment of the real-cargo tests.
    #[cfg(unix)]
    pub fn shell(sb: &Sandbox, script: &str) -> Command {
        warm_up();
        let mut c = super::sh(sb, script);
        apply(&mut c, true);
        c
    }

    pub fn marigold_real(sb: &Sandbox) -> Command {
        warm_up();
        let mut c = marigold(sb);
        apply(&mut c, true);
        c
    }
}
