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

fn checked_in(relative: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join(relative)
}

#[cfg(unix)]
fn run_checked_in(relative: &str) -> String {
    let sandbox = Sandbox::new(&relative.replace(['/', '.'], "-"));
    let out = marigold_run(&sandbox, &checked_in(relative));
    assert!(out.status.success(), "{relative}: {}", stderr(&out));
    stdout(&out)
}

#[cfg(unix)]
#[test]
fn run_integers_example() {
    assert_eq!(
        run_checked_in("examples/integers.marigold"),
        "0\n1\n2\n3\n4\n5\n6\n7\n8\n9\n"
    );
}

#[cfg(unix)]
#[test]
fn run_hello_world_example() {
    assert_eq!(run_checked_in("hello_world.marigold"), "0\n1\n2\n3\n4\n");
}

#[cfg(unix)]
mod palette {
    use super::run_checked_in;
    use std::collections::BTreeSet;

    type Color = [i64; 3];

    fn linear(channel: i64) -> i64 {
        let v = channel as f64 / 255.0;
        let linear = if channel <= 10 {
            v / 12.92
        } else {
            ((v + 0.055) / 1.055).powf(2.4)
        };
        (linear * 1_000_000.0).round() as i64
    }

    fn pair_score(a: Color, b: Color) -> i64 {
        let (a, b) = (a.map(linear), b.map(linear));
        let diff = |weights: Color| {
            (0..3)
                .map(|i| weights[i] * (a[i] - b[i]))
                .sum::<i64>()
                .abs()
        };
        let l = diff([390473, 549904, 8902]);
        let m = diff([70926, 963107, 1358]);
        let s = diff([23143, 128012, 936052]);
        let luminance = diff([212673, 715152, 72175]);
        (l + m + s).min(l + s).min(m + s).min(l + m).min(luminance)
    }

    fn score(p: &[Color; 3]) -> i64 {
        pair_score(p[0], p[1])
            .min(pair_score(p[0], p[2]))
            .min(pair_score(p[1], p[2]))
    }

    fn assert_top_five(relative: &str, candidates: &[[Color; 3]]) {
        let printed: Vec<[Color; 3]> = run_checked_in(relative)
            .lines()
            .map(|line| {
                let channels: Vec<i64> = line
                    .split(',')
                    .map(|field| field.parse().unwrap_or_else(|e| panic!("{line}: {e}")))
                    .collect();
                assert_eq!(channels.len(), 9, "{line}");
                std::array::from_fn(|color| std::array::from_fn(|i| channels[color * 3 + i]))
            })
            .collect();

        let allowed: BTreeSet<_> = candidates.iter().collect();
        for palette in &printed {
            assert!(allowed.contains(palette), "{relative}: {palette:?}");
        }
        assert_eq!(printed.iter().collect::<BTreeSet<_>>().len(), printed.len());

        let mut best: Vec<i64> = candidates.iter().map(score).collect();
        best.sort_unstable_by(|a, b| b.cmp(a));
        best.truncate(5);
        assert_eq!(
            printed.iter().map(score).collect::<Vec<_>>(),
            best,
            "{relative}"
        );
    }

    #[test]
    fn run_brute_force_palette_example() {
        let levels = [0, 51, 102, 153, 204, 255];
        let mut colors = Vec::new();
        for r in levels {
            for g in levels {
                for b in levels {
                    colors.push([r, g, b]);
                }
            }
        }
        let mut candidates = Vec::new();
        for i in 0..colors.len() {
            for j in i + 1..colors.len() {
                for k in j + 1..colors.len() {
                    candidates.push([colors[i], colors[j], colors[k]]);
                }
            }
        }
        assert_top_five("examples/color-palette-picker.marigold", &candidates);
    }

    fn wheel_color(hue: i64, ring: i64) -> Color {
        let step = (hue % 3) * 85;
        let base = match (hue % 18) / 3 {
            0 => [255, step, 0],
            1 => [255 - step, 255, 0],
            2 => [0, 255, step],
            3 => [0, 255 - step, 255],
            4 => [step, 0, 255],
            _ => [255, 0, 255 - step],
        };
        match ring {
            0 => [255; 3],
            1 => base.map(|c| c + (255 - c) * 2 / 3),
            2 => base,
            3 => base.map(|c| c * 2 / 3),
            4 => base.map(|c| c / 3),
            _ => [0; 3],
        }
    }

    #[test]
    fn run_geometric_palette_example() {
        let mut candidates = Vec::new();
        for hue in 0..6 {
            for r0 in 0..6 {
                for r1 in 0..6 {
                    for r2 in 0..6 {
                        candidates.push([
                            wheel_color(hue, r0),
                            wheel_color(hue + 6, r1),
                            wheel_color(hue + 12, r2),
                        ]);
                    }
                }
            }
        }
        assert_top_five(
            "examples/color-palette-picker-geometric.marigold",
            &candidates,
        );
    }
}
