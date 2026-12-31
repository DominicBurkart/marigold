"""Build REAL assembly fixtures from Marigold programs.

For each program: `marigold emit` -> src/marigold_gen.rs, wrap with the `run` prelude, compile
with `cargo rustc ... -- --emit asm=OUT -C debuginfo=line-tables-only -C codegen-units=1`,
copy OUT, normalise machine-specific path prefixes in `.file` lines.

usage: build_fixtures.py OUTDIR [--only NAME] [--configs release,debug,...]
env: MARIGOLD_ROOT (the checkout the cargo path dependencies point to, rewritten to /work/marigold), STANDALONE_DIR (rewritten to /work/standalone), MARIGOLD (path of a built `marigold` CLI), PROJ (scratch project dir), CARGO_TARGET_DIR,
     XSYSROOT (scratch sysroot for cross targets)
"""
import json, os, re, subprocess, sys, shutil

HERE = os.path.dirname(os.path.abspath(__file__))
PROGRAMS = os.path.join(HERE, "..", "..", "marigold-grammar", "tests", "fixtures", "asm", "programs")
PROJ = os.environ["PROJ"]
MARIGOLD = os.environ["MARIGOLD"]
XSYSROOT = os.environ.get("XSYSROOT")
PRELUDE = open(os.path.join(HERE, "prelude.rs")).read()
MAIN_TAIL = '#[tokio::main] async fn main() { use ::marigold::marigold_impl::futures::StreamExt; let mut items = MarigoldFinish::items(include!("marigold_gen.rs").await); while let Some(item) = items.next().await { marigold_print_json!(item); } }'

CONFIGS = {
    "release": dict(args=["--release"], target=None),
    "debug": dict(args=[], target=None),
    "aarch64": dict(args=["--release"], target="aarch64-unknown-linux-gnu"),
    "i686": dict(args=["--release"], target="i686-unknown-linux-gnu"),
    "armv7": dict(args=["--release"], target="armv7-unknown-linux-gnueabihf"),
    "macho": dict(args=["--release"], target="aarch64-apple-darwin"),
    "msvc": dict(args=["--release"], target="x86_64-pc-windows-msvc"),
}


def normalise(s):
    s = s.replace(PROJ, "/work/proj")
    s = s.replace(os.environ.get("MARIGOLD_ROOT", ""), "/work/marigold") if os.environ.get("MARIGOLD_ROOT") else s
    s = s.replace(os.environ.get("STANDALONE_DIR", ""), "/work/standalone") if os.environ.get("STANDALONE_DIR") else s
    s = re.sub(r"/root/\.cargo/registry/src/index\.crates\.io-[0-9a-f]+", "/cargo/registry", s)
    return s


def build(prog, config, out_dir, nonce):
    cfg = CONFIGS[config]
    name = os.path.splitext(os.path.basename(prog))[0]
    gen = subprocess.run([MARIGOLD, "emit", prog], check=True, capture_output=True).stdout
    open(os.path.join(PROJ, "src/marigold_gen.rs"), "wb").write(gen)
    open(os.path.join(PROJ, "src/main.rs"), "w").write(PRELUDE + "\n" + MAIN_TAIL + "\n")
    asm = os.path.join(out_dir, f".tmp-{nonce}.s")
    cmd = ["cargo", "rustc", "--manifest-path", os.path.join(PROJ, "Cargo.toml"), *cfg["args"], "--message-format=json"]
    env = dict(os.environ)
    if cfg["target"]:
        cmd += ["--target", cfg["target"]]
        env["RUSTFLAGS"] = f"--sysroot {XSYSROOT}"
        env["CC_" + cfg["target"].replace("-", "_")] = "clang"
        env["AR_" + cfg["target"].replace("-", "_")] = "llvm-ar"
        if "windows" in cfg["target"]:
            env["CC_" + cfg["target"].replace("-", "_")] = os.path.join(HERE, "shim", "fakecc")
            env["AR_" + cfg["target"].replace("-", "_")] = os.path.join(HERE, "shim", "fakear")
        env["CARGO_TARGET_DIR"] = env["CARGO_TARGET_DIR"] + "-" + cfg["target"]
    cmd += ["--", "--emit", f"asm={asm}", "-C", "debuginfo=line-tables-only", "-C", "codegen-units=1"]
    r = subprocess.run(cmd, capture_output=True, text=True, env=env, cwd=PROJ)
    msgs = [json.loads(l) for l in r.stdout.splitlines() if l.startswith("{")]
    errors = [m["message"]["message"] for m in msgs if m.get("reason") == "compiler-message" and m["message"]["level"] == "error"]
    if not os.path.exists(asm):
        raise SystemExit(f"{name}/{config}: no asm produced; errors={errors} stderr={r.stderr[-400:]}")
    dst = os.path.join(out_dir, f"{name}.{config}.s")
    text = normalise(open(asm, encoding="utf-8").read())
    open(dst, "w", encoding="utf-8", newline="").write(text)
    os.remove(asm)
    return dst, errors, r.returncode


if __name__ == "__main__":
    out = sys.argv[1]
    os.makedirs(out, exist_ok=True)
    only = None
    configs = ["release"]
    a = sys.argv[2:]
    while a:
        k = a.pop(0)
        if k == "--only": only = a.pop(0)
        elif k == "--configs": configs = a.pop(0).split(",")
    n = 0
    for prog in sorted(os.listdir(PROGRAMS)):
        if only and only not in prog: continue
        for c in configs:
            n += 1
            dst, errors, rc = build(os.path.join(PROGRAMS, prog), c, out, n)
            print(f"{prog} {c}: {os.path.getsize(dst)} bytes rc={rc} errors={[e[:60] for e in errors]}")
