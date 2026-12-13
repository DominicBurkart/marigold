import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const bundle = resolve(process.argv[2] ?? "target/marigold-playground-web");
const script = pathToFileURL(join(bundle, "marigold_playground.js")).href;
const wasm = new WebAssembly.Module(readFileSync(join(bundle, "marigold_playground_bg.wasm")));
let instances = 0;

async function load() {
  const module = await import(`${script}?${instances++}`);
  module.initSync({ module: wasm });
  return module;
}

const shared = await load();
const run = (source) => JSON.parse(shared.inspect(source));
const fresh = async (name, source) => {
  const { inspect } = await load();
  const started = performance.now();
  let result;
  try {
    result = JSON.parse(inspect(source));
  } catch (error) {
    assert.fail(`${name}: ${error.message}`);
  }
  const seconds = (performance.now() - started) / 1000;
  assert.ok(seconds < 10, `${name} took ${seconds.toFixed(1)}s`);
  return result;
};
const codes = (result) => result.diagnostics.map((d) => d.code);

assert.deepEqual(JSON.parse(shared.build_info()).features, ["io"]);

const valid = run("struct S { a: i32 }\nx = range(0, 5)\nx.return");
assert.match(valid.rust, /^async \{\n/);
assert.match(valid.rust, /serde/);
assert.deepEqual(valid.diagnostics, []);
assert.equal(valid.streams.length, 2);
assert.equal(valid.program.time, "O(1)");

const source = "range(0, 3).map(f).return /* \u{1F600} */ §";
const broken = run(source);
assert.equal(broken.rust, null);
assert.equal(broken.diagnostics[0].severity, "error");
assert.equal(broken.diagnostics[0].start, source.indexOf("/*"));
assert.ok(broken.tokens.some((t) => source.slice(t.start, t.end) === "/* \u{1F600} */"));

assert.deepEqual(codes(run(" ".repeat(64 * 1024 + 1))), ["input-too-large"]);
assert.deepEqual(codes(run(" ".repeat(10 * 1024 * 1024 + 1))), ["input-too-large"]);

const nest = (open, core, close, depth) => open.repeat(depth) + core + close.repeat(depth);
const fn = (body) => `fn f(x: i32) -> i32 { ${body} }`;
const shapes = {
  selectAll: [90, (d) => `${nest("select_all(", "range(0, 1)", ")", d)}.return`],
  boundParens: [390, (d) => `struct S { a: int[0, ${nest("(", "1", ")", d)}] }`],
  boundNegation: [1100, (d) => `struct S { a: int[0, ${"-".repeat(d)}1] }`],
  boundNegationLines: [1100, (d) => `struct S { a: int[0, ${"-\n".repeat(d)}1] }`],
  boundSum: [1100, (d) => `struct S { a: int[0, 1${"+1".repeat(d)}] }`],
  options: [120, (d) => `struct S { a: ${nest("Option<", "i32", ">", d)} }`],
  spacedOptions: [120, (d) => `struct S { a: ${nest("Option < ", "i32", " >", d)} }`],
  generics: [120, (d) => `struct S { a: ${nest("Vec<", "i32", ">", d)} }`],
  arrays: [270, (d) => `fn f(x: ${nest("[", "i32", "]", d)}) -> i32 { 1 }`],
  angles: [120, (d) => `fn f(x: ${nest("<", "1", ">", d)}) -> i32 { 1 }`],
  blocks: [250, (d) => fn(nest("{", "1", "}", d))],
  parens: [270, (d) => fn(nest("(", "1", ")", d))],
  calls: [270, (d) => fn(nest("g(", "1", ")", d))],
  structs: [240, (d) => fn(nest("A { b: ", "1", " }", d))],
  asyncs: [135, (d) => fn(nest("async move { ", "1", " }", d))],
  ifs: [120, (d) => fn(nest("if true { ", "1", " } else { 0 }", d))],
  returns: [560, (d) => fn(`${"return ".repeat(d)}x`)],
  yields: [560, (d) => fn(`${"yield ".repeat(d)}x`)],
  breaks: [560, (d) => fn(`${"break ".repeat(d)}x`)],
  references: [560, (d) => fn(`${"&".repeat(d)}x`)],
  nots: [560, (d) => fn(`${"!".repeat(d)}x`)],
  negations: [560, (d) => fn(`${"- ".repeat(d)}x`)],
  dereferences: [560, (d) => fn(`${"*".repeat(d)}x`)],
  sums: [560, (d) => fn(`x${" + x".repeat(d)}`)],
  assignments: [560, (d) => fn(`${"x = ".repeat(d)}x`)],
  compound: [560, (d) => fn(`${"x += ".repeat(d / 2)}x`)],
  fields: [560, (d) => fn(`x${".a".repeat(d)}`)],
  questions: [560, (d) => fn(`x${"?".repeat(d)}`)],
  casts: [560, (d) => fn(`x${" as i32".repeat(d)}`)],
  closures: [270, (d) => fn(`${"|a| ".repeat(d)}x`)],
  callChain: [270, (d) => fn(`x${"()".repeat(d)}`)],
  indexChain: [270, (d) => fn(`x${"[0]".repeat(d)}`)],
  elseIfs: [200, (d) => fn(`if x { 1 }${" else if x { 1 }".repeat(d)} else { 0 }`)],
  refType: [560, (d) => `fn f(x: ${"&".repeat(d)}i32) -> i32 { 1 }`],
  refTypeAfterCalls: [
    560,
    (d) => `fn f(x: ${"&".repeat(d)}i32) -> i32 { ${"g(); ".repeat(Math.min(d, 390))}1 }`,
  ],
  pointerType: [270, (d) => fn(`let a: ${"*const ".repeat(d)}i32; 1`)],
  fnType: [115, (d) => fn(`let a: ${"fn() -> ".repeat(d)}i32; 1`)],
  dynType: [70, (d) => fn(`let a: ${nest("Box<dyn Fn() -> ", "i32", ">", d)}; 1`)],
  maps: [190, (d) => `range(0, 9)${".map(f)".repeat(d)}.return`],
  filters: [45, (d) => `range(0, 9)${".filter(f)".repeat(d)}.return`],
  keeps: [100, (d) => `range(0, 9)${".keep_first_n(1, f)".repeat(d)}.return`],
  oks: [80, (d) => `range(0, 9)${".ok()".repeat(d)}.return`],
};

for (const [name, [depth, make]] of Object.entries(shapes)) {
  const atLimit = await fresh(`${name} ${depth}`, make(depth));
  assert.ok(!codes(atLimit).includes("too-complex"), `${name} ${depth} was rejected`);
  for (const factor of [1.3, 2, 4, 16]) {
    const source = make(Math.ceil(depth * factor));
    await fresh(`${name} x${factor}`, source);
  }
  for (const size of [3000, 3800, 8000]) {
    const source = make(size);
    if (source.length <= 64 * 1024) await fresh(`${name} ${size}`, source);
  }
}

const tooComplex = {
  returnChain: fn(`${"return ".repeat(3000)}x`),
  yieldChain: fn(`${"yield ".repeat(3000)}x`),
  referencesAfterCalls: `${"g(); ".repeat(3000)}fn f(x: ${"&".repeat(3800)}i32) -> i32 { 1 }`,
  longNumber: fn("9".repeat(65_000)),
  openers: "(".repeat(60_000),
};
for (const [name, program] of Object.entries(tooComplex)) {
  const result = await fresh(name, program);
  assert.ok(result.rust === null, name);
}

const skipped = {
  byteRawString:
    'fn f() -> i32 { let _ = br#"""#; 1 } range(0, 1000000).permutations(52428).return ',
  manyStreams:
    "x = range(0, 170141183460469231731687303715884105727).permutations(2000)\n" +
    "x.return\n".repeat(900),
  slowFormatting:
    `x = range(0, 1${"0".repeat(999)}).combinations(100)\n` + "x.return\n".repeat(198),
};
for (const [name, program] of Object.entries(skipped)) {
  assert.deepEqual(codes(await fresh(name, program)), ["analysis-skipped"], name);
}

const accepted = {
  comparisons: fn(`${"let a = x < 1; ".repeat(260)}x`),
  comment: fn(`x // ${"word ".repeat(4100)}\n`),
  streams: `x = range(0, 9)\n${"x.return\n".repeat(900)}`,
};
for (const [name, program] of Object.entries(accepted)) {
  const result = await fresh(name, program);
  assert.ok(!codes(result).includes("too-complex"), name);
}

await fresh("unterminatedQuotes", '"\\"\n'.repeat(16_000));

console.log("smoke test passed");
