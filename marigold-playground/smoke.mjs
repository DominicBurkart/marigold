import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const bundle = resolve(process.argv[2] ?? "target/marigold-playground-web");
const { initSync, inspect, build_info } = await import(
  pathToFileURL(join(bundle, "marigold_playground.js"))
);
initSync({ module: readFileSync(join(bundle, "marigold_playground_bg.wasm")) });

const run = (source) => JSON.parse(inspect(source));
const codes = (result) => result.diagnostics.map((d) => d.code);

assert.deepEqual(JSON.parse(build_info()).features, ["io"]);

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
assert.deepEqual(codes(run("(".repeat(60000))), ["too-complex"]);

const nested = (open, core, close, depth) => open.repeat(depth) + core + close.repeat(depth);
for (const open of ["Option < ", "Vec < "]) {
  for (const depth of [257, 600, 1200]) {
    const program = `struct S { a: ${nested(open, "i32", " >", depth)} }`;
    assert.deepEqual(codes(run(program)), ["too-complex"], `${open}${depth}`);
  }
}
const depth = 248;
const length = 3936;
const atLimit = {
  selectAll: `${nested("select_all(", "range(0, 1)", ")", depth)}.return`,
  boundParens: `struct S { a: int[0, ${nested("(", "1", ")", depth)}] }`,
  options: `struct S { a: ${nested("Option<", "i32", ">", depth)} }`,
  generics: `struct S { a: ${nested("Vec<", "i32", ">", depth)} }`,
  blocks: `fn f() -> i32 { ${nested("{", "1", "}", depth)} }`,
  arrays: `fn f(x: ${nested("[", "i32", "]", depth)}) -> i32 { 1 }`,
  boundNegation: `struct S { a: int[0, ${"-".repeat(length)}1] }`,
  boundSum: `struct S { a: int[0, 1${"+1".repeat(length / 2)}] }`,
  not: `fn f(x: bool) -> bool { ${"!".repeat(length)}x }`,
  negate: `fn f(x: i32) -> i32 { ${"- ".repeat(length)}x }`,
  sum: `fn f(x: i32) -> i32 { x${" + x".repeat(length / 2)} }`,
  fields: `fn f(x: i32) -> i32 { x${".a".repeat(length / 2)} }`,
  elseIf: `fn f(x: bool) -> i32 { if x { 1 }${" else if x { 1 }".repeat(200)} else { 0 } }`,
  chain: `range(0, 9)${".map(f)".repeat(240)}.return`,
  filterChain: `range(0, 9)${".filter(f)".repeat(240)}.return`,
  keepChain: `range(0, 9)${".keep_first_n(1, f)".repeat(240)}.return`,
  spacedOptions: `struct S { a: ${nested("Option < ", "i32", " >", depth)} }`,
  spacedGenerics: `struct S { a: ${nested("Vec < ", "i32", " >", depth)} }`,
  rustParens: `fn f() -> i32 { ${nested("(", "1", ")", depth)} }`,
  rustIfs: `fn f() -> i32 { ${nested("if true { ", "1", " } else { 0 }", depth / 2)} }`,
  rustClosures: `fn f() -> i32 { ${nested("|| ", "1", "", length / 3)} }`,
  rustDeref: `fn f(x: i32) -> i32 { ${"*".repeat(length)}x }`,
  rustAssign: `fn f(x: i32) -> i32 { ${"x = ".repeat(length / 2)}x }`,
};
for (const [name, program] of Object.entries(atLimit)) {
  const result = run(program);
  assert.ok(!codes(result).includes("too-complex"), name);
}

console.log("smoke test passed");
