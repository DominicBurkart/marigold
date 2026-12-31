import test from 'node:test';
import assert from 'node:assert/strict';
import { V, tokens } from './helpers.mjs';

const rust = (t) => tokens(t, V.tokenizeRust);
const mari = (t) => tokens(t, V.tokenizeMarigold);

const RUST_CASES = [
  ['a string holding // is not a comment', 'let s = "a // b"; // c', [['keyword', 'let'], ['variable', 's'], ['operator', '='], ['string', '"a // b"'], ['punctuation', ';'], ['comment', '// c']]],
  ['a url in a string, then a real comment', '"http://x" // real', [['string', '"http://x"'], ['comment', '// real']]],
  ['raw strings with quotes and hashes inside', 'r#"he said "hi" // no"# x', [['string', 'r#"he said "hi" // no"#'], ['variable', 'x']]],
  ['a raw string needs the matching number of hashes', 'r##"a"# b"## y', [['string', 'r##"a"# b"##'], ['variable', 'y']]],
  ['raw string without hashes does not process escapes', 'r"a\\" b', [['string', 'r"a\\"'], ['variable', 'b']]],
  ['nested generics end in one >> operator', 'Vec<Vec<u8>>', [['type', 'Vec'], ['operator', '<'], ['type', 'Vec'], ['operator', '<'], ['type', 'u8'], ['operator', '>>']]],
  ['lifetimes and references', "fn f<'a>(x: &'a str) -> &'static str", [['keyword', 'fn'], ['function', 'f'], ['operator', '<'], ['lifetime', "'a"], ['operator', '>'], ['punctuation', '('], ['variable', 'x'], ['punctuation', ':'], ['operator', '&'], ['lifetime', "'a"], ['type', 'str'], ['punctuation', ')'], ['operator', '->'], ['operator', '&'], ['lifetime', "'static"], ['type', 'str']]],
  ['char literals are not lifetimes', "'a' '\\'' '\\u{1F600}' b'x' '\u{1F600}'", [['string', "'a'"], ['string', "'\\''"], ['string', "'\\u{1F600}'"], ['string', "b'x'"], ['string', "'\u{1F600}'"]]],
  ['a lifetime followed by a comma and a char literal with a quote after', "<'a, 'b> 'c'", [['operator', '<'], ['lifetime', "'a"], ['punctuation', ','], ['lifetime', "'b"], ['operator', '>'], ['string', "'c'"]]],
  ['block comments nest', '/* a /* b */ c */ x', [['comment', '/* a /* b */ c */'], ['variable', 'x']]],
  ['doc comments are comments', '/// d\n//! e\nx', [['comment', '/// d'], ['comment', '//! e'], ['variable', 'x']]],
  ['number forms', '0x1F_u8 1.5e-3f64 1_000 0b101 2e10', [['number', '0x1F_u8'], ['number', '1.5e-3f64'], ['number', '1_000'], ['number', '0b101'], ['number', '2e10']]],
  ['a range is not a float and a method call is not a fraction', '1..2 1.max(2) x.0', [['number', '1'], ['operator', '..'], ['number', '2'], ['number', '1'], ['punctuation', '.'], ['function', 'max'], ['punctuation', '('], ['number', '2'], ['punctuation', ')'], ['variable', 'x'], ['punctuation', '.'], ['number', '0']]],
  ['attributes are one token', '#[derive(Debug, Clone)]\nstruct S;', [['attribute', '#[derive(Debug, Clone)]'], ['keyword', 'struct'], ['type', 'S'], ['punctuation', ';']]],
  ['an attribute may contain ] in a string', '#[serde(rename = "a]b")] x', [['attribute', '#[serde(rename = "a]b")]'], ['variable', 'x']]],
  ['macros', 'println!("{}", x)', [['macro', 'println'], ['operator', '!'], ['punctuation', '('], ['string', '"{}"'], ['punctuation', ','], ['variable', 'x'], ['punctuation', ')']]],
  ['!= is not a macro call', 'a != b', [['variable', 'a'], ['operator', '!='], ['variable', 'b']]],
  ['paths', '::marigold::impl_::*;', [['punctuation', '::'], ['variable', 'marigold'], ['punctuation', '::'], ['variable', 'impl_'], ['punctuation', '::'], ['operator', '*'], ['punctuation', ';']]],
  ['byte, c and raw byte strings', 'b"x\\"y" br#"z"# c"s"', [['string', 'b"x\\"y"'], ['string', 'br#"z"#'], ['string', 'c"s"']]],
  ['raw identifiers', 'r#type', [['variable', 'r#type']]],
  ['identifiers that start like literals', 'bar car rate', [['variable', 'bar'], ['variable', 'car'], ['variable', 'rate']]],
  ['unterminated string runs to the end', 'x "abc\ny', [['variable', 'x'], ['string', '"abc\ny']]],
  ['unterminated block comment runs to the end', 'x /* abc', [['variable', 'x'], ['comment', '/* abc']]],
  ['unterminated raw string runs to the end', 'r#"abc"', [['string', 'r#"abc"']]],
  ['unicode identifiers and astral strings keep UTF-16 offsets', 'let \u00e9 = "\u{1F600}" x', [['keyword', 'let'], ['variable', '\u00e9'], ['operator', '='], ['string', '"\u{1F600}"'], ['variable', 'x']]],
  ['functions are names before a parenthesis or after fn', 'fn go() { go2(1); }', [['keyword', 'fn'], ['function', 'go'], ['punctuation', '('], ['punctuation', ')'], ['punctuation', '{'], ['function', 'go2'], ['punctuation', '('], ['number', '1'], ['punctuation', ')'], ['punctuation', ';'], ['punctuation', '}']]]
];

for (const [name, text, want] of RUST_CASES) {
  test(`rust tokens: ${name}`, () => { assert.deepEqual(rust(text), want); });
}

const MARIGOLD_CASES = [
  ['a stream', 'range(0, 3).return', [['function', 'range'], ['punctuation', '('], ['number', '0'], ['punctuation', ','], ['number', '3'], ['punctuation', ')'], ['punctuation', '.'], ['keyword', 'return']]],
  ['a stream variable', 'x = range(0, 5)', [['variable', 'x'], ['operator', '='], ['function', 'range'], ['punctuation', '('], ['number', '0'], ['punctuation', ','], ['number', '5'], ['punctuation', ')']]],
  ['a struct', 'struct R { a: i32 }', [['keyword', 'struct'], ['type', 'R'], ['punctuation', '{'], ['variable', 'a'], ['punctuation', ':'], ['type', 'i32'], ['punctuation', '}']]],
  ['hyphenated names outside braces are one word, inside braces they are subtraction', 'my-var { a-b }', [['variable', 'my-var'], ['punctuation', '{'], ['variable', 'a'], ['operator', '-'], ['variable', 'b'], ['punctuation', '}']]],
  ['a function body with a block comment and a string', 'fn pick(x: &str) -> bool { /* \u00e9 */ x == "\u65e5\u672c\u8a9e}" }', [['keyword', 'fn'], ['variable', 'pick'], ['punctuation', '('], ['variable', 'x'], ['punctuation', ':'], ['operator', '&'], ['type', 'str'], ['punctuation', ')'], ['operator', '->'], ['type', 'bool'], ['punctuation', '{'], ['comment', '/* \u00e9 */'], ['variable', 'x'], ['operator', '=='], ['string', '"\u65e5\u672c\u8a9e}"'], ['punctuation', '}']]],
  ['types and keywords', 'Self string_10 Foo bar default', [['keyword', 'Self'], ['type', 'string_10'], ['type', 'Foo'], ['variable', 'bar'], ['keyword', 'default']]],
  ['enum variants with string values', 'enum Mood { Happy = "\u{1F600}", Sad }', [['keyword', 'enum'], ['type', 'Mood'], ['punctuation', '{'], ['type', 'Happy'], ['operator', '='], ['string', '"\u{1F600}"'], ['punctuation', ','], ['type', 'Sad'], ['punctuation', '}']]],
  ['numbers', '1_000 3.14 0..=5', [['number', '1_000'], ['number', '3.14'], ['number', '0'], ['operator', '..='], ['number', '5']]],
  ['comments', '// c\nx /* d */', [['comment', '// c'], ['variable', 'x'], ['comment', '/* d */']]],
  ['a path with a quote and a dot', 'read_file("a.csv", csv, struct=R).ok()', [['function', 'read_file'], ['punctuation', '('], ['string', '"a.csv"'], ['punctuation', ','], ['keyword', 'csv'], ['punctuation', ','], ['keyword', 'struct'], ['operator', '='], ['type', 'R'], ['punctuation', ')'], ['punctuation', '.'], ['function', 'ok'], ['punctuation', '('], ['punctuation', ')']]]
];

for (const [name, text, want] of MARIGOLD_CASES) {
  test(`marigold tokens: ${name}`, () => { assert.deepEqual(mari(text), want); });
}

function shapeOk(text, t) {
  let prev = 0;
  for (let i = 0; i < t.s.length; i++) {
    assert.ok(t.s[i] >= prev, 'sorted and non-overlapping');
    assert.ok(t.e[i] > t.s[i] && t.e[i] <= text.length, 'in range');
    prev = t.e[i];
  }
}

test('tokens are sorted, disjoint, inside the text and never throw on random input', () => {
  let seed = 99;
  const next = () => (seed = (seed * 1103515245 + 12345) & 0x7fffffff);
  const pieces = ['"', "'", '/*', '*/', '//', 'r#"', '"#', '\\', '\n', ' ', 'a', '1', '.', '<', '>', '#[', ']', '\u{1F600}', 'e\u0301', '\uD800', '\0', '-', '{', '}', 'b', 'r', '0x'];
  for (let i = 0; i < 1500; i++) {
    let text = '';
    for (let k = next() % 30; k > 0; k--) { text += pieces[next() % pieces.length]; }
    shapeOk(text, V.tokenizeRust(text));
    shapeOk(text, V.tokenizeMarigold(text));
  }
});

test('the tokenizers do linear work on adversarial text', () => {
  const nasty = ["'", '/*', '"', 'r#"', "'\\", '0x', '#[', 'a-', 'r', "b'", '\\', '1.', '/*/*', '"#', "'a", 'r##"x"#'];
  for (const piece of nasty) {
    const work = (n) => {
      const text = piece.repeat(n);
      let worst = 0;
      for (const f of [V.tokenizeRust, V.tokenizeMarigold]) {
        V.resetStats();
        f(text);
        worst = Math.max(worst, V.stats.tokenSteps);
      }
      return worst;
    };
    const small = work(2000);
    const large = work(8000);
    assert.ok(large <= small * 4.5 + 200, `${JSON.stringify(piece)}: ${small} -> ${large}`);
    assert.ok(large <= 40 * 8000 * piece.length, `${JSON.stringify(piece)} absolute`);
  }
});

test('text over the size limit is left uncolored instead of tokenized', () => {
  const big = 'x '.repeat(262144 + 10);
  assert.equal(V.tokenizeRust(big).s.length, 0);
  assert.equal(V.tokenizeMarigold(big).s.length, 0);
});

test('rust tokens: != and !x without spaces are operators, not macro calls', () => {
  assert.deepEqual(rust('a!=b'), [['variable', 'a'], ['operator', '!='], ['variable', 'b']]);
  assert.deepEqual(rust('a!b'), [['macro', 'a'], ['operator', '!'], ['variable', 'b']]);
  assert.deepEqual(rust('x!(1)'), [['macro', 'x'], ['operator', '!'], ['punctuation', '('], ['number', '1'], ['punctuation', ')']]);
});

test('the size limits are exactly these and take effect at the edge', () => {
  assert.deepEqual(V.limits, { MAX_TOKENIZE_UNITS: 524288, MAX_ATOMS: 250000, OUTLINE_EXPAND_ALL_LIMIT: 400, MAX_CHIPS: 20000 });
  for (const f of [V.tokenizeRust, V.tokenizeMarigold]) {
    const at = 'ab '.repeat(174762) + 'ab';
    assert.equal(at.length, 524288);
    assert.ok(f(at).s.length > 174000, 'a text of exactly the limit is tokenized');
    assert.equal(f(at + 'c').s.length, 0, 'one unit more is not');
  }
});
