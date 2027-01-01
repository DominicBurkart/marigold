import test from 'node:test';
import assert from 'node:assert/strict';
import { V } from './helpers.mjs';

const none = { s: [], e: [], c: [] };

function chips(text, cuts = []) {
  const atoms = V.makeAtoms(text, none, cuts);
  const out = [];
  for (let i = 0; i < atoms.count; i++) {
    if (atoms.ctl[i]) { out.push([atoms.s[i], atoms.e[i], V.chipLabel(text.slice(atoms.s[i], atoms.e[i]))]); }
  }
  return out;
}

const MUST_BE_MARKED = [
  [0x0000, '\u2039NUL\u203A'], [0x0001, '\u20390001\u203A'], [0x0008, '\u2039BS\u203A'], [0x000B, '\u2039VT\u203A'],
  [0x000D, '\u2039CR\u203A'], [0x001B, '\u2039ESC\u203A'], [0x001F, '\u2039001F\u203A'], [0x007F, '\u2039DEL\u203A'],
  [0x0080, '\u20390080\u203A'], [0x0085, '\u20390085\u203A'], [0x009F, '\u2039009F\u203A'], [0x00AD, '\u203900AD\u203A'],
  [0x034F, '\u2039034F\u203A'], [0x061C, '\u2039061C\u203A'], [0x115F, '\u2039115F\u203A'], [0x1160, '\u20391160\u203A'],
  [0x17B4, '\u203917B4\u203A'], [0x17B5, '\u203917B5\u203A'], [0x180B, '\u2039180B\u203A'], [0x180D, '\u2039180D\u203A'],
  [0x180E, '\u2039180E\u203A'], [0x200B, '\u2039ZWSP\u203A'], [0x200C, '\u2039ZWNJ\u203A'], [0x200D, '\u2039ZWJ\u203A'],
  [0x200E, '\u2039LRM\u203A'], [0x200F, '\u2039RLM\u203A'], [0x2028, '\u2039LS\u203A'], [0x2029, '\u2039PS\u203A'],
  [0x202A, '\u2039LRE\u203A'], [0x202E, '\u2039RLO\u203A'], [0x2060, '\u20392060\u203A'], [0x2062, '\u20392062\u203A'],
  [0x2064, '\u20392064\u203A'], [0x2066, '\u2039LRI\u203A'], [0x2069, '\u2039PDI\u203A'], [0x206A, '\u2039206A\u203A'],
  [0x206F, '\u2039206F\u203A'], [0x2800, '\u20392800\u203A'], [0x3164, '\u20393164\u203A'], [0xFE00, '\u2039FE00\u203A'],
  [0xFE0F, '\u2039FE0F\u203A'], [0xFEFF, '\u2039BOM\u203A'], [0xFFA0, '\u2039FFA0\u203A'], [0xFFF9, '\u2039FFF9\u203A'],
  [0xFFFB, '\u2039FFFB\u203A'], [0xFFFC, '\u2039FFFC\u203A'], [0x1D173, '\u20391D173\u203A'], [0xE0001, '\u2039E0001\u203A'],
  [0xE0020, '\u2039E0020\u203A'], [0xE007F, '\u2039E007F\u203A'], [0xE0100, '\u2039E0100\u203A'], [0xE01EF, '\u2039E01EF\u203A']
];

test('every invisible, control or format character in the literal list becomes one marked atom with its label', () => {
  for (const [code, label] of MUST_BE_MARKED) {
    const ch = String.fromCodePoint(code);
    const text = `a${ch}b`;
    const found = chips(text);
    assert.deepEqual(found, [[1, 1 + ch.length, label]], `U+${code.toString(16)}`);
  }
});

test('ordinary characters, tabs and newlines are never marked', () => {
  const text = 'a\tb\n\u00e9\u3042\u{1F600}\u0301 \u00a0z\u2003';
  assert.deepEqual(chips(text), []);
});

test('a lone surrogate is marked, a pair is not', () => {
  assert.deepEqual(chips('a\uD800b').map((c) => c[2]), ['\u2039D800\u203A']);
  assert.deepEqual(chips('a\u{1F600}b'), []);
});

test('a run of the same character is one marked atom with a count', () => {
  const run = '\u200B'.repeat(20000);
  const found = chips(`x${run}y`);
  assert.deepEqual(found, [[1, 20001, '\u2039ZWSP\u00d720000\u203A']]);
  assert.deepEqual(chips('\r\r\r'), [[0, 3, '\u2039CR\u00d73\u203A']]);
  assert.deepEqual(chips('\u200B\u200C'), [[0, 1, '\u2039ZWSP\u203A'], [1, 2, '\u2039ZWNJ\u203A']]);
  assert.deepEqual(chips('\u{E0020}\u{E0020}'), [[0, 4, '\u2039E0020\u00d72\u203A']]);
});

test('a segment boundary inside a run splits the run into two marked atoms', () => {
  assert.deepEqual(chips('\u200B'.repeat(10), [4]), [[0, 4, '\u2039ZWSP\u00d74\u203A'], [4, 10, '\u2039ZWSP\u00d76\u203A']]);
  assert.deepEqual(chips('\u200B\u200B', [1]), [[0, 1, '\u2039ZWSP\u203A'], [1, 2, '\u2039ZWSP\u203A']]);
});

test('a ZWJ between two pictographs and a VS16 after one are part of the emoji, anywhere else they are marked', () => {
  assert.deepEqual(chips('\u{1F468}\u200D\u{1F469}'), []);
  assert.deepEqual(chips('\u2764\uFE0F'), []);
  assert.deepEqual(chips('a\u200Db').map((c) => c[2]), ['\u2039ZWJ\u203A']);
  assert.deepEqual(chips('a\uFE0F').map((c) => c[2]), ['\u2039FE0F\u203A']);
  assert.deepEqual(chips('\u2764\uFE0F\uFE0F').map((c) => c[2]), ['\u2039FE0F\u203A']);
  assert.deepEqual(chips('\u{1F468}\u200D').map((c) => c[2]), ['\u2039ZWJ\u203A']);
  assert.deepEqual(chips('\u200D\u{1F469}').map((c) => c[2]), ['\u2039ZWJ\u203A']);
});

test('a ZWNJ between two Arabic-script letters is part of the word, anywhere else it is marked', () => {
  assert.deepEqual(chips('\u0645\u06CC\u200C\u062E\u0648\u0627\u0647\u0645'), []);
  assert.deepEqual(chips('a\u200Cb').map((c) => c[2]), ['\u2039ZWNJ\u203A']);
  assert.deepEqual(chips('\u0645\u200C').map((c) => c[2]), ['\u2039ZWNJ\u203A']);
});

test('the marks are bounded: past the limit further invisible characters become U+FFFD and the atoms say so', () => {
  assert.equal(V.limits.MAX_CHIPS, 20000);
  const n = V.limits.MAX_CHIPS;
  const text = 'a\r'.repeat(n + 5);
  const atoms = V.makeAtoms(text, none, []);
  let marked = 0;
  for (let i = 0; i < atoms.count; i++) { marked += atoms.ctl[i]; }
  assert.equal(marked, n);
  assert.equal(atoms.chipsCapped, true);
  const exact = V.makeAtoms('a\r'.repeat(n), none, []);
  assert.equal(exact.chipsCapped, false);
  assert.equal(Array.from(exact.ctl).reduce((a, b) => a + b, 0), n);
  assert.equal(V.makeAtoms('plain text', none, []).chipsCapped, false);
});

test('no invisible character survives in the text of an atom that is not marked', () => {
  const text = 'a\r'.repeat(V.limits.MAX_CHIPS + 3) + '\u202E\u200B';
  const atoms = V.makeAtoms(text, none, []);
  for (let i = 0; i < atoms.count; i++) {
    if (!atoms.ctl[i]) { assert.ok(!/[\r\u202E\u200B]/.test(V.shownText(text.slice(atoms.s[i], atoms.e[i]))), `atom ${i}`); }
  }
  assert.equal(V.shownText('a\r\u202Eb'), 'a\uFFFD\uFFFDb');
  assert.equal(V.shownText('plain'), 'plain');
});

test('the work to find the marked atoms is linear in the text', () => {
  const work = (n) => {
    V.resetStats();
    V.makeAtoms('\u200B-'.repeat(n), none, []);
    return V.stats.atomSteps;
  };
  assert.ok(work(16000) <= work(4000) * 4.6 + 100, `${work(4000)} ${work(16000)}`);
});

test('a keycap sequence keeps its selector, a selector next to a bare digit or after a pictograph is text only in the right places', () => {
  for (const base of ['1', '0', '9', '#', '*']) {
    assert.deepEqual(chips(`${base}\uFE0F\u20E3`), [], base);
  }
  assert.deepEqual(chips('1\uFE0F').map((c) => c[2]), ['\u2039FE0F\u203A']);
  assert.deepEqual(chips('a\uFE0F\u20E3').map((c) => c[2]), ['\u2039FE0F\u203A']);
  assert.deepEqual(chips('\u2764\uFE0E'), []);
  assert.deepEqual(chips('a\uFE0E').map((c) => c[2]), ['\u2039FE0E\u203A']);
  assert.deepEqual(chips('x\uFE0F\u20E3 1\uFE0F\u20E3').map((c) => c[2]), ['\u2039FE0F\u203A']);
});
