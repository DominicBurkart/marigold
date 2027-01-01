import test from 'node:test';
import assert from 'node:assert/strict';
import { V } from './helpers.mjs';

const seg = (ss, se, gs, ge, parent = null, expr = 0, kind = 'k') => ({
  kind, ident: null, name: null, expr_index: expr, parent,
  source: { start: ss, end: se }, generated: { start: gs, end: ge }
});
const doc = (segments, source = 'x'.repeat(40), rust = 'y'.repeat(40)) => ({ version: 1, source, rust, features: [], segments });

function assertFlagged(d, pattern, what) {
  const ix = V.buildIndex(d);
  assert.ok(ix.anomalies.some((a) => pattern.test(a)), `${what}: ${ix.anomalies}`);
  assert.equal(ix.sound, false, `${what}: sound`);
  assert.deepEqual(V.focusFromSource(ix, 2, 3).primary, [], `${what}: source hover`);
  assert.deepEqual(V.focusFromGen(ix, 2, 3).primary, [], `${what}: generated hover`);
  assert.deepEqual(V.focusFromSegment(ix, 0).primary, [], `${what}: segment focus`);
  return ix;
}

test('a well-formed hand-made document has no anomaly', () => {
  const ix = V.buildIndex(doc([seg(0, 10, 0, 10), seg(2, 5, 2, 5, 0), seg(12, 20, 10, 20)]));
  assert.deepEqual(ix.anomalies, []);
  assert.equal(ix.sound, true);
  assert.deepEqual(V.focusFromSource(ix, 3, 4).primary, [1]);
  assert.deepEqual(V.focusFromSegment(ix, 2).primary, [2]);
});

test('segments whose generated starts are not ascending are flagged although every parent is valid', () => {
  assertFlagged(doc([seg(0, 5, 10, 20), seg(10, 15, 0, 5)]), /generated starts are not ascending at segment 1/, 'swapped generated order');
});

test('an empty source range or an empty generated range is flagged on its own', () => {
  assertFlagged(doc([seg(3, 3, 0, 5)]), /segment 0 has an empty range/, 'empty source');
  assertFlagged(doc([seg(0, 5, 4, 4)]), /segment 0 has an empty range/, 'empty generated');
});

test('two source ranges that partly overlap are flagged and the index is not used afterwards', () => {
  const ix = assertFlagged(doc([seg(0, 10, 0, 10), seg(5, 15, 10, 20)]), /segment 1 partly overlaps another source range/, 'partial overlap');
  assert.equal(ix.anomalies.length, 1);
});

test('a child outside its parent and a parent that does not precede it are each flagged', () => {
  assertFlagged(doc([seg(0, 10, 0, 10), seg(8, 12, 8, 9, 0)]), /segment 1 is not inside its parent/, 'source outside parent');
  assertFlagged(doc([seg(0, 10, 0, 10), seg(2, 3, 2, 12, 0)]), /segment 1 is not inside its parent/, 'generated outside parent');
  assertFlagged(doc([seg(0, 10, 0, 10, 0)]), /segment 0 has a parent that does not precede it/, 'self parent');
});

test('offsets beyond the text are flagged instead of being clamped silently', () => {
  assertFlagged(doc([seg(0, 1e9, 0, 5)]), /segment 0 has an offset outside its text/, 'source end');
  assertFlagged(doc([seg(0, 5, 0, 1e9)]), /segment 0 has an offset outside its text/, 'generated end');
  assertFlagged(doc([seg(41, 50, 0, 5)]), /segment 0 has an offset outside its text/, 'source start');
  assertFlagged(doc([seg(0, 5, 50, 60)]), /segment 0 has an offset outside its text/, 'generated start');
  assertFlagged(doc([seg(0, 5, 0, 5), seg(10, 2 ** 53, 5, 6)]), /segment 1 has an offset outside its text/, '2^53');
});

test('offsets exactly at the end of the text are fine, also for multibyte text', () => {
  const ix = V.buildIndex(doc([seg(0, 40, 0, 40)]));
  assert.deepEqual(ix.anomalies, []);
  const multibyte = V.buildIndex(doc([seg(0, 5, 0, 3)], '\u00e9\u3042', 'abc'));
  assert.deepEqual(multibyte.anomalies, [], 'two characters are 5 bytes, 5 is the end');
  assertFlagged(doc([seg(0, 6, 0, 3)], '\u00e9\u3042', 'abc'), /segment 0 has an offset outside its text/, 'two characters are 5 bytes; 6 is outside');
});

test('the same range with another expr_index is not a twin, with the same one it is', () => {
  const same = V.buildIndex(doc([seg(0, 10, 0, 10, null, 3), seg(0, 10, 10, 20, null, 3)]));
  assert.deepEqual(V.focusFromSegment(same, 0).twins, [1]);
  assert.deepEqual(V.focusFromSegment(same, 1).twins, [0]);
  const other = V.buildIndex(doc([seg(0, 10, 0, 10, null, 3), seg(0, 10, 10, 20, null, 4)]));
  assert.deepEqual(V.focusFromSegment(other, 0).twins, []);
  assert.deepEqual(V.focusFromSegment(other, 1).twins, []);
});

test('a parent and its child with the same range are not twins', () => {
  const ix = V.buildIndex(doc([seg(0, 10, 0, 10, null, 3), seg(0, 10, 0, 10, 0, 3)]));
  assert.deepEqual(V.focusFromSegment(ix, 0).twins, []);
  assert.deepEqual(V.focusFromSegment(ix, 1).twins, []);
});

test('a status line names at most four segments and counts the rest', () => {
  const segments = [];
  for (let i = 0; i < 6; i++) { segments.push(seg(0, 10, i * 5, i * 5 + 5, null, 7, 'twin_kind')); }
  const d = doc(segments);
  const ix = V.buildIndex(d);
  const f = V.focusFromSource(ix, 2, 3);
  assert.equal(f.primary.length, 6);
  const text = V.describeFocus(ix, d, f);
  assert.equal((text.match(/twin_kind /g) || []).length, 4, text);
  assert.match(text, /\(\+2 more\)/);
});

test('the status line texts are exactly these', () => {
  const d = doc([seg(0, 10, 0, 20, null, 1, 'outer'), seg(2, 5, 2, 5, 0, 2, 'inner'), seg(2, 5, 12, 15, 0, 2, 'inner_twin')]);
  d.segments[1].ident = 'name';
  const ix = V.buildIndex(d);
  assert.equal(V.describeFocus(ix, d, V.focusFromSegment(ix, 1)), 'inner name, Marigold bytes 2-5, Rust bytes 2-5. In outer. Also generated: 1 more region.');
  assert.equal(V.describeFocus(ix, d, V.focusFromSegment(ix, 0)), 'outer xxxxxxxxxx, Marigold bytes 0-10, Rust bytes 0-20.');
  assert.equal(V.describeFocus(ix, d, V.focusFromGen(ix, 30, 31)), 'Generated code with no Marigold source (glue).');
  assert.equal(V.describeFocus(ix, d, V.focusFromSource(ix, 30, 31)), 'No generated code for this part of the Marigold source.');
});

test('the status line counts the segments past the fourth only when there are some', () => {
  for (const [n, more] of [[4, null], [5, '(+1 more)'], [6, '(+2 more)']]) {
    const segments = [];
    for (let i = 0; i < n; i++) { segments.push(seg(0, 10, i * 5, i * 5 + 5, null, 7, 'twin_kind')); }
    const d = doc(segments);
    const ix = V.buildIndex(d);
    const text = V.describeFocus(ix, d, V.focusFromSource(ix, 2, 3));
    assert.equal((text.match(/twin_kind /g) || []).length, Math.min(n, 4), `${n}: ${text}`);
    if (more) { assert.ok(text.includes(more), `${n}: ${text}`); } else { assert.ok(!/more\)/.test(text), `${n}: ${text}`); }
  }
});

test('an unnamed segment is named by at most 40 characters of its text, cut with an ellipsis', () => {
  for (const [len, want] of [[40, 'a'.repeat(40)], [41, 'a'.repeat(39) + '\u2026']]) {
    const d = doc([seg(0, len, 0, 5)], 'a'.repeat(len) + '\n');
    const ix = V.buildIndex(d);
    assert.ok(V.segmentName(ix, d, 0).startsWith(`k ${want}, Marigold bytes`), V.segmentName(ix, d, 0));
  }
});
