import test from 'node:test';
import assert from 'node:assert/strict';
import { V } from './helpers.mjs';

test('parseHash reads seg, src and gen, with or without the leading #', () => {
  assert.deepEqual(V.parseHash('#seg=12'), { seg: 12, src: null, gen: null, errors: [] });
  assert.deepEqual(V.parseHash('src=10-20'), { seg: null, src: [10, 20], gen: null, errors: [] });
  assert.deepEqual(V.parseHash('#gen=0-0&seg=3'), { seg: 3, src: null, gen: [0, 0], errors: [] });
  assert.deepEqual(V.parseHash(''), { seg: null, src: null, gen: null, errors: [] });
  assert.deepEqual(V.parseHash('#unknown=1&x'), { seg: null, src: null, gen: null, errors: [] });
});

test('malformed values are reported and ignored, never thrown', () => {
  for (const bad of ['#seg=', '#seg=-1', '#seg=1.5', '#seg=abc', '#seg=1234567890', '#src=5', '#src=a-b', '#src=20-10', '#gen=1-', '#src=1-2-3', '#src=%31-2']) {
    const r = V.parseHash(bad);
    assert.equal(r.errors.length, 1, bad);
    assert.equal(r.seg, null, bad);
    assert.equal(r.src, null, bad);
    assert.equal(r.gen, null, bad);
  }
});

test('formatHash is the inverse of parseHash for what the viewer writes', () => {
  for (const link of [{ seg: 0 }, { seg: 41 }, { src: [3, 9] }, { gen: [100, 250] }, { src: [0, 0] }]) {
    const h = V.formatHash(link);
    const p = V.parseHash(h);
    assert.deepEqual({ seg: p.seg, src: p.src, gen: p.gen }, { seg: null, src: null, gen: null, ...link }, h);
  }
  assert.equal(V.formatHash({ seg: null }), '');
  assert.equal(V.formatHash({ seg: 0, src: [1, 2] }), '#seg=0');
});

test('random garbage never throws', () => {
  let seed = 12345;
  const next = () => (seed = (seed * 1103515245 + 12345) & 0x7fffffff);
  const alphabet = '#&=-seg0123456789srcgn\u00e9\u{1F600}%';
  for (let i = 0; i < 2000; i++) {
    let s = '';
    for (let k = next() % 24; k > 0; k--) { s += alphabet[next() % alphabet.length]; }
    const r = V.parseHash(s);
    assert.ok(Array.isArray(r.errors));
  }
});

test('values of up to 12 digits are accepted for ranges and 9 for segments, one more digit is not', () => {
  assert.deepEqual(V.parseHash('#src=100000000000-999999999999').src, [100000000000, 999999999999]);
  assert.deepEqual(V.parseHash('#gen=0-999999999999').gen, [0, 999999999999]);
  assert.equal(V.parseHash('#src=0-1000000000000').errors.length, 1);
  assert.equal(V.parseHash('#src=1000000000000-1000000000001').src, null);
  assert.equal(V.parseHash('#seg=999999999').seg, 999999999);
  assert.equal(V.parseHash('#seg=1000000000').errors.length, 1);
});

test('every malformed part is reported, valid parts next to it still count', () => {
  const r = V.parseHash('#seg=x&src=9-1&gen=1-2');
  assert.equal(r.errors.length, 2);
  assert.deepEqual(r.errors, ['bad seg value', 'bad src range']);
  assert.deepEqual(r.gen, [1, 2]);
  assert.equal(V.parseHash('#src=3-3').errors.length, 0);
  assert.deepEqual(V.parseHash('#src=3-3').src, [3, 3]);
});

test('a segment and a range in one link are both parsed (the page prefers the segment)', () => {
  const r = V.parseHash('#seg=2&src=3-9');
  assert.equal(r.seg, 2);
  assert.deepEqual(r.src, [3, 9]);
  assert.equal(V.formatHash(r), '#seg=2');
});
