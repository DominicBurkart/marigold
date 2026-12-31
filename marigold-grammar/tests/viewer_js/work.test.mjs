import test from 'node:test';
import assert from 'node:assert/strict';
import { V, bigDocs } from './helpers.mjs';

const docs = bigDocs();

function lcg(seed) {
  let s = seed;
  return () => (s = (s * 1103515245 + 12345) & 0x7fffffff);
}

function counting(ix) {
  const box = { reads: 0 };
  const wrap = (a) => new Proxy(a, {
    get(target, key) {
      if (typeof key === 'string' && key.length > 0 && key.charCodeAt(0) >= 48 && key.charCodeAt(0) <= 57) { box.reads++; }
      return Reflect.get(target, key);
    }
  });
  const copy = { ...ix };
  for (const k of ['sS', 'sE', 'gS', 'gE', 'parent', 'end', 'cellStart', 'cellEnd', 'cellHits', 'srcOrder']) { copy[k] = wrap(ix[k]); }
  return { ix: copy, box };
}

test('the fixtures are large documents of 1500, 3000 and 6000 segments', () => {
  assert.deepEqual(docs.map((d) => d.doc.segments.length), [1500, 3000, 6000]);
});

test('building the index is linear in the segments (step counter)', () => {
  const steps = docs.map(({ doc }) => {
    V.resetStats();
    V.buildIndex(doc);
    return V.stats.indexSteps + V.stats.offsetSteps;
  });
  for (let k = 1; k < steps.length; k++) { assert.ok(steps[k] <= steps[k - 1] * 2.3, `${steps}`); }
  steps.forEach((s, k) => assert.ok(s <= 110 * docs[k].doc.segments.length, `${s} steps for ${docs[k].doc.segments.length}`));
});

test('a lookup reads a bounded number of array elements however large the document is', () => {
  const averages = docs.map(({ doc }) => {
    const { ix, box } = counting(V.buildIndex(doc));
    const next = lcg(7);
    let worst = 0;
    const N = 600;
    for (let k = 0; k < N; k++) {
      const before = box.reads;
      const p = next() % doc.source.length;
      V.hitsInSourceRange(ix, p, p + 1);
      const q = next() % doc.rust.length;
      V.hitsInGenRange(ix, q, q + 1);
      V.genContaining(ix, q);
      worst = Math.max(worst, box.reads - before);
    }
    assert.ok(worst <= 400, `worst case ${worst} element reads`);
    return box.reads / N;
  });
  assert.ok(averages.every((a) => a <= 120), `${averages}`);
  assert.ok(averages[2] <= averages[0] + 30, `growth ${averages}`);
});

test('a lookup costs the same number of counted steps at every size', () => {
  const per = docs.map(({ doc }) => {
    const ix = V.buildIndex(doc);
    const next = lcg(11);
    V.resetStats();
    for (let k = 0; k < 800; k++) {
      const p = next() % doc.source.length;
      V.hitsInSourceRange(ix, p, p + 1);
      const q = next() % doc.rust.length;
      V.hitsInGenRange(ix, q, q + 1);
    }
    return V.stats.lookupSteps / 800;
  });
  assert.ok(per.every((p) => p <= 80), `${per}`);
  assert.ok(per[2] <= per[0] + 12, `${per}`);
});

test('focusing every segment costs O(depth) each and never scans the document', () => {
  const { doc } = docs[2];
  const { ix, box } = counting(V.buildIndex(doc));
  for (let i = 0; i < doc.segments.length; i++) { V.focusRanges(ix, V.focusFromSegment(ix, i), 'rust'); }
  assert.ok(box.reads <= doc.segments.length * 40, `${box.reads} reads`);
});

test('a selection of the whole document costs time proportional to the segments it covers', () => {
  const { doc } = docs[2];
  const ix = V.buildIndex(doc);
  V.resetStats();
  const hits = V.hitsInSourceRange(ix, 0, doc.source.length);
  assert.equal(hits.length, 4000, 'the innermost segments: input, map and the statement have children');
  assert.ok(V.stats.lookupSteps <= 20 * doc.segments.length, `${V.stats.lookupSteps}`);
  V.resetStats();
  V.hitsInGenRange(ix, 0, doc.rust.length);
  assert.ok(V.stats.lookupSteps <= 20 * doc.segments.length, `${V.stats.lookupSteps}`);
});

test('tokenizing and atomizing a large document is linear', () => {
  const rows = docs.map(({ doc }) => {
    V.resetStats();
    const t = V.tokenizeRust(doc.rust);
    const tokenSteps = V.stats.tokenSteps;
    const ix = V.buildIndex(doc);
    V.resetStats();
    const atoms = V.makeAtoms(doc.rust, t, Array.from(ix.gS).concat(Array.from(ix.gE)));
    return {
      len: doc.rust.length,
      lines: doc.rust.split('\n').length,
      segments: doc.segments.length,
      tokenSteps,
      atomSteps: V.stats.atomSteps,
      atoms: atoms.count,
      tokens: t.s.length
    };
  });
  for (const r of rows) {
    assert.ok(r.tokenSteps <= 3 * r.len, JSON.stringify(r));
    assert.ok(r.atomSteps <= 6 * (r.atoms + r.tokens), JSON.stringify(r));
    if (r.len > V.limits.MAX_TOKENIZE_UNITS) {
      assert.equal(r.tokens, 0, `a text past the limit is not tokenized: ${JSON.stringify(r)}`);
      assert.equal(r.tokenSteps, 0, JSON.stringify(r));
      assert.ok(r.atoms <= 2 * r.segments + r.lines, `atoms are bounded by cuts plus lines: ${JSON.stringify(r)}`);
    } else {
      assert.ok(r.atoms <= r.tokens * 2 + 2 * r.segments + 10, `atoms are bounded by tokens plus cuts: ${JSON.stringify(r)}`);
    }
  }
  const perChar = rows.filter((r) => r.len <= V.limits.MAX_TOKENIZE_UNITS).map((r) => r.tokenSteps / r.len);
  assert.ok(perChar.length >= 2, 'at least two documents are small enough to be tokenized');
  assert.ok(Math.max(...perChar) <= Math.min(...perChar) * 1.15, `${perChar}`);
});

test('atoms never contain a newline and every cut falls on an atom boundary', () => {
  const doc = docs[0].doc;
  const ix = V.buildIndex(doc);
  const atoms = V.makeAtoms(doc.rust, V.tokenizeRust(doc.rust), Array.from(ix.gS).concat(Array.from(ix.gE)));
  const starts = new Set(atoms.s);
  const ends = new Set(atoms.e);
  for (let i = 0; i < atoms.count; i++) { assert.ok(!doc.rust.slice(atoms.s[i], atoms.e[i]).includes('\n')); }
  for (let i = 0; i < ix.n; i++) {
    assert.ok(starts.has(ix.gS[i]) || doc.rust[ix.gS[i]] === '\n' || starts.has(ix.gS[i] + 1), `start ${i}`);
    assert.ok(ends.has(ix.gE[i]) || doc.rust[ix.gE[i] - 1] === '\n', `end ${i}`);
  }
  for (let i = 1; i < atoms.count; i++) { assert.ok(atoms.s[i] >= atoms.e[i - 1]); }
});

test('control, bidi and line-separator characters become atoms of their own', () => {
  const text = 'a\u202eb\0c\u2028d\r\ne\uFEFF';
  const atoms = V.makeAtoms(text, { s: [], e: [], c: [] }, []);
  const specials = [];
  for (let i = 0; i < atoms.count; i++) { if (atoms.ctl[i]) { specials.push(text.slice(atoms.s[i], atoms.e[i])); } }
  assert.deepEqual(specials, ['\u202e', '\0', '\u2028', '\r', '\uFEFF']);
});

test('no atom ever straddles a segment boundary, even inside one token', () => {
  const text = 'let abcdef = 1;';
  const tokens = { s: [4], e: [10], c: ['t-ident'] };
  const atoms = V.makeAtoms(text, tokens, [6, 8]);
  const pieces = [];
  for (let i = 0; i < atoms.count; i++) { pieces.push(text.slice(atoms.s[i], atoms.e[i])); }
  assert.ok(pieces.includes('ab') && pieces.includes('cd') && pieces.includes('ef'), pieces.join('|'));
  assert.equal(pieces.join(''), text);
});

test('on every fixture program no atom strictly contains a segment boundary of its side', () => {
  const sides = [['source', 'sS', 'sE', V.tokenizeMarigold], ['rust', 'gS', 'gE', V.tokenizeRust]];
  let checked = 0;
  for (const { doc } of docs) {
    const ix = V.buildIndex(doc);
    for (const [side, lo, hi, tok] of sides) {
      const text = doc[side];
      const cuts = Array.from(ix[lo]).concat(Array.from(ix[hi]));
      const atoms = V.makeAtoms(text, tok(text), cuts);
      const starts = Array.from(atoms.s);
      const ends = Array.from(atoms.e);
      for (const c of cuts) {
        let a = 0;
        let b = atoms.count - 1;
        while (a < b) { const m = (a + b + 1) >> 1; if (starts[m] <= c) { a = m; } else { b = m - 1; } }
        const straddles = atoms.count > 0 && starts[a] < c && c < ends[a];
        assert.ok(!straddles, `${side} cut ${c} inside atom ${starts[a]}-${ends[a]}`);
        checked++;
      }
    }
  }
  assert.ok(checked > 10000, `${checked}`);
});
