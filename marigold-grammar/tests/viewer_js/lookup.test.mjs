import test from 'node:test';
import assert from 'node:assert/strict';
import { V, byteTable, oracles } from './helpers.mjs';

const all = oracles();

test('there are oracles for every golden program and the extra unicode and CRLF programs', () => {
  assert.ok(all.length >= 26 + 2, `${all.length} oracles`);
  assert.ok(all.some((o) => o.name === 'x_astral_fn_body') && all.some((o) => o.name === 'x_crlf_multiline'));
  assert.ok(all.filter((o) => o.doc.segments.length > 0).length >= 20);
});

for (const o of all) {
  const src = byteTable(o.doc.source);
  const gen = byteTable(o.doc.rust);
  const su = (b) => src.at(b).floor;
  const gu = (b) => gen.at(b).floor;

  test(`${o.name}: the index has no anomalies and converts every segment range`, () => {
    const ix = V.buildIndex(o.doc);
    assert.deepEqual(ix.anomalies, []);
    assert.equal(ix.sound, true);
    o.doc.segments.forEach((s, i) => {
      assert.equal(ix.sS[i], src.at(s.source.start).floor, `source start ${i}`);
      assert.equal(ix.sE[i], src.at(s.source.end).ceil, `source end ${i}`);
      assert.equal(ix.gS[i], gen.at(s.generated.start).floor, `generated start ${i}`);
      assert.equal(ix.gE[i], gen.at(s.generated.end).ceil, `generated end ${i}`);
    });
  });

  test(`${o.name}: every source position finds exactly generated_for_source_innermost`, () => {
    const ix = V.buildIndex(o.doc);
    for (const [b, want] of Object.entries(o.srcPoints)) {
      assert.deepEqual(V.hitsInSourceRange(ix, su(+b), su(+b)), want, `byte ${b}`);
    }
  });

  test(`${o.name}: source ranges find exactly generated_for_source_innermost`, () => {
    const ix = V.buildIndex(o.doc);
    for (const [a, b, want] of o.srcRanges) {
      assert.deepEqual(V.hitsInSourceRange(ix, su(a), su(b)), want, `${a}..${b}`);
    }
  });

  test(`${o.name}: every generated position finds exactly source_for_generated`, () => {
    const ix = V.buildIndex(o.doc);
    for (const [b, want] of Object.entries(o.genPoints)) {
      assert.equal(V.genContaining(ix, gu(+b)), want === null ? -1 : want, `byte ${b}`);
      assert.deepEqual(V.hitsInGenRange(ix, gu(+b), gu(+b)), want === null ? [] : [want], `point ${b}`);
    }
  });

  test(`${o.name}: generated ranges find the innermost overlapping segments`, () => {
    const ix = V.buildIndex(o.doc);
    for (const [a, b, want] of o.genRanges) {
      assert.deepEqual(V.hitsInGenRange(ix, gu(a), gu(b)), want, `${a}..${b}`);
    }
  });

  test(`${o.name}: focus has the twins and ancestors of the brute-force oracle`, () => {
    const ix = V.buildIndex(o.doc);
    o.doc.segments.forEach((s, i) => {
      const f = V.focusFromSegment(ix, i);
      assert.deepEqual(f.primary, [i]);
      assert.deepEqual(f.twins, o.twins[i], `twins of ${i}`);
      assert.deepEqual(f.ancestors, o.ancestors[i], `ancestors of ${i}`);
      const ranges = V.focusRanges(ix, f, 'source');
      assert.deepEqual(ranges.primary, [[src.at(s.source.start).floor, src.at(s.source.end).ceil]]);
      const twinRanges = new Set(o.twins[i].map((t) => `${ix.sS[t]}:${ix.sE[t]}`));
      assert.deepEqual(new Set(ranges.twin.map((r) => `${r[0]}:${r[1]}`)), twinRanges);
      assert.deepEqual(V.focusRanges(ix, f, 'rust').primary, [[gen.at(s.generated.start).floor, gen.at(s.generated.end).ceil]]);
    });
  });
}

test('one-to-many: a stream variable and write_file give several generated regions', () => {
  const o = all.find((x) => x.name === 'g04_var_named_nonreturning');
  const ix = V.buildIndex(o.doc);
  const kinds = o.doc.segments.map((s) => s.kind);
  const decl = kinds.indexOf('stream_variable');
  const runner = kinds.indexOf('stream_variable_runner');
  assert.ok(decl >= 0 && runner > decl);
  const f = V.focusFromSegment(ix, decl);
  assert.deepEqual(f.twins, [runner]);
  const w = kinds.indexOf('output_write_file');
  assert.deepEqual(V.focusFromSegment(ix, w).twins, [kinds.lastIndexOf('output_write_file')]);
  const hits = V.hitsInSourceRange(ix, ix.sS[w], ix.sS[w]);
  assert.deepEqual(hits, [w, kinds.lastIndexOf('output_write_file')]);
});

test('glue maps to nothing: generated text outside every segment has no source', () => {
  const o = all.find((x) => x.name === 'g01_unnamed_returning');
  const ix = V.buildIndex(o.doc);
  assert.equal(V.genContaining(ix, 0), -1);
  const f = V.focusFromGen(ix, 0, 1);
  assert.deepEqual(f.primary, []);
  assert.match(V.describeFocus(ix, o.doc, f), /no Marigold source/);
  assert.match(V.describeFocus(ix, o.doc, V.focusFromSource(ix, o.doc.source.length, o.doc.source.length + 1)), /No generated code/);
});

test('innermost wins and the ancestors are context, never primary', () => {
  const o = all.find((x) => x.name === 'g21_all_stream_fns');
  const ix = V.buildIndex(o.doc);
  const at = o.doc.source.indexOf('permutations(2)') + 2;
  const f = V.focusFromSource(ix, at, at + 1);
  assert.equal(f.primary.length, 1);
  assert.equal(o.doc.segments[f.primary[0]].kind, 'stream_permutations');
  assert.equal(o.doc.segments[f.ancestors[0]].kind, 'returning_stream');
  const statement = f.ancestors[0];
  assert.ok(!f.primary.includes(statement));
  const dot = o.doc.source.indexOf(')', at) + 1;
  assert.deepEqual(V.focusFromSource(ix, dot, dot + 1).primary.map((i) => o.doc.segments[i].kind), ['returning_stream']);
});

test('hand-made documents that break the invariants are flagged instead of mis-highlighted', () => {
  const base = all.find((x) => x.name === 'g01_unnamed_returning').doc;
  const bad = JSON.parse(JSON.stringify(base));
  bad.segments[1].parent = 1;
  let ix = V.buildIndex(bad);
  assert.ok(ix.anomalies.length > 0 && !ix.sound);
  assert.deepEqual(V.focusFromSource(ix, 0, 5).primary, []);
  const overlap = JSON.parse(JSON.stringify(base));
  overlap.segments[0].source = { ...overlap.segments[0].source, end: 5 };
  ix = V.buildIndex(overlap);
  assert.ok(!ix.sound);
  const outOfOrder = JSON.parse(JSON.stringify(base));
  outOfOrder.segments.reverse();
  assert.ok(!V.buildIndex(outOfOrder).sound);
});

test('an unsound index paints and describes nothing from any entry point', () => {
  const base = all.find((x) => x.name === 'g01_unnamed_returning').doc;
  const bad = JSON.parse(JSON.stringify(base));
  bad.segments[1].source = { ...bad.segments[1].source, end: bad.source.length + 5000 };
  const ix = V.buildIndex(bad);
  assert.equal(ix.sound, false);
  for (const f of [V.focusFromSource(ix, 0, 3), V.focusFromGen(ix, 0, 3), V.focusFromSegment(ix, 0), V.focusFromSegment(ix, 1)]) {
    assert.deepEqual(f.primary, []);
    assert.deepEqual(f.twins, []);
    assert.deepEqual(f.ancestors, []);
  }
});

test('an anomaly found while sweeping the source ranges also makes the index unsound (the flag is not computed too early)', () => {
  const d = { version: 1, source: 'a'.repeat(20), rust: 'b'.repeat(20), features: [], segments: [
    { kind: 'k', expr_index: 0, parent: null, source: { start: 0, end: 10 }, generated: { start: 0, end: 10 } },
    { kind: 'k', expr_index: 0, parent: null, source: { start: 5, end: 15 }, generated: { start: 10, end: 20 } }
  ] };
  const ix = V.buildIndex(d);
  assert.equal(ix.anomalies.length, 1);
  assert.equal(ix.sound, false);
  for (const at of [2, 7, 12]) { assert.deepEqual(V.focusFromSource(ix, at, at + 1).primary, [], `source ${at}`); }
  assert.deepEqual(V.focusFromGen(ix, 12, 13).primary, []);
});
