import test from 'node:test';
import assert from 'node:assert/strict';
import { V, byteTable, oracles } from './helpers.mjs';

const samples = {
  ascii: 'range(0, 3).return',
  twoByte: 'caf\u00e9 \u00fcber',
  threeByte: '\u65e5\u672c\u8a9e x \u20ac',
  astral: 'a\u{1F600}b\u{1F468}\u200D\u{1F469}c',
  combining: 'e\u0301e\u0301\u0301x',
  crlf: 'a\r\nb\r\n\r\n',
  bom: '\uFEFFx',
  mixedEdges: '\u{10FFFF}\u0000\u007f\u0080\u07ff\u0800\uffff',
  empty: '',
  loneHigh: 'a\uD800b',
  loneLow: 'a\uDC00b'
};

function expectedFloorCeil(text) {
  if (/[\uD800-\uDFFF]/u.test(text.replace(/[\uD800-\uDBFF][\uDC00-\uDFFF]/g, ''))) { return null; }
  return byteTable(text);
}

for (const [name, text] of Object.entries(samples)) {
  test(`byte to UTF-16: every byte offset of ${name}`, () => {
    const o = V.buildOffsets(text);
    const want = expectedFloorCeil(text);
    if (!want) { return; }
    assert.equal(o.totalBytes, want.bytes);
    assert.equal(o.totalUnits, want.units);
    for (let b = 0; b <= want.bytes + 3; b++) {
      assert.equal(V.byteToUnit(o, b, false), want.at(b).floor, `floor ${b}`);
      assert.equal(V.byteToUnit(o, b, true), want.at(b).ceil, `ceil ${b}`);
    }
  });

  test(`UTF-16 to byte: every unit offset of ${name}`, () => {
    const o = V.buildOffsets(text);
    const enc = new TextEncoder();
    if (!expectedFloorCeil(text)) { return; }
    for (let u = 0; u <= text.length; u++) {
      const floorUnits = u > 0 && u < text.length && /[\uDC00-\uDFFF]/.test(text[u]) && /[\uD800-\uDBFF]/.test(text[u - 1]) ? u - 1 : u;
      const ceilUnits = floorUnits === u ? u : u + 1;
      assert.equal(V.unitToByte(o, u, false), enc.encode(text.slice(0, floorUnits)).length, `floor ${u}`);
      assert.equal(V.unitToByte(o, u, true), enc.encode(text.slice(0, ceilUnits)).length, `ceil ${u}`);
    }
    assert.equal(V.unitToByte(o, text.length + 5, false), o.totalBytes);
  });
}

test('lone surrogates count as three bytes and one unit (WTF-8) and never throw', () => {
  const o = V.buildOffsets('a\uD800b');
  assert.equal(o.totalBytes, 5);
  assert.equal(V.byteToUnit(o, 4, false), 2);
  assert.equal(V.byteToUnit(o, 2, false), 1);
  assert.equal(V.byteToUnit(o, 2, true), 2);
});

test('negative, NaN and fractional offsets clamp instead of throwing', () => {
  const o = V.buildOffsets('a\u{1F600}');
  assert.equal(V.byteToUnit(o, -4, false), 0);
  assert.equal(V.byteToUnit(o, NaN, true), 0);
  assert.equal(V.byteToUnit(o, 1e12, true), 3);
  assert.equal(V.unitToByte(o, -1, false), 0);
  assert.equal(V.unitToByte(o, 1e12, true), 5);
});

test('the conversion agrees with the byte offsets the Rust side derived for the golden documents', () => {
  for (const o of oracles()) {
    for (const [text, boundaries] of [[o.doc.source, Object.keys(o.srcPoints)], [o.doc.rust, Object.keys(o.genPoints)]]) {
      const table = V.buildOffsets(text);
      const expected = byteTable(text);
      for (const b of boundaries.map(Number)) {
        assert.equal(V.byteToUnit(table, b, false), expected.at(b).floor, `${o.name} ${b}`);
      }
    }
  }
});

test('the conversion table is sparse: ASCII text stores no entries and the work is linear', () => {
  V.resetStats();
  const text = 'x'.repeat(100000);
  const o = V.buildOffsets(text);
  assert.equal(o.count, 0);
  assert.ok(V.stats.offsetSteps <= text.length + 1);
  for (let k = 0; k < 1000; k++) { V.byteToUnit(o, k * 97, true); }
  assert.ok(V.stats.offsetSteps <= text.length + 1);
  const wide = '\u00e9'.repeat(50000);
  V.resetStats();
  const w = V.buildOffsets(wide);
  const build = V.stats.offsetSteps;
  for (let k = 0; k < 1000; k++) { V.byteToUnit(w, k * 97, false); }
  assert.ok(V.stats.offsetSteps - build <= 1000 * 18, 'each lookup is a binary search');
});
