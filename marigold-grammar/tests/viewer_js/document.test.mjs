import test from 'node:test';
import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { V, oracles, pages } from './helpers.mjs';

const doc = () => JSON.parse(JSON.stringify(oracles().find((o) => o.name === 'g01_unnamed_returning').doc));

test('validateDocument accepts a version 1 document and rejects everything else', () => {
  assert.deepEqual(V.validateDocument(doc()), { ok: true });
  for (const [what, mutate, pattern] of [
    ['version 2', (d) => { d.version = 2; }, /unsupported document version 2/],
    ['version as a string', (d) => { d.version = '1'; }, /unsupported/],
    ['no version', (d) => { delete d.version; }, /unsupported/],
    ['source not a string', (d) => { d.source = 5; }, /no source or rust/],
    ['no rust', (d) => { delete d.rust; }, /no source or rust/],
    ['segments not an array', (d) => { d.segments = {}; }, /no segment list/],
    ['segment not an object', (d) => { d.segments[0] = null; }, /segment 0 is malformed/],
    ['negative offset', (d) => { d.segments[1].source.start = -1; }, /segment 1 is malformed/],
    ['fractional offset', (d) => { d.segments[1].generated.end = 1.5; }, /segment 1 is malformed/],
    ['kind missing', (d) => { delete d.segments[0].kind; }, /segment 0 is malformed/]
  ]) {
    const d = doc();
    mutate(d);
    const r = V.validateDocument(d);
    assert.equal(r.ok, false, what);
    assert.match(r.error, pattern, what);
  }
  for (const junk of [null, 1, 'x', [], undefined]) { assert.equal(V.validateDocument(junk).ok, false); }
});

test('unknown keys and kinds are ignored, as the schema requires of consumers', () => {
  const d = doc();
  d.extra = { anything: 1 };
  d.segments[0].kind = 'a_kind_from_the_future';
  d.segments[0].more = [];
  assert.equal(V.validateDocument(d).ok, true);
  const ix = V.buildIndex(d);
  assert.equal(V.segmentName(ix, d, 0).startsWith('a_kind_from_the_future '), true);
});

test('the CSP hashes in every page are the SHA-256 of the exact inline blocks', () => {
  const list = pages();
  assert.ok(list.length >= 28 + 12);
  for (const { name, html } of list) {
    const policy = /http-equiv="Content-Security-Policy" content="([^"]*)"/.exec(html)[1];
    const style = /<style>([\s\S]*?)<\/style>/.exec(html)[1];
    const script = html.slice(html.lastIndexOf('<script>') + 8, html.lastIndexOf('</script>'));
    const h = (s) => `'sha256-${createHash('sha256').update(s, 'utf8').digest('base64')}'`;
    assert.ok(policy.includes(`script-src ${h(script)}`), `${name} script hash`);
    assert.ok(policy.includes(`style-src ${h(style)}`), `${name} style hash`);
    assert.ok(script.includes('MarigoldViewer') && style.includes('--bg'), name);
  }
});

test('every page embeds JSON that parses to the document and survives the viewer validation', () => {
  const byName = new Map(oracles().map((o) => [o.name, o.doc]));
  for (const { name, html } of pages()) {
    const m = /<script type="application\/json" id="marigold-document">([\s\S]*?)<\/script>/.exec(html);
    if (name === 'badjson.html') { assert.throws(() => JSON.parse(m[1])); continue; }
    const parsed = JSON.parse(m[1]);
    const want = byName.get(name.replace('.html', ''));
    if (want) { assert.deepEqual(parsed, want, name); }
    assert.equal(V.validateDocument(parsed).ok, name !== 'badversion.html', name);
    assert.ok(/^[\x20-\x7e]*$/.test(m[1]), 'ASCII only');
  }
});

test('hand-edited documents with the wrong shape in ident, name or asm are rejected before anything is built', () => {
  for (const [what, mutate, pattern] of [
    ['ident as an object', (d) => { d.segments[0].ident = { toString: 1 }; }, /segment 0 is malformed/],
    ['ident as a number', (d) => { d.segments[0].ident = 5; }, /segment 0 is malformed/],
    ['name as an array', (d) => { d.segments[1].name = []; }, /segment 1 is malformed/],
    ['asm as a string', (d) => { d.asm = 'mov'; }, /asm list is malformed/],
    ['asm with a null line', (d) => { d.asm = [null]; }, /asm line 0 is malformed/],
    ['asm line without text', (d) => { d.asm = [{ text: 'x' }, { generated: null }]; }, /asm line 1 is malformed/],
    ['asm line with a text number', (d) => { d.asm = [{ text: 5 }]; }, /asm line 0 is malformed/],
    ['asm range as a string', (d) => { d.asm = [{ text: 'x', generated: 'abc' }]; }, /asm line 0 is malformed/],
    ['asm range with a negative start', (d) => { d.asm = [{ text: 'x', generated: { start: -1, end: 2 } }]; }, /asm line 0 is malformed/]
  ]) {
    const d = doc();
    mutate(d);
    const r = V.validateDocument(d);
    assert.equal(r.ok, false, what);
    assert.match(r.error, pattern, what);
  }
});

test('well-formed asm lines, null idents and an absent asm key are accepted', () => {
  const d = doc();
  d.segments[0].ident = null;
  d.segments[0].name = null;
  d.asm = [{ text: 'mov eax, 1', generated: { start: 0, end: 3 } }, { text: 'nop', generated: null }, { text: 'ret' }];
  assert.deepEqual(V.validateDocument(d), { ok: true });
  delete d.asm;
  assert.deepEqual(V.validateDocument(d), { ok: true });
  d.asm = null;
  assert.deepEqual(V.validateDocument(d), { ok: true });
});
