import { readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import assert from 'node:assert/strict';
import { launch } from './cdp.mjs';
import { byteTable } from '../viewer_js/oracle_tables.mjs';

const dir = process.env.MARIGOLD_VIEWER_FIXTURES;
if (!dir) { throw new Error('MARIGOLD_VIEWER_FIXTURES is not set; run through cargo test'); }
const css = readFileSync(join(process.env.MARIGOLD_VIEWER_DIR, 'viewer.css'), 'utf8');
const only = process.env.MARIGOLD_E2E_ONLY ? new RegExp(process.env.MARIGOLD_E2E_ONLY) : null;
const oracles = new Map(readdirSync(dir).filter((f) => f.endsWith('.oracle.json')).map((f) => {
  const o = JSON.parse(readFileSync(join(dir, f), 'utf8'));
  return [o.name, o];
}));
const url = (name, hash = '') => pathToFileURL(join(dir, name + '.html')).href + hash;

const HELPER = `
window.__violations = [];
document.addEventListener('securitypolicyviolation', (e) => window.__violations.push(e.violatedDirective + ' ' + e.blockedURI));
window.__t = {
  snapshot(id) {
    const root = document.getElementById(id);
    const out = [];
    let off = 0;
    root.querySelectorAll('.mv-l').forEach((row, ri) => {
      if (ri > 0) { off += 1; }
      row.querySelectorAll('[data-a]').forEach((el) => {
        const ctl = el.hasAttribute('data-ctl');
        const len = ctl ? Number(el.getAttribute('data-len')) : el.textContent.length;
        out.push({ s: off, e: off + len, cls: [...el.classList], ctl, text: el.textContent, row: ri });
        off += len;
      });
    });
    return out;
  },
  rows(id) {
    return [...document.getElementById(id).querySelectorAll('.mv-l')].map((r) => [...r.classList]);
  },
  center(id, index) {
    const el = document.getElementById(id).querySelectorAll('[data-a]')[index];
    el.scrollIntoView({ block: 'center', inline: 'center', behavior: 'instant' });
    const r = el.getClientRects()[0] || el.getBoundingClientRect();
    return [r.left + r.width / 2, r.top + r.height / 2];
  },
  point(id, offset) {
    const root = document.getElementById(id);
    const rows = [...root.querySelectorAll('.mv-l')];
    let off = 0;
    for (let ri = 0; ri < rows.length; ri++) {
      if (ri > 0) { off += 1; }
      for (const el of rows[ri].querySelectorAll('[data-a]')) {
        const ctl = el.hasAttribute('data-ctl');
        const len = ctl ? Number(el.getAttribute('data-len')) : el.textContent.length;
        if (offset >= off && offset <= off + len) {
          return ctl ? [el, offset > off ? 1 : 0] : [el.firstChild, offset - off];
        }
        off += len;
      }
      if (offset === off) { return [rows[ri], rows[ri].childNodes.length]; }
    }
    return [root.firstChild, root.firstChild.childNodes.length];
  },
  select(id, a, b) {
    const [n1, o1] = this.point(id, a);
    const [n2, o2] = this.point(id, b);
    getSelection().setBaseAndExtent(n1, o1, n2, o2);
  },
  frame() { return new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r))); }
};
`;

const results = [];
let browser;
async function t(name, fn) {
  if (only && !only.test(name)) { return; }
  try { await fn(); results.push([true, name]); } catch (e) { results.push([false, name, String(e && e.stack || e).split('\n').slice(0, 6).join('\n')]); }
}

async function open(name, o = {}) {
  const page = await browser.newPage();
  const { call } = page;
  await call('Page.addScriptToEvaluateOnNewDocument', { source: HELPER });
  await call('Network.enable');
  await call('Emulation.setDeviceMetricsOverride', { width: o.width || 1400, height: o.height || 900, deviceScaleFactor: 1, mobile: !!o.mobile });
  const features = [{ name: 'prefers-color-scheme', value: o.scheme || 'light' }, { name: 'prefers-reduced-motion', value: o.reduced ? 'reduce' : 'no-preference' }];
  await call('Emulation.setEmulatedMedia', { features });
  page.requests = [];
  page.errors = [];
  browser.onEvent((m) => {
    if (m.sessionId !== page.sessionId) { return; }
    if (m.method === 'Network.requestWillBeSent' && !m.params.request.url.startsWith('file:')) { page.requests.push(m.params.request.url); }
    if (m.method === 'Runtime.exceptionThrown') { page.errors.push(m.params.exceptionDetails.exception?.description || m.params.exceptionDetails.text); }
    if (m.method === 'Runtime.consoleAPICalled' && m.params.type === 'error') { page.errors.push('console.error ' + JSON.stringify(m.params.args.map((a) => a.value))); }
  });
  await page.goto(url(name, o.hash || ''));
  await page.waitFor(`document.documentElement.getAttribute('data-mv')`, 'data-mv', 1200);
  return page;
}

const snap = (page, id) => page.eval(`__t.snapshot(${JSON.stringify(id)})`);

function expectedName(doc, i) {
  const s = doc.segments[i];
  const label = s.ident || s.name || (() => {
    const text = doc.source;
    const enc = new TextEncoder();
    const bytes = enc.encode(text);
    const slice = new TextDecoder().decode(bytes.slice(s.source.start, s.source.end));
    const one = slice.slice(0, 200).replace(/\s+/g, ' ').trim();
    return one.length > 40 ? one.slice(0, 39) + '\u2026' : one;
  })();
  const r = (x) => `${x.start_line}:${x.start_column}-${x.end_line}:${x.end_column}`;
  return `${s.kind} ${label}, Marigold ${r(s.source)}, Rust ${r(s.generated)}`;
}

function union(ranges) {
  const key = new Set();
  for (const [a, b] of ranges) { for (let k = a; k < b; k++) { key.add(k); } }
  return key;
}

function highlighted(atoms, cls) {
  const set = new Set();
  for (const a of atoms) { if (a.cls.includes(cls)) { for (let k = a.s; k < a.e; k++) { set.add(k); } } }
  return set;
}

function cover(atoms, ranges) {
  const set = new Set();
  for (const a of atoms) { if (ranges.some(([s, e]) => a.s < e && a.e > s)) { for (let k = a.s; k < a.e; k++) { set.add(k); } } }
  return set;
}

function sameSet(a, b, what) {
  const only1 = [...a].filter((x) => !b.has(x)).slice(0, 5);
  const only2 = [...b].filter((x) => !a.has(x)).slice(0, 5);
  assert.ok(only1.length === 0 && only2.length === 0, `${what}: extra ${only1} missing ${only2}`);
}

function linesOf(atoms, ranges) {
  const rows = new Set();
  for (const [s, e] of ranges) {
    const hit = atoms.filter((a) => a.s < e && a.e > s).map((a) => a.row);
    if (hit.length) { for (let r = Math.min(...hit); r <= Math.max(...hit); r++) { rows.add(r); } }
  }
  return rows;
}

function oracleFor(name) {
  const o = oracles.get(name);
  const src = byteTable(o.doc.source);
  const gen = byteTable(o.doc.rust);
  const segs = o.doc.segments;
  const sRange = (i) => [src.at(segs[i].source.start).floor, src.at(segs[i].source.end).ceil];
  const gRange = (i) => [gen.at(segs[i].generated.start).floor, gen.at(segs[i].generated.end).ceil];
  return { o, src, gen, segs, sRange, gRange };
}

function expectedState(or, primary) {
  const { o, sRange, gRange } = or;
  const twins = [...new Set(primary.flatMap((i) => o.twins[i]))].filter((i) => !primary.includes(i));
  const ancestors = [...new Set(primary.concat(twins).flatMap((i) => o.ancestors[i]))].filter((i) => !primary.includes(i) && !twins.includes(i));
  return {
    srcPri: primary.map(sRange), srcTwin: twins.map(sRange), srcCtx: ancestors.map(sRange),
    genPri: primary.map(gRange), genTwin: twins.map(gRange), genCtx: ancestors.map(gRange)
  };
}

async function assertState(page, or, primary, what) {
  const want = expectedState(or, primary);
  const sa = await snap(page, 'mv-source');
  const ra = await snap(page, 'mv-rust');
  sameSet(highlighted(sa, 'mv-pri'), cover(sa, want.srcPri), `${what}: source primary`);
  sameSet(highlighted(ra, 'mv-pri'), cover(ra, want.genPri), `${what}: rust primary`);
  sameSet(highlighted(sa, 'mv-twin'), cover(sa, want.srcTwin), `${what}: source twin`);
  sameSet(highlighted(ra, 'mv-twin'), cover(ra, want.genTwin), `${what}: rust twin`);
  const rows = async (id, atoms, ranges) => {
    const classes = await page.eval(`__t.rows(${JSON.stringify(id)})`);
    const got = new Set(classes.map((c, i) => (c.includes('mv-ctx') ? i : -1)).filter((i) => i >= 0));
    const exp = linesOf(atoms, ranges);
    assert.deepEqual([...got].sort((a, b) => a - b), [...exp].sort((a, b) => a - b), `${what}: ${id} context lines`);
  };
  await rows('mv-source', sa, want.srcCtx);
  await rows('mv-rust', ra, want.genCtx);
}

function sampleIndexes(n, must) {
  const set = new Set(must);
  for (let i = 0; i < n; i += 7) { set.add(i); }
  return [...set].filter((i) => i >= 0 && i < n).sort((a, b) => a - b);
}

const INVISIBLE = [[0, 8], [0xB, 0x1F], [0x7F, 0x9F], [0xAD, 0xAD], [0x34F, 0x34F], [0x61C, 0x61C], [0x115F, 0x1160], [0x17B4, 0x17B5], [0x180B, 0x180E], [0x200B, 0x200F], [0x2028, 0x202E], [0x2060, 0x2064], [0x2066, 0x206F], [0x2800, 0x2800], [0x3164, 0x3164], [0xFE00, 0xFE0F], [0xFEFF, 0xFEFF], [0xFFA0, 0xFFA0], [0xFFF9, 0xFFFC], [0x1D173, 0x1D17A], [0xE0000, 0xE007F], [0xE0100, 0xE01EF], [0xD800, 0xDFFF]];
const NAMED = { 0: 'NUL', 8: 'BS', 11: 'VT', 12: 'FF', 13: 'CR', 27: 'ESC', 127: 'DEL', 0x200B: 'ZWSP', 0x200C: 'ZWNJ', 0x200D: 'ZWJ', 0x200E: 'LRM', 0x200F: 'RLM', 0x2028: 'LS', 0x2029: 'PS', 0x202A: 'LRE', 0x202B: 'RLE', 0x202C: 'PDF', 0x202D: 'LRO', 0x202E: 'RLO', 0x2066: 'LRI', 0x2067: 'RLI', 0x2068: 'FSI', 0x2069: 'PDI', 0xFEFF: 'BOM' };
const isInvisible = (cp) => INVISIBLE.some(([a, b]) => cp >= a && cp <= b);

function expectedShown(text) {
  const chars = [...text];
  let out = '';
  for (let i = 0; i < chars.length; i++) {
    const cp = chars[i].codePointAt(0);
    if (!isInvisible(cp)) { out += chars[i]; continue; }
    let j = i;
    while (j + 1 < chars.length && chars[j + 1] === chars[i]) { j++; }
    out += '\u2039' + (NAMED[cp] || cp.toString(16).toUpperCase().padStart(4, '0')) + (j > i ? '\u00d7' + (j - i + 1) : '') + '\u203A';
    i = j;
  }
  return out;
}

const TEMPLATE = readFileSync(join(dir, 'g01_unnamed_returning.html'), 'utf8');
const DATA_RE = /(<script type="application\/json" id="marigold-document">)[\s\S]*?(<\/script>)/;
const escapeJson = (json) => json.replace(/[<>&\u007f-\uffff]/g, (c) => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'));

function synth(name, doc) {
  writeFileSync(join(dir, `synth_${name}.html`), TEMPLATE.replace(DATA_RE, (m, a, b) => a + escapeJson(JSON.stringify(doc)) + b));
  return `synth_${name}`;
}

const seg = (ss, se, gs, ge, parent = null, kind = 'k', expr = 0) => ({
  kind, ident: null, name: null, expr_index: expr, parent,
  source: { start: ss, end: se }, generated: { start: gs, end: ge }
});
const textDoc = (source, rust, segments = []) => ({ version: 1, source, rust, features: [], segments });

const chainDoc = (n) => {
  const segments = [];
  let at = 0;
  while (segments.length + 3 <= n) {
    const r = segments.length;
    segments.push(seg(at, at + 30, at, at + 30, null, 'root'), seg(at + 5, at + 25, at + 5, at + 25, r, 'child'), seg(at + 10, at + 20, at + 10, at + 20, r + 1, 'leaf'));
    at += 30;
  }
  while (segments.length < n) { segments.push(seg(at, at + 10, at, at + 10, null, 'root')); at += 10; }
  return textDoc('x'.repeat(at + 1), 'y'.repeat(at + 1), segments);
};

const goldenNames = [...oracles.keys()].filter((n) => oracles.get(n).doc.segments.length > 0);

async function main() {
  browser = await launch();

  await t('every fixture page loads with no error, no CSP violation and no network request', async () => {
    for (const name of readdirSync(dir).filter((f) => f.endsWith('.html')).map((f) => f.slice(0, -5))) {
      if (['badjson', 'badversion', 'anomaly', 'big'].includes(name) || name.startsWith('synth_')) { continue; }
      const page = await open(name);
      const state = await page.eval(`document.documentElement.getAttribute('data-mv')`);
      assert.equal(state, 'ready', name);
      assert.deepEqual(page.errors, [], name);
      assert.deepEqual(page.requests, [], name);
      assert.deepEqual(await page.eval('window.__violations'), [], name);
      const text = await page.eval(`document.getElementById('mv-meta').textContent`);
      assert.match(text, /^schema v1 - \d+ segments - grammar features: (io|none|[a-z, -]+)$/, name);
      await page.close();
    }
  });

  await t('hovering any source atom or sampled generated atom marks exactly what the T2 oracle says (every golden program)', async () => {
    for (const name of goldenNames) {
      const or = oracleFor(name);
      const page = await open(name);
      const sa = await snap(page, 'mv-source');
      for (let k = 0; k < sa.length; k++) {
        if (sa[k].ctl) { continue; }
        const [x, y] = await page.eval(`__t.center('mv-source', ${k})`);
        await page.mouseMove(x, y);
        const byte = or.o.doc ? or.src && Buffer.byteLength(or.o.doc.source.slice(0, sa[k].s)) : 0;
        await assertState(page, or, or.o.srcPoints[String(byte)], `${name} source atom ${k} @${sa[k].s}`);
      }
      const ra = await snap(page, 'mv-rust');
      const must = or.segs.flatMap((s, i) => [or.gRange(i)[0], or.gRange(i)[1]]);
      const idx = sampleIndexes(ra.length, ra.map((a, i) => (must.includes(a.s) || must.includes(a.e) ? i : -1)).filter((i) => i >= 0));
      for (const k of idx) {
        if (ra[k].ctl) { continue; }
        const [x, y] = await page.eval(`__t.center('mv-rust', ${k})`);
        await page.mouseMove(x, y);
        const byte = Buffer.byteLength(or.o.doc.rust.slice(0, ra[k].s));
        const hit = or.o.genPoints[String(byte)];
        await assertState(page, or, hit === null ? [] : [hit], `${name} rust atom ${k} @${ra[k].s}`);
      }
      await page.mouseMove(2, 2);
      await assertState(page, or, [], `${name} after the pointer left`);
      assert.deepEqual(page.errors, [], name);
      await page.close();
    }
  });

  await t('moving the pointer away restores the pinned state; clicking pins and writes the deep link', async () => {
    const or = oracleFor('g04_var_named_nonreturning');
    const page = await open('g04_var_named_nonreturning');
    const kinds = or.segs.map((s) => s.kind);
    const target = kinds.indexOf('stream_map') >= 0 ? kinds.indexOf('stream_map') : kinds.indexOf('stream_variable');
    const sa = await snap(page, 'mv-source');
    const [lo, hi] = or.sRange(target);
    const k = sa.findIndex((a) => a.s >= lo && a.e <= hi && !a.ctl && /\w/.test(a.text));
    const [x, y] = await page.eval(`__t.center('mv-source', ${k})`);
    await page.click(x, y);
    const byte = Buffer.byteLength(or.o.doc.source.slice(0, sa[k].s));
    const primary = or.o.srcPoints[String(byte)];
    await page.mouseMove(2, 2);
    await assertState(page, or, primary, 'after leaving');
    if (primary.length === 1) { assert.equal(await page.eval('location.hash'), `#seg=${primary[0]}`); }
    const label = await page.eval(`document.getElementById('mv-status').textContent`);
    assert.ok(label.startsWith(expectedName(or.o.doc, primary[0])), label);
    await page.eval(`document.getElementById('mv-clear').click()`);
    await assertState(page, or, [], 'cleared');
    assert.equal(await page.eval('location.hash'), '');
    await page.close();
  });

  await t('the outline is an ARIA tree whose item names are kind, label and both ranges', async () => {
    for (const name of ['g21_all_stream_fns', 'g04_var_named_nonreturning', 'g16_unicode', 'g25_corpus_multi_consumer']) {
      const or = oracleFor(name);
      const page = await open(name);
      const { nodes } = await page.call('Accessibility.getFullAXTree');
      const live = nodes.filter((n) => !n.ignored);
      const items = live.filter((n) => n.role?.value === 'treeitem').map((n) => n.name?.value);
      assert.deepEqual([...items].sort(), or.segs.map((_, i) => expectedName(or.o.doc, i)).sort(), name);
      const trees = live.filter((n) => n.role?.value === 'tree');
      assert.equal(trees.length, 1);
      assert.equal(trees[0].name.value, 'Segment outline');
      const levels = live.filter((n) => n.role?.value === 'treeitem').map((n) => Number(n.properties.find((p) => p.name === 'level').value.value));
      const depth = (i) => { let d = 1; let p = or.segs[i].parent; while (p !== null) { d++; p = or.segs[p].parent; } return d; };
      const pairs = live.filter((n) => n.role?.value === 'treeitem').map((n, k) => `${levels[k]} ${n.name.value}`).sort();
      assert.deepEqual(pairs, or.segs.map((_, i) => `${depth(i)} ${expectedName(or.o.doc, i)}`).sort(), `${name} levels`);
      assert.deepEqual(live.filter((n) => n.role?.value === 'heading' && n.properties.some((p) => p.name === 'level' && p.value.value === 1)).map((n) => n.name.value), ['Marigold source and generated Rust']);
      const regions = live.filter((n) => n.role?.value === 'region').map((n) => n.name.value);
      assert.deepEqual(regions, ['Marigold source code', 'Generated Rust code']);
      assert.deepEqual(live.filter((n) => n.role?.value === 'heading' && n.properties.some((p) => p.name === 'level' && p.value.value === 2)).map((n) => n.name.value), ['Segments', 'Marigold source', 'Generated Rust']);
      assert.deepEqual(live.filter((n) => n.role?.value === 'button').map((n) => n.name.value), ['Copy link', 'Clear selection', 'Wrap lines', 'Theme: auto']);
      assert.ok(live.some((n) => n.role?.value === 'status'));
      assert.ok(!live.some((n) => n.name?.value === 'Assembly'), 'no assembly pane without asm');
      await page.close();
    }
  });

  await t('keyboard: the outline moves, expands, collapses and pins; Tab order is toolbar, tree, panes', async () => {
    const page = await open('g21_all_stream_fns');
    const or = oracleFor('g21_all_stream_fns');
    const order = [];
    for (let k = 0; k < 9; k++) {
      await page.key('Tab');
      order.push(await page.eval(`(document.activeElement.id || document.activeElement.getAttribute('role') || document.activeElement.className)`));
    }
    assert.deepEqual(order.slice(0, 8), ['mv-skip', 'mv-copy', 'mv-clear', 'mv-wrap', 'mv-theme', 'treeitem', 'mv-source', 'mv-rust']);
    await page.eval(`document.querySelector('[role=treeitem][tabindex="0"]').focus()`);
    await page.key('ArrowDown');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '1');
    assert.equal(await page.eval(`document.activeElement.getAttribute('aria-selected')`), 'true');
    assert.equal(await page.eval('location.hash'), '#seg=1');
    await assertState(page, or, [1], 'arrow down');
    await page.key('End');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), String(or.segs.length - 1));
    await page.key('Home');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '0');
    await page.key('ArrowLeft');
    assert.equal(await page.eval(`document.activeElement.getAttribute('aria-expanded')`), 'false');
    await page.key('ArrowDown');
    assert.equal(or.o.doc.segments.findIndex((s, i) => i > 0 && s.parent === null), -1, 'the whole program is one statement');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '0', 'a collapsed only top-level item has no next visible item');
    await page.key('Home');
    await page.key('ArrowRight');
    assert.equal(await page.eval(`document.activeElement.getAttribute('aria-expanded')`), 'true');
    await page.key('ArrowRight');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '1');
    await page.key('Escape');
    await assertState(page, or, [], 'escape');
    await page.close();
  });

  await t('keyboard: Alt+arrows move between segments from a code pane in that pane\'s order', async () => {
    const or = oracleFor('g15_two_of_each');
    const page = await open('g15_two_of_each');
    const n = or.segs.length;
    const srcOrder = [...Array(n).keys()].sort((a, b) => or.segs[a].source.start - or.segs[b].source.start || or.segs[b].source.end - or.segs[a].source.end || a - b);
    await page.eval(`document.getElementById('mv-source').focus()`);
    await page.key('ArrowDown', 1);
    await assertState(page, or, [srcOrder[0]], 'first in source order');
    await page.key('ArrowDown', 1);
    const hash = await page.eval('location.hash');
    assert.equal(hash, `#seg=${srcOrder[1]}`);
    await page.key('ArrowLeft', 1);
    const parent = or.segs[srcOrder[1]].parent;
    assert.equal(await page.eval('location.hash'), `#seg=${parent === null ? srcOrder[1] : parent}`);
    await page.eval(`document.getElementById('mv-rust').focus()`);
    await page.eval(`document.getElementById('mv-clear').click()`);
    await page.eval(`document.getElementById('mv-rust').focus()`);
    await page.key('ArrowDown', 1);
    assert.equal(await page.eval('location.hash'), '#seg=0');
    await page.key('ArrowDown', 1);
    assert.equal(await page.eval('location.hash'), '#seg=1');
    await page.close();
  });

  await t('text selection in either pane marks what the oracle says (programmatic and real drag)', async () => {
    for (const name of ['g21_all_stream_fns', 'g16_unicode', 'x_astral_fn_body', 'x_crlf_multiline', 'g04_var_named_nonreturning', 'g26_bounded_types_example']) {
      const or = oracleFor(name);
      const page = await open(name);
      const check = async (id, ranges, table) => {
        let done = 0;
        for (const [a, b, want] of ranges) {
          if (done++ % 3 !== 0 && ranges.length > 120) { continue; }
          const ua = table.at(a).floor;
          const ub = table.at(b).floor;
          await page.eval(`__t.select(${JSON.stringify(id)}, ${ua}, ${ub}); __t.frame()`);
          await assertState(page, or, want, `${name} ${id} selection ${a}..${b}`);
        }
      };
      await check('mv-source', or.o.srcRanges, or.src);
      await check('mv-rust', or.o.genRanges, or.gen);
      await page.eval('getSelection().removeAllRanges(); __t.frame()');
      await assertState(page, or, [], 'selection removed');
      const sa = await snap(page, 'mv-source');
      const byteAt = (u) => Buffer.byteLength(or.o.doc.source.slice(0, u));
      const aligned = or.o.srcRanges.find(([a, b]) => sa.some((x) => !x.ctl && byteAt(x.s) === a) && sa.some((x) => !x.ctl && byteAt(x.e) === b) && b - a >= 3);
      assert.ok(aligned, `${name}: no sampled range is aligned to atoms`);
      const first = sa.findIndex((x) => !x.ctl && byteAt(x.s) === aligned[0]);
      const last = sa.findIndex((x) => !x.ctl && byteAt(x.e) === aligned[1]);
      const [x1, y1] = await page.eval(`__t.center('mv-source', ${first})`);
      const [w1] = await page.eval(`(() => { const r = document.getElementById('mv-source').querySelectorAll('[data-a]')[${first}].getBoundingClientRect(); return [r.width]; })()`);
      const [x2, y2] = await page.eval(`__t.center('mv-source', ${last})`);
      const [w2] = await page.eval(`(() => { const r = document.getElementById('mv-source').querySelectorAll('[data-a]')[${last}].getBoundingClientRect(); return [r.width]; })()`);
      const startX = x1 - w1 / 2 + 1;
      const endX = x2 + w2 / 2 - 1;
      await page.call('Input.dispatchMouseEvent', { type: 'mousePressed', x: startX, y: y1, button: 'left', clickCount: 1 });
      await page.call('Input.dispatchMouseEvent', { type: 'mouseMoved', x: endX, y: y2, button: 'left' });
      await page.call('Input.dispatchMouseEvent', { type: 'mouseReleased', x: endX, y: y2, button: 'left', clickCount: 1 });
      await page.mouseMove(2, 2);
      await page.eval('__t.frame()');
      assert.ok((await page.eval('getSelection().toString()')).length > 0, `${name}: the drag selected nothing`);
      await assertState(page, or, aligned[2], `${name} real drag ${aligned[0]}..${aligned[1]}`);
      assert.deepEqual(page.errors, [], name);
      await page.close();
    }
  });

  await t('deep links: #seg for every segment, #src and #gen byte ranges (also inside characters), garbage ignored', async () => {
    const or = oracleFor('x_astral_fn_body');
    const page = await open('x_astral_fn_body', { reduced: true });
    for (let i = 0; i < or.segs.length; i++) {
      await page.eval(`location.hash = '#seg=${i}'`);
      await page.eval('__t.frame()');
      await assertState(page, or, [i], `#seg=${i}`);
      const status = await page.eval(`document.getElementById('mv-status').textContent`);
      assert.ok(status.startsWith(expectedName(or.o.doc, i)), status);
    }
    const src = or.o.doc.source;
    const emoji = Buffer.byteLength(src.slice(0, src.indexOf('\u{1F600}')));
    for (const [a, b, wantUnits] of [[emoji, emoji + 4, [src.indexOf('\u{1F600}'), src.indexOf('\u{1F600}') + 2]], [emoji + 1, emoji + 2, [src.indexOf('\u{1F600}'), src.indexOf('\u{1F600}') + 2]], [emoji, emoji, null]]) {
      await page.eval(`location.hash = '#src=${a}-${b}'`);
      await page.eval('__t.frame()');
      const sa = await snap(page, 'mv-source');
      const link = highlighted(sa, 'mv-link');
      sameSet(link, wantUnits ? cover(sa, [wantUnits]) : new Set(), `#src=${a}-${b}`);
    }
    const filterAt = src.indexOf('filter(pick)');
    const filterBytes = [Buffer.byteLength(src.slice(0, filterAt)), Buffer.byteLength(src.slice(0, filterAt + 'filter(pick)'.length))];
    assert.notEqual(filterBytes[0], filterAt, 'the range must come after multibyte characters');
    const filterSeg = or.segs.findIndex((s) => s.source.start === filterBytes[0] && s.source.end === filterBytes[1]);
    assert.ok(filterSeg >= 0);
    await page.eval(`location.hash = '#src=${filterBytes[0]}-${filterBytes[1]}'`);
    await page.eval('__t.frame()');
    await assertState(page, or, [filterSeg], '#src after multibyte text');
    sameSet(highlighted(await snap(page, 'mv-source'), 'mv-link'), cover(await snap(page, 'mv-source'), [[filterAt, filterAt + 'filter(pick)'.length]]), '#src link range after multibyte text');
    await page.eval(`location.hash = '#gen=0-5'`);
    await page.eval('__t.frame()');
    const rustAtoms = await snap(page, 'mv-rust');
    sameSet(highlighted(rustAtoms, 'mv-link'), cover(rustAtoms, [[0, 5]]), '#gen=0-5 link range');
    assert.ok(highlighted(rustAtoms, 'mv-link').size >= 5);
    const badLinks = [
      ['#seg=9999', 'Link ignored: no segment 9999 in this document.'],
      [`#seg=${or.segs.length}`, `Link ignored: no segment ${or.segs.length} in this document.`],
      ['#seg=x', 'Link ignored: bad seg value.'],
      ['#src=9-1', 'Link ignored: bad src range.'],
      ['#gen=', 'Link ignored: bad gen range.'],
      ['#seg=x&src=9-1', 'Link ignored: bad seg value, bad src range.']
    ];
    for (const [bad, expected] of badLinks) {
      await page.eval(`location.hash = ${JSON.stringify(bad)}`);
      await page.eval('__t.frame()');
      assert.equal(await page.eval(`document.getElementById('mv-status').textContent`), expected, bad);
    }
    await page.eval(`location.hash = '#seg=${or.segs.length - 1}'`);
    await page.eval('__t.frame()');
    await assertState(page, or, [or.segs.length - 1], 'the last segment is a valid link');
    await page.eval(`location.hash = '#seg=1&src=0-3'`);
    await page.eval('__t.frame()');
    await assertState(page, or, [1], 'a segment wins over a range in the same link');
    await page.eval(`location.hash = '#src=100000000000-100000000001'`);
    await page.eval('__t.frame()');
    assert.ok(!(await page.eval(`document.getElementById('mv-status').textContent`)).startsWith('Link ignored'), 'twelve digits are a valid, clamped range');
    sameSet(highlighted(await snap(page, 'mv-source'), 'mv-link'), new Set(), 'a range past the end paints nothing');
    assert.deepEqual(page.errors, []);
    const fresh = await open('g21_all_stream_fns', { hash: '#seg=3', reduced: true });
    await assertState(fresh, oracleFor('g21_all_stream_fns'), [3], 'initial #seg=3');
    const visible = await fresh.eval(`(() => { const r = document.querySelector('#mv-source .mv-pri').getBoundingClientRect(); const c = document.getElementById('mv-source').getBoundingClientRect(); return r.bottom > c.top && r.top < c.bottom; })()`);
    assert.ok(visible, 'the linked segment is scrolled into view');
    await fresh.close();
    await page.close();
  });

  await t('Copy link writes a hash that round-trips: pinned segment and selected byte range', async () => {
    const or = oracleFor('x_astral_fn_body');
    const page = await open('x_astral_fn_body');
    await page.eval(`location.hash = '#seg=2'`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval('location.hash'), '#seg=2');
    assert.match(await page.eval(`document.getElementById('mv-status').textContent`), /Link copied|address bar/);
    await page.eval(`document.getElementById('mv-clear').click()`);
    const src = or.o.doc.source;
    const a = src.indexOf('\u{1F600}');
    await page.eval(`__t.select('mv-source', ${a}, ${a + 3}); __t.frame()`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    const bytes = [Buffer.byteLength(src.slice(0, a)), Buffer.byteLength(src.slice(0, a + 3))];
    assert.equal(await page.eval('location.hash'), `#src=${bytes[0]}-${bytes[1]}`);
    await page.eval(`__t.select('mv-source', ${a}, ${a + 1}); __t.frame()`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval('location.hash'), `#src=${bytes[0]}-${bytes[0] + 4}`, 'a selection ending inside a surrogate pair covers the whole character');
    await page.eval(`__t.select('mv-source', ${a + 1}, ${a + 2}); __t.frame()`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval('location.hash'), `#src=${bytes[0]}-${bytes[0] + 4}`, 'a selection starting inside a surrogate pair covers the whole character');
    await page.close();
    const crlf = await open('x_crlf_multiline');
    const text = oracleFor('x_crlf_multiline').o.doc.source;
    const afterCr = text.indexOf('\r') + 1;
    await crlf.eval(`__t.select('mv-source', 0, ${afterCr}); __t.frame()`);
    await crlf.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await crlf.eval('location.hash'), `#src=0-${afterCr}`, 'a selection that ends after a CR chip includes the CR');
    await crlf.close();
  });

  await t('hostile documents run no script, create no element and show every character', async () => {
    const files = readdirSync(dir).filter((f) => f.startsWith('hostile_')).map((f) => f.slice(0, -5));
    assert.ok(files.length >= 12);
    for (const name of files) {
      const page = await open(name);
      assert.equal(await page.eval(`document.documentElement.getAttribute('data-mv')`), 'ready', name);
      assert.equal(await page.eval('typeof window.__pwned'), 'undefined', name);
      assert.equal(await page.eval(`document.querySelectorAll('img,iframe,object,embed,link,base,form,input,svg,video,audio').length`), 0, name);
      assert.equal(await page.eval(`document.querySelectorAll('script').length`), 2, name);
      assert.equal(await page.eval(`document.querySelectorAll('[onerror],[onload],[onclick]').length`), 0, name);
      assert.deepEqual(page.errors, [], name);
      assert.deepEqual(page.requests, [], name);
      const data = JSON.parse(await page.eval(`document.getElementById('marigold-document').textContent`));
      for (const [id, text] of [['mv-source', data.source], ['mv-rust', data.rust]]) {
        const shown = await page.eval(`(() => { const rows = [...document.getElementById(${JSON.stringify(id)}).querySelectorAll('.mv-l')].map((r) => [...r.querySelectorAll('[data-a]')].map((e) => e.textContent).join('')); return rows.join('\\n'); })()`);
        assert.equal(shown, expectedShown(text), `${name} ${id}`);
      }
      const chips = await page.eval(`[...document.querySelectorAll('.mv-ctl')].map((e) => { const r = e.getBoundingClientRect(); return [r.width, r.height, getComputedStyle(e).display, getComputedStyle(e).visibility]; })`);
      for (const [w, h, display, visibility] of chips) {
        assert.ok(w > 0 && h > 0 && display !== 'none' && visibility === 'visible', `${name}: a marked character is not rendered: ${[w, h, display, visibility]}`);
      }
      const marked = [...(data.source + data.rust)].filter((ch) => isInvisible(ch.codePointAt(0))).length;
      assert.equal(chips.length > 0, marked > 0, `${name}: marks exist exactly when there are invisible characters`);
      await page.close();
    }
  });

  await t('hostile segment names become text, never elements', async () => {
    const page = await open('hostile_hostile_names');
    const names = await page.eval(`[...document.querySelectorAll('.mv-o-label')].map((e) => e.textContent)`);
    assert.ok(names.includes('</script><img src=x onerror=window.__pwned=1>'));
    assert.ok(names.includes('<!--'));
    const labels = await page.eval(`[...document.querySelectorAll('[role=treeitem]')].map((e) => e.getAttribute('aria-label'))`);
    assert.ok(labels.some((l) => l.includes('<img src=x onerror=window.__pwned=1>')));
    await page.close();
  });

  await t('the CSP blocks network access, eval, injected scripts and inline handlers', async () => {
    let hits = 0;
    const server = createServer((req, res) => { hits++; res.setHeader('access-control-allow-origin', '*'); res.end('x'); });
    await new Promise((r) => server.listen(0, '127.0.0.1', r));
    const port = server.address().port;
    const page = await open('g01_unnamed_returning');
    const verdicts = await page.eval(`(async () => {
      const out = {};
      try { await fetch('http://127.0.0.1:${port}/f'); out.fetch = 'allowed'; } catch (e) { out.fetch = 'blocked'; }
      navigator.sendBeacon('http://127.0.0.1:${port}/b', 'x');
      const s = document.createElement('script'); s.textContent = 'window.__injected = 1'; document.head.appendChild(s);
      out.script = window.__injected === 1 ? 'allowed' : 'blocked';
      const b = document.createElement('button'); b.setAttribute('onclick', 'window.__handler = 1'); document.body.appendChild(b); b.click();
      out.handler = window.__handler === 1 ? 'allowed' : 'blocked';
      const img = new Image(); img.src = 'http://127.0.0.1:${port}/i.png'; document.body.appendChild(img);
      const f = document.createElement('iframe'); f.src = 'http://127.0.0.1:${port}/frame'; document.body.appendChild(f);
      await new Promise((r) => setTimeout(r, 500));
      return out;
    })()`);
    assert.deepEqual(verdicts, { fetch: 'blocked', script: 'blocked', handler: 'blocked' });
    assert.equal(hits, 0, 'the server must see no request');
    const violations = await page.eval('window.__violations');
    for (const directive of ['connect-src', 'script-src', 'img-src', 'frame-src']) { assert.ok(violations.some((v) => v.startsWith(directive)), `${directive}: ${violations}`); }
    await page.close();
    server.close();
  });

  await t('theming: prefers-color-scheme, the theme button and token colors', async () => {
    const light = css.match(/:root\{color-scheme:light dark;([^}]*)\}/)[1];
    const dark = css.match(/:root\[data-theme="dark"\]\{color-scheme:dark;([^}]*)\}/)[1];
    const get = (block, name) => block.match(new RegExp(`--${name}:(#[0-9a-f]{6})`))[1];
    const rgb = (hex) => `rgb(${[1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16)).join(', ')})`;
    for (const [scheme, block] of [['light', light], ['dark', dark]]) {
      const page = await open('g16_unicode', { scheme });
      assert.equal(await page.eval(`getComputedStyle(document.body).backgroundColor`), rgb(get(block, 'bg')), scheme);
      assert.equal(await page.eval(`getComputedStyle(document.querySelector('.t-keyword')).color`), rgb(get(block, 't-keyword')), scheme);
      assert.equal(await page.eval(`getComputedStyle(document.querySelector('.t-string')).color`), rgb(get(block, 't-string')), scheme);
      await page.close();
    }
    const page = await open('g21_all_stream_fns', { scheme: 'light' });
    await page.eval(`document.getElementById('mv-theme').click()`);
    assert.equal(await page.eval(`document.documentElement.getAttribute('data-theme')`), 'dark');
    assert.equal(await page.eval(`getComputedStyle(document.body).backgroundColor`), rgb(get(dark, 'bg')));
    assert.equal(await page.eval(`document.getElementById('mv-theme').textContent`), 'Theme: dark');
    await page.eval(`document.getElementById('mv-theme').click()`);
    assert.equal(await page.eval(`document.documentElement.getAttribute('data-theme')`), 'light');
    await page.eval(`document.getElementById('mv-theme').click()`);
    assert.equal(await page.eval(`document.documentElement.hasAttribute('data-theme')`), false);
    await page.close();
  });

  await t('responsive layout: side by side on a desktop, stacked without horizontal overflow on a phone', async () => {
    let page = await open('g21_all_stream_fns', { width: 1400, height: 900 });
    const rect = (id) => page.eval(`(() => { const r = document.getElementById(${JSON.stringify(id)}).getBoundingClientRect(); return [r.left, r.top, r.right, r.bottom]; })()`);
    let s = await rect('mv-source');
    let r = await rect('mv-rust');
    assert.ok(s[2] <= r[0] + 1 && Math.abs(s[1] - r[1]) < 2, 'panes are side by side');
    assert.ok(await page.eval('document.documentElement.scrollWidth <= innerWidth'));
    await page.close();
    page = await open('g21_all_stream_fns', { width: 375, height: 667, mobile: true });
    s = await rect('mv-source');
    r = await rect('mv-rust');
    assert.ok(r[1] >= s[3] - 1, 'panes are stacked');
    assert.ok(await page.eval('document.documentElement.scrollWidth <= innerWidth'), 'no horizontal page scroll');
    const small = await page.eval(`[...document.querySelectorAll('button')].map((b) => { const q = b.getBoundingClientRect(); return [b.id, q.width, q.height]; }).filter(([, w, h]) => w < 24 || h < 24)`);
    assert.deepEqual(small, []);
    const fits = await page.eval(`[...document.querySelectorAll('.mv-header, .mv-main')].every((e) => e.getBoundingClientRect().right <= innerWidth + 1)`);
    assert.ok(fits);
    await page.close();
  });

  await t('reduced motion: no smooth scrolling is requested', async () => {
    for (const [reduced, want] of [[true, 'auto'], [false, 'smooth']]) {
      const page = await open('g21_all_stream_fns', { reduced });
      await page.eval(`window.__behaviors = []; for (const name of ['scrollIntoView', 'scrollTo']) { const orig = Element.prototype[name]; Element.prototype[name] = function (o) { window.__behaviors.push(o && o.behavior); return orig.apply(this, arguments); }; }`);
      await page.eval(`location.hash = '#seg=2'`);
      await page.eval('__t.frame()');
      const seen = await page.eval('window.__behaviors');
      assert.ok(seen.length >= 2 && seen.every((b) => b === want), `${reduced}: ${seen}`);
      assert.equal(await page.eval(`getComputedStyle(document.documentElement).scrollBehavior`), 'auto');
      await page.close();
    }
  });

  await t('the optional assembly column is a third pane that links both ways', async () => {
    const page = await open('asm', { width: 1700, height: 900 });
    const doc = JSON.parse(await page.eval(`document.getElementById('marigold-document').textContent`));
    assert.equal(await page.eval(`document.getElementById('mv-asm').hidden`), false);
    const { nodes } = await page.call('Accessibility.getFullAXTree');
    assert.ok(nodes.some((n) => !n.ignored && n.role?.value === 'region' && n.name?.value === 'Assembly'));
    const xs = await page.eval(`['mv-source', 'mv-rust', 'mv-asm-body'].map((id) => document.getElementById(id).getBoundingClientRect().left)`);
    assert.ok(xs[0] < xs[1] && xs[1] < xs[2], `three columns: ${xs}`);
    const lines = await page.eval(`[...document.querySelectorAll('#mv-asm-body .mv-l')].map((e) => e.textContent)`);
    assert.equal(lines.length, doc.asm.length);
    const gen = byteTable(doc.rust);
    const segIndex = doc.segments.findIndex((s) => s.kind === 'stream_map');
    const lineOfSeg = doc.asm.findIndex((l) => l.text.includes(`instr_${segIndex} `));
    const [x, y] = await page.eval(`(() => { const e = document.querySelectorAll('#mv-asm-body .mv-l')[${lineOfSeg}]; e.scrollIntoView({ block: 'center', behavior: 'instant' }); const r = e.getBoundingClientRect(); return [r.left + 40, r.top + r.height / 2]; })()`);
    await page.mouseMove(x, y);
    const ra = await snap(page, 'mv-rust');
    const g = doc.segments[segIndex].generated;
    sameSet(highlighted(ra, 'mv-pri'), union([[gen.at(g.start).floor, gen.at(g.end).ceil]]), 'asm hover marks the rust of its segment');
    const sa = await snap(page, 'mv-source');
    const s = doc.segments[segIndex].source;
    const src = byteTable(doc.source);
    sameSet(highlighted(sa, 'mv-pri'), union([[src.at(s.start).floor, src.at(s.end).ceil]]), 'asm hover marks the source');
    await page.mouseMove(2, 2);
    await page.eval(`location.hash = '#seg=${segIndex}'`);
    const marked = await page.eval(`[...document.querySelectorAll('#mv-asm-body .mv-l')].map((e, i) => e.classList.contains('mv-pri') ? i : -1).filter((i) => i >= 0)`);
    const expected = doc.asm.map((l, i) => (l.generated && l.generated.start < g.end && l.generated.end > g.start ? i : -1)).filter((i) => i >= 0);
    assert.deepEqual(marked, expected);
    assert.ok(expected.length >= 1);
    await page.close();
    const plain = await open('g01_unnamed_returning');
    assert.equal(await plain.eval(`document.getElementById('mv-asm').hidden`), true);
    assert.equal(await plain.eval(`getComputedStyle(document.getElementById('mv-asm')).display`), 'none');
    await plain.close();
  });

  await t('broken documents show an alert and never throw', async () => {
    for (const [name, pattern] of [['badversion', /unsupported document version 2/], ['badjson', /not valid JSON/]]) {
      const page = await open(name);
      assert.equal(await page.eval(`document.documentElement.getAttribute('data-mv')`), 'error');
      assert.match(await page.eval(`document.getElementById('mv-banner').textContent`), pattern);
      assert.equal(await page.eval(`document.getElementById('mv-banner').getAttribute('role')`), 'alert');
      assert.deepEqual(page.errors, [], name);
      await page.close();
    }
    const page = await open('anomaly');
    assert.equal(await page.eval(`document.documentElement.getAttribute('data-mv')`), 'ready');
    assert.match(await page.eval(`document.getElementById('mv-banner').textContent`), /cross-highlighting is disabled/);
    const sa = await snap(page, 'mv-source');
    const [x, y] = await page.eval(`__t.center('mv-source', 0)`);
    await page.mouseMove(x, y);
    assert.equal(highlighted(await snap(page, 'mv-source'), 'mv-pri').size, 0);
    assert.deepEqual(page.errors, []);
    assert.ok(sa.length > 0);
    await page.close();
  });

  await t('a 6000-segment document renders, stays within the DOM and work budgets and still highlights', async () => {
    const page = await open('big');
    const n = await page.eval('MarigoldViewer.app.ix.n');
    assert.equal(n, 6000);
    const stats = await page.eval('JSON.parse(JSON.stringify(MarigoldViewer.stats))');
    assert.ok(stats.indexSteps + stats.offsetSteps <= 110 * n, JSON.stringify(stats));
    assert.ok(stats.tokenSteps <= 3 * (await page.eval('MarigoldViewer.app.panes.rust.text.length + MarigoldViewer.app.panes.source.text.length')), JSON.stringify(stats));
    const elements = await page.eval('document.getElementsByTagName("*").length');
    const limit = 250000 * 2 + 6 * n + 200;
    assert.ok(elements <= limit, `${elements} elements`);
    const [x, y] = await page.eval(`__t.center('mv-source', 40)`);
    await page.eval('MarigoldViewer.resetStats()');
    await page.mouseMove(x, y);
    const after = await page.eval('JSON.parse(JSON.stringify(MarigoldViewer.stats))');
    assert.ok(after.paintSteps <= 400 && after.lookupSteps <= 400, JSON.stringify(after));
    assert.ok(highlighted(await snap(page, 'mv-rust'), 'mv-pri').size > 0);
    assert.equal(await page.eval(`document.querySelectorAll('[role=treeitem]').length`), 6000);
    assert.deepEqual(page.errors, []);
    await page.close();
  });

  await t('a large outline starts with only the statement level expanded, and the keyboard skips collapsed items', async () => {
    const page = await open('nested');
    const doc = JSON.parse(await page.eval(`document.getElementById('marigold-document').textContent`));
    assert.ok(doc.segments.length > 400);
    const parents = new Set(doc.segments.map((s) => s.parent).filter((p) => p !== null));
    const nestedParents = [...parents].filter((p) => doc.segments[p].parent !== null);
    assert.ok(nestedParents.length >= 120);
    assert.equal(await page.eval(`document.querySelectorAll('ul[role=group][hidden]').length`), nestedParents.length);
    const top = doc.segments.map((s, i) => (s.parent === null ? i : -1)).filter((i) => i >= 0);
    await page.eval(`document.querySelector('[role=treeitem][tabindex="0"]').focus()`);
    await page.key('ArrowDown');
    await page.key('ArrowDown');
    const second = Number(await page.eval(`document.activeElement.getAttribute('data-i')`));
    const afterSelectAll = doc.segments.findIndex((s, i) => i > 1 && s.parent === 0);
    assert.equal(doc.segments[1].kind, 'input_select_all');
    assert.equal(second, afterSelectAll, 'the collapsed select_all input hides its branches, so the second step lands on the next statement part');
    await page.key('ArrowUp');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '1');
    assert.equal(await page.eval(`document.activeElement.getAttribute('aria-expanded')`), 'false');
    await page.key('ArrowRight');
    assert.equal(await page.eval(`document.activeElement.getAttribute('aria-expanded')`), 'true');
    await page.key('ArrowDown');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '2');
    assert.ok(top.length === 120);
    await page.close();
  });

  await t('the huge-line document stays within the highlighting limits', async () => {
    const page = await open('hostile_huge_line');
    assert.equal(await page.eval(`document.getElementById('mv-status').textContent`), 'Syntax highlighting is off for a very large text.');
    assert.equal(await page.eval(`MarigoldViewer.app.panes.source.plain`), true);
    await page.close();
  });


  const docOf = (page) => page.eval(`JSON.parse(document.getElementById('marigold-document').textContent)`);
  const frame = (page) => page.eval('__t.frame()');
  const hashTo = async (page, h) => { await page.eval(`location.hash = ${JSON.stringify(h)}`); await frame(page); };
  const rgbOf = (hex) => `rgb(${[1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16)).join(', ')})`;
  const themeVars = {
    light: Object.fromEntries([...css.match(/:root\{color-scheme:light dark;([^}]*)\}/)[1].matchAll(/--([a-z-]+):(#[0-9a-f]{6})/g)].map((m) => [m[1], m[2]])),
    dark: Object.fromEntries([...css.match(/:root\[data-theme="dark"\]\{color-scheme:dark;([^}]*)\}/)[1].matchAll(/--([a-z-]+):(#[0-9a-f]{6})/g)].map((m) => [m[1], m[2]]))
  };

  async function assertSeen(page, id, what, horizontal, centered = true) {
    const info = await page.eval(`(() => {
      const pane = document.getElementById(${JSON.stringify(id)});
      const atoms = [...pane.querySelectorAll('.mv-pri')];
      if (!atoms.length) { return null; }
      const p = pane.getBoundingClientRect();
      const a = atoms[0].getBoundingClientRect();
      return { pane: [p.left, p.top, p.right, p.bottom], first: [a.left, a.top, a.right, a.bottom], left: pane.scrollLeft, maxLeft: pane.scrollWidth - pane.clientWidth, top: pane.scrollTop, maxTop: pane.scrollHeight - pane.clientHeight };
    })()`);
    assert.ok(info, `${what}: nothing is highlighted in ${id}`);
    const [pl, pt, pr, pb] = info.pane;
    const [al, at, ar, ab] = info.first;
    assert.ok(al >= pl - 0.5 && ar <= pr + 0.5 && at >= pt - 0.5 && ab <= pb + 0.5, `${what}: the highlighted range is clipped in ${id}: ${JSON.stringify(info)}`);
    const centerOk = (lo, hi, from, to, pos, max) => (pos <= 1 || pos >= max - 1) || Math.abs((from + to) / 2 - (lo + hi) / 2) <= (hi - lo) * 0.3;
    if (!centered) { return; }
    assert.ok(centerOk(pt, pb, at, ab, info.top, info.maxTop), `${what}: not centered vertically in ${id}: ${JSON.stringify(info)}`);
    if (horizontal) { assert.ok(centerOk(pl, pr, al, ar, info.left, info.maxLeft), `${what}: not centered horizontally in ${id}: ${JSON.stringify(info)}`); }
  }

  await t('the target of a pin, a deep link, an outline click and the keyboard is scrolled into view and centered, wrapped or not, and the gutter stays', async () => {
    for (const wrapped of [true, false]) {
      const page = await open('long_pipeline', { width: 1280, height: 800, reduced: true });
      const doc = await docOf(page);
      assert.equal(await page.eval(`document.body.classList.contains('mv-wrap')`), true, 'lines wrap by default');
      assert.equal(await page.eval(`document.getElementById('mv-wrap').getAttribute('aria-pressed')`), 'true');
      assert.ok(await page.eval(`(() => { const p = document.getElementById('mv-rust'); return p.scrollWidth <= p.clientWidth + 1; })()`), 'a long generated line wraps by default');
      if (!wrapped) {
        await page.eval(`document.getElementById('mv-wrap').click()`);
        assert.equal(await page.eval(`document.getElementById('mv-wrap').getAttribute('aria-pressed')`), 'false');
        assert.equal(await page.eval(`document.body.classList.contains('mv-wrap')`), false);
        assert.ok(await page.eval(`(() => { const p = document.getElementById('mv-rust'); return p.scrollWidth > p.clientWidth * 3; })()`), 'without wrapping the pipeline line is very wide');
        const gutter = await page.eval(`(() => { const s = getComputedStyle(document.querySelector('#mv-rust .mv-l'), '::before'); return [s.position, s.left]; })()`);
        assert.deepEqual(gutter, ['sticky', '0px'], 'the line numbers stay in view when the pane scrolls sideways');
      }
      const maps = doc.segments.map((s, i) => (s.kind === 'stream_map' ? i : -1)).filter((i) => i >= 0);
      assert.ok(maps.length >= 50, `${maps.length} maps`);
      const target = maps[Math.floor(maps.length / 2)];
      await hashTo(page, `#seg=${target}`);
      for (const id of ['mv-source', 'mv-rust']) { await assertSeen(page, id, `deep link wrapped=${wrapped}`, !wrapped); }
      const second = maps[Math.floor(maps.length / 4)];
      const [ox, oy] = await page.eval(`(() => { const e = document.querySelector('[role=treeitem][data-i="${second}"] .mv-o'); e.scrollIntoView({ block: 'center', behavior: 'instant' }); const r = e.getBoundingClientRect(); return [r.left + 10, r.top + r.height / 2]; })()`);
      await page.click(ox, oy);
      assert.equal(await page.eval('location.hash'), `#seg=${second}`);
      for (const id of ['mv-source', 'mv-rust']) { await assertSeen(page, id, `outline click wrapped=${wrapped}`, !wrapped); }
      const third = maps[Math.floor((maps.length * 3) / 4)];
      const atomIndex = await page.eval(`(() => { const ix = MarigoldViewer.app.ix; const a = MarigoldViewer.app.panes.source.atoms; for (let k = 0; k < a.count; k++) { if (a.s[k] <= ix.sS[${third}] + 1 && a.e[k] > ix.sS[${third}] + 1) { return k; } } return -1; })()`);
      assert.ok(atomIndex >= 0);
      const [sx, sy] = await page.eval(`__t.center('mv-source', ${atomIndex})`);
      await page.click(sx, sy);
      assert.equal(await page.eval('location.hash'), `#seg=${third}`);
      await assertSeen(page, 'mv-rust', `source click wrapped=${wrapped}`, !wrapped);
      await assertSeen(page, 'mv-source', `source click, own pane wrapped=${wrapped}`, false, false);
      await page.eval(`document.getElementById('mv-source').focus()`);
      await page.key('ArrowDown', 1);
      for (const id of ['mv-source', 'mv-rust']) { await assertSeen(page, id, `Alt+Down wrapped=${wrapped}`, !wrapped); }
      assert.deepEqual(page.errors, []);
      await page.close();
    }
  });

  await t('a target far down a tall text is scrolled to the middle of both panes, from a link, the outline and the keyboard', async () => {
    const rows = Array.from({ length: 600 }, (_, i) => `row ${String(i).padStart(3, '0')} text`);
    const text = rows.join('\n') + '\n';
    const at = (row) => rows.slice(0, row).join('\n').length + (row ? 1 : 0);
    const segments = [seg(at(0), at(0) + 5, at(0), at(0) + 5), seg(at(400), at(400) + 9, at(450), at(450) + 9), seg(at(550), at(550) + 9, at(100), at(100) + 9)];
    segments[2].generated = { start: at(550), end: at(550) + 9 };
    const page = await open(synth('tall_target', textDoc(text, text, segments)), { reduced: true, width: 1280, height: 800 });
    for (const id of ['mv-source', 'mv-rust']) { assert.equal(await page.eval(`document.getElementById('${id}').scrollTop`), 0, id); }
    await hashTo(page, '#seg=1');
    await assertSeen(page, 'mv-source', 'deep link', false);
    await assertSeen(page, 'mv-rust', 'deep link', false);
    const tops = await page.eval(`['mv-source', 'mv-rust'].map((id) => document.getElementById(id).scrollTop)`);
    assert.ok(tops[0] > 5000 && tops[1] > 5000, `both panes scrolled far down: ${tops}`);
    const [ox, oy] = await page.eval(`(() => { const e = document.querySelector('[role=treeitem][data-i="2"] .mv-o'); const r = e.getBoundingClientRect(); return [r.left + 30, r.top + r.height / 2]; })()`);
    await page.click(ox, oy);
    assert.equal(await page.eval('location.hash'), '#seg=2');
    await assertSeen(page, 'mv-source', 'outline click', false);
    await assertSeen(page, 'mv-rust', 'outline click', false);
    await page.mouseMove(2, 2);
    await page.eval(`document.getElementById('mv-source').focus()`);
    await page.key('ArrowUp', 1);
    assert.equal(await page.eval('location.hash'), '#seg=1');
    await assertSeen(page, 'mv-source', 'Alt+Up', false);
    await assertSeen(page, 'mv-rust', 'Alt+Up', false);
    assert.deepEqual(page.errors, []);
    await page.close();
  });

  await t('a document whose source ranges partly overlap shows the banner and highlights nothing, whatever the pointer does', async () => {
    const name = synth('partial', textDoc('a'.repeat(20) + '\n', 'b'.repeat(20) + '\n', [seg(0, 10, 0, 10), seg(5, 15, 10, 20)]));
    const page = await open(name);
    assert.equal(await page.eval(`document.getElementById('mv-banner').hidden`), false);
    assert.match(await page.eval(`document.getElementById('mv-banner').textContent`), /\(segment 1 partly overlaps another source range\); cross-highlighting is disabled\./);
    assert.equal(await page.eval(`document.getElementById('mv-banner').getAttribute('role')`), 'alert');
    const painted = `document.querySelectorAll('.mv-pri, .mv-twin, .mv-ctx, .mv-link').length`;
    for (const id of ['mv-source', 'mv-rust']) {
      const atoms = await snap(page, id);
      for (const k of [2, 7, 12, 18]) {
        const at = atoms.findIndex((a) => a.s <= k && a.e > k && !a.ctl);
        const [x, y] = await page.eval(`__t.center(${JSON.stringify(id)}, ${at})`);
        await page.mouseMove(x, y);
        assert.equal(await page.eval(painted), 0, `${id} hover at ${k}`);
        const readout = await page.eval(`document.getElementById('mv-readout').textContent`);
        assert.ok(!/No generated code|no Marigold source|Marigold bytes/.test(readout), `${id} hover at ${k}: ${readout}`);
        await page.click(x, y);
        assert.equal(await page.eval(painted), 0, `${id} click at ${k}`);
        assert.equal(await page.eval('location.hash'), '', `${id} click at ${k}`);
        assert.ok(!/No generated code|no Marigold source|Marigold bytes/.test(await page.eval(`document.getElementById('mv-status').textContent`)), `${id} status at ${k}`);
      }
    }
    const [ox, oy] = await page.eval(`(() => { const r = document.querySelector('[role=treeitem] .mv-o').getBoundingClientRect(); return [r.left + 5, r.top + 5]; })()`);
    await page.click(ox, oy);
    assert.equal(await page.eval(painted), 0, 'outline click');
    await hashTo(page, '#seg=0');
    assert.equal(await page.eval(painted), 0, 'deep link');
    assert.deepEqual(page.errors, []);
    await page.close();
  });

  await t('offsets outside the text raise the banner instead of painting the whole pane', async () => {
    for (const [what, segments] of [['source end', [seg(0, 1e9, 0, 5)]], ['generated end', [seg(0, 5, 0, 1e9)]], ['2^53', [seg(0, 5, 0, 5), seg(10, 2 ** 53, 6, 8)]]]) {
      const page = await open(synth('beyond', textDoc('abcdefghij\n'.repeat(3), 'klmnopqrst\n'.repeat(3), segments)));
      assert.equal(await page.eval(`document.getElementById('mv-banner').hidden`), false, what);
      assert.match(await page.eval(`document.getElementById('mv-banner').textContent`), /has an offset outside its text\); cross-highlighting is disabled\./, what);
      await hashTo(page, '#seg=0');
      assert.equal(await page.eval(`document.querySelectorAll('.mv-pri').length`), 0, what);
      const [x, y] = await page.eval(`__t.center('mv-source', 0)`);
      await page.mouseMove(x, y);
      assert.equal(await page.eval(`document.querySelectorAll('.mv-pri').length`), 0, what);
      await page.close();
    }
  });

  await t('very many invisible characters are marked in bounded numbers and a long run is one mark', async () => {
    const cases = [
      ['zwsp_run', textDoc('// ' + '\u200b'.repeat(20000) + '\n', 'fn f() {}\n'), 1, '\u2039ZWSP\u00d720000\u203A'],
      ['cr_only', textDoc('a\r'.repeat(10000), 'x'), 10000, null],
      ['alternating', textDoc('\u200b-'.repeat(30000), 'x'), 20000, null]
    ];
    for (const [name, doc, count, label] of cases) {
      const page = await open(synth(name, doc));
      const chips = await page.eval(`[...document.querySelectorAll('[data-ctl]')].map((e) => e.textContent)`);
      assert.equal(chips.length, count, name);
      if (label) { assert.deepEqual(chips, [label], name); }
      const widths = await page.eval(`[...document.querySelectorAll('[data-ctl]')].slice(0, 50).every((e) => e.getBoundingClientRect().width > 0)`);
      assert.ok(widths, name);
      const status = await page.eval(`document.getElementById('mv-status').textContent`);
      if (name === 'alternating') {
        assert.equal(status, 'Control and invisible characters beyond the first 20000 in a text are shown as U+FFFD.');
        assert.equal(await page.eval(`document.getElementById('mv-source').textContent.includes('\\u200b')`), false, 'no raw invisible character is left past the limit');
        assert.equal(await page.eval(`(document.getElementById('mv-source').textContent.match(/\\ufffd/g) || []).length`), 10000);
      } else {
        assert.equal(status, '', name);
      }
      assert.deepEqual(page.errors, [], name);
      await page.close();
    }
  });

  await t('emoji joiners and Arabic-script joiners are not marked, other joiners are', async () => {
    const page = await open(synth('joiners', textDoc('// \u{1F468}\u200d\u{1F469} \u2764\ufe0f \u0645\u06cc\u200c\u062e\u0648\u0627\u0647\u0645 a\u200db\n', 'x')));
    const chips = await page.eval(`[...document.querySelectorAll('[data-ctl]')].map((e) => e.textContent)`);
    assert.deepEqual(chips, ['\u2039ZWJ\u203A']);
    await page.close();
  });

  await t('the highlight rules have computed styles that differ from the page and from each other, in both themes', async () => {
    for (const scheme of ['light', 'dark']) {
      const v = themeVars[scheme];
      const or = oracleFor('g04_var_named_nonreturning');
      const page = await open('g04_var_named_nonreturning', { scheme, reduced: true });
      await hashTo(page, '#seg=4');
      const style = (selector, props) => page.eval(`(() => { const e = document.querySelector(${JSON.stringify(selector)}); if (!e) { return null; } const s = getComputedStyle(e); return ${JSON.stringify(props)}.map((p) => s[p]); })()`);
      const body = (await style('body', ['backgroundColor']))[0];
      const [pri, priShadow] = await style('#mv-rust .mv-pri', ['backgroundColor', 'boxShadow']);
      const [twin, twinStyle, twinLine] = await style('#mv-rust .mv-twin:not(.mv-pri)', ['backgroundColor', 'textDecorationStyle', 'textDecorationLine']);
      const [ctx] = await style('.mv-l.mv-ctx', ['backgroundColor']);
      assert.equal(pri, rgbOf(v.pri), `${scheme}: primary background`);
      assert.equal(twin, rgbOf(v.twin), `${scheme}: twin background`);
      assert.equal(ctx, rgbOf(v.ctx), `${scheme}: context rail background`);
      assert.equal(new Set([body, pri, twin, ctx]).size, 4, `${scheme}: four different backgrounds`);
      assert.ok(priShadow.includes(rgbOf(v.accent)), `${scheme}: the primary range has an accent line: ${priShadow}`);
      assert.equal(twinStyle, 'dashed', `${scheme}: a twin is not marked by color alone`);
      assert.ok(twinLine.includes('underline'), `${scheme}: ${twinLine}`);
      const [sel] = await style('[role=treeitem][aria-selected=true] > .mv-o', ['backgroundColor']);
      assert.equal(sel, rgbOf(v.pri), `${scheme}: the selected outline row`);
      const src = or.o.doc.source;
      await hashTo(page, `#src=0-${Buffer.byteLength(src.slice(0, 5))}`);
      const [lineKind, lineStyle] = await style('#mv-source .mv-link', ['textDecorationLine', 'textDecorationStyle']);
      assert.ok(lineKind.includes('underline') && lineStyle === 'wavy', `${scheme}: a deep-link range is underlined: ${lineKind} ${lineStyle}`);
      for (const [id, ring] of [['mv-copy', 'button'], ['mv-source', 'pane']]) {
        await page.key('Tab');
        await page.eval(`document.getElementById(${JSON.stringify(id)}).focus()`);
        const focused = await page.eval(`(() => { const e = document.getElementById(${JSON.stringify(id)}); const s = getComputedStyle(e); return [s.outlineStyle, s.outlineColor, s.outlineWidth, e.matches(':focus-visible')]; })()`);
        assert.deepEqual(focused, ['solid', rgbOf(v.focus), '3px', true], `${scheme}: ${ring} focus ring`);
      }
      await page.eval(`document.querySelector('[role=treeitem][tabindex="0"]').focus()`);
      await page.key('ArrowDown');
      const treeRing = await style(`[role=treeitem][aria-selected=true] > .mv-o`, ['outlineStyle', 'outlineColor']);
      assert.deepEqual(treeRing, ['solid', rgbOf(v.focus)], `${scheme}: tree item focus ring`);
      await page.close();
    }
    const doc = textDoc('// note\nfn f(x: i32) -> i32 { x + 1 }\nrange(0, 3).map(f).return\n', 'fn g<\'a>(x: &\'a str) -> u8 { /* c */ let s = "a"; println!("{}", 1u8) } #[attr] // r\n');
    for (const scheme of ['light', 'dark']) {
      const page = await open(synth('tokens', doc), { scheme });
      for (const cls of ['keyword', 'function', 'type', 'number', 'string', 'comment', 'operator', 'variable', 'punctuation', 'lifetime', 'macro', 'attribute']) {
        const got = await page.eval(`(() => { const e = document.querySelector('.t-${cls}'); return e ? [getComputedStyle(e).color, getComputedStyle(e).fontStyle] : null; })()`);
        assert.ok(got, `${scheme}: no ${cls} token in the sample`);
        assert.equal(got[0], rgbOf(themeVars[scheme][`t-${cls}`]), `${scheme}: ${cls}`);
        assert.equal(got[1], cls === 'comment' ? 'italic' : 'normal', `${scheme}: ${cls} font style`);
      }
      const colors = await page.eval(`[...new Set([...document.querySelectorAll('[class^="t-"]')].map((e) => getComputedStyle(e).color))].length`);
      assert.ok(colors >= 9, `${scheme}: ${colors} distinct token colors`);
      await page.close();
    }
  });

  await t('the panes scroll, the page is a column, and the wrap button changes the layout', async () => {
    const page = await open('g25_corpus_multi_consumer', { width: 1400, height: 400 });
    assert.deepEqual(await page.eval(`(() => { const s = getComputedStyle(document.body); return [s.display, s.flexDirection]; })()`), ['flex', 'column']);
    const scrolls = await page.eval(`['mv-source', 'mv-rust'].map((id) => { const e = document.getElementById(id); const s = getComputedStyle(e); e.scrollTop = 40; return [s.overflowY, e.scrollHeight > e.clientHeight, e.scrollTop > 0]; })`);
    assert.deepEqual(scrolls, [['auto', true, true], ['auto', true, true]]);
    assert.ok(await page.eval(`(() => { const e = document.getElementById('mv-rust'); return e.scrollWidth <= e.clientWidth + 1; })()`));
    await page.eval(`document.getElementById('mv-wrap').click()`);
    assert.equal(await page.eval(`document.getElementById('mv-wrap').getAttribute('aria-pressed')`), 'false');
    assert.ok(await page.eval(`(() => { const e = document.getElementById('mv-rust'); return e.scrollWidth > e.clientWidth + 20; })()`), 'long generated lines overflow without wrapping');
    await page.eval(`document.getElementById('mv-wrap').click()`);
    assert.equal(await page.eval(`document.getElementById('mv-wrap').getAttribute('aria-pressed')`), 'true');
    assert.ok(await page.eval(`(() => { const e = document.getElementById('mv-rust'); return e.scrollWidth <= e.clientWidth + 1; })()`));
    await page.close();
  });

  await t('print: no pane clips its text and the document paginates', async () => {
    const lines = (prefix) => Array.from({ length: 400 }, (_, i) => `${prefix} line ${i}`).join('\n') + '\n';
    const page = await open(synth('tall', textDoc(lines('source'), lines('rust'), [seg(0, 10, 0, 10)])), { width: 1000, height: 700 });
    const screen = await page.eval(`['mv-source', 'mv-rust'].map((id) => { const e = document.getElementById(id); return e.scrollHeight > e.clientHeight; })`);
    assert.deepEqual(screen, [true, true], 'on the screen the panes scroll');
    await page.call('Emulation.setEmulatedMedia', { media: 'print', features: [{ name: 'prefers-color-scheme', value: 'light' }] });
    const laid = await page.eval(`['mv-source', 'mv-rust'].map((id) => { const e = document.getElementById(id); const s = getComputedStyle(e); const rows = [...e.querySelectorAll('.mv-l')]; const box = e.getBoundingClientRect(); const last = rows[rows.length - 1].getBoundingClientRect(); return [s.overflowY, s.maxHeight, rows.length, last.bottom <= box.bottom + 1, e.scrollHeight <= e.clientHeight + 1]; })`);
    assert.deepEqual(laid, [['visible', 'none', 401, true, true], ['visible', 'none', 401, true, true]]);
    const pdf = await page.call('Page.printToPDF', { printBackground: false });
    const text = Buffer.from(pdf.data, 'base64').toString('latin1');
    const pages = (text.match(/\/Type\s*\/Page[^s]/g) || []).length;
    assert.ok(pages >= 8, `${pages} printed pages for 800 lines`);
    await page.close();
  });

  await t('the readout invites the first action, says each state once and the header stays visible on a phone', async () => {
    const or = oracleFor('g21_all_stream_fns');
    const page = await open('g21_all_stream_fns');
    const hint = await page.eval(`document.getElementById('mv-readout').textContent`);
    assert.ok(hint.length > 10 && /click|point/i.test(hint), hint);
    assert.equal(await page.eval(`document.getElementById('mv-status').textContent`), '');
    const sa = await snap(page, 'mv-source');
    const k = sa.findIndex((a) => a.s >= or.sRange(7)[0] && a.e <= or.sRange(7)[1] && /\w/.test(a.text));
    const [x, y] = await page.eval(`__t.center('mv-source', ${k})`);
    await page.click(x, y);
    const status = await page.eval(`document.getElementById('mv-status').textContent`);
    const readout = await page.eval(`document.getElementById('mv-readout').textContent`);
    assert.ok(status.startsWith(expectedName(or.o.doc, 7)), status);
    assert.notEqual(readout, status, 'the same sentence is not shown twice');
    await page.mouseMove(2, 2);
    assert.equal(await page.eval(`document.getElementById('mv-readout').textContent`), hint);
    await page.close();
    const phone = await open('g21_all_stream_fns', { width: 390, height: 844, mobile: true });
    await hashTo(phone, '#seg=3');
    await phone.eval(`window.scrollTo(0, document.documentElement.scrollHeight)`);
    await frame(phone);
    const where = await phone.eval(`(() => { const r = document.getElementById('mv-status').getBoundingClientRect(); return [r.top, r.bottom, innerHeight]; })()`);
    assert.ok(where[0] >= 0 && where[1] <= where[2] && where[1] > where[0], `the status line is on screen after scrolling: ${where}`);
    await phone.close();
  });

  await t('hover wins over a pin while the pointer is on code, and the pin comes back', async () => {
    const or = oracleFor('g15_two_of_each');
    const page = await open('g15_two_of_each', { reduced: true });
    await hashTo(page, '#seg=4');
    const sa = await snap(page, 'mv-source');
    const k = sa.findIndex((a) => a.s >= or.sRange(6)[0] && a.e <= or.sRange(6)[1] && /\w/.test(a.text));
    const [x, y] = await page.eval(`__t.center('mv-source', ${k})`);
    await page.mouseMove(x, y);
    const byte = Buffer.byteLength(or.o.doc.source.slice(0, sa[k].s));
    await assertState(page, or, or.o.srcPoints[String(byte)], 'hover while pinned');
    await page.mouseMove(2, 2);
    await assertState(page, or, [4], 'pin restored');
    await page.close();
  });

  await t('moving from code to the empty part of the pane takes the marks away', async () => {
    const or = oracleFor('g21_all_stream_fns');
    const page = await open('g21_all_stream_fns', { reduced: true });
    const sa = await snap(page, 'mv-source');
    const k = sa.findIndex((a) => !a.ctl && a.s >= or.sRange(7)[0] && a.e <= or.sRange(7)[1] && /\w/.test(a.text));
    const [x, y] = await page.eval(`__t.center('mv-source', ${k})`);
    await page.mouseMove(x, y);
    assert.ok(await page.eval(`document.querySelectorAll('.mv-pri').length`) > 0, 'something is marked while the pointer is on code');
    const right = await page.eval(`document.getElementById('mv-source').getBoundingClientRect().right`);
    await page.mouseMove(right - 12, y);
    assert.equal(await page.eval(`document.querySelectorAll('.mv-pri, .mv-twin, .mv-ctx').length`), 0, 'nothing is marked while the pointer is on blank space');
    await page.close();
  });

  await t('Alt+arrows: right goes to the first child but not from a leaf, up goes to the previous segment', async () => {
    const or = oracleFor('g15_two_of_each');
    const page = await open('g15_two_of_each', { reduced: true });
    await hashTo(page, '#seg=4');
    await page.eval(`document.getElementById('mv-source').focus()`);
    await page.key('ArrowRight', 1);
    assert.equal(await page.eval('location.hash'), '#seg=5');
    await page.key('ArrowRight', 1);
    assert.equal(await page.eval('location.hash'), '#seg=5', 'a leaf has no first child');
    await page.eval(`document.getElementById('mv-rust').focus()`);
    await hashTo(page, '#seg=3');
    await page.eval(`document.getElementById('mv-rust').focus()`);
    await page.key('ArrowUp', 1);
    assert.equal(await page.eval('location.hash'), '#seg=2');
    const n = or.segs.length;
    const srcOrder = [...Array(n).keys()].sort((a, b) => or.segs[a].source.start - or.segs[b].source.start || or.segs[b].source.end - or.segs[a].source.end || a - b);
    await hashTo(page, `#seg=${srcOrder[3]}`);
    await page.eval(`document.getElementById('mv-source').focus()`);
    await page.key('ArrowUp', 1);
    assert.equal(await page.eval('location.hash'), `#seg=${srcOrder[2]}`);
    await page.close();
  });

  await t('End on a partly collapsed outline lands on the last visible item', async () => {
    const page = await open('nested');
    const doc = await docOf(page);
    const depth = (i) => { let d = 0; let p = doc.segments[i].parent; while (p !== null) { d++; p = doc.segments[p].parent; } return d; };
    const lastVisible = doc.segments.map((s, i) => i).filter((i) => depth(i) <= 1).pop();
    await page.eval(`document.querySelector('[role=treeitem][tabindex="0"]').focus()`);
    await page.key('End');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), String(lastVisible));
    assert.ok(await page.eval(`document.activeElement.getClientRects().length > 0`), 'the focused item is displayed');
    await page.close();
  });

  await t('End on an outline whose last segment is inside a closed group lands on the last visible item', async () => {
    const page = await open(synth('outline_402', chainDoc(402)));
    assert.equal(await page.eval(`document.querySelector('[role=treeitem][data-i="401"]').getClientRects().length`), 0, 'the last segment is hidden');
    await page.eval(`document.querySelector('[role=treeitem][tabindex="0"]').focus()`);
    await page.key('End');
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '400');
    assert.equal(await page.eval('location.hash'), '#seg=400');
    await page.close();
  });

  await t('a click while text is selected does not pin; clicking an outline row moves focus there; Escape in a pane clears the pin', async () => {
    const or = oracleFor('g21_all_stream_fns');
    const page = await open('g21_all_stream_fns', { reduced: true });
    await page.eval(`__t.select('mv-source', 0, 6); __t.frame()`);
    await page.eval(`document.querySelector('#mv-source [data-a]').dispatchEvent(new MouseEvent('click', { bubbles: true }))`);
    assert.equal(await page.eval('location.hash'), '', 'no pin while a selection exists');
    await page.eval(`getSelection().removeAllRanges(); __t.frame()`);
    const [ox, oy] = await page.eval(`(() => { const r = document.querySelector('[role=treeitem][data-i="3"] .mv-o').getBoundingClientRect(); return [r.left + 20, r.top + r.height / 2]; })()`);
    await page.click(ox, oy);
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), '3');
    assert.deepEqual(await page.eval(`[...document.querySelectorAll('[role=treeitem][tabindex="0"]')].map((e) => e.getAttribute('data-i'))`), ['3'], 'the one tab stop of the tree moves to the clicked row');
    assert.equal(await page.eval('location.hash'), '#seg=3');
    await page.eval(`document.getElementById('mv-rust').focus()`);
    await page.key('Escape');
    assert.equal(await page.eval('location.hash'), '');
    await assertState(page, or, [], 'Escape in the Rust pane');
    await hashTo(page, '#seg=2');
    await page.eval(`document.getElementById('mv-source').focus()`);
    await page.key('Escape');
    assert.equal(await page.eval('location.hash'), '');
    await page.close();
  });

  await t('Copy link: the newest explicit choice wins, a pin alone is a segment link, and nothing selected says so', async () => {
    const or = oracleFor('x_astral_fn_body');
    const page = await open('x_astral_fn_body', { reduced: true });
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval(`document.getElementById('mv-status').textContent`), 'Nothing to link: pin a segment or select text first.');
    assert.equal(await page.eval('location.hash'), '');
    await hashTo(page, '#seg=2');
    await page.eval(`__t.select('mv-source', 3, 9); __t.frame()`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval('location.hash'), `#src=3-9`, 'a selection made after the pin is the link');
    await page.eval(`getSelection().removeAllRanges(); __t.frame()`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval('location.hash'), '#seg=2', 'the pin is the link when nothing is selected');
    await page.eval(`__t.select('mv-source', 3, 9); __t.frame()`);
    await hashTo(page, '#seg=1');
    await page.eval(`document.getElementById('mv-copy').click()`);
    assert.equal(await page.eval('location.hash'), '#seg=1', 'pinning clears the selection');
    assert.match(await page.eval(`document.getElementById('mv-status').textContent`), /^Link (copied|is in the address bar): #seg=1$/);
    void or;
    await page.close();
  });

  await t('moving within one segment does not repaint, and an address bar that refuses changes does not break the buttons', async () => {
    const or = oracleFor('g21_all_stream_fns');
    const page = await open('g21_all_stream_fns', { reduced: true });
    const sa = await snap(page, 'mv-source');
    const groups = new Map();
    sa.forEach((a, i) => {
      if (a.ctl || !/\w/.test(a.text)) { return; }
      const key = JSON.stringify(or.o.srcPoints[String(Buffer.byteLength(or.o.doc.source.slice(0, a.s)))]);
      if (key !== '[]') { groups.set(key, (groups.get(key) || []).concat(i)); }
    });
    const inside = [...groups.values()].sort((p, q) => q.length - p.length)[0];
    assert.ok(inside.length >= 3, `${inside.length} atoms with the same segments`);
    const [x1, y1] = await page.eval(`__t.center('mv-source', ${inside[0]})`);
    await page.mouseMove(x1, y1);
    const before = await page.eval('MarigoldViewer.stats.paintSteps');
    assert.ok(before > 0);
    const [x2, y2] = await page.eval(`__t.center('mv-source', ${inside[1]})`);
    await page.mouseMove(x2, y2);
    const [x3, y3] = await page.eval(`__t.center('mv-source', ${inside[2]})`);
    await page.mouseMove(x3, y3);
    assert.equal(await page.eval('MarigoldViewer.stats.paintSteps'), before, 'the same segment is not painted again');
    await page.eval(`history.replaceState = () => { throw new DOMException('refused', 'SecurityError'); }`);
    await page.eval(`location.hash = '#seg=2'`);
    await page.eval(`document.getElementById('mv-copy').click()`);
    await frame(page);
    assert.match(await page.eval(`document.getElementById('mv-status').textContent`), /Link (copied|is in the address bar): #seg=2/);
    await page.eval(`document.getElementById('mv-clear').click()`);
    assert.equal(await page.eval(`document.getElementById('mv-status').textContent`), 'Selection cleared.');
    assert.deepEqual(page.errors, []);
    await page.close();
  });

  await t('copying code gives the original text, not the marks', async () => {
    const page = await open('x_crlf_multiline');
    const doc = await docOf(page);
    await page.eval(`__t.select('mv-source', 0, ${doc.source.length}); __t.frame()`);
    const copied = await page.eval(`(() => { const dt = new DataTransfer(); const ev = new ClipboardEvent('copy', { clipboardData: dt, bubbles: true, cancelable: true }); document.getElementById('mv-source').querySelector('[data-a]').dispatchEvent(ev); return [ev.defaultPrevented, dt.getData('text/plain')]; })()`);
    assert.equal(copied[0], true);
    assert.equal(copied[1], doc.source);
    await page.eval(`__t.select('mv-rust', 0, 20); __t.frame()`);
    const rust = await page.eval(`(() => { const dt = new DataTransfer(); const ev = new ClipboardEvent('copy', { clipboardData: dt, bubbles: true, cancelable: true }); document.getElementById('mv-rust').querySelector('[data-a]').dispatchEvent(ev); return dt.getData('text/plain'); })()`);
    assert.equal(rust, doc.rust.slice(0, 20));
    await page.close();
  });

  await t('outline groups can be opened with the mouse, and a link to a hidden segment opens its ancestors', async () => {
    const page = await open('nested');
    const doc = await docOf(page);
    assert.equal(await page.eval(`document.querySelector('[role=treeitem][data-i="1"]').getAttribute('aria-expanded')`), 'false');
    const [x, y] = await page.eval(`(() => { const e = document.querySelector('[role=treeitem][data-i="1"] .mv-o-toggle'); e.scrollIntoView({ block: 'center', behavior: 'instant' }); const r = e.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()`);
    await page.click(x, y);
    assert.equal(await page.eval(`document.querySelector('[role=treeitem][data-i="1"]').getAttribute('aria-expanded')`), 'true');
    assert.equal(await page.eval('location.hash'), '', 'opening a group does not pin it');
    await page.click(x, y);
    assert.equal(await page.eval(`document.querySelector('[role=treeitem][data-i="1"]').getAttribute('aria-expanded')`), 'false');
    const deep = doc.segments.findIndex((s) => s.parent !== null && doc.segments[s.parent].parent !== null);
    assert.ok(deep > 0);
    assert.equal(await page.eval(`document.querySelector('[role=treeitem][data-i="${deep}"]').getClientRects().length`), 0, 'hidden to start with');
    await hashTo(page, `#seg=${deep}`);
    assert.ok(await page.eval(`document.querySelector('[role=treeitem][data-i="${deep}"]').getClientRects().length > 0`), 'a pinned segment is revealed in the outline');
    await page.close();
  });

  await t('the outline opens everything up to 400 segments and only the statements beyond', async () => {
    for (const [n, hidden] of [[399, 0], [400, 0], [401, 133]]) {
      const page = await open(synth(`outline_${n}`, chainDoc(n)));
      assert.equal(await page.eval('MarigoldViewer.app.ix.n'), n);
      assert.equal(await page.eval(`document.getElementById('mv-banner').hidden`), true, `${n}: no anomaly`);
      assert.equal(await page.eval(`document.querySelectorAll('ul[role=group][hidden]').length`), hidden, `${n} segments`);
      await page.close();
    }
  });

  await t('highlighting stays on up to 250000 atoms in a pane and is dropped beyond', async () => {
    for (const [repeats, plain, atoms] of [[125000, false, 250000], [125001, true, 1]]) {
      const page = await open(synth(`atoms_${repeats}`, textDoc('a '.repeat(repeats), 'x')));
      assert.equal(await page.eval('MarigoldViewer.app.panes.source.atoms.count'), atoms, `${repeats} repeats`);
      assert.equal(await page.eval('MarigoldViewer.app.panes.source.plain'), plain, `${repeats} repeats`);
      assert.equal(await page.eval(`document.querySelectorAll('#mv-source .t-variable').length > 0`), !plain);
      await page.close();
    }
  });

  await t('hand-edited documents with a malformed asm or ident show an alert and no half-built page', async () => {
    for (const [what, mutate] of [['asm null line', (d) => { d.asm = [null]; }], ['ident object', (d) => { d.segments[0].ident = { toString: 1 }; }]]) {
      const doc = textDoc('abc\n', 'def\n', [seg(0, 3, 0, 3)]);
      mutate(doc);
      const page = await open(synth('handmade', doc));
      assert.equal(await page.eval(`document.documentElement.getAttribute('data-mv')`), 'error', what);
      assert.equal(await page.eval(`document.getElementById('mv-banner').getAttribute('role')`), 'alert', what);
      assert.equal(await page.eval(`document.querySelectorAll('[data-a]').length`), 0, `${what}: no panes were built`);
      assert.deepEqual(page.errors, [], what);
      await page.close();
    }
  });

  await t('the asm column marks only the lines that overlap a segment, not the ones that touch it', async () => {
    const page = await open('asm', { width: 1700, height: 900 });
    const doc = await docOf(page);
    const segIndex = doc.segments.findIndex((s) => s.kind === 'stream_map');
    const g = doc.segments[segIndex].generated;
    const touching = doc.asm.map((l, i) => (l.text.startsWith('  touches_the_map') ? i : -1)).filter((i) => i >= 0);
    assert.equal(touching.length, 2);
    for (const i of touching) { assert.ok(doc.asm[i].generated.end === g.start || doc.asm[i].generated.start === g.end); }
    await hashTo(page, `#seg=${segIndex}`);
    const marked = await page.eval(`[...document.querySelectorAll('#mv-asm-body .mv-l')].map((e, i) => e.classList.contains('mv-pri') ? i : -1).filter((i) => i >= 0)`);
    for (const i of touching) { assert.ok(!marked.includes(i), `line ${i} only touches the segment`); }
    assert.ok(marked.length >= 1);
    await page.close();
  });

  await browser.close();
  let failed = 0;
  results.forEach(([ok, name, detail], i) => {
    console.log(`${ok ? 'ok' : 'not ok'} ${i + 1} - ${name}`);
    if (!ok) { failed++; console.log(String(detail).split('\n').map((l) => '  # ' + l).join('\n')); }
  });
  console.log(`1..${results.length}`);
  process.exit(failed ? 1 : 0);
}

main().catch(async (e) => { console.error(e); try { await browser?.close(); } catch (x) { void x; } process.exit(2); });
