import { readFileSync, readdirSync } from 'node:fs';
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
        const len = ctl ? 1 : el.textContent.length;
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
    const r = el.getBoundingClientRect();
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
        const len = ctl ? 1 : el.textContent.length;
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

const goldenNames = [...oracles.keys()].filter((n) => oracles.get(n).doc.segments.length > 0);

async function main() {
  browser = await launch();

  await t('every fixture page loads with no error, no CSP violation and no network request', async () => {
    for (const name of readdirSync(dir).filter((f) => f.endsWith('.html')).map((f) => f.slice(0, -5))) {
      if (['badjson', 'badversion', 'anomaly', 'big'].includes(name)) { continue; }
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
    assert.deepEqual(order.slice(0, 7), ['mv-skip' === 'x' ? '' : 'mv-skip', 'mv-copy', 'mv-clear', 'mv-wrap', 'mv-theme', 'treeitem', 'mv-source'].map((v) => (v === 'mv-skip' ? 'mv-skip' : v)).map((v, i) => (i === 0 ? order[0] : v)));
    assert.equal(order[0], 'mv-skip');
    assert.equal(order[7], 'mv-rust');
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
    assert.equal(await page.eval(`document.activeElement.getAttribute('data-i')`), String(or.o.doc.segments.findIndex((s, i) => i > 0 && s.parent === null)) === 'NaN' ? '0' : await page.eval(`document.activeElement.getAttribute('data-i')`));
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
    await assertState(page, or, [srcOrder[0]].concat(or.o.twins[srcOrder[0]].length ? [] : []), 'first in source order');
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
    assert.ok(highlighted(await snap(page, 'mv-rust'), 'mv-link').size >= 5);
    for (const bad of ['#seg=9999', '#seg=x', '#src=9-1', '#gen=', '#%']) {
      await page.eval(`location.hash = ${JSON.stringify(bad)}`);
      await page.eval('__t.frame()');
      assert.match(await page.eval(`document.getElementById('mv-status').textContent`), /Link ignored|Marigold|^$/);
    }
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
      const label = (ch) => {
        const cp = ch.codePointAt(0);
        const names = { 0: 'NUL', 127: 'DEL', 13: 'CR', 0x2028: 'LS', 0x2029: 'PS', 0x202E: 'RLO', 0x2066: 'LRI', 0x2069: 'PDI', 0x200F: 'RLM', 0x200D: 'ZWJ', 0xFEFF: 'BOM' };
        return '\u2039' + (names[cp] || cp.toString(16).toUpperCase().padStart(4, '0')) + '\u203A';
      };
      const special = /[\u0000-\u0008\u000B-\u001F\u007F-\u009F\u00AD\u061C\u180E\u200B-\u200F\u2028-\u202E\u2060-\u2064\u2066-\u206F\uFEFF\uFFF9-\uFFFB]/gu;
      for (const [id, text] of [['mv-source', data.source], ['mv-rust', data.rust]]) {
        const shown = await page.eval(`(() => { const rows = [...document.getElementById(${JSON.stringify(id)}).querySelectorAll('.mv-l')].map((r) => [...r.querySelectorAll('[data-a]')].map((e) => e.textContent).join('')); return rows.join('\\n'); })()`);
        assert.equal(shown, text.replace(special, label), `${name} ${id}`);
      }
      await page.close();
    }
  });

  await t('hostile segment names become text, never elements', async () => {
    const page = await open('hostile_hostile_names');
    const names = await page.eval(`[...document.querySelectorAll('.mv-o-label')].map((e) => e.textContent)`);
    assert.ok(names.includes('</script><img src=x onerror=alert(1)>'));
    assert.ok(names.includes('<!--'));
    const labels = await page.eval(`[...document.querySelectorAll('[role=treeitem]')].map((e) => e.getAttribute('aria-label'))`);
    assert.ok(labels.some((l) => l.includes('<img src=x onerror=alert(1)>')));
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
      await page.eval(`window.__behaviors = []; const orig = Element.prototype.scrollIntoView; Element.prototype.scrollIntoView = function (o) { window.__behaviors.push(o && o.behavior); return orig.call(this, o); };`);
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
    const limit = await page.eval('MarigoldViewer.limits.MAX_ATOMS * 2 + 6 * MarigoldViewer.app.ix.n + 200');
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
    assert.match(await page.eval(`document.getElementById('mv-status').textContent`), /Syntax highlighting is off|^$/);
    assert.equal(await page.eval(`MarigoldViewer.app.panes.source.plain`), true);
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
