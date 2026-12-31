import { createRequire } from 'node:module';
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

export { byteTable } from './oracle_tables.mjs';
const here = fileURLToPath(new URL('.', import.meta.url));
export const viewerDir = process.env.MARIGOLD_VIEWER_DIR || join(here, '../../src/viewer');
export const fixturesDir = process.env.MARIGOLD_VIEWER_FIXTURES;
export const V = createRequire(import.meta.url)(join(viewerDir, 'viewer.js'));

export function oracles() {
  if (!fixturesDir) { throw new Error('MARIGOLD_VIEWER_FIXTURES is not set; run through cargo test'); }
  return readdirSync(fixturesDir).filter((f) => f.endsWith('.oracle.json')).sort()
    .map((f) => JSON.parse(readFileSync(join(fixturesDir, f), 'utf8')));
}

export function bigDocs() {
  const size = (f) => Number(/big_(\d+)/.exec(f)[1]);
  return readdirSync(fixturesDir).filter((f) => f.startsWith('big_') && f.endsWith('.doc.json')).sort((a, b) => size(a) - size(b))
    .map((f) => ({ name: f, doc: JSON.parse(readFileSync(join(fixturesDir, f), 'utf8')) }));
}

export function pages() {
  return readdirSync(fixturesDir).filter((f) => f.endsWith('.html')).sort()
    .map((f) => ({ name: f, html: readFileSync(join(fixturesDir, f), 'utf8') }));
}

export function tokens(text, fn) {
  const t = fn(text);
  return t.s.map((s, i) => [t.c[i], text.slice(s, t.e[i])]);
}
