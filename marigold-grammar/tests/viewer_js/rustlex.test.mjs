import test from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { V, fixturesDir } from './helpers.mjs';

function significant(text) {
  const t = V.tokenizeRust(text);
  const out = [];
  for (let i = 0; i < t.s.length; i++) {
    const c = t.c[i];
    const s = text.slice(t.s[i], t.e[i]);
    if (c === 'attribute') {
      out.push(...significant(s.slice(s.startsWith('#!') ? 2 : 1)));
    } else if (c === 'lifetime') {
      out.push(s.slice(1));
    } else if (['string', 'number', 'variable', 'keyword', 'type', 'function', 'macro'].includes(c)) {
      out.push(s);
    }
  }
  return out;
}

test('the Rust tokenizer finds the same identifiers and literals as proc_macro2 in every Rust file of this crate and every generated program', () => {
  const corpus = JSON.parse(readFileSync(join(fixturesDir, 'rustlex.json'), 'utf8'));
  assert.ok(corpus.length >= 150 && corpus.length <= 1000, `${corpus.length} texts`);
  assert.ok(corpus.every((c) => c.name.startsWith('generated:') || /^(src|tests|benches)[\\/]/.test(c.name)), 'the corpus never leaves the crate');
  assert.ok(corpus.some((c) => c.name.startsWith('generated:')));
  for (const { name, text, want } of corpus) {
    assert.deepEqual(significant(text), want, name);
  }
});
