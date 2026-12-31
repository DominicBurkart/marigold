import test from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { V, tokens } from './helpers.mjs';

function pestWords(text) {
  let rule = '';
  const words = [];
  for (const line of text.split('\n')) {
    if (line.trimStart().startsWith('//')) { continue; }
    const eq = line.indexOf(' = ');
    if (eq >= 0 && !line.startsWith(' ')) { rule = line.slice(0, eq); }
    let i = 0;
    while (i < line.length) {
      if (line[i] !== '"') { i++; continue; }
      let literal = '';
      i++;
      while (i < line.length && line[i] !== '"') {
        if (line[i] === '\\') { literal += '\\'; i++; }
        literal += line[i] ?? '';
        i++;
      }
      i++;
      const word = /^[A-Za-z0-9_]*/.exec(literal)[0];
      if (/^[A-Za-z]/.test(word) && !(rule === 'fn_raw_string_literal' && word === 'r')) { words.push(word); }
    }
  }
  return words;
}

test('every keyword and function word of marigold.pest gets a highlight class', () => {
  const words = pestWords(readFileSync(process.env.MARIGOLD_PEST, 'utf8'));
  for (const expected of ['range', 'ok_or_panic', 'return', 'cardinality', 'compression', 'usize']) {
    assert.ok(words.includes(expected), `${expected} not extracted`);
  }
  assert.ok(words.length > 40);
  for (const word of words) {
    const t = tokens(word, V.tokenizeMarigold);
    assert.equal(t.length, 1, word);
    assert.ok(['keyword', 'function', 'type'].includes(t[0][0]), `${word} is ${t[0][0]}`);
  }
});

test('the vocabulary tables are sorted and have no duplicates', () => {
  for (const list of Object.values(V.vocab)) {
    assert.deepEqual([...list], [...list].sort(), 'sorted');
    assert.equal(new Set(list).size, list.length);
  }
});
