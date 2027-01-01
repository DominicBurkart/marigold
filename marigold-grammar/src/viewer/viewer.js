/*
 * Marigold source map viewer.
 *
 * The page that marigold_grammar::viewer renders embeds one JSON document (version 1 of
 * marigold emit --format json: the Marigold source, the generated Rust and a list of
 * segments that pair a byte range of the one with a byte range of the other). This script
 * reads it, shows both texts with light syntax highlighting, and links them: pointing at,
 * selecting or pinning code in either pane marks the code it came from or produced.
 *
 * Plain ES2020 with no dependencies and no network access. All document text reaches the
 * page through textContent, never as markup. The functions before createApp are pure and
 * are what the node tests drive through module.exports; createApp and boot touch the DOM.
 *
 * Sections: offsets (UTF-8 bytes <-> UTF-16 units), tokenizers, document checks, the
 * segment index, lookups and focus, atoms (the spans a pane is made of, with marks for
 * invisible characters), links in the address, the app (panes, painting, outline, buttons).
 */
(function (root) {
'use strict';

var stats = { offsetSteps: 0, tokenSteps: 0, indexSteps: 0, lookupSteps: 0, atomSteps: 0, paintSteps: 0, asmSteps: 0 };

function resetStats() {
  for (var k in stats) { stats[k] = 0; }
}

var MAX_TOKENIZE_UNITS = 524288;
var MAX_ATOMS = 250000;
var OUTLINE_EXPAND_ALL_LIMIT = 400;
var MAX_CHIPS = 20000;
var HINT = 'Point at code or a segment in the outline to see what it came from. Click to pin it.';
var HINT_PINNED = 'Pinned. Point at other code to compare; press Escape or Clear selection to let go.';
var NAMES = { 0: 'NUL', 8: 'BS', 11: 'VT', 12: 'FF', 13: 'CR', 27: 'ESC', 127: 'DEL', 0x200B: 'ZWSP', 0x200C: 'ZWNJ', 0x200D: 'ZWJ', 0x200E: 'LRM', 0x200F: 'RLM', 0x2028: 'LS', 0x2029: 'PS', 0x202A: 'LRE', 0x202B: 'RLE', 0x202C: 'PDF', 0x202D: 'LRO', 0x202E: 'RLO', 0x2066: 'LRI', 0x2067: 'RLI', 0x2068: 'FSI', 0x2069: 'PDI', 0xFEFF: 'BOM' };
var SPECIAL = /[\u0000-\u0008\u000B-\u001F\u007F-\u009F\u00AD\u034F\u061C\u115F\u1160\u17B4\u17B5\u180B-\u180E\u200B-\u200F\u2028-\u202E\u2060-\u2064\u2066-\u206F\u2800\u3164\uFE00-\uFE0F\uFEFF\uFFA0\uFFF9-\uFFFC\u{1D173}-\u{1D17A}\u{E0000}-\u{E007F}\u{E0100}-\u{E01EF}]|[\uD800-\uDFFF]/gu;
var PICTOGRAPH = /^\p{Extended_Pictographic}$/u;
var ARABIC = /^\p{Script=Arabic}$/u;
var KEYCAP_BASE = /^[0-9#*]$/;

// ---- Offsets: UTF-8 bytes <-> UTF-16 units ---------------------------------

function buildOffsets(text) {
  var mb = [];
  var bytes = 0;
  var units = 0;
  var i = 0;
  var n = text.length;
  while (i < n) {
    stats.offsetSteps++;
    var c = text.charCodeAt(i);
    if (c < 0x80) { bytes++; units++; i++; continue; }
    var cp = c;
    var w = 1;
    if (c >= 0xD800 && c <= 0xDBFF && i + 1 < n) {
      var d = text.charCodeAt(i + 1);
      if (d >= 0xDC00 && d <= 0xDFFF) { cp = 0x10000 + ((c - 0xD800) << 10) + (d - 0xDC00); w = 2; }
    }
    var nb = cp < 0x800 ? 2 : cp < 0x10000 ? 3 : 4;
    mb.push(bytes, bytes + nb, units, units + w);
    bytes += nb;
    units += w;
    i += w;
  }
  return { mb: Uint32Array.from(mb), count: mb.length / 4, totalBytes: bytes, totalUnits: units };
}

function lastScalarStartingAtOrBefore(o, key, value) {
  var lo = 0;
  var hi = o.count;
  while (lo < hi) {
    stats.offsetSteps++;
    var mid = (lo + hi) >>> 1;
    if (o.mb[4 * mid + key] <= value) { lo = mid + 1; } else { hi = mid; }
  }
  return lo - 1;
}

function byteToUnit(o, b, ceil) {
  if (!(b > 0)) { return 0; }
  if (b >= o.totalBytes) { return o.totalUnits; }
  var k = lastScalarStartingAtOrBefore(o, 0, b);
  if (k < 0) { return b; }
  var bs = o.mb[4 * k];
  var be = o.mb[4 * k + 1];
  var us = o.mb[4 * k + 2];
  var ue = o.mb[4 * k + 3];
  if (b < be) {
    if (b === bs) { return us; }
    return ceil ? ue : us;
  }
  return ue + (b - be);
}

function unitToByte(o, u, ceil) {
  if (!(u > 0)) { return 0; }
  if (u >= o.totalUnits) { return o.totalBytes; }
  var k = lastScalarStartingAtOrBefore(o, 2, u);
  if (k < 0) { return u; }
  var bs = o.mb[4 * k];
  var be = o.mb[4 * k + 1];
  var us = o.mb[4 * k + 2];
  var ue = o.mb[4 * k + 3];
  if (u < ue) {
    if (u === us) { return bs; }
    return ceil ? be : bs;
  }
  return be + (u - ue);
}

// ---- Tokenizers (Marigold and Rust) ----------------------------------------

var MARIGOLD_FUNCTIONS = ['cardinality', 'combinations', 'filter', 'filter_map', 'fold', 'keep_first_n', 'len', 'map', 'max', 'min', 'ok', 'ok_or_panic', 'permutations', 'permutations_with_replacement', 'range', 'read_file', 'select_all', 'write_file'];
var MARIGOLD_KEYWORDS = ['Self', 'as', 'async', 'await', 'break', 'compression', 'const', 'continue', 'crate', 'csv', 'default', 'dyn', 'else', 'enum', 'false', 'fn', 'for', 'gz', 'if', 'impl', 'in', 'infer_compression', 'let', 'loop', 'match', 'mod', 'move', 'mut', 'none', 'pub', 'ref', 'return', 'self', 'static', 'struct', 'super', 'trait', 'true', 'type', 'unsafe', 'use', 'where', 'while'];
var MARIGOLD_TYPES = ['bool', 'char', 'f32', 'f64', 'i128', 'i16', 'i32', 'i64', 'i8', 'int', 'isize', 'str', 'u128', 'u16', 'u32', 'u64', 'u8', 'uint', 'usize'];
var RUST_KEYWORDS = ['Self', 'as', 'async', 'await', 'break', 'const', 'continue', 'crate', 'dyn', 'else', 'enum', 'extern', 'false', 'fn', 'for', 'if', 'impl', 'in', 'let', 'loop', 'match', 'mod', 'move', 'mut', 'pub', 'ref', 'return', 'self', 'static', 'struct', 'super', 'trait', 'true', 'type', 'union', 'unsafe', 'use', 'where', 'while'];
var RUST_PRIMITIVES = ['bool', 'char', 'f32', 'f64', 'i128', 'i16', 'i32', 'i64', 'i8', 'isize', 'str', 'u128', 'u16', 'u32', 'u64', 'u8', 'usize'];

function toSet(list) {
  var s = Object.create(null);
  for (var i = 0; i < list.length; i++) { s[list[i]] = true; }
  return s;
}

var M_KEYWORD = toSet(MARIGOLD_KEYWORDS);
var M_FUNCTION = toSet(MARIGOLD_FUNCTIONS);
var M_TYPE = toSet(MARIGOLD_TYPES);
var R_KEYWORD = toSet(RUST_KEYWORDS);
var R_TYPE = toSet(RUST_PRIMITIVES);

var COMPOUND = ['..=', '...', '<<=', '>>=', '->', '=>', '==', '!=', '<=', '>=', '&&', '||', '+=', '-=', '*=', '/=', '%=', '^=', '&=', '|=', '<<', '>>', '..'];
var OPERATOR_CHARS = '=+-*/%<>!&|^~?';
var PUNCT_CHARS = '()[]{},.;:#@$\\';

var ID_CHAR = /[\p{Alphabetic}\p{N}_]/u;
var ID_START = /[\p{ID_Start}_]/u;
var WHITESPACE = /[\p{White_Space}\uFEFF]/u;
var UPPER = /^\p{Lu}/u;

function codePointAt(t, i) {
  var c = t.charCodeAt(i);
  if (c >= 0xD800 && c <= 0xDBFF && i + 1 < t.length) {
    var d = t.charCodeAt(i + 1);
    if (d >= 0xDC00 && d <= 0xDFFF) { return 0x10000 + ((c - 0xD800) << 10) + (d - 0xDC00); }
  }
  return c;
}

function isWordCode(t, i) {
  if (i >= t.length) { return false; }
  var c = t.charCodeAt(i);
  if (c < 0x80) { return (c >= 48 && c <= 57) || (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || c === 95; }
  return ID_CHAR.test(String.fromCodePoint(codePointAt(t, i)));
}

function isStartCode(t, i) {
  if (i >= t.length) { return false; }
  var c = t.charCodeAt(i);
  if (c < 0x80) { return (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || c === 95; }
  return ID_START.test(String.fromCodePoint(codePointAt(t, i)));
}

function stepOf(t, i) {
  var c = t.charCodeAt(i);
  return c >= 0xD800 && c <= 0xDBFF && i + 1 < t.length && t.charCodeAt(i + 1) >= 0xDC00 && t.charCodeAt(i + 1) <= 0xDFFF ? 2 : 1;
}

function wordEnd(t, i) {
  var n = t.length;
  while (i < n && isWordCode(t, i)) { stats.tokenSteps++; i += stepOf(t, i); }
  return i;
}

function quotedEnd(t, i, quote) {
  var n = t.length;
  var j = i + 1;
  while (j < n) {
    stats.tokenSteps++;
    var c = t.charAt(j);
    if (c === '\\') { j += 2; continue; }
    if (c === quote) { return j + 1; }
    j++;
  }
  return n;
}

function rawStringEnd(t, i) {
  var n = t.length;
  if (t.charAt(i) !== 'r') { return -1; }
  var j = i + 1;
  var hashes = 0;
  while (j < n && t.charAt(j) === '#') { hashes++; j++; stats.tokenSteps++; }
  if (t.charAt(j) !== '"') { return -1; }
  var closing = '"' + '#'.repeat(hashes);
  var at = t.indexOf(closing, j + 1);
  stats.tokenSteps += (at < 0 ? n : at) - j;
  return at < 0 ? n : at + closing.length;
}

function charLiteralEnd(t, i) {
  var n = t.length;
  if (i + 1 >= n) { return -1; }
  var first = t.charAt(i + 1);
  if (first === '\\') {
    var limit = Math.min(n, i + 14);
    for (var j = i + 3; j < limit; j++) {
      stats.tokenSteps++;
      var c = t.charAt(j);
      if (c === '\n') { return -1; }
      if (c === '\'') { return j + 1; }
    }
    return -1;
  }
  if (first === '\'') { return -1; }
  var w = stepOf(t, i + 1);
  return t.charAt(i + 1 + w) === '\'' ? i + 2 + w : -1;
}

function prefixedLiteralEnd(t, i) {
  var c = t.charAt(i);
  if (c !== 'b' && c !== 'c') { return -1; }
  var next = t.charAt(i + 1);
  if (next === '"') { return quotedEnd(t, i + 1, '"'); }
  if (next === '\'') { return charLiteralEnd(t, i + 1); }
  if (next === 'r') { return rawStringEnd(t, i + 1); }
  return -1;
}

function newTokens() {
  return { s: [], e: [], c: [] };
}

function push(tokens, s, e, c) {
  tokens.s.push(s);
  tokens.e.push(e);
  tokens.c.push(c);
}

function skipSpace(t, i) {
  var n = t.length;
  while (i < n) {
    var c = t.charCodeAt(i);
    if (c === 32 || c === 9 || c === 10 || c === 13) { i++; continue; }
    if (c < 0x80) { break; }
    if (WHITESPACE.test(String.fromCodePoint(codePointAt(t, i)))) { i += stepOf(t, i); continue; }
    break;
  }
  return i;
}

function numberEndMarigold(t, i) {
  var n = t.length;
  var j = wordEnd(t, i);
  if (t.charAt(j) === '.' && j + 1 < n && t.charCodeAt(j + 1) >= 48 && t.charCodeAt(j + 1) <= 57) {
    j = wordEnd(t, j + 1);
  }
  return j;
}

function tokenizeMarigold(text) {
  var tokens = newTokens();
  var n = text.length;
  if (n > MAX_TOKENIZE_UNITS) { return tokens; }
  var depth = 0;
  var i = 0;
  while (i < n) {
    stats.tokenSteps++;
    var c = text.charAt(i);
    var code = text.charCodeAt(i);
    var end = -1;
    var cls = null;
    if (code === 32 || code === 9 || code === 10 || code === 13) { i++; continue; }
    if (code >= 0x80 && WHITESPACE.test(String.fromCodePoint(codePointAt(text, i)))) { i += stepOf(text, i); continue; }
    if (c === '/' && text.charAt(i + 1) === '/') {
      var nl = text.indexOf('\n', i);
      end = nl < 0 ? n : nl;
      cls = 'comment';
    } else if (c === '/' && text.charAt(i + 1) === '*') {
      var close = text.indexOf('*/', i + 2);
      end = close < 0 ? n : close + 2;
      cls = 'comment';
    } else if ((end = rawStringEnd(text, i)) >= 0 || (end = prefixedLiteralEnd(text, i)) >= 0) {
      cls = 'string';
    } else if (c === '"') {
      end = quotedEnd(text, i, '"');
      cls = 'string';
    } else if (c === '\'') {
      end = charLiteralEnd(text, i);
      if (end >= 0) { cls = 'string'; } else { end = i + 1; cls = 'punctuation'; }
    } else if (code >= 48 && code <= 57) {
      end = numberEndMarigold(text, i);
      cls = 'number';
    } else if (isWordCode(text, i)) {
      end = wordEnd(text, i);
      while (depth === 0 && text.charAt(end) === '-' && end + 1 < n && isWordCode(text, end + 1)) {
        end = wordEnd(text, end + 1);
      }
      var word = text.slice(i, end);
      if (M_KEYWORD[word]) { cls = 'keyword'; }
      else if (M_FUNCTION[word]) { cls = 'function'; }
      else if (M_TYPE[word] || word.indexOf('string_') === 0 || UPPER.test(word)) { cls = 'type'; }
      else { cls = 'variable'; }
    } else {
      end = -1;
      for (var k = 0; k < COMPOUND.length; k++) {
        if (text.startsWith(COMPOUND[k], i)) { end = i + COMPOUND[k].length; cls = 'operator'; break; }
      }
      if (end < 0) {
        if (OPERATOR_CHARS.indexOf(c) >= 0) { end = i + 1; cls = 'operator'; }
        else if (PUNCT_CHARS.indexOf(c) >= 0) {
          end = i + 1;
          cls = 'punctuation';
          if (c === '{') { depth++; } else if (c === '}' && depth > 0) { depth--; }
        } else { i += stepOf(text, i); continue; }
      }
    }
    push(tokens, i, end, cls);
    i = end;
  }
  return tokens;
}

function numberEndRust(t, i) {
  var n = t.length;
  var j = i;
  var c1 = t.charAt(i + 1);
  if (t.charAt(i) === '0' && (c1 === 'x' || c1 === 'o' || c1 === 'b')) {
    j = i + 2;
    while (j < n && /[0-9a-fA-F_]/.test(t.charAt(j))) { stats.tokenSteps++; j++; }
    return wordEnd(t, j);
  }
  while (j < n && /[0-9_]/.test(t.charAt(j))) { stats.tokenSteps++; j++; }
  if (t.charAt(j) === '.' && /[0-9]/.test(t.charAt(j + 1))) {
    j++;
    while (j < n && /[0-9_]/.test(t.charAt(j))) { stats.tokenSteps++; j++; }
  }
  var e = t.charAt(j);
  if (e === 'e' || e === 'E') {
    var k = j + 1;
    if (t.charAt(k) === '+' || t.charAt(k) === '-') { k++; }
    if (/[0-9]/.test(t.charAt(k))) {
      j = k;
      while (j < n && /[0-9_]/.test(t.charAt(j))) { stats.tokenSteps++; j++; }
    }
  }
  return wordEnd(t, j);
}

function blockCommentEnd(t, i) {
  var n = t.length;
  var depth = 1;
  var j = i + 2;
  while (j < n) {
    stats.tokenSteps++;
    if (t.charAt(j) === '/' && t.charAt(j + 1) === '*') { depth++; j += 2; }
    else if (t.charAt(j) === '*' && t.charAt(j + 1) === '/') { depth--; j += 2; if (depth === 0) { return j; } }
    else { j++; }
  }
  return n;
}

function attributeEnd(t, i) {
  var n = t.length;
  var j = i + 1;
  if (t.charAt(j) === '!') { j++; }
  if (t.charAt(j) !== '[') { return -1; }
  var depth = 0;
  while (j < n) {
    stats.tokenSteps++;
    var c = t.charAt(j);
    if (c === '"') { j = quotedEnd(t, j, '"'); continue; }
    if (c === '[') { depth++; }
    else if (c === ']') { depth--; if (depth === 0) { return j + 1; } }
    j++;
  }
  return n;
}

function tokenizeRust(text) {
  var tokens = newTokens();
  var n = text.length;
  if (n > MAX_TOKENIZE_UNITS) { return tokens; }
  var i = 0;
  var afterFn = false;
  while (i < n) {
    stats.tokenSteps++;
    var c = text.charAt(i);
    var code = text.charCodeAt(i);
    var end = -1;
    var cls = null;
    if (code === 32 || code === 9 || code === 10 || code === 13) { i++; continue; }
    if (code >= 0x80 && WHITESPACE.test(String.fromCodePoint(codePointAt(text, i)))) { i += stepOf(text, i); continue; }
    var wasFn = afterFn;
    afterFn = false;
    if (c === '/' && text.charAt(i + 1) === '/') {
      var nl = text.indexOf('\n', i);
      end = nl < 0 ? n : nl;
      stats.tokenSteps += end - i;
      cls = 'comment';
    } else if (c === '/' && text.charAt(i + 1) === '*') {
      end = blockCommentEnd(text, i);
      cls = 'comment';
    } else if (c === '"') {
      end = quotedEnd(text, i, '"');
      cls = 'string';
    } else if (c === '#' && (text.charAt(i + 1) === '[' || (text.charAt(i + 1) === '!' && text.charAt(i + 2) === '['))) {
      end = attributeEnd(text, i);
      cls = 'attribute';
    } else if (c === 'r' && text.charAt(i + 1) === '#' && isStartCode(text, i + 2)) {
      end = wordEnd(text, i + 2);
      cls = 'variable';
    } else if ((c === 'r' || c === 'b' || c === 'c') && ((end = rawStringEnd(text, i)) >= 0 || (end = prefixedLiteralEnd(text, i)) >= 0)) {
      cls = 'string';
    } else if (c === '\'') {
      end = charLiteralEnd(text, i);
      if (end >= 0) { cls = 'string'; }
      else if (isStartCode(text, i + 1)) { end = wordEnd(text, i + 1); cls = 'lifetime'; }
      else { end = i + 1; cls = 'punctuation'; }
    } else if (code >= 48 && code <= 57) {
      end = numberEndRust(text, i);
      cls = 'number';
    } else if (isStartCode(text, i)) {
      end = wordEnd(text, i);
      var word = text.slice(i, end);
      var next = text.charAt(end);
      if (R_KEYWORD[word]) { cls = 'keyword'; afterFn = word === 'fn'; }
      else if (next === '!' && text.charAt(end + 1) !== '=') { cls = 'macro'; }
      else if (wasFn || next === '(') { cls = 'function'; }
      else if (R_TYPE[word] || UPPER.test(word)) { cls = 'type'; }
      else { cls = 'variable'; }
    } else if (c === ':' && text.charAt(i + 1) === ':') {
      end = i + 2;
      cls = 'punctuation';
    } else {
      end = -1;
      for (var k = 0; k < COMPOUND.length; k++) {
        if (text.startsWith(COMPOUND[k], i)) { end = i + COMPOUND[k].length; cls = 'operator'; break; }
      }
      if (end < 0) {
        if (OPERATOR_CHARS.indexOf(c) >= 0) { end = i + 1; cls = 'operator'; }
        else if (PUNCT_CHARS.indexOf(c) >= 0) { end = i + 1; cls = 'punctuation'; }
        else { i += stepOf(text, i); continue; }
      }
    }
    push(tokens, i, end, cls);
    i = end;
  }
  return tokens;
}

// ---- Document checks -------------------------------------------------------

function isObject(v) {
  return v !== null && typeof v === 'object' && !Array.isArray(v);
}

function isUint(v) {
  return typeof v === 'number' && isFinite(v) && v >= 0 && Math.floor(v) === v;
}

function isTextOrAbsent(v) {
  return v === undefined || v === null || typeof v === 'string';
}

function validateDocument(doc) {
  if (!isObject(doc)) { return { ok: false, error: 'the embedded document is not a JSON object' }; }
  if (doc.version !== 1) { return { ok: false, error: 'unsupported document version ' + String(doc.version) + ' (this viewer reads version 1)' }; }
  if (typeof doc.source !== 'string' || typeof doc.rust !== 'string') { return { ok: false, error: 'the document has no source or rust text' }; }
  if (!Array.isArray(doc.segments)) { return { ok: false, error: 'the document has no segment list' }; }
  for (var i = 0; i < doc.segments.length; i++) {
    var s = doc.segments[i];
    if (!isObject(s) || !isObject(s.source) || !isObject(s.generated) || typeof s.kind !== 'string' ||
        !isUint(s.source.start) || !isUint(s.source.end) || !isUint(s.generated.start) || !isUint(s.generated.end) ||
        !isTextOrAbsent(s.ident) || !isTextOrAbsent(s.name)) {
      return { ok: false, error: 'segment ' + i + ' is malformed' };
    }
  }
  if (doc.asm !== undefined && doc.asm !== null) {
    if (!Array.isArray(doc.asm)) { return { ok: false, error: 'asm list is malformed' }; }
    for (var a = 0; a < doc.asm.length; a++) {
      var line = doc.asm[a];
      var g = isObject(line) ? line.generated : null;
      if (!isObject(line) || typeof line.text !== 'string' ||
          (g !== undefined && g !== null && (!isObject(g) || !isUint(g.start) || !isUint(g.end)))) {
        return { ok: false, error: 'asm line ' + a + ' is malformed' };
      }
    }
  }
  return { ok: true };
}

// ---- Segment index ---------------------------------------------------------

function sortedIndexes(count, less) {
  var ix = new Array(count);
  for (var i = 0; i < count; i++) { ix[i] = i; }
  ix.sort(function (a, b) {
    stats.indexSteps++;
    return less(a, b);
  });
  return ix;
}

function buildIndex(doc) {
  var segs = doc.segments;
  var n = segs.length;
  var srcOff = buildOffsets(doc.source);
  var genOff = buildOffsets(doc.rust);
  var sS = new Int32Array(n);
  var sE = new Int32Array(n);
  var gS = new Int32Array(n);
  var gE = new Int32Array(n);
  var parent = new Int32Array(n);
  var anomalies = [];
  var i;
  for (i = 0; i < n; i++) {
    stats.indexSteps++;
    var s = segs[i];
    sS[i] = byteToUnit(srcOff, s.source.start, false);
    sE[i] = byteToUnit(srcOff, s.source.end, true);
    gS[i] = byteToUnit(genOff, s.generated.start, false);
    gE[i] = byteToUnit(genOff, s.generated.end, true);
    var p = s.parent;
    parent[i] = (p === null || p === undefined) ? -1 : (isUint(p) && p < i ? p : -2);
    if (parent[i] === -2) { anomalies.push('segment ' + i + ' has a parent that does not precede it'); parent[i] = -1; }
    if (sE[i] <= sS[i] || gE[i] <= gS[i]) { anomalies.push('segment ' + i + ' has an empty range'); }
    if (s.source.start > srcOff.totalBytes || s.source.end > srcOff.totalBytes || s.generated.start > genOff.totalBytes || s.generated.end > genOff.totalBytes) {
      anomalies.push('segment ' + i + ' has an offset outside its text');
    }
  }
  var end = new Int32Array(n);
  for (i = 0; i < n; i++) { end[i] = i + 1; }
  for (i = n - 1; i >= 0; i--) {
    stats.indexSteps++;
    if (parent[i] >= 0 && end[i] > end[parent[i]]) { end[parent[i]] = end[i]; }
  }
  for (i = 0; i < n; i++) {
    stats.indexSteps++;
    if (i > 0 && gS[i] < gS[i - 1]) { anomalies.push('generated starts are not ascending at segment ' + i); }
    if (parent[i] >= 0 && (gS[i] < gS[parent[i]] || gE[i] > gE[parent[i]] || sS[i] < sS[parent[i]] || sE[i] > sE[parent[i]])) {
      anomalies.push('segment ' + i + ' is not inside its parent');
    }
  }
  var order = sortedIndexes(n, function (a, b) { return sS[a] - sS[b] || sE[b] - sE[a] || a - b; });
  var cellStart = [];
  var cellEnd = [];
  var cellHits = [];
  var stack = [];
  var pos = 0;

  function innermost(members) {
    var inner = [];
    var skip = Object.create(null);
    for (var m = 0; m < members.length; m++) {
      stats.indexSteps++;
      if (parent[members[m]] >= 0) { skip[parent[members[m]]] = true; }
    }
    for (var q = 0; q < members.length; q++) {
      stats.indexSteps++;
      if (!skip[members[q]]) { inner.push(members[q]); }
    }
    inner.sort(function (a, b) { return a - b; });
    return inner;
  }

  function emit(a, b) {
    if (a < b && stack.length > 0) {
      cellStart.push(a);
      cellEnd.push(b);
      cellHits.push(innermost(stack));
    }
  }

  function popUntil(limit) {
    while (stack.length > 0 && sE[stack[stack.length - 1]] <= limit) {
      var top = stack[stack.length - 1];
      emit(pos, sE[top]);
      pos = Math.max(pos, sE[top]);
      stack.pop();
    }
  }

  for (var oi = 0; oi < order.length; oi++) {
    stats.indexSteps++;
    var x = order[oi];
    if (sE[x] <= sS[x]) { continue; }
    popUntil(sS[x]);
    if (stack.length > 0) { emit(pos, sS[x]); } 
    pos = sS[x];
    if (stack.length > 0 && sE[x] > sE[stack[stack.length - 1]]) {
      anomalies.push('segment ' + x + ' partly overlaps another source range');
      continue;
    }
    stack.push(x);
  }
  popUntil(Infinity);
  var sound = anomalies.length === 0;

  var twinGroups = Object.create(null);
  for (i = 0; i < n; i++) {
    stats.indexSteps++;
    var key = segs[i].expr_index + ':' + sS[i] + ':' + sE[i];
    (twinGroups[key] = twinGroups[key] || []).push(i);
  }
  var twinGroupOf = new Array(n);
  for (var k in twinGroups) {
    var group = twinGroups[k];
    for (var a = 0; a < group.length; a++) { twinGroupOf[group[a]] = group.length > 1 ? group : null; }
  }
  var srcOrder = order.filter(function (x2) { return sE[x2] > sS[x2]; });

  return {
    n: n, segs: segs, srcOff: srcOff, genOff: genOff,
    sS: sS, sE: sE, gS: gS, gE: gE, parent: parent,
    cellStart: cellStart, cellEnd: cellEnd, cellHits: cellHits,
    twinGroupOf: twinGroupOf, end: end, srcOrder: srcOrder, anomalies: anomalies, sound: sound
  };
}

// ---- Lookups and focus -----------------------------------------------------

function upperBound(arr, value) {
  var lo = 0;
  var hi = arr.length;
  while (lo < hi) {
    stats.lookupSteps++;
    var mid = (lo + hi) >>> 1;
    if (arr[mid] <= value) { lo = mid + 1; } else { hi = mid; }
  }
  return lo;
}

function innermostAmong(ix, set) {
  var marked = Object.create(null);
  var out = [];
  var list = Object.keys(set).map(Number);
  var i;
  for (i = 0; i < list.length; i++) {
    var p = ix.parent[list[i]];
    while (p >= 0 && !marked[p]) {
      stats.lookupSteps++;
      marked[p] = true;
      p = ix.parent[p];
    }
  }
  for (i = 0; i < list.length; i++) {
    stats.lookupSteps++;
    if (!marked[list[i]]) { out.push(list[i]); }
  }
  out.sort(function (a, b) { return a - b; });
  return out;
}

function hitsInSourceRange(ix, a, b) {
  if (!(b > a)) { b = a + 1; }
  var first = upperBound(ix.cellStart, a) - 1;
  if (first < 0 || ix.cellEnd[first] <= a) { first++; }
  var set = Object.create(null);
  for (var c = first; c < ix.cellStart.length && ix.cellStart[c] < b; c++) {
    stats.lookupSteps++;
    var hits = ix.cellHits[c];
    for (var h = 0; h < hits.length; h++) { set[hits[h]] = true; }
  }
  return innermostAmong(ix, set);
}

function genContaining(ix, offset) {
  var after = upperBound(ix.gS, offset);
  var cand = after - 1;
  while (cand >= 0) {
    stats.lookupSteps++;
    if (offset < ix.gE[cand]) { return cand; }
    cand = ix.parent[cand];
  }
  return -1;
}

function hitsInGenRange(ix, a, b) {
  if (!(b > a)) { b = a + 1; }
  var set = Object.create(null);
  var at = genContaining(ix, a);
  var p = at;
  while (p >= 0) { stats.lookupSteps++; set[p] = true; p = ix.parent[p]; }
  var lo = upperBound(ix.gS, a - 1);
  for (var i = lo; i < ix.n && ix.gS[i] < b; i++) {
    stats.lookupSteps++;
    if (ix.gE[i] > a) { set[i] = true; }
  }
  return innermostAmong(ix, set);
}

function ancestorsOf(ix, list) {
  var seen = Object.create(null);
  var out = [];
  for (var i = 0; i < list.length; i++) {
    var p = ix.parent[list[i]];
    while (p >= 0 && !seen[p]) { seen[p] = true; out.push(p); p = ix.parent[p]; }
  }
  var own = Object.create(null);
  for (var j = 0; j < list.length; j++) { own[list[j]] = true; }
  out = out.filter(function (x) { return !own[x]; });
  out.sort(function (a, b) { return a - b; });
  return out;
}

function twinsOf(ix, x) {
  var group = ix.twinGroupOf[x];
  var out = [];
  if (!group) { return out; }
  for (var b = 0; b < group.length; b++) {
    stats.lookupSteps++;
    var y = group[b];
    if (y !== x && !(y > x && y < ix.end[x]) && !(x > y && x < ix.end[y])) { out.push(y); }
  }
  return out;
}

function makeFocus(ix, origin, primary) {
  var own = Object.create(null);
  var i;
  for (i = 0; i < primary.length; i++) { own[primary[i]] = true; }
  var twinSet = Object.create(null);
  for (i = 0; i < primary.length; i++) {
    var t = twinsOf(ix, primary[i]);
    for (var j = 0; j < t.length; j++) { if (!own[t[j]]) { twinSet[t[j]] = true; } }
  }
  var twins = Object.keys(twinSet).map(Number).sort(function (a, b) { return a - b; });
  return { origin: origin, primary: primary, twins: twins, ancestors: ancestorsOf(ix, primary.concat(twins)) };
}

function focusFromSource(ix, a, b) {
  return makeFocus(ix, 'source', ix.sound ? hitsInSourceRange(ix, a, b) : []);
}

function focusFromGen(ix, a, b) {
  return makeFocus(ix, 'rust', ix.sound ? hitsInGenRange(ix, a, b) : []);
}

function focusFromSegment(ix, i) {
  return makeFocus(ix, 'segment', ix.sound && i >= 0 && i < ix.n ? [i] : []);
}

function focusRanges(ix, focus, side) {
  var lo = side === 'source' ? ix.sS : ix.gS;
  var hi = side === 'source' ? ix.sE : ix.gE;
  function ranges(list) {
    var seen = Object.create(null);
    var out = [];
    for (var i = 0; i < list.length; i++) {
      var key = lo[list[i]] + ':' + hi[list[i]];
      if (!seen[key]) { seen[key] = true; out.push([lo[list[i]], hi[list[i]]]); }
    }
    return out;
  }
  return { primary: ranges(focus.primary), twin: ranges(focus.twins), context: ranges(focus.ancestors) };
}

// ---- Atoms: spans of a pane, with marks for invisible characters -----------

function mergeSorted(a, b) {
  var out = new Int32Array(a.length + b.length);
  var i = 0;
  var j = 0;
  var k = 0;
  while (i < a.length || j < b.length) {
    stats.atomSteps++;
    out[k++] = j >= b.length || (i < a.length && a[i] <= b[j]) ? a[i++] : b[j++];
  }
  return out;
}

function codePointBefore(t, i) {
  if (i <= 0) { return ''; }
  var c = t.charCodeAt(i - 1);
  if (c >= 0xDC00 && c <= 0xDFFF && i >= 2) {
    var h = t.charCodeAt(i - 2);
    if (h >= 0xD800 && h <= 0xDBFF) { return t.slice(i - 2, i); }
  }
  return t.charAt(i - 1);
}

function codePointAfter(t, i) {
  return i < t.length ? String.fromCodePoint(codePointAt(t, i)) : '';
}

function endsPictograph(t, i) {
  var before = codePointBefore(t, i);
  if (before === '\uFE0F' || before === '\uFE0E') { before = codePointBefore(t, i - 1); }
  return before !== '' && PICTOGRAPH.test(before);
}

function belongsToText(t, at, ch) {
  var code = ch.charCodeAt(0);
  if (code === 0x200D) { return endsPictograph(t, at) && PICTOGRAPH.test(codePointAfter(t, at + 1)); }
  if (code === 0xFE0F && KEYCAP_BASE.test(codePointBefore(t, at)) && t.charCodeAt(at + 1) === 0x20E3) { return true; }
  if (code === 0xFE0F || code === 0xFE0E) { return PICTOGRAPH.test(codePointBefore(t, at)); }
  if (code === 0x200C) { return ARABIC.test(codePointBefore(t, at)) && ARABIC.test(codePointAfter(t, at + 1)); }
  return false;
}

function specialRuns(text) {
  var runs = [];
  var m;
  SPECIAL.lastIndex = 0;
  while ((m = SPECIAL.exec(text)) !== null) {
    stats.atomSteps++;
    if (m[0].length === 1 && belongsToText(text, m.index, m[0])) { continue; }
    var last = runs.length - 3;
    if (last >= 0 && runs[last + 1] === m.index && runs[last + 2] === m[0]) {
      runs[last + 1] = m.index + m[0].length;
    } else {
      runs.push(m.index, m.index + m[0].length, m[0]);
    }
  }
  return runs;
}

function makeAtoms(text, tokens, cuts) {
  var n = text.length;
  var found = specialRuns(text);
  var runStart = [];
  var runEnd = [];
  var specials = [];
  for (var q = 0; q < found.length; q += 3) {
    runStart.push(found[q]);
    runEnd.push(found[q + 1]);
    specials.push(found[q], found[q + 1]);
  }
  var lines = [];
  var nl = text.indexOf('\n');
  while (nl >= 0) {
    stats.atomSteps++;
    lines.push(nl, nl + 1);
    nl = text.indexOf('\n', nl + 1);
  }
  var tokenBounds = new Int32Array(tokens.s.length * 2);
  for (var t = 0; t < tokens.s.length; t++) { tokenBounds[2 * t] = tokens.s[t]; tokenBounds[2 * t + 1] = tokens.e[t]; }
  var extra = Int32Array.from(cuts.concat(specials, lines)).sort();
  var bounds = mergeSorted(tokenBounds, extra);
  var starts = [];
  var ends = [];
  var classes = [];
  var ctl = [];
  var prev = 0;
  var tk = 0;
  var run = 0;
  var chips = 0;
  var capped = false;
  function push2(a, z) {
    if (z <= a || text.charCodeAt(a) === 10) { return; }
    while (tk < tokens.s.length && tokens.e[tk] <= a) { tk++; }
    while (run < runEnd.length && runEnd[run] <= a) { run++; }
    var special = run < runStart.length && runStart[run] <= a;
    var isCtl = special && chips < MAX_CHIPS;
    if (special && !isCtl) { capped = true; }
    if (isCtl) { chips++; }
    starts.push(a);
    ends.push(z);
    ctl.push(isCtl ? 1 : 0);
    classes.push(!special && tk < tokens.s.length && tokens.s[tk] <= a && a < tokens.e[tk] ? tokens.c[tk] : '');
  }
  for (var b = 0; b <= bounds.length; b++) {
    var at = b < bounds.length ? bounds[b] : n;
    if (at > n) { at = n; }
    if (at > prev) { push2(prev, at); prev = at; }
  }
  return { s: Int32Array.from(starts), e: Int32Array.from(ends), c: classes, ctl: Uint8Array.from(ctl), count: starts.length, chipsCapped: capped };
}

function hex4(code) {
  var hex = code.toString(16).toUpperCase();
  while (hex.length < 4) { hex = '0' + hex; }
  return hex;
}

function chipLabel(chunk) {
  var code = codePointAt(chunk, 0);
  var count = 0;
  for (var i = 0; i < chunk.length; i += stepOf(chunk, i)) { count++; }
  var name = NAMES[code] || hex4(code);
  return '\u2039' + name + (count > 1 ? '\u00d7' + count : '') + '\u203A';
}

function shownText(chunk) {
  return chunk.replace(SPECIAL, '\uFFFD');
}

// ---- Links in the address (#seg=, #src=, #gen=) ----------------------------

function parseHash(hash) {
  var out = { seg: null, src: null, gen: null, errors: [] };
  var body = String(hash || '');
  if (body.charAt(0) === '#') { body = body.slice(1); }
  if (body === '') { return out; }
  var parts = body.split('&');
  for (var i = 0; i < parts.length; i++) {
    var eq = parts[i].indexOf('=');
    if (eq < 0) { continue; }
    var key = parts[i].slice(0, eq);
    var val = parts[i].slice(eq + 1);
    var m;
    if (key === 'seg') {
      if (/^[0-9]{1,9}$/.test(val)) { out.seg = Number(val); } else { out.errors.push('bad seg value'); }
    } else if (key === 'src' || key === 'gen') {
      m = /^([0-9]{1,12})-([0-9]{1,12})$/.exec(val);
      if (m && Number(m[1]) <= Number(m[2])) { out[key] = [Number(m[1]), Number(m[2])]; } else { out.errors.push('bad ' + key + ' range'); }
    }
  }
  return out;
}

function formatHash(link) {
  if (link.seg !== null && link.seg !== undefined) { return '#seg=' + link.seg; }
  if (link.src) { return '#src=' + link.src[0] + '-' + link.src[1]; }
  if (link.gen) { return '#gen=' + link.gen[0] + '-' + link.gen[1]; }
  return '';
}

// ---- Descriptions ----------------------------------------------------------

function snippet(text) {
  var one = text.replace(/\s+/g, ' ').replace(SPECIAL, '\uFFFD').trim();
  return one.length > 40 ? one.slice(0, 39) + '\u2026' : one;
}

function segmentLabel(ix, doc, i) {
  var s = doc.segments[i];
  if (s.ident) { return s.ident; }
  if (s.name) { return s.name; }
  return snippet(doc.source.slice(ix.sS[i], ix.sE[i]).slice(0, 200));
}

function rangeText(r) {
  return r.start_line + ':' + r.start_column + '-' + r.end_line + ':' + r.end_column;
}

function segmentName(ix, doc, i) {
  var s = doc.segments[i];
  var head = s.kind + ' ' + segmentLabel(ix, doc, i);
  var src = s.source.start_line !== undefined ? 'Marigold ' + rangeText(s.source) : 'Marigold bytes ' + s.source.start + '-' + s.source.end;
  var gen = s.generated.start_line !== undefined ? 'Rust ' + rangeText(s.generated) : 'Rust bytes ' + s.generated.start + '-' + s.generated.end;
  return head + ', ' + src + ', ' + gen;
}

function describeFocus(ix, doc, focus) {
  var ids = focus.primary;
  if (ids.length === 0) {
    return focus.origin === 'rust' ? 'Generated code with no Marigold source (glue).' : 'No generated code for this part of the Marigold source.';
  }
  var names = [];
  for (var i = 0; i < ids.length && i < 4; i++) { names.push(segmentName(ix, doc, ids[i])); }
  var chain = [];
  var p = ix.parent[ids[0]];
  while (p >= 0) { chain.unshift(doc.segments[p].kind); p = ix.parent[p]; }
  var more = ids.length > 4 ? ' (+' + (ids.length - 4) + ' more)' : '';
  var path = chain.length ? ' In ' + chain.join(' > ') + '.' : '';
  var twin = focus.twins.length ? ' Also generated: ' + focus.twins.length + ' more region' + (focus.twins.length === 1 ? '' : 's') + '.' : '';
  return names.join('; ') + more + '.' + path + twin;
}

// ---- The app ---------------------------------------------------------------

function createApp(doc, env) {
  var d = env.document;
  var ix = buildIndex(doc);
  var el = function (tag, cls, text) {
    var e = d.createElement(tag);
    if (cls) { e.className = cls; }
    if (text !== undefined) { e.textContent = text; }
    return e;
  };
  var byId = function (id) { return d.getElementById(id); };
  var state = { pinned: null, hover: null, selection: null, link: null, lastHoverKey: '' };
  var applied = [];
  var panes = {};

  function buildPane(name, text, tokens, cuts, host) {
    var atoms = makeAtoms(text, tokens, cuts);
    var big = atoms.count > MAX_ATOMS || text.length > MAX_TOKENIZE_UNITS;
    if (atoms.count > MAX_ATOMS) { atoms = makeAtoms(text, newTokens(), cuts); }
    var pre = el('div', 'mv-code');
    var lines = [];
    var lineStart = 0;
    var row = null;
    var atomEls = new Array(atoms.count);
    var a = 0;
    var n = text.length;
    var rowNo = 0;
    var frag = d.createDocumentFragment();
    function open(start) {
      rowNo++;
      row = el('div', 'mv-l');
      row.setAttribute('data-n', String(rowNo));
      row.setAttribute('data-s', String(start));
      frag.appendChild(row);
      lines.push(row);
      lineStart = start;
    }
    open(0);
    for (var pos = 0; pos <= n; pos++) {
      if (pos === n || text.charCodeAt(pos) === 10) {
        row.setAttribute('data-e', String(pos));
        if (pos < n) { open(pos + 1); }
      }
    }
    var lineStarts = lines.map(function (r) { return Number(r.getAttribute('data-s')); });
    var li = 0;
    for (a = 0; a < atoms.count; a++) {
      stats.atomSteps++;
      while (li + 1 < lines.length && lineStarts[li + 1] <= atoms.s[a]) { li++; }
      var span = el('span');
      var chunk = text.slice(atoms.s[a], atoms.e[a]);
      if (atoms.ctl[a]) {
        var code = codePointAt(chunk, 0);
        span.className = 'mv-ctl';
        span.textContent = chipLabel(chunk);
        span.setAttribute('data-ctl', '1');
        span.setAttribute('data-len', String(chunk.length));
        span.setAttribute('title', 'U+' + hex4(code));
      } else {
        if (atoms.c[a]) { span.className = 't-' + atoms.c[a]; }
        span.textContent = atoms.chipsCapped ? shownText(chunk) : chunk;
      }
      span.setAttribute('data-a', String(a));
      lines[li].appendChild(span);
      atomEls[a] = span;
    }
    pre.appendChild(frag);
    host.appendChild(pre);
    var pane = { name: name, text: text, atoms: atoms, atomEls: atomEls, lines: lines, root: pre, host: host, plain: big };
    panes[name] = pane;
    return pane;
  }

  function cutsFor(side) {
    var lo = side === 'source' ? ix.sS : ix.gS;
    var hi = side === 'source' ? ix.sE : ix.gE;
    var cuts = [];
    for (var i = 0; i < ix.n; i++) { cuts.push(lo[i], hi[i]); }
    return cuts;
  }

  function firstAtomEndingAfter(pane, a) {
    var lo = 0;
    var hi = pane.atoms.count;
    while (lo < hi) {
      stats.paintSteps++;
      var mid = (lo + hi) >>> 1;
      if (pane.atoms.e[mid] <= a) { lo = mid + 1; } else { hi = mid; }
    }
    return lo;
  }

  function paint(pane, ranges, cls) {
    for (var r = 0; r < ranges.length; r++) {
      var i = firstAtomEndingAfter(pane, ranges[r][0]);
      for (; i < pane.atoms.count && pane.atoms.s[i] < ranges[r][1]; i++) {
        stats.paintSteps++;
        pane.atomEls[i].classList.add(cls);
        applied.push(pane.atomEls[i], cls);
      }
    }
  }

  function paintLines(pane, ranges, cls) {
    for (var r = 0; r < ranges.length; r++) {
      var i = firstAtomEndingAfter(pane, ranges[r][0]);
      if (i >= pane.atoms.count) { continue; }
      var lineOf = function (atom) { return Number(pane.atomEls[atom].parentNode.getAttribute('data-n')) - 1; };
      var first = lineOf(i);
      var j = i;
      while (j + 1 < pane.atoms.count && pane.atoms.s[j + 1] < ranges[r][1]) { stats.paintSteps++; j++; }
      for (var l = first; l <= lineOf(j); l++) {
        pane.lines[l].classList.add(cls);
        applied.push(pane.lines[l], cls);
      }
    }
  }

  function clearPaint() {
    for (var i = 0; i < applied.length; i += 2) { applied[i].classList.remove(applied[i + 1]); }
    applied = [];
  }

  function effective() {
    return state.hover || state.selection || state.pinned || state.link;
  }

  function render() {
    clearPaint();
    var f = effective();
    var outlineSel = state.pinned && state.pinned.primary.length === 1 ? state.pinned.primary[0] : -1;
    if (outline) { outline.mark(outlineSel); }
    var readout = byId('mv-readout');
    if (!f) { readout.textContent = HINT; return; }
    var src = focusRanges(ix, f, 'source');
    var gen = focusRanges(ix, f, 'rust');
    paint(panes.source, src.twin, 'mv-twin');
    paint(panes.source, src.primary, 'mv-pri');
    paintLines(panes.source, src.context, 'mv-ctx');
    paint(panes.rust, gen.twin, 'mv-twin');
    paint(panes.rust, gen.primary, 'mv-pri');
    paintLines(panes.rust, gen.context, 'mv-ctx');
    if (f.userRange && f.userRange.b > f.userRange.a) { paint(panes[f.userRange.pane], [[f.userRange.a, f.userRange.b]], 'mv-link'); }
    if (panes.asm) { paintAsm(gen.primary.concat(gen.twin)); }
    var said = state.hover || state.selection ? describe(f) : '';
    readout.textContent = said && said !== byId('mv-status').textContent ? said : state.pinned ? HINT_PINNED : HINT;
  }

  function describe(focus) {
    return ix.sound ? describeFocus(ix, doc, focus) : '';
  }

  var asmLines = [];
  function paintAsm(genRanges) {
    for (var i = 0; i < asmLines.length; i++) {
      stats.asmSteps++;
      var g = asmLines[i].gen;
      if (!g) { continue; }
      for (var r = 0; r < genRanges.length; r++) {
        if (g[0] < genRanges[r][1] && g[1] > genRanges[r][0]) {
          asmLines[i].el.classList.add('mv-pri');
          applied.push(asmLines[i].el, 'mv-pri');
          break;
        }
      }
    }
  }

  function announce(focus) {
    if (ix.sound) { byId('mv-status').textContent = describeFocus(ix, doc, focus); }
  }

  function setHash(hash) {
    try {
      if (env.history && env.history.replaceState) {
        env.history.replaceState(null, '', env.location.href.split('#')[0] + hash);
        return true;
      }
    } catch (e) { void e; }
    return false;
  }

  var SCROLL_SETTLE_FRAMES = 4;

  function scrollTo(pane, ranges) {
    if (!ranges.length) { return; }
    var i = firstAtomEndingAfter(pane, ranges[0][0]);
    if (i >= pane.atoms.count) { return; }
    var host = pane.host;
    var token = (pane.scrollToken || 0) + 1;
    pane.scrollToken = token;
    function aim() {
      var box = host.getBoundingClientRect();
      var at = pane.atomEls[i].getBoundingClientRect();
      var top = host.scrollTop + (at.top - box.top) - (host.clientHeight - at.height) / 2;
      var left = host.scrollLeft + (at.left - box.left) - (host.clientWidth - at.width) / 2;
      top = Math.max(0, Math.min(top, host.scrollHeight - host.clientHeight));
      left = Math.max(0, Math.min(left, host.scrollWidth - host.clientWidth));
      if (Math.abs(top - host.scrollTop) < 1 && Math.abs(left - host.scrollLeft) < 1) { return false; }
      if (host.scrollTo) { host.scrollTo({ top: top, left: left, behavior: 'auto' }); }
      else { host.scrollTop = top; host.scrollLeft = left; }
      return true;
    }
    aim();
    var frames = 0;
    function again() {
      if (pane.scrollToken !== token || frames++ >= SCROLL_SETTLE_FRAMES) { return; }
      aim();
      env.requestAnimationFrame(again);
    }
    if (env.requestAnimationFrame) { env.requestAnimationFrame(again); }
  }

  function revealInPage(pane, ranges) {
    if (!ranges.length) { return; }
    var root = env.document.scrollingElement || env.document.documentElement;
    if (!root || !(root.scrollHeight > root.clientHeight + 1)) { return; }
    var i = firstAtomEndingAfter(pane, ranges[0][0]);
    var el = i < pane.atoms.count ? pane.atomEls[i] : null;
    if (el && el.scrollIntoView) { el.scrollIntoView({ block: 'center', inline: 'nearest', behavior: 'auto' }); }
  }

  function pin(focus, announceIt) {
    state.pinned = focus;
    state.selection = null;
    state.link = null;
    if (announceIt) { announce(focus); }
    render();
    var src = focusRanges(ix, focus, 'source');
    var gen = focusRanges(ix, focus, 'rust');
    if (focus.origin !== 'source') { scrollTo(panes.source, src.primary); }
    if (focus.origin !== 'rust') { scrollTo(panes.rust, gen.primary); }
    setHash(focus.primary.length === 1 ? '#seg=' + focus.primary[0] : '');
  }

  function release() {
    state.pinned = null;
    state.link = null;
    render();
    byId('mv-status').textContent = '';
  }

  function clear() {
    state.pinned = null;
    state.selection = null;
    state.hover = null;
    state.link = null;
    render();
    byId('mv-status').textContent = 'Selection cleared.';
    setHash('');
  }

  function atomOf(target) {
    var e = target && target.nodeType === 1 ? target : target ? target.parentNode : null;
    while (e && e.nodeType === 1 && !e.hasAttribute('data-a')) { e = e.parentNode; }
    return e && e.nodeType === 1 ? e : null;
  }

  function signature(focus) {
    return focus.primary.join(',') + '|' + focus.twins.join(',') + '|' + focus.ancestors.join(',');
  }

  function hoverOn(focus) {
    if (state.hover && signature(state.hover) === signature(focus)) { return; }
    state.hover = focus;
    render();
  }

  function wirePane(pane) {
    var side = pane.name;
    pane.root.addEventListener('pointerover', function (ev) {
      var a = atomOf(ev.target);
      if (!a) {
        if (state.hover) { state.hover = null; state.lastHoverKey = ''; render(); }
        return;
      }
      var idx = Number(a.getAttribute('data-a'));
      var key = side + idx;
      if (key === state.lastHoverKey) { return; }
      state.lastHoverKey = key;
      var s = pane.atoms.s[idx];
      var e = pane.atoms.e[idx];
      hoverOn(side === 'source' ? focusFromSource(ix, s, e) : focusFromGen(ix, s, e));
    });
    pane.root.addEventListener('pointerleave', function () {
      state.hover = null;
      state.lastHoverKey = '';
      render();
    });
    pane.root.addEventListener('click', function (ev) {
      var a = atomOf(ev.target);
      if (!a || !d.getSelection().isCollapsed) { return; }
      var idx = Number(a.getAttribute('data-a'));
      var s = pane.atoms.s[idx];
      var e = pane.atoms.e[idx];
      pin(side === 'source' ? focusFromSource(ix, s, e) : focusFromGen(ix, s, e), true);
    });
    pane.host.setAttribute('tabindex', '0');
    pane.host.addEventListener('copy', function (ev) {
      var r = selectedRange();
      if (!r || r.pane !== side || !ev.clipboardData) { return; }
      ev.clipboardData.setData('text/plain', pane.text.slice(r.a, r.b));
      ev.preventDefault();
    });
    pane.host.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape' && !ev.altKey) { clear(); return; }
      if (!ev.altKey) { return; }
      var cur = state.pinned && state.pinned.primary.length ? state.pinned.primary[0] : -1;
      var order = side === 'source' ? ix.srcOrder : null;
      var next = -1;
      if (ev.key === 'ArrowLeft') { next = cur >= 0 ? ix.parent[cur] : -1; }
      else if (ev.key === 'ArrowRight') { next = cur >= 0 && cur + 1 < ix.end[cur] ? cur + 1 : -1; }
      else if (ev.key === 'ArrowDown' || ev.key === 'ArrowUp') {
        var delta = ev.key === 'ArrowDown' ? 1 : -1;
        if (order) {
          var at = cur < 0 ? -1 : order.indexOf(cur);
          next = order[Math.max(0, Math.min(order.length - 1, at + delta))];
          if (at < 0 && delta < 0) { next = order[order.length - 1]; }
        } else {
          next = cur < 0 ? (delta > 0 ? 0 : ix.n - 1) : Math.max(0, Math.min(ix.n - 1, cur + delta));
        }
      } else { return; }
      ev.preventDefault();
      if (next >= 0 && next < ix.n) { pin(focusFromSegment(ix, next), true); }
    });
  }

  function domPointToOffset(pane, node, off) {
    var a = atomOf(node);
    if (a && pane.root.contains(a)) {
      var idx = Number(a.getAttribute('data-a'));
      if (a.getAttribute('data-ctl')) { return off > 0 ? pane.atoms.e[idx] : pane.atoms.s[idx]; }
      return Math.min(pane.atoms.s[idx] + off, pane.atoms.e[idx]);
    }
    var e = node.nodeType === 1 ? node : node.parentNode;
    if (e && e.classList && e.classList.contains('mv-l') && pane.root.contains(e)) {
      var kids = e.childNodes;
      if (node.nodeType === 1 && off < kids.length) { return pane.atoms.s[Number(kids[off].getAttribute('data-a'))]; }
      return Number(e.getAttribute('data-e'));
    }
    if (node === pane.root) {
      return off < pane.lines.length ? Number(pane.lines[off].getAttribute('data-s')) : pane.text.length;
    }
    return -1;
  }

  function selectedRange() {
    var sel = d.getSelection();
    if (!sel || sel.isCollapsed || sel.rangeCount === 0) { return null; }
    var r = sel.getRangeAt(0);
    var names = ['source', 'rust'];
    for (var i = 0; i < names.length; i++) {
      var pane = panes[names[i]];
      if (pane.root.contains(r.startContainer) && pane.root.contains(r.endContainer)) {
        var a = domPointToOffset(pane, r.startContainer, r.startOffset);
        var b = domPointToOffset(pane, r.endContainer, r.endOffset);
        if (a >= 0 && b > a) { return { pane: names[i], a: a, b: b }; }
      }
    }
    return null;
  }

  function onSelection() {
    var r = selectedRange();
    state.selection = null;
    if (r) {
      state.selection = r.pane === 'source' ? focusFromSource(ix, r.a, r.b) : focusFromGen(ix, r.a, r.b);
      state.selection.selectionRange = r;
    }
    render();
  }

  var outline = null;

  function buildOutline() {
    var host = byId('mv-outline-tree');
    var tree = el('ul');
    tree.setAttribute('role', 'tree');
    tree.setAttribute('aria-label', 'Segment outline');
    var items = new Array(ix.n);
    var groups = new Array(ix.n);
    var expandAll = ix.n <= OUTLINE_EXPAND_ALL_LIMIT;
    var depth = new Int32Array(ix.n);
    for (var i = 0; i < ix.n; i++) {
      var li = el('li');
      li.setAttribute('role', 'treeitem');
      li.setAttribute('data-i', String(i));
      li.setAttribute('aria-label', segmentName(ix, doc, i));
      li.setAttribute('aria-selected', 'false');
      li.setAttribute('tabindex', '-1');
      var row = el('div', 'mv-o');
      row.appendChild(el('span', 'mv-o-toggle'));
      row.appendChild(el('span', 'mv-o-kind', doc.segments[i].kind));
      row.appendChild(el('span', 'mv-o-label', segmentLabel(ix, doc, i)));
      li.appendChild(row);
      items[i] = li;
      var p = ix.parent[i];
      depth[i] = p >= 0 ? depth[p] + 1 : 0;
      li.setAttribute('aria-level', String(depth[i] + 1));
      if (p >= 0) {
        if (!groups[p]) {
          groups[p] = el('ul');
          groups[p].setAttribute('role', 'group');
          items[p].appendChild(groups[p]);
          items[p].setAttribute('aria-expanded', expandAll || depth[p] < 1 ? 'true' : 'false');
        }
        groups[p].appendChild(li);
      } else {
        tree.appendChild(li);
      }
    }
    for (i = 0; i < ix.n; i++) {
      if (groups[i] && items[i].getAttribute('aria-expanded') === 'false') { groups[i].hidden = true; }
      if (!groups[i]) { items[i].firstChild.firstChild.className = 'mv-o-toggle mv-o-leaf'; }
    }
    host.appendChild(tree);
    var current = ix.n ? 0 : -1;
    var marked = -1;
    if (ix.n) { items[0].setAttribute('tabindex', '0'); }

    function keepInView(row) {
      var box = host.parentNode;
      if (!row.getBoundingClientRect || !box.getBoundingClientRect) { return; }
      var r = row.getBoundingClientRect();
      var b = box.getBoundingClientRect();
      if (r.height === 0) { return; }
      var top = b.top + box.clientTop;
      var bottom = top + box.clientHeight;
      if (r.top < top) { box.scrollTop += r.top - top; }
      else if (r.bottom > bottom) { box.scrollTop += r.bottom - bottom; }
    }

    function visible(i2) {
      var q = ix.parent[i2];
      while (q >= 0) { if (items[q].getAttribute('aria-expanded') !== 'true') { return false; } q = ix.parent[q]; }
      return true;
    }
    function moveTo(i2) {
      if (i2 < 0 || i2 >= ix.n) { return; }
      items[current].setAttribute('tabindex', '-1');
      current = i2;
      items[i2].setAttribute('tabindex', '0');
      items[i2].focus();
    }
    function step(from, delta) {
      var i2 = from + delta;
      while (i2 >= 0 && i2 < ix.n && !visible(i2)) { i2 += delta; }
      return i2;
    }
    function select(i2) { pin(focusFromSegment(ix, i2), true); }
    function setOpen(i2, open) {
      if (!groups[i2]) { return; }
      items[i2].setAttribute('aria-expanded', open ? 'true' : 'false');
      groups[i2].hidden = !open;
    }

    tree.addEventListener('keydown', function (ev) {
      if (current < 0) { return; }
      var k = ev.key;
      var next = -2;
      if (k === 'ArrowDown') { next = step(current, 1); }
      else if (k === 'ArrowUp') { next = step(current, -1); }
      else if (k === 'Home') { next = 0; }
      else if (k === 'End') { next = step(ix.n, -1); }
      else if (k === 'ArrowRight') {
        if (items[current].getAttribute('aria-expanded') === 'false') { setOpen(current, true); ev.preventDefault(); return; }
        next = items[current].getAttribute('aria-expanded') === 'true' ? current + 1 : -2;
      } else if (k === 'ArrowLeft') {
        if (items[current].getAttribute('aria-expanded') === 'true') { setOpen(current, false); ev.preventDefault(); return; }
        next = ix.parent[current] >= 0 ? ix.parent[current] : -2;
      } else if (k === 'Enter' || k === ' ') { select(current); ev.preventDefault(); return; }
      else if (k === 'Escape') { clear(); return; }
      else { return; }
      ev.preventDefault();
      if (next >= 0 && next < ix.n) { moveTo(next); select(next); }
    });
    tree.addEventListener('click', function (ev) {
      var t = ev.target;
      while (t && t !== tree && !(t.getAttribute && t.getAttribute('data-i') !== null && t.getAttribute('role') === 'treeitem')) { t = t.parentNode; }
      if (!t || t === tree) { return; }
      var i2 = Number(t.getAttribute('data-i'));
      var hit = ev.target;
      if (hit && hit.classList && hit.classList.contains('mv-o-toggle') && groups[i2]) {
        setOpen(i2, items[i2].getAttribute('aria-expanded') !== 'true');
        return;
      }
      moveTo(i2);
      select(i2);
    });
    tree.addEventListener('pointerover', function (ev) {
      var t = ev.target;
      while (t && t !== tree && !(t.getAttribute && t.getAttribute('role') === 'treeitem')) { t = t.parentNode; }
      if (!t || t === tree) { return; }
      var i2 = Number(t.getAttribute('data-i'));
      if (state.lastHoverKey === 'o' + i2) { return; }
      state.lastHoverKey = 'o' + i2;
      hoverOn(focusFromSegment(ix, i2));
    });
    tree.addEventListener('pointerleave', function () { state.hover = null; state.lastHoverKey = ''; render(); });
    return {
      mark: function (i2) {
        if (i2 === marked) { return; }
        if (marked >= 0) { items[marked].setAttribute('aria-selected', 'false'); }
        if (i2 >= 0) {
          items[i2].setAttribute('aria-selected', 'true');
          for (var q = ix.parent[i2]; q >= 0; q = ix.parent[q]) { setOpen(q, true); }
          keepInView(items[i2].firstChild);
        }
        marked = i2;
      },
      items: items
    };
  }

  function linkFor(focus) {
    if (state.selection && state.selection.selectionRange) {
      var sr = state.selection.selectionRange;
      var off = sr.pane === 'source' ? ix.srcOff : ix.genOff;
      var range = [unitToByte(off, sr.a, false), unitToByte(off, sr.b, true)];
      return sr.pane === 'source' ? { src: range } : { gen: range };
    }
    var ur = state.pinned && state.pinned.userRange;
    if (ur) {
      var uoff = ur.pane === 'source' ? ix.srcOff : ix.genOff;
      var urange = [unitToByte(uoff, ur.a, false), unitToByte(uoff, ur.b, true)];
      return ur.pane === 'source' ? { src: urange } : { gen: urange };
    }
    if (state.pinned && state.pinned.primary.length === 1) { return { seg: state.pinned.primary[0] }; }
    return null;
  }

  function applyLink(link) {
    if (link.errors.length) { byId('mv-status').textContent = 'Link ignored: ' + link.errors.join(', ') + '.'; return; }
    if (link.seg !== null) {
      if (link.seg >= ix.n) { byId('mv-status').textContent = 'Link ignored: no segment ' + link.seg + ' in this document.'; return; }
      var linked = focusFromSegment(ix, link.seg);
      pin(linked, true);
      revealInPage(panes.source, focusRanges(ix, linked, 'source').primary);
      return;
    }
    var which = link.src ? 'source' : link.gen ? 'rust' : null;
    if (!which) { return; }
    var range = link.src || link.gen;
    var off = which === 'source' ? ix.srcOff : ix.genOff;
    var a = byteToUnit(off, range[0], false);
    var b = byteToUnit(off, range[1], true);
    var f = which === 'source' ? focusFromSource(ix, a, b) : focusFromGen(ix, a, b);
    f.userRange = { pane: which, a: a, b: b };
    state.pinned = f;
    state.selection = null;
    announce(f);
    render();
    scrollTo(panes[which], [[a, b]]);
    scrollTo(panes[which === 'source' ? 'rust' : 'source'], focusRanges(ix, f, which === 'source' ? 'rust' : 'source').primary);
    revealInPage(panes[which], [[a, b]]);
  }

  function copyLink() {
    var link = linkFor();
    var base = env.location.href.split('#')[0];
    if (!link) { byId('mv-status').textContent = 'Nothing to link: pin a segment or select text first.'; return; }
    var hash = formatHash(link);
    var url = base + hash;
    var inBar = setHash(hash);
    if (!inBar) {
      try { env.location.hash = hash; inBar = true; } catch (e) { void e; }
    }
    var done = function () { byId('mv-status').textContent = 'Link copied: ' + hash; };
    var fallback = function () { byId('mv-status').textContent = (inBar ? 'Link is in the address bar: ' : 'Link: ') + hash; };
    if (env.navigator && env.navigator.clipboard && env.navigator.clipboard.writeText) {
      env.navigator.clipboard.writeText(url).then(done, fallback);
    } else { fallback(); }
  }

  var sourceHost = byId('mv-source');
  var rustHost = byId('mv-rust');
  var srcTokens = tokenizeMarigold(doc.source);
  var genTokens = tokenizeRust(doc.rust);
  buildPane('source', doc.source, srcTokens, cutsFor('source'), sourceHost);
  buildPane('rust', doc.rust, genTokens, cutsFor('rust'), rustHost);
  wirePane(panes.source);
  wirePane(panes.rust);
  outline = buildOutline();

  if (Array.isArray(doc.asm)) {
    byId('mv-asm').hidden = false;
    var asmRoot = el('div', 'mv-code');
    byId('mv-asm-body').appendChild(asmRoot);
    for (var q = 0; q < doc.asm.length; q++) {
      var line = el('div', 'mv-l', typeof doc.asm[q].text === 'string' ? doc.asm[q].text : '');
      line.setAttribute('data-n', String(q + 1));
      var g = doc.asm[q].generated;
      var range = g && isUint(g.start) && isUint(g.end) ? [byteToUnit(ix.genOff, g.start, false), byteToUnit(ix.genOff, g.end, true)] : null;
      asmLines.push({ el: line, gen: range });
      asmRoot.appendChild(line);
      if (range) {
        (function (r, node) {
          node.addEventListener('pointerover', function () { hoverOn(focusFromGen(ix, r[0], r[1])); });
          node.addEventListener('pointerleave', function () { state.hover = null; render(); });
        })(range, line);
      }
    }
    panes.asm = { name: 'asm' };
  }

  byId('mv-copy').addEventListener('click', copyLink);
  byId('mv-clear').addEventListener('click', clear);
  byId('mv-theme').addEventListener('click', function () {
    var cur = d.documentElement.getAttribute('data-theme');
    var next = cur === 'dark' ? 'light' : cur === 'light' ? 'auto' : 'dark';
    if (next === 'auto') { d.documentElement.removeAttribute('data-theme'); } else { d.documentElement.setAttribute('data-theme', next); }
    byId('mv-theme').textContent = 'Theme: ' + next;
  });
  byId('mv-wrap').addEventListener('click', function () {
    var on = d.body.classList.toggle('mv-wrap');
    byId('mv-wrap').setAttribute('aria-pressed', on ? 'true' : 'false');
  });
  d.addEventListener('selectionchange', function () {
    if (state.selTimer) { return; }
    state.selTimer = true;
    (env.requestAnimationFrame || function (f) { f(); })(function () { state.selTimer = false; onSelection(); });
  });
  env.addEventListener('hashchange', function () {
    var h = env.location.hash;
    if (h === '' || h === '#') { release(); } else { applyLink(parseHash(h)); }
  });
  var skipLink = d.querySelector('.mv-skip');
  if (skipLink) { skipLink.addEventListener('click', function (ev) { ev.preventDefault(); sourceHost.focus(); }); }

  byId('mv-meta').textContent = 'schema v' + doc.version + ' - ' + ix.n + ' segments - grammar features: ' + (Array.isArray(doc.features) && doc.features.length ? doc.features.join(', ') : 'none');
  if (ix.anomalies.length) {
    var banner = byId('mv-banner');
    banner.hidden = false;
    banner.setAttribute('role', 'alert');
    banner.textContent = 'This document breaks the version 1 invariants (' + ix.anomalies[0] + '); cross-highlighting is disabled.';
  }
  var notices = [];
  if (panes.source.plain || panes.rust.plain) { notices.push('Syntax highlighting is off for a very large text.'); }
  if (panes.source.atoms.chipsCapped || panes.rust.atoms.chipsCapped) {
    notices.push('Control and invisible characters beyond the first ' + MAX_CHIPS + ' in a text are shown as U+FFFD.');
  }
  byId('mv-status').textContent = notices.join(' ');
  d.documentElement.setAttribute('data-mv', 'ready');
  render();
  applyLink(parseHash(env.location.hash));
  return { ix: ix, state: state, panes: panes, pin: pin, focusFromSegment: focusFromSegment, render: render };
}

// ---- Boot and exports ------------------------------------------------------

function showError(d, message) {
  var box = d.getElementById('mv-banner');
  box.hidden = false;
  box.setAttribute('role', 'alert');
  box.textContent = message;
  d.documentElement.setAttribute('data-mv', 'error');
}

function boot(env) {
  var d = env.document;
  var holder = d.getElementById('marigold-document');
  if (!holder) { return null; }
  var doc;
  try {
    doc = JSON.parse(holder.textContent);
  } catch (e) {
    showError(d, 'The embedded document is not valid JSON: ' + e.message);
    return null;
  }
  var v = validateDocument(doc);
  if (!v.ok) { showError(d, v.error); return null; }
  try {
    return createApp(doc, env);
  } catch (e2) {
    showError(d, 'The viewer failed to render this document: ' + e2.message);
    return null;
  }
}

var api = {
  stats: stats, resetStats: resetStats,
  buildOffsets: buildOffsets, byteToUnit: byteToUnit, unitToByte: unitToByte,
  tokenizeMarigold: tokenizeMarigold, tokenizeRust: tokenizeRust,
  validateDocument: validateDocument, buildIndex: buildIndex,
  hitsInSourceRange: hitsInSourceRange, hitsInGenRange: hitsInGenRange, genContaining: genContaining,
  focusFromSource: focusFromSource, focusFromGen: focusFromGen, focusFromSegment: focusFromSegment, focusRanges: focusRanges,
  makeAtoms: makeAtoms, parseHash: parseHash, formatHash: formatHash,
  segmentName: segmentName, describeFocus: describeFocus,
  vocab: { keyword: MARIGOLD_KEYWORDS, function: MARIGOLD_FUNCTIONS, type: MARIGOLD_TYPES },
  chipLabel: chipLabel, shownText: shownText,
  limits: { MAX_TOKENIZE_UNITS: MAX_TOKENIZE_UNITS, MAX_ATOMS: MAX_ATOMS, OUTLINE_EXPAND_ALL_LIMIT: OUTLINE_EXPAND_ALL_LIMIT, MAX_CHIPS: MAX_CHIPS }
};

root.MarigoldViewer = api;
if (typeof module !== 'undefined' && module.exports) { module.exports = api; }
if (typeof document !== 'undefined' && typeof window !== 'undefined') {
  api.app = boot({ document: document, location: window.location, history: window.history, navigator: window.navigator, matchMedia: window.matchMedia ? window.matchMedia.bind(window) : null, requestAnimationFrame: window.requestAnimationFrame ? window.requestAnimationFrame.bind(window) : null, addEventListener: window.addEventListener.bind(window) });
}
})(typeof globalThis !== 'undefined' ? globalThis : this);
