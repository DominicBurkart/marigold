//! One self-contained HTML page that shows a Marigold program next to the Rust generated
//! from it, with highlighting in both directions. This is what `marigold emit --format
//! html` prints.
//!
//! [`render_html`] takes the [`EmitDocument`] that `--format json` prints and returns the
//! page. The page needs no network and no other file: the style sheet and the script are
//! inline, the document is embedded as JSON, and a `Content-Security-Policy` meta tag
//! (with hashes of the two inline blocks) forbids everything else. The output is a pure
//! function of the document: the same document gives the same bytes, and the page is ASCII.
//!
//! # What the page contains
//!
//! * `<script type="application/json" id="marigold-document">` holds the document, exactly
//!   the version 1 JSON of [`crate::emit`] (compact, with `<`, `>`, `&` and every non-ASCII
//!   character written as a `\uXXXX` escape, so that no program text can end the script
//!   element or open a comment). Any JSON parser reads it back; the optional `"asm"` key
//!   is the only addition, see [`AsmLine`].
//! * The viewer script turns the byte offsets of the document into UTF-16 offsets (JavaScript
//!   strings are UTF-16), highlights both texts, and links the two: pointing at, selecting or
//!   focusing code in either pane marks the code it was generated from or generated, with
//!   the innermost segment winning and its enclosing segments shown as context.
//! * `#seg=12`, `#src=10-20` and `#gen=100-250` in the address select a segment, a range of
//!   the source or a range of the generated code. The ranges are UTF-8 byte offsets, like
//!   the document.
//!
//! # The assembly column
//!
//! [`render_html_with`] with [`ViewerOptions::with_asm`] adds a third pane of assembly lines,
//! each with the range of generated Rust it came from ([`AsmLine`]). Nothing in `marigold
//! emit` produces assembly: the planned `marigold asm --format html` is the caller that
//! compiles the generated code, maps the output back to byte ranges of
//! [`EmitDocument::rust`], and passes the lines here. A line is marked when its range
//! overlaps the focused segment's generated range; ranges that only touch do not overlap.
//!
//! ```
//! use marigold_grammar::{emit::EmitDocument, marigold_generate, viewer::render_html};
//!
//! let src = "range(0, 3).return";
//! let program = marigold_generate(src).unwrap();
//! let doc = EmitDocument::new(src, &program.rust, &program.map);
//! let page = render_html(&doc);
//! assert!(page.starts_with("<!doctype html>"));
//! assert!(page.contains("id=\"marigold-document\""));
//! assert_eq!(page, render_html(&doc));
//! ```

use crate::emit::EmitDocument;
use serde::Serialize;
use std::fmt::Write;

const PAGE: &str = include_str!("viewer/page.html");
const STYLE: &str = include_str!("viewer/viewer.css");
const SCRIPT: &str = include_str!("viewer/viewer.js");

const MARKER_CSP: &str = "@@CSP@@";
const MARKER_TITLE: &str = "@@TITLE@@";
const MARKER_HEADING: &str = "@@HEADING@@";
const MARKER_STYLE: &str = "@@STYLE@@";
const MARKER_DATA: &str = "@@DATA@@";
const MARKER_SCRIPT: &str = "@@SCRIPT@@";

const DEFAULT_TITLE: &str = "Marigold source map";
const DEFAULT_HEADING: &str = "Marigold source and generated Rust";

/// One line of assembly for the optional third column, and the generated code it came from.
///
/// This is the seam for the assembly view: the document gets an `"asm"` array of these and
/// the page shows it as a third pane. Hovering a line marks the segments that produced
/// `generated`, and hovering a segment marks the lines whose `generated` range overlaps its
/// own.
///
/// ```
/// use marigold_grammar::viewer::AsmLine;
///
/// let line = AsmLine::new("mov eax, 1", Some(10..24));
/// assert_eq!(line.text, "mov eax, 1");
/// ```
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmLine {
    /// The text of the line.
    pub text: String,
    /// The byte range of [`EmitDocument::rust`] the line was generated from, if known.
    pub generated: Option<AsmRange>,
}

/// A half-open byte range of the generated Rust, as serialized in an [`AsmLine`].
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmRange {
    /// First byte.
    pub start: usize,
    /// One past the last byte.
    pub end: usize,
}

impl AsmRange {
    /// The range `start..end` of bytes.
    pub fn new(start: usize, end: usize) -> AsmRange {
        AsmRange { start, end }
    }
}

impl From<std::ops::Range<usize>> for AsmRange {
    fn from(range: std::ops::Range<usize>) -> AsmRange {
        AsmRange::new(range.start, range.end)
    }
}

impl AsmLine {
    /// A line of assembly that came from `generated` bytes of the Rust code, if known. The
    /// range is a plain `start..end`; [`AsmRange`] is what ends up in the document.
    pub fn new(text: impl Into<String>, generated: Option<std::ops::Range<usize>>) -> AsmLine {
        AsmLine {
            text: text.into(),
            generated: generated.map(AsmRange::from),
        }
    }
}

/// What [`render_html_with`] can add to the page.
///
/// ```
/// use marigold_grammar::viewer::ViewerOptions;
///
/// let options = ViewerOptions::new().with_title("my program");
/// assert_eq!(options.title.as_deref(), Some("my program"));
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct ViewerOptions {
    /// The `<title>` of the page and its heading. Escaped; defaults to a fixed text.
    pub title: Option<String>,
    /// Assembly for a third column. `None` shows two columns.
    pub asm: Option<Vec<AsmLine>>,
}

impl ViewerOptions {
    /// No title and no assembly.
    pub fn new() -> ViewerOptions {
        ViewerOptions::default()
    }

    /// The same options with `title` as the page title.
    pub fn with_title(mut self, title: impl Into<String>) -> ViewerOptions {
        self.title = Some(title.into());
        self
    }

    /// The same options with an assembly column.
    pub fn with_asm(mut self, asm: Vec<AsmLine>) -> ViewerOptions {
        self.asm = Some(asm);
        self
    }
}

#[derive(Serialize)]
struct Payload<'a> {
    #[serde(flatten)]
    document: &'a EmitDocument,
    #[serde(skip_serializing_if = "Option::is_none")]
    asm: Option<&'a [AsmLine]>,
}

/// The viewer page for `document`: the same as [`render_html_with`] with default options.
pub fn render_html(document: &EmitDocument) -> String {
    render_html_with(document, &ViewerOptions::default())
}

/// The viewer page for `document` with `options`. See the [module documentation](self).
///
/// Never panics. Takes `O(n)` time for `n` bytes of document.
pub fn render_html_with(document: &EmitDocument, options: &ViewerOptions) -> String {
    render_with_assets(document, options, &Assets::shipped())
}

struct Assets<'a> {
    page: &'a str,
    style: &'a str,
    script: &'a str,
}

impl Assets<'static> {
    fn shipped() -> Self {
        Assets {
            page: PAGE,
            style: STYLE,
            script: SCRIPT,
        }
    }
}

fn render_with_assets(
    document: &EmitDocument,
    options: &ViewerOptions,
    assets: &Assets<'_>,
) -> String {
    let payload = Payload {
        document,
        asm: options.asm.as_deref(),
    };
    let json = serde_json::to_string(&payload).unwrap_or_else(|_| String::from("null"));
    let data = escape_json_for_script(&json);
    let title = escape_html(options.title.as_deref().unwrap_or(DEFAULT_TITLE));
    let heading = escape_html(options.title.as_deref().unwrap_or(DEFAULT_HEADING));
    let page = lf(assets.page);
    let style = lf(assets.style);
    let script = lf(assets.script);
    let csp = policy_for(&script, &style);
    fill(
        &page,
        &[
            (MARKER_CSP, &csp),
            (MARKER_TITLE, &title),
            (MARKER_HEADING, &heading),
            (MARKER_STYLE, &style),
            (MARKER_DATA, &data),
            (MARKER_SCRIPT, &script),
        ],
    )
}

/// The `Content-Security-Policy` the page carries: nothing may load or connect, and only
/// the page's own script and style block (by hash) may run.
///
/// ```
/// let policy = marigold_grammar::viewer::content_security_policy();
/// assert!(policy.starts_with("default-src 'none'; script-src 'sha256-"));
/// assert!(!policy.contains("unsafe"));
/// ```
pub fn content_security_policy() -> String {
    policy_for(SCRIPT, STYLE)
}

/// `text` with every `\r\n` turned into `\n`: a checkout that converts line endings must not
/// change the page or the hashes in its policy.
fn lf(text: &str) -> std::borrow::Cow<'_, str> {
    if text.contains('\r') {
        std::borrow::Cow::Owned(text.replace("\r\n", "\n"))
    } else {
        std::borrow::Cow::Borrowed(text)
    }
}

fn policy_for(script: &str, style: &str) -> String {
    let (script, style) = (lf(script), lf(style));
    format!(
        "default-src 'none'; script-src 'sha256-{}'; style-src 'sha256-{}'; img-src 'none'; \
         connect-src 'none'; font-src 'none'; frame-src 'none'; object-src 'none'; \
         base-uri 'none'; form-action 'none'",
        base64(&sha256(script.as_bytes())),
        base64(&sha256(style.as_bytes())),
    )
}

/// Replace each marker of `template` with its value in one pass over the template: the
/// values are never scanned, so a value that contains a marker stays as it is.
fn fill(template: &str, values: &[(&str, &str)]) -> String {
    let mut positions: Vec<(usize, &str, &str)> = values
        .iter()
        .filter_map(|(marker, value)| template.find(marker).map(|at| (at, *marker, *value)))
        .collect();
    positions.sort_by_key(|(at, _, _)| *at);
    let mut out = String::with_capacity(
        template.len() + values.iter().map(|(_, value)| value.len()).sum::<usize>(),
    );
    let mut cursor = 0;
    for (at, marker, value) in positions {
        out.push_str(&template[cursor..at]);
        out.push_str(value);
        cursor = at + marker.len();
    }
    out.push_str(&template[cursor..]);
    out
}

/// `json` made safe to put inside a `<script>` element and printable ASCII only: `<`, `>`,
/// `&`, DEL and every non-ASCII character become `\uXXXX` escapes (a surrogate pair for
/// characters above U+FFFF). They occur only inside JSON strings, where the escape means the same.
fn escape_json_for_script(json: &str) -> String {
    let mut out = String::with_capacity(json.len() + json.len() / 16);
    for c in json.chars() {
        match c {
            '<' | '>' | '&' => {
                let _ = write!(out, "\\u{:04x}", c as u32);
            }
            c if c.is_ascii() && c != '\u{7f}' => out.push(c),
            c => {
                let mut units = [0u16; 2];
                for unit in c.encode_utf16(&mut units) {
                    let _ = write!(out, "\\u{unit:04x}");
                }
            }
        }
    }
    out
}

fn escape_html(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '"' => out.push_str("&quot;"),
            '\'' => out.push_str("&#39;"),
            c if c.is_ascii() && !c.is_ascii_control() => out.push(c),
            c => {
                let _ = write!(out, "&#x{:x};", c as u32);
            }
        }
    }
    out
}

const K: [u32; 64] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];

fn sha256(data: &[u8]) -> [u8; 32] {
    let mut h: [u32; 8] = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
        0x5be0cd19,
    ];
    let mut padded = data.to_vec();
    padded.push(0x80);
    while padded.len() % 64 != 56 {
        padded.push(0);
    }
    padded.extend_from_slice(&((data.len() as u64).wrapping_mul(8)).to_be_bytes());
    for start in (0..padded.len()).step_by(64) {
        let block = &padded[start..start + 64];
        let mut w = [0u32; 64];
        for (i, slot) in w.iter_mut().enumerate().take(16) {
            let at = 4 * i;
            *slot = u32::from_be_bytes([block[at], block[at + 1], block[at + 2], block[at + 3]]);
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16]
                .wrapping_add(s0)
                .wrapping_add(w[i - 7])
                .wrapping_add(s1);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh] = h;
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ (!e & g);
            let t1 = hh
                .wrapping_add(s1)
                .wrapping_add(ch)
                .wrapping_add(K[i])
                .wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            hh = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (slot, value) in h.iter_mut().zip([a, b, c, d, e, f, g, hh]) {
            *slot = slot.wrapping_add(value);
        }
    }
    let mut out = [0u8; 32];
    for (i, word) in h.iter().enumerate() {
        out[4 * i..4 * i + 4].copy_from_slice(&word.to_be_bytes());
    }
    out
}

fn base64(bytes: &[u8]) -> String {
    const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let n = (u32::from(chunk[0]) << 16)
            | (u32::from(*chunk.get(1).unwrap_or(&0)) << 8)
            | u32::from(*chunk.get(2).unwrap_or(&0));
        out.push(ALPHABET[(n >> 18) as usize & 63] as char);
        out.push(ALPHABET[(n >> 12) as usize & 63] as char);
        out.push(if chunk.len() > 1 {
            ALPHABET[(n >> 6) as usize & 63] as char
        } else {
            '='
        });
        out.push(if chunk.len() > 2 {
            ALPHABET[n as usize & 63] as char
        } else {
            '='
        });
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn hex(bytes: &[u8]) -> String {
        bytes.iter().map(|b| format!("{b:02x}")).collect()
    }

    #[test]
    fn sha256_matches_the_nist_vectors() {
        assert_eq!(
            hex(&sha256(b"")),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            hex(&sha256(b"abc")),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        assert_eq!(
            hex(&sha256(
                b"abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
            )),
            "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
        );
        assert_eq!(
            hex(&sha256(&vec![b'a'; 1_000_000])),
            "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
        );
    }

    #[test]
    fn sha256_known_block_boundary_digests() {
        assert_eq!(
            hex(&sha256(&[b'a'; 55])),
            "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318"
        );
        assert_eq!(
            hex(&sha256(&[b'a'; 56])),
            "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a"
        );
        assert_eq!(
            hex(&sha256(&[b'a'; 64])),
            "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"
        );
    }

    #[test]
    fn base64_matches_the_rfc_4648_vectors() {
        for (input, want) in [
            ("", ""),
            ("f", "Zg=="),
            ("fo", "Zm8="),
            ("foo", "Zm9v"),
            ("foob", "Zm9vYg=="),
            ("fooba", "Zm9vYmE="),
            ("foobar", "Zm9vYmFy"),
        ] {
            assert_eq!(base64(input.as_bytes()), want);
        }
        assert_eq!(base64(&[0xfb, 0xff, 0xfe]), "+//+");
    }

    #[test]
    fn script_json_escape_is_ascii_and_reversible() {
        let value = "a</script><!--&\u{2028}\u{2029}\0\u{7f}\u{202e}\u{1f600}\u{e9}z";
        let json = serde_json::to_string(value).unwrap();
        let escaped = escape_json_for_script(&json);
        assert!(escaped.bytes().all(|b| (0x20..0x7f).contains(&b)));
        for forbidden in ['<', '>', '&'] {
            assert!(!escaped.contains(forbidden), "{forbidden}");
        }
        assert_eq!(serde_json::from_str::<String>(&escaped).unwrap(), value);
    }

    #[test]
    fn fill_does_not_rescan_inserted_values() {
        let out = fill("a@@X@@b@@Y@@c", &[("@@X@@", "@@Y@@"), ("@@Y@@", "[y]")]);
        assert_eq!(out, "a@@Y@@b[y]c");
    }

    #[test]
    fn the_page_template_has_each_marker_exactly_once_and_the_assets_none() {
        for marker in [
            MARKER_CSP,
            MARKER_TITLE,
            MARKER_HEADING,
            MARKER_STYLE,
            MARKER_DATA,
            MARKER_SCRIPT,
        ] {
            assert_eq!(PAGE.matches(marker).count(), 1, "{marker}");
            assert!(
                !STYLE.contains(marker) && !SCRIPT.contains(marker),
                "{marker}"
            );
        }
    }

    #[test]
    fn fill_substitutes_markers_that_the_values_list_in_another_order() {
        let out = fill(
            "<@@A@@><@@B@@><@@C@@>",
            &[("@@C@@", "3"), ("@@A@@", "1"), ("@@B@@", "2")],
        );
        assert_eq!(out, "<1><2><3>");
        let out = fill("x@@B@@y@@A@@z", &[("@@A@@", "@@B@@"), ("@@B@@", "b")]);
        assert_eq!(out, "xby@@B@@z");
    }

    fn crlf(text: &str) -> String {
        text.replace('\n', "\r\n")
    }

    #[test]
    fn assets_checked_out_with_crlf_line_endings_give_the_same_page_and_hashes() {
        let doc = EmitDocument::new(
            "range(0, 1).return",
            "fn x() {}",
            &crate::source_map::SourceMap::new(Vec::new()),
        );
        let options = ViewerOptions::new();
        let lf = render_with_assets(&doc, &options, &Assets::shipped());
        let page = crlf(PAGE);
        let style = crlf(STYLE);
        let script = crlf(SCRIPT);
        assert!(script.contains('\r') && style.contains('\r') && page.contains('\r'));
        let converted = render_with_assets(
            &doc,
            &options,
            &Assets {
                page: &page,
                style: &style,
                script: &script,
            },
        );
        assert!(!converted.contains('\r'), "the page must not contain a CR");
        assert_eq!(converted, lf);
    }

    #[test]
    fn the_public_policy_is_the_same_for_crlf_assets() {
        assert_eq!(
            policy_for(&crlf(SCRIPT), &crlf(STYLE)),
            content_security_policy()
        );
        assert_ne!(policy_for(SCRIPT, STYLE), policy_for(STYLE, SCRIPT));
    }

    #[test]
    fn asm_ranges_are_built_from_std_ranges() {
        let range = AsmRange::new(3, 9);
        assert_eq!((range.start, range.end), (3, 9));
        assert_eq!(AsmRange::from(3..9), range);
        assert_eq!(AsmLine::new("x", Some(3..9)).generated, Some(range));
    }
}
