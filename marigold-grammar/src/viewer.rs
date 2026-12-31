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

const PAGE: &str = include_str!("viewer/page.html");
const STYLE: &str = include_str!("viewer/viewer.css");
const SCRIPT: &str = include_str!("viewer/viewer.js");

const MARKER_CSP: &str = "@@CSP@@";
const MARKER_TITLE: &str = "@@TITLE@@";
const MARKER_STYLE: &str = "@@STYLE@@";
const MARKER_DATA: &str = "@@DATA@@";
const MARKER_SCRIPT: &str = "@@SCRIPT@@";

const DEFAULT_TITLE: &str = "Marigold source map";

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

impl AsmLine {
    /// A line of assembly that came from `generated` bytes of the Rust code, if known.
    pub fn new(text: impl Into<String>, generated: Option<std::ops::Range<usize>>) -> AsmLine {
        AsmLine {
            text: text.into(),
            generated: generated.map(|r| AsmRange {
                start: r.start,
                end: r.end,
            }),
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
    /// The `<title>` of the page. Escaped; defaults to a fixed text.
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
    let _ = (document, options);
    String::new()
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
    String::new()
}

/// Replace each marker of `template` with its value in one pass over the template: the
/// values are never scanned, so a value that contains a marker stays as it is.
fn fill(template: &str, values: &[(&str, &str)]) -> String {
    let _ = (template, values);
    unimplemented!()
}

/// `json` made safe to put inside a `<script>` element and printable ASCII only: `<`, `>`,
/// `&`, DEL and every non-ASCII character become `\uXXXX` escapes (a surrogate pair for
/// characters above U+FFFF). They occur only inside JSON strings, where the escape means the same.
fn escape_json_for_script(json: &str) -> String {
    let _ = json;
    unimplemented!()
}

fn escape_html(text: &str) -> String {
    let _ = text;
    unimplemented!()
}

fn sha256(data: &[u8]) -> [u8; 32] {
    let _ = data;
    unimplemented!()
}

fn base64(bytes: &[u8]) -> String {
    let _ = bytes;
    unimplemented!()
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
}
