//! Which capabilities a Marigold program needs, and which ones a build target provides.
//!
//! A capability is something a program needs from its host, such as a file system. It is
//! inferred from the constructs a program uses; programs never declare one. A program that
//! needs a capability its target lacks is rejected at build time: by
//! [`crate::marigold_check_for_target`], and by the Rust build, where `marigold-impl` leaves
//! the file operations' `HostReads` and `HostWrites` bounds unimplemented.
//!
//! Only Marigold constructs are inspected. The Rust inside a `fn` body is not, so a function
//! that calls `std::fs` itself is not detected.
//!
//! ```
//! use marigold_grammar::capabilities::{infer, Capability};
//!
//! let src = "range(0, 5).write_file(\"out.csv\", csv)";
//! assert_eq!(infer(src).unwrap()[0].capability, Capability::FsWrite);
//! assert!(infer("range(0, 5).return").unwrap().is_empty());
//! ```

use crate::diagnostics::{ByteRange, Diagnostic};
use crate::parser::{MarigoldParseError, MarigoldPestParser, Rule};
use pest::Parser;
use serde::Serialize;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[non_exhaustive]
pub enum Capability {
    #[serde(rename = "fs.read")]
    FsRead,
    #[serde(rename = "fs.write")]
    FsWrite,
}

impl Capability {
    pub fn as_str(self) -> &'static str {
        match self {
            Capability::FsRead => "fs.read",
            Capability::FsWrite => "fs.write",
        }
    }
}

/// One construct in a program that needs a capability.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct CapabilityUse {
    pub capability: Capability,
    /// The Marigold construct, such as `read_file`.
    pub construct: &'static str,
    /// Where the construct is, in bytes of the source.
    pub range: ByteRange,
}

/// Whether the target with this triple provides `capability`.
///
/// WebAssembly targets without WASI or Emscripten have no host file system. Every other
/// target is assumed to provide everything.
///
/// ```
/// use marigold_grammar::capabilities::{target_provides, Capability};
///
/// assert!(!target_provides("wasm32-unknown-unknown", Capability::FsRead));
/// assert!(target_provides("wasm32-wasip2", Capability::FsRead));
/// assert!(target_provides("x86_64-unknown-linux-gnu", Capability::FsRead));
/// ```
pub fn target_provides(target: &str, capability: Capability) -> bool {
    let bare_wasm =
        target.starts_with("wasm") && !target.contains("wasi") && !target.contains("emscripten");
    match capability {
        Capability::FsRead | Capability::FsWrite => !bare_wasm,
    }
}

/// Every use of a capability in `source`, in source order.
pub fn infer(source: &str) -> Result<Vec<CapabilityUse>, MarigoldParseError> {
    let pairs = MarigoldPestParser::parse(Rule::program, source)
        .map_err(|e| MarigoldParseError(format!("Parse error: {e}")))?;
    Ok(uses(&pairs))
}

pub(crate) fn uses(pairs: &pest::iterators::Pairs<'_, Rule>) -> Vec<CapabilityUse> {
    pairs
        .clone()
        .flatten()
        .filter_map(|pair| {
            let (capability, construct) = match pair.as_rule() {
                Rule::read_file_csv_input => (Capability::FsRead, "read_file"),
                Rule::write_file_fn => (Capability::FsWrite, "write_file"),
                _ => return None,
            };
            let start = pair.as_span().start();
            Some(CapabilityUse {
                capability,
                construct,
                range: ByteRange {
                    start,
                    end: start + pair.as_str().trim_end().len(),
                },
            })
        })
        .collect()
}

/// Errors for the uses `target` does not provide. Empty if `source` does not parse, which
/// [`crate::marigold_check`] reports.
pub(crate) fn target_diagnostics(source: &str, target: &str) -> Vec<Diagnostic> {
    infer(source)
        .unwrap_or_default()
        .into_iter()
        .filter(|u| !target_provides(target, u.capability))
        .map(|u| {
            Diagnostic::error(
                u.range,
                "missing-capability",
                format!(
                    "`{}` needs `{}`, which target `{target}` does not provide",
                    u.construct,
                    u.capability.as_str()
                ),
            )
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn constructs(source: &str) -> Vec<&'static str> {
        infer(source).unwrap().iter().map(|u| u.construct).collect()
    }

    #[test]
    fn finds_uses_nested_in_select_all_and_stream_variables() {
        let source = "struct D { x: i32 }\n\
                      a = read_file(\"a.csv\", csv, struct=D)\n\
                      select_all(read_file(\"b.csv\", csv, struct=D), range(0, 1))\
                      .write_file(\"c.csv\", csv)";
        assert_eq!(constructs(source), ["read_file", "read_file", "write_file"]);
    }

    #[test]
    fn a_construct_named_in_a_fn_body_is_not_a_use() {
        let source = "fn f(x: i32) -> String { \"read_file(\".to_string() }\n\
                      range(0, 1).map(f).return";
        assert!(constructs(source).is_empty());
    }

    #[test]
    fn a_use_range_covers_the_construct() {
        let source = "range(0, 1).write_file(\"o.csv\", csv)\n";
        let range = infer(source).unwrap()[0].range;
        assert_eq!(
            &source[range.start..range.end],
            "write_file(\"o.csv\", csv)"
        );
    }

    #[test]
    fn only_wasm_without_a_host_file_system_lacks_fs() {
        for target in [
            "wasm32-unknown-unknown",
            "wasm32v1-none",
            "wasm64-unknown-unknown",
        ] {
            assert!(!target_provides(target, Capability::FsRead), "{target}");
        }
        for target in [
            "wasm32-wasip1",
            "wasm32-wasip2",
            "wasm64-unknown-emscripten",
            "aarch64-apple-darwin",
        ] {
            assert!(target_provides(target, Capability::FsWrite), "{target}");
        }
    }

    #[test]
    fn a_target_check_reports_each_missing_use_with_its_range() {
        let source = "struct D { x: i32 }\n\
                      read_file(\"a.csv\", csv, struct=D).ok().write_file(\"b.csv\", csv)";
        let diags = crate::marigold_check_for_target(source, "wasm32-unknown-unknown");
        let found: Vec<(&str, &str)> = diags.iter().map(|d| (d.code, d.message.as_str())).collect();
        assert_eq!(
            found,
            [
                (
                    "missing-capability",
                    "`read_file` needs `fs.read`, which target `wasm32-unknown-unknown` \
                     does not provide"
                ),
                (
                    "missing-capability",
                    "`write_file` needs `fs.write`, which target `wasm32-unknown-unknown` \
                     does not provide"
                ),
            ]
        );
        assert!(source[diags[0].range.start..].starts_with("read_file("));
        assert!(crate::marigold_check_for_target(source, "wasm32-wasip2").is_empty());
    }

    #[test]
    fn a_source_that_does_not_parse_has_only_its_syntax_diagnostics() {
        let source = "range(0, 1).write_file(";
        assert!(infer(source).is_err());
        assert_eq!(
            crate::marigold_check_for_target(source, "wasm32-unknown-unknown"),
            crate::marigold_check(source)
        );
    }
}
