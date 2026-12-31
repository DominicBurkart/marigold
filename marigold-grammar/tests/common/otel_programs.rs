//! The program list that every instrumented-code test shares: the byte goldens, the structural
//! checks and the node-join checks all walk the same programs.
#![cfg(feature = "otel")]
#![allow(dead_code)]

use super::programs::Opts;
use marigold_grammar::instrument::CodegenOptions;
use marigold_grammar::node_ids::NodeInfo;

pub const TELEMETRY: &str = "::marigold::marigold_impl::telemetry";

#[derive(Debug, PartialEq, Eq)]
pub struct Meta {
    pub id: String,
    pub start: usize,
    pub end: usize,
}

pub fn metas_in(text: &str) -> Vec<Meta> {
    let needle = format!("{TELEMETRY}::NodeMeta::new(\"");
    let mut out = Vec::new();
    let mut at = 0;
    while let Some(found) = text[at..].find(&needle) {
        let from = at + found + needle.len();
        let id_end = from + text[from..].find('"').unwrap();
        let bytes = text.as_bytes();
        let close = (id_end..bytes.len())
            .find(|&i| bytes[i] == b')' && bytes[i - 1].is_ascii_digit())
            .unwrap();
        let numbers: Vec<usize> = text[id_end..close]
            .rsplit(", ")
            .take(2)
            .map(|n| n.parse().unwrap())
            .collect();
        out.push(Meta {
            id: text[from..id_end].to_string(),
            start: numbers[1],
            end: numbers[0],
        });
        at = close;
    }
    out
}

pub fn meta_of(node: &NodeInfo) -> Meta {
    Meta {
        id: node.id.to_string(),
        start: node.range.start,
        end: node.range.end,
    }
}

impl Opts {
    pub fn options(self) -> CodegenOptions {
        let base = CodegenOptions::new("demo");
        match self {
            Opts::Plain => base,
            Opts::File => base.with_file("demo.marigold"),
            Opts::Discriminated => base.with_discriminator("ab12"),
            Opts::Hostile => CodegenOptions::new("d\"\u{e9}\\").with_file("f\"\\\u{e9}.mg"),
        }
    }
}
