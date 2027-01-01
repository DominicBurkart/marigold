#![forbid(unsafe_code)]

extern crate proc_macro;
use proc_macro::{Delimiter, Group, TokenStream, TokenTree};

#[cfg(not(feature = "otel"))]
fn generate(
    source: &str,
    _site: &str,
) -> Result<String, marigold_grammar::parser::MarigoldParseError> {
    marigold_grammar::marigold_parse(source)
}

#[cfg(feature = "otel")]
static SITES: marigold_grammar::instrument::SiteRegistry =
    marigold_grammar::instrument::SiteRegistry::new();

#[cfg(feature = "otel")]
fn generate(
    source: &str,
    site: &str,
) -> Result<String, marigold_grammar::parser::MarigoldParseError> {
    let program = std::env::var("CARGO_CRATE_NAME").unwrap_or_else(|_| "marigold".to_string());
    marigold_grammar::marigold_parse_instrumented(source, &SITES.options(source, &program, site))
}

fn call_site() -> String {
    let rendered = format!("{:?}", proc_macro::Span::call_site());
    match rendered.find("bytes(") {
        Some(at) => rendered[at..].to_string(),
        None => rendered,
    }
}

fn is_doc_attribute(tree: &TokenTree) -> bool {
    let TokenTree::Group(group) = tree else {
        return false;
    };
    group.delimiter() == Delimiter::Bracket
        && matches!(
            group.stream().into_iter().next(),
            Some(TokenTree::Ident(ident)) if ident.to_string() == "doc"
        )
}

/// Rust drops `//` comments before a macro sees its body, but turns `///` and `//!`
/// comments into `#[doc = ".."]` attributes. Marigold treats them as comments.
fn without_doc_comments(stream: TokenStream) -> TokenStream {
    let mut out: Vec<TokenTree> = Vec::new();
    for tree in stream {
        if is_doc_attribute(&tree) {
            let bang = matches!(out.last(), Some(TokenTree::Punct(p)) if p.as_char() == '!');
            let hash_at = out.len().checked_sub(1 + usize::from(bang));
            if let Some(at) = hash_at {
                if matches!(&out[at], TokenTree::Punct(p) if p.as_char() == '#') {
                    out.truncate(at);
                    continue;
                }
            }
        }
        out.push(match tree {
            TokenTree::Group(group) => {
                let mut stripped =
                    Group::new(group.delimiter(), without_doc_comments(group.stream()));
                stripped.set_span(group.span());
                TokenTree::Group(stripped)
            }
            other => other,
        });
    }
    out.into_iter().collect()
}

#[proc_macro]
pub fn marigold(item: TokenStream) -> TokenStream {
    let s = without_doc_comments(item).to_string();
    format!(
        "{{\n{}\n}}\n",
        generate(&s, &call_site()).expect("marigold parsing error")
    )
    .parse()
    .unwrap()
}
