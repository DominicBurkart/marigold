use proc_macro2::{Delimiter, TokenStream, TokenTree};

pub const MAX_SOURCE_BYTES: usize = 64 * 1024;
const MAX_BRACES: usize = 256;
const MAX_BRACKETS: usize = 400;
const MAX_GENERICS: usize = 128;
const MAX_ANGLES: usize = 600;
const MAX_MERGED_STREAMS: usize = 96;
const MAX_CHAIN: usize = 1200;
const MAX_DIGITS: usize = 1000;
const MAX_RUST_DEPTH: usize = 600;
const MAX_COMBINATORIC_CALLS: usize = 16;
const MAX_COMBINATORIC_SIZE_SUM: u64 = 2000;
const MAX_COMBINATORIC_WORK: u64 = 500_000_000;
const MAX_EVALUATED_BITS: u64 = 1 << 20;
const BITS_PER_DIGIT: u64 = 4;

const NESTING_KEYWORDS: &[&str] = &[
    "as", "async", "await", "become", "box", "break", "const", "continue", "dyn", "fn", "impl",
    "in", "let", "move", "mut", "ref", "return", "static", "unsafe", "yield",
];

pub(crate) fn exceeds_source_limits(source: &str) -> bool {
    let (mut braces, mut brackets, mut angles, mut generics) = (0, 0, 0, 0);
    let (mut chain, mut run) = (0, 0);
    let mut numeric = false;
    let mut previous = ' ';
    let mut line_ended = false;
    let mut angle_pending = false;
    for c in source.chars() {
        let word = c.is_alphanumeric() || c == '_';
        if word {
            if run == 0 {
                numeric = c.is_ascii_digit();
            }
            run += 1;
            if numeric && run > MAX_DIGITS {
                return true;
            }
        } else {
            run = 0;
        }
        if c == '\n' {
            line_ended |= previous.is_alphanumeric() || "_)]\"".contains(previous);
        }
        if c.is_whitespace() {
            continue;
        }
        if angle_pending && !c.is_ascii_digit() && c != '=' {
            generics += 1;
        }
        angle_pending = c == '<';
        if line_ended && c.is_alphabetic() {
            chain = 0;
        }
        line_ended = false;
        match c {
            '{' => braces += 1,
            '(' | '[' => brackets += 1,
            '<' => angles += 1,
            _ => {}
        }
        if ",;{}".contains(c) {
            chain = 0;
        } else if !word {
            chain += 1;
            if chain > MAX_CHAIN {
                return true;
            }
        }
        previous = c;
    }
    braces > MAX_BRACES
        || brackets > MAX_BRACKETS
        || generics > MAX_GENERICS
        || angles > MAX_ANGLES
        || source.matches("select_all").count() > MAX_MERGED_STREAMS
}

struct Level {
    tokens: proc_macro2::token_stream::IntoIter,
    chain: usize,
    child: usize,
    deepest: usize,
    after_block: bool,
}

impl Level {
    fn new(stream: TokenStream) -> Self {
        Level {
            tokens: stream.into_iter(),
            chain: 0,
            child: 0,
            deepest: 0,
            after_block: false,
        }
    }

    fn end_segment(&mut self) {
        self.deepest = self.deepest.max(self.chain + self.child);
        self.chain = 0;
        self.child = 0;
    }

    fn take(&mut self, token: &TokenTree) {
        if std::mem::take(&mut self.after_block) {
            let starts_statement = match token {
                TokenTree::Ident(ident) => ident != "else" && ident != "as",
                TokenTree::Punct(punct) => punct.as_char() == '#',
                _ => false,
            };
            if starts_statement {
                self.end_segment();
            }
        }
        match token {
            TokenTree::Punct(punct) => match punct.as_char() {
                ';' | ',' => self.end_segment(),
                ':' | '#' | '\'' => {}
                _ => self.chain += 1,
            },
            TokenTree::Ident(ident) if NESTING_KEYWORDS.iter().any(|keyword| ident == keyword) => {
                self.chain += 1;
            }
            _ => {}
        }
    }
}

pub(crate) fn exceeds_rust_depth(code: &str) -> bool {
    let Ok(stream) = code.parse::<TokenStream>() else {
        return false;
    };
    let mut outer: Vec<Level> = Vec::new();
    let mut level = Level::new(stream);
    loop {
        match level.tokens.next() {
            Some(token) => {
                level.take(&token);
                if let TokenTree::Group(group) = token {
                    level.after_block = group.delimiter() == Delimiter::Brace;
                    outer.push(std::mem::replace(&mut level, Level::new(group.stream())));
                }
            }
            None => {
                level.end_segment();
                let Some(parent) = outer.pop() else {
                    return level.deepest > MAX_RUST_DEPTH;
                };
                let depth = level.deepest;
                level = parent;
                level.chain += 2;
                level.child = level.child.max(depth);
                if level.chain + level.child > MAX_RUST_DEPTH {
                    return true;
                }
            }
        }
    }
}

pub(crate) fn exceeds_analysis_limits(source: &str) -> bool {
    let sizes: Vec<u64> = ["permutations", "combinations"]
        .iter()
        .flat_map(|name| source.match_indices(name))
        .filter_map(|(i, name)| {
            let rest = &source[i + name.len()..];
            let rest = rest.strip_prefix("_with_replacement").unwrap_or(rest);
            let size = rest.trim_start().strip_prefix('(')?.trim_start();
            let digits = size
                .find(|c: char| !c.is_ascii_digit())
                .unwrap_or(size.len());
            (digits > 0).then(|| size[..digits].parse().unwrap_or(u64::MAX))
        })
        .collect();
    let sum = sizes.iter().fold(0u64, |sum, n| sum.saturating_add(*n));
    let uses = source.matches("return").count()
        + source.matches("write_file").count()
        + source.matches("produce").count()
        + source.matches("publish").count()
        + source.matches("respond").count()
        + source.matches('=').count();
    let digits = source
        .split(|c: char| !c.is_ascii_digit())
        .map(str::len)
        .max()
        .unwrap_or(0);
    let bits = sizes
        .iter()
        .fold(BITS_PER_DIGIT * digits.max(1) as u64, |bits, n| {
            bits.saturating_mul((*n).max(1))
        })
        .min(MAX_EVALUATED_BITS);
    sizes.len() > MAX_COMBINATORIC_CALLS
        || sum > MAX_COMBINATORIC_SIZE_SUM
        || sum.saturating_mul(bits).saturating_mul(uses.max(1) as u64) > MAX_COMBINATORIC_WORK
}
