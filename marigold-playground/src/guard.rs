use crate::lex::{Token, TokenClass};

pub const MAX_SOURCE_BYTES: usize = 64 * 1024;
pub const MAX_OPENERS: usize = 256;
pub const MAX_UNITS: usize = 4000;
const MAX_COMBINATORIC_CALLS: usize = 16;
const MAX_COMBINATORIC_SIZE_SUM: u64 = 2000;

pub(crate) fn exceeds_structural_limits(source: &str) -> bool {
    let mut openers = 0;
    let mut units = 0;
    let mut in_word = false;
    for c in source.chars() {
        let word = c.is_alphanumeric() || c == '_';
        if !c.is_whitespace() && !(word && in_word) {
            units += 1;
        }
        if matches!(c, '(' | '[' | '{' | '<') {
            openers += 1;
        }
        in_word = word;
    }
    openers > MAX_OPENERS || units > MAX_UNITS
}

pub(crate) fn exceeds_analysis_limits(source: &str, tokens: &[Token]) -> bool {
    let code: Vec<&str> = tokens
        .iter()
        .filter(|t| t.class != TokenClass::Comment)
        .map(|t| &source[t.start..t.end])
        .collect();
    let sizes: Vec<u64> = code
        .windows(3)
        .filter(|w| {
            matches!(
                w[0],
                "combinations" | "permutations" | "permutations_with_replacement"
            ) && w[1] == "("
        })
        .map(|w| w[2].parse().unwrap_or(u64::MAX))
        .collect();
    sizes.len() > MAX_COMBINATORIC_CALLS
        || sizes.iter().fold(0u64, |sum, n| sum.saturating_add(*n)) > MAX_COMBINATORIC_SIZE_SUM
}
