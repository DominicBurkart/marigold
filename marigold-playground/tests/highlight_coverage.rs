use marigold_playground::{inspect, TokenClass};

const GRAMMAR: &str = include_str!("../../marigold-grammar/src/marigold.pest");

const NOT_WORDS_OF_THE_LANGUAGE: [(&str, &str); 5] = [
    ("fn_raw_string_literal", "r"),
    // Units: only ever written against a number, as in `30s` or `64kb`.
    ("duration", "ms"),
    ("duration", "s"),
    ("byte_size", "kb"),
    ("byte_size", "mb"),
];

fn words() -> Vec<String> {
    let mut rule = String::new();
    let mut words = Vec::new();
    for line in GRAMMAR.lines() {
        if line.trim_start().starts_with("//") {
            continue;
        }
        if let Some((name, _)) = line.split_once(" = ") {
            if !name.starts_with(' ') {
                rule = name.to_string();
            }
        }
        let mut chars = line.chars();
        while let Some(c) = chars.next() {
            if c != '"' {
                continue;
            }
            let mut literal = String::new();
            while let Some(c) = chars.next() {
                match c {
                    '"' => break,
                    '\\' => {
                        chars.next();
                        literal.push('\\');
                    }
                    c => literal.push(c),
                }
            }
            let word: String = literal
                .chars()
                .take_while(|c| c.is_ascii_alphanumeric() || *c == '_')
                .collect();
            let is_word = word.starts_with(|c: char| c.is_ascii_alphabetic());
            if is_word && !NOT_WORDS_OF_THE_LANGUAGE.contains(&(rule.as_str(), word.as_str())) {
                words.push(word);
            }
        }
    }
    words
}

#[test]
fn every_keyword_and_function_of_the_grammar_has_a_highlight_class() {
    let words = words();
    for expected in [
        "range",
        "ok_or_panic",
        "return",
        "cardinality",
        "compression",
        "usize",
    ] {
        assert!(
            words.iter().any(|w| w == expected),
            "{expected} not extracted"
        );
    }
    for word in &words {
        let tokens = inspect(&format!("{word}(")).tokens;

        assert_eq!((tokens[0].start, tokens[0].end), (0, word.len()), "{word}");
        let bare = inspect(word).tokens[0].class;
        assert!(
            matches!(
                bare,
                TokenClass::Keyword | TokenClass::Function | TokenClass::Type
            ),
            "{word} is highlighted as {bare:?}"
        );
    }
}
