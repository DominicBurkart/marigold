use serde::Serialize;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum TokenClass {
    Keyword,
    Function,
    Type,
    Number,
    String,
    Operator,
    Comment,
    Variable,
    Punctuation,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct Token {
    pub start: usize,
    pub end: usize,
    pub class: TokenClass,
}

const FUNCTIONS: &[&str] = &[
    "ack",
    "ca_file",
    "call",
    "cardinality",
    "cert_files",
    "combinations",
    "consume",
    "consume_records",
    "filter",
    "filter_map",
    "fold",
    "get",
    "keep_first_n",
    "len",
    "map",
    "max",
    "min",
    "offset",
    "ok",
    "ok_or_panic",
    "patch",
    "permutations",
    "permutations_with_replacement",
    "post",
    "produce",
    "publish",
    "put",
    "range",
    "read_file",
    "respond",
    "select_all",
    "send",
    "serve",
    "std",
    "system_roots",
    "timestamp",
    "write_file",
];

const KEYWORDS: &[&str] = &[
    "Self",
    "as",
    "async",
    "await",
    "batch",
    "break",
    "bytes",
    "callers",
    "client_cert",
    "commit",
    "compression",
    "const",
    "continue",
    "crate",
    "csv",
    "default",
    "dyn",
    "earliest",
    "else",
    "end",
    "enum",
    "false",
    "fn",
    "for",
    "group",
    "grpc",
    "gz",
    "gzip",
    "http",
    "idle_timeout",
    "if",
    "impl",
    "in",
    "infer_compression",
    "json",
    "jsonapi",
    "jsonl",
    "kafka",
    "key",
    "latest",
    "let",
    "loop",
    "lz4",
    "manual",
    "match",
    "max_bytes",
    "max_in_flight",
    "max_messages",
    "max_requests",
    "mod",
    "move",
    "mut",
    "net",
    "never",
    "none",
    "parquet",
    "password_env",
    "path",
    "plain",
    "protobuf",
    "pub",
    "ref",
    "request",
    "return",
    "sasl",
    "scram_sha_256",
    "scram_sha_512",
    "self",
    "snappy",
    "start",
    "static",
    "status",
    "std",
    "struct",
    "super",
    "taken",
    "timeout",
    "tls",
    "trait",
    "true",
    "type",
    "unsafe",
    "until",
    "use",
    "username",
    "version",
    "vortex",
    "where",
    "while",
    "zstd",
];

const TYPES: &[&str] = &[
    "bool", "char", "f32", "f64", "i128", "i16", "i32", "i64", "i8", "int", "isize", "str", "u128",
    "u16", "u32", "u64", "u8", "uint", "usize",
];

const COMPOUND_OPERATORS: &[&str] = &[
    "..=", "<<=", ">>=", "->", "=>", "==", "!=", "<=", ">=", "&&", "||", "+=", "-=", "*=", "/=",
    "%=", "^=", "&=", "|=", "<<", ">>", "..",
];

fn word_class(word: &str) -> TokenClass {
    if KEYWORDS.contains(&word) {
        TokenClass::Keyword
    } else if FUNCTIONS.contains(&word) {
        TokenClass::Function
    } else if TYPES.contains(&word)
        || word.starts_with("string_")
        || word.starts_with(char::is_uppercase)
    {
        TokenClass::Type
    } else {
        TokenClass::Variable
    }
}

fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

fn length_while(text: &str, keep: impl Fn(char) -> bool) -> usize {
    text.find(|c: char| !keep(c)).unwrap_or(text.len())
}

fn quoted_length(text: &str) -> usize {
    let mut escaped = false;
    for (i, c) in text.char_indices().skip(1) {
        if escaped {
            escaped = false;
        } else if c == '\\' {
            escaped = true;
        } else if c == '"' {
            return i + 1;
        }
    }
    text.len()
}

fn prefixed_literal_length(text: &str) -> Option<usize> {
    let body = text.strip_prefix(['b', 'c'])?;
    if body.starts_with('"') {
        Some(1 + quoted_length(body))
    } else if body.starts_with('\'') {
        char_literal_length(body).map(|length| 1 + length)
    } else {
        raw_string_length(body).map(|length| 1 + length)
    }
}

fn raw_string_length(text: &str) -> Option<usize> {
    let after_r = text.strip_prefix('r')?;
    let hashes = length_while(after_r, |c| c == '#');
    let body = after_r[hashes..].strip_prefix('"')?;
    let closing = format!("\"{}", &after_r[..hashes]);
    let opening = text.len() - body.len();
    Some(
        body.find(&closing)
            .map_or(text.len(), |i| opening + i + closing.len()),
    )
}

fn char_literal_length(text: &str) -> Option<usize> {
    let body = text.strip_prefix('\'')?;
    let first = body.chars().next()?;
    let closing = if first == '\\' {
        let escaped = 1 + body[1..].chars().next()?.len_utf8();
        escaped + body[escaped..].find(['\'', '\n'])?
    } else if first == '\'' {
        return None;
    } else {
        first.len_utf8()
    };
    body[closing..].starts_with('\'').then_some(closing + 2)
}

pub(crate) fn lex(source: &str) -> Vec<Token> {
    let mut tokens = Vec::new();
    let mut depth = 0usize;
    let mut i = 0;
    while let Some(c) = source[i..].chars().next() {
        let rest = &source[i..];
        let (length, class) = if c.is_whitespace() || c == '\u{feff}' {
            (c.len_utf8(), None)
        } else if rest.starts_with("//") {
            (
                rest.find('\n').unwrap_or(rest.len()),
                Some(TokenClass::Comment),
            )
        } else if let Some(body) = rest.strip_prefix("/*") {
            (
                body.find("*/").map_or(rest.len(), |end| end + 4),
                Some(TokenClass::Comment),
            )
        } else if let Some(length) =
            raw_string_length(rest).or_else(|| prefixed_literal_length(rest))
        {
            (length, Some(TokenClass::String))
        } else if c == '"' {
            (quoted_length(rest), Some(TokenClass::String))
        } else if c == '\'' {
            match char_literal_length(rest) {
                Some(length) => (length, Some(TokenClass::String)),
                None => (1, Some(TokenClass::Punctuation)),
            }
        } else if c.is_ascii_digit() {
            let mut length = length_while(rest, is_word_char);
            let fraction = rest[length..].strip_prefix('.');
            if let Some(fraction) = fraction.filter(|f| f.starts_with(|c: char| c.is_ascii_digit()))
            {
                length += 1 + length_while(fraction, is_word_char);
            }
            (length, Some(TokenClass::Number))
        } else if is_word_char(c) {
            let mut length = length_while(rest, is_word_char);
            while depth == 0
                && rest[length..].starts_with('-')
                && rest[length + 1..].starts_with(is_word_char)
            {
                length += 1 + length_while(&rest[length + 1..], is_word_char);
            }
            (length, Some(word_class(&rest[..length])))
        } else if let Some(operator) = COMPOUND_OPERATORS.iter().find(|o| rest.starts_with(**o)) {
            (operator.len(), Some(TokenClass::Operator))
        } else if "=+-*/%<>!&|^~".contains(c) {
            (1, Some(TokenClass::Operator))
        } else if "()[]{},.;:#?@$\\'".contains(c) {
            if c == '{' {
                depth += 1;
            } else if c == '}' {
                depth = depth.saturating_sub(1);
            }
            (1, Some(TokenClass::Punctuation))
        } else {
            (c.len_utf8(), None)
        };
        if let Some(class) = class {
            tokens.push(Token {
                start: i,
                end: i + length,
                class,
            });
        }
        i += length;
    }
    tokens
}
