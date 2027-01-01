#![allow(clippy::enum_variant_names)]

use std::collections::BTreeMap;
use std::fmt;
use std::str::FromStr;

/// Implement `PartialOrd` and `Ord` for a type that has an `ordinal()` method.
macro_rules! impl_ord_via_ordinal {
    ($ty:ty) => {
        impl PartialOrd for $ty {
            fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
                Some(self.cmp(other))
            }
        }

        impl Ord for $ty {
            fn cmp(&self, other: &Self) -> std::cmp::Ordering {
                self.ordinal().cmp(&other.ordinal())
            }
        }
    };
}

use num_bigint::BigUint;
use num_traits::{One, Zero};
use pest::Parser;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

use crate::nodes::{InputCount, InputVariability, StreamFunctionKind, TypedExpression};
use crate::sizes::{Resolution, StageResolution};

#[derive(pest_derive::Parser)]
#[grammar = "complexity_notation.pest"]
struct ComplexityNotationParser;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ComplexityClass {
    O1,
    OLogN,
    ON,
    ONLogK(u64),
    ONLogN,
    OPolynomial(u64),
    OCombinatorial(u64),
    OPermutational(u64),
    OFactorial,
    Unknown,
}

impl ComplexityClass {
    fn growth_key(&self) -> (u8, u64, u8, u8, u64) {
        const CONSTANT: u8 = 0;
        const LOGARITHMIC: u8 = 1;
        const FIXED_DEGREE: u8 = 2;
        const FACTORIAL: u8 = 3;
        const UNKNOWN: u8 = 4;
        let of_degree = |degree: u64, variant: u8| {
            let tier = if degree == 0 { CONSTANT } else { FIXED_DEGREE };
            (tier, degree, 0, variant, 0)
        };
        match self {
            ComplexityClass::O1 => (CONSTANT, 0, 0, 0, 0),
            ComplexityClass::OLogN => (LOGARITHMIC, 0, 0, 0, 0),
            ComplexityClass::ON => (FIXED_DEGREE, 1, 0, 0, 0),
            ComplexityClass::ONLogK(k) => (FIXED_DEGREE, 1, 1, 0, *k),
            ComplexityClass::ONLogN => (FIXED_DEGREE, 1, 2, 0, 0),
            ComplexityClass::OPolynomial(k) => of_degree(*k, 1),
            ComplexityClass::OCombinatorial(k) => of_degree(*k, 2),
            ComplexityClass::OPermutational(k) => of_degree(*k, 3),
            ComplexityClass::OFactorial => (FACTORIAL, 0, 0, 0, 0),
            ComplexityClass::Unknown => (UNKNOWN, 0, 0, 0, 0),
        }
    }

    pub fn max(self, other: ComplexityClass) -> ComplexityClass {
        if self >= other {
            self
        } else {
            other
        }
    }
}

impl PartialOrd for ComplexityClass {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

/// Classes are ordered by how fast they grow with the input size `n`, so the greater of two
/// classes is never the slower-growing one. The exception is `O(n log k)` with `k <= 1`, where
/// `log k` is not positive: such a class still ranks above `O(n)` and the degree-1 forms, and
/// orders by `k` against the other `O(n log k)` classes. `C(n,k)`, `n!/(n-k)!` and `n^k` all
/// have degree `k`, so a class of higher degree is greater whichever of the three forms it
/// takes. At equal degree the three grow at the same rate and order as
/// `n^k < C(n,k) < n!/(n-k)!`. Two classes compare equal only when they are the same class.
///
/// ```
/// use marigold_grammar::complexity::ComplexityClass;
///
/// assert!(ComplexityClass::OPolynomial(5) > ComplexityClass::OCombinatorial(2));
/// assert!(ComplexityClass::OPolynomial(3) < ComplexityClass::OCombinatorial(3));
/// assert!(ComplexityClass::OFactorial > ComplexityClass::OPolynomial(1000));
/// assert_ne!(
///     ComplexityClass::ONLogK(1).cmp(&ComplexityClass::ONLogK(2)),
///     std::cmp::Ordering::Equal
/// );
/// ```
impl Ord for ComplexityClass {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.growth_key().cmp(&other.growth_key())
    }
}

impl fmt::Display for ComplexityClass {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ComplexityClass::O1 => write!(f, "O(1)"),
            ComplexityClass::OLogN => write!(f, "O(log(n))"),
            ComplexityClass::ON => write!(f, "O(n)"),
            ComplexityClass::ONLogK(k) => write!(f, "O(n*log({k}))"),
            ComplexityClass::ONLogN => write!(f, "O(n*log(n))"),
            ComplexityClass::OPolynomial(k) => write!(f, "O(n^{k})"),
            ComplexityClass::OCombinatorial(k) => write!(f, "O(C(n,{k}))"),
            ComplexityClass::OPermutational(k) => write!(f, "O(n!/(n-{k})!)"),
            ComplexityClass::OFactorial => write!(f, "O(n!)"),
            ComplexityClass::Unknown => write!(f, "O(?)"),
        }
    }
}

impl FromStr for ComplexityClass {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        ComplexityNotationParser::parse(Rule::simple_complexity, s)
            .map_err(|e| format!("Invalid complexity notation: {e}"))?;

        if let Some(rest) = s.strip_prefix("O(n!/(n-") {
            if let Some(num_str) = rest.strip_suffix(")!)") {
                let k: u64 = num_str
                    .parse()
                    .map_err(|_| format!("Invalid permutation argument: {num_str}"))?;
                return Ok(ComplexityClass::OPermutational(k));
            }
        }
        if let Some(rest) = s.strip_prefix("O(n^") {
            if let Some(num_str) = rest.strip_suffix(')') {
                let k: u64 = num_str
                    .parse()
                    .map_err(|_| format!("Invalid exponent: {num_str}"))?;
                return Ok(ComplexityClass::OPolynomial(k));
            }
        }
        if let Some(rest) = s.strip_prefix("O(n*log(") {
            if let Some(num_str) = rest.strip_suffix("))") {
                if num_str == "n" {
                    return Ok(ComplexityClass::ONLogN);
                }
                let k: u64 = num_str
                    .parse()
                    .map_err(|_| format!("Invalid log argument: {num_str}"))?;
                return Ok(ComplexityClass::ONLogK(k));
            }
        }
        if let Some(rest) = s.strip_prefix("O(C(n,") {
            if let Some(num_str) = rest.strip_suffix("))") {
                let k: u64 = num_str
                    .parse()
                    .map_err(|_| format!("Invalid combination argument: {num_str}"))?;
                return Ok(ComplexityClass::OCombinatorial(k));
            }
        }

        match s {
            "O(1)" => Ok(ComplexityClass::O1),
            "O(log(n))" => Ok(ComplexityClass::OLogN),
            "O(n)" => Ok(ComplexityClass::ON),
            "O(n!)" => Ok(ComplexityClass::OFactorial),
            "O(?)" => Ok(ComplexityClass::Unknown),
            _ => Err(format!("Could not classify complexity expression: {s}")),
        }
    }
}

impl ComplexityClass {
    fn fmt_inner(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ComplexityClass::O1 => write!(f, "1"),
            ComplexityClass::OLogN => write!(f, "log(n)"),
            ComplexityClass::ON => write!(f, "n"),
            ComplexityClass::ONLogK(k) => write!(f, "n*log({k})"),
            ComplexityClass::ONLogN => write!(f, "n*log(n)"),
            ComplexityClass::OPolynomial(k) => write!(f, "n^{k}"),
            ComplexityClass::OCombinatorial(k) => write!(f, "C(n,{k})"),
            ComplexityClass::OPermutational(k) => write!(f, "n!/(n-{k})!"),
            ComplexityClass::OFactorial => write!(f, "n!"),
            ComplexityClass::Unknown => write!(f, "?"),
        }
    }
}

impl Serialize for ComplexityClass {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        serializer.serialize_str(&self.to_string())
    }
}

impl<'de> Deserialize<'de> for ComplexityClass {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let s = String::deserialize(deserializer)?;
        ComplexityClass::from_str(&s).map_err(serde::de::Error::custom)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExactComplexity {
    terms: BTreeMap<ComplexityClass, u64>,
}

impl ExactComplexity {
    pub fn new() -> Self {
        ExactComplexity {
            terms: BTreeMap::new(),
        }
    }

    pub fn add_work(&mut self, class: ComplexityClass, count: u64) {
        *self.terms.entry(class).or_insert(0) += count;
    }

    pub fn merge(&mut self, other: &ExactComplexity) {
        for (class, count) in &other.terms {
            *self.terms.entry(class.clone()).or_insert(0) += count;
        }
    }

    pub fn simplified(&self) -> ComplexityClass {
        self.terms
            .keys()
            .max()
            .cloned()
            .unwrap_or(ComplexityClass::O1)
    }

    pub fn is_empty(&self) -> bool {
        self.terms.is_empty()
    }
}

impl Default for ExactComplexity {
    fn default() -> Self {
        Self::new()
    }
}

impl fmt::Display for ExactComplexity {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.terms.is_empty() {
            return write!(f, "O(1)");
        }

        let has_higher = self.terms.keys().any(|k| *k > ComplexityClass::O1);
        let terms_desc: Vec<_> = self
            .terms
            .iter()
            .rev()
            .filter(|(class, _)| !has_higher || **class != ComplexityClass::O1)
            .collect();

        if terms_desc.is_empty() {
            return write!(f, "O(1)");
        }

        write!(f, "O(")?;
        for (i, (class, coeff)) in terms_desc.iter().enumerate() {
            if i > 0 {
                write!(f, " + ")?;
            }
            if **class == ComplexityClass::O1 {
                write!(f, "{coeff}")?;
            } else if **coeff == 1 {
                class.fmt_inner(f)?;
            } else {
                write!(f, "{coeff}")?;
                class.fmt_inner(f)?;
            }
        }
        write!(f, ")")
    }
}

impl FromStr for ExactComplexity {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if let Ok(simple) = ComplexityClass::from_str(s) {
            let mut ec = ExactComplexity::new();
            ec.add_work(simple, 1);
            return Ok(ec);
        }

        let pairs = ComplexityNotationParser::parse(Rule::exact_complexity, s)
            .map_err(|e| format!("Invalid exact complexity notation: {e}"))?;

        let mut ec = ExactComplexity::new();

        for pair in pairs {
            if pair.as_rule() != Rule::exact_complexity {
                continue;
            }
            for inner in pair.into_inner() {
                if inner.as_rule() != Rule::exact_expr {
                    continue;
                }
                for term in inner.into_inner() {
                    if term.as_rule() != Rule::exact_term {
                        continue;
                    }
                    let mut coeff: u64 = 1;
                    let mut class = ComplexityClass::O1;
                    for part in term.into_inner() {
                        match part.as_rule() {
                            Rule::coefficient => {
                                coeff = part
                                    .as_str()
                                    .parse()
                                    .map_err(|_| "Invalid coefficient".to_string())?;
                            }
                            Rule::base_complexity | Rule::base_complexity_non_constant => {
                                class = parse_base_complexity(part.as_str())?;
                            }
                            Rule::constant_term => {
                                coeff = part
                                    .as_str()
                                    .parse()
                                    .map_err(|_| "Invalid constant".to_string())?;
                                class = ComplexityClass::O1;
                            }
                            _ => {}
                        }
                    }
                    ec.add_work(class, coeff);
                }
            }
        }

        Ok(ec)
    }
}

impl Serialize for ExactComplexity {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        serializer.serialize_str(&self.to_string())
    }
}

impl<'de> Deserialize<'de> for ExactComplexity {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let s = String::deserialize(deserializer)?;
        ExactComplexity::from_str(&s).map_err(serde::de::Error::custom)
    }
}

fn parse_base_complexity(s: &str) -> Result<ComplexityClass, String> {
    if let Some(rest) = s.strip_prefix("n!/(n-") {
        if let Some(num_str) = rest.strip_suffix(")!") {
            let k: u64 = num_str
                .parse()
                .map_err(|_| format!("Invalid permutation argument: {num_str}"))?;
            return Ok(ComplexityClass::OPermutational(k));
        }
    }
    if let Some(rest) = s.strip_prefix("n^") {
        let k: u64 = rest
            .parse()
            .map_err(|_| format!("Invalid exponent: {rest}"))?;
        return Ok(ComplexityClass::OPolynomial(k));
    }
    if let Some(rest) = s.strip_prefix("n*log(") {
        if let Some(num_str) = rest.strip_suffix(')') {
            if num_str == "n" {
                return Ok(ComplexityClass::ONLogN);
            }
            let k: u64 = num_str
                .parse()
                .map_err(|_| format!("Invalid log argument: {num_str}"))?;
            return Ok(ComplexityClass::ONLogK(k));
        }
    }
    if let Some(rest) = s.strip_prefix("C(n,") {
        if let Some(num_str) = rest.strip_suffix(')') {
            let k: u64 = num_str
                .parse()
                .map_err(|_| format!("Invalid combination argument: {num_str}"))?;
            return Ok(ComplexityClass::OCombinatorial(k));
        }
    }
    match s {
        "1" => Ok(ComplexityClass::O1),
        "log(n)" => Ok(ComplexityClass::OLogN),
        "n" => Ok(ComplexityClass::ON),
        "n!" => Ok(ComplexityClass::OFactorial),
        "?" => Ok(ComplexityClass::Unknown),
        _ => Err(format!("Could not classify base complexity: {s}")),
    }
}

/// The name of an input size: an ASCII letter or underscore followed by ASCII letters, digits or
/// underscores. It prints as `$name` inside a [`Symbolic`].
///
/// ```
/// use marigold_grammar::complexity::SizeName;
///
/// assert_eq!(SizeName::new("rows_2").unwrap().as_str(), "rows_2");
/// assert!(SizeName::new("2rows").is_err());
/// assert!("a-b".parse::<SizeName>().is_err());
/// ```
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SizeName(String);

/// A string that [`SizeName::new`] rejected.
///
/// ```
/// use marigold_grammar::complexity::SizeName;
///
/// let error = SizeName::new("2rows").unwrap_err();
/// assert_eq!(error.name(), "2rows");
/// assert!(error.to_string().starts_with("\"2rows\" is not a valid size name"));
/// ```
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct InvalidSizeName(String);

impl InvalidSizeName {
    /// The rejected name, as given.
    pub fn name(&self) -> &str {
        &self.0
    }
}

impl fmt::Display for InvalidSizeName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{:?} is not a valid size name: use an ASCII letter or underscore followed by letters, digits or underscores",
            self.0
        )
    }
}

impl std::error::Error for InvalidSizeName {}

impl SizeName {
    /// Validates `name`, which is given without the `$` sigil.
    ///
    /// ```
    /// use marigold_grammar::complexity::SizeName;
    ///
    /// assert!(SizeName::new("_n").is_ok());
    /// assert!(SizeName::new("").is_err());
    /// assert!(SizeName::new("$n").is_err());
    /// assert!(SizeName::new("n\u{e9}").is_err());
    /// ```
    pub fn new(name: &str) -> Result<SizeName, InvalidSizeName> {
        let mut chars = name.chars();
        let valid = match chars.next() {
            Some(first) if first.is_ascii_alphabetic() || first == '_' => {
                chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
            }
            _ => false,
        };
        if valid {
            Ok(SizeName(name.to_string()))
        } else {
            Err(InvalidSizeName(name.to_string()))
        }
    }

    /// The name without the `$` sigil.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeName, Symbolic};
    ///
    /// let rows = SizeName::new("rows").unwrap();
    /// assert_eq!(rows.as_str(), "rows");
    /// assert_eq!(Symbolic::Param(rows).to_string(), "$rows");
    /// ```
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl fmt::Display for SizeName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl FromStr for SizeName {
    type Err = InvalidSizeName;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        SizeName::new(s)
    }
}

/// Item counts for named sizes, used to evaluate a [`Symbolic`].
///
/// ```
/// use marigold_grammar::complexity::{SizeBindings, SizeName, Symbolic};
/// use num_bigint::BigUint;
///
/// let mut bindings = SizeBindings::new();
/// bindings.insert(SizeName::new("n").unwrap(), BigUint::from(5u32));
/// let permutations: Symbolic = "P($n, 2)".parse().unwrap();
/// assert_eq!(permutations.evaluate(&bindings), Some(BigUint::from(20u32)));
/// ```
pub type SizeBindings = BTreeMap<SizeName, BigUint>;

#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum Symbolic {
    Constant(BigUint),
    /// The size of an input bound to this name, printed and parsed as `$name`.
    Param(SizeName),
    Unknown,
    Filtered(Box<Symbolic>),
    Permutations {
        n: Box<Symbolic>,
        k: u64,
    },
    PermutationsWithReplacement {
        n: Box<Symbolic>,
        k: u64,
    },
    Combinations {
        n: Box<Symbolic>,
        k: u64,
    },
    Min(Box<Symbolic>, Box<Symbolic>),
    Sum(Vec<Symbolic>),
    /// The product of its parts, printed and parsed as `$n * $m`. No stream function produces
    /// one yet. [`Symbolic::product`] builds one in its simplest form.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeBindings, SizeName, Symbolic};
    /// use num_bigint::BigUint;
    ///
    /// let pairs: Symbolic = "$n * $m".parse().unwrap();
    /// assert!(matches!(&pairs, Symbolic::Product(parts) if parts.len() == 2));
    /// let bindings = SizeBindings::from([
    ///     (SizeName::new("n").unwrap(), BigUint::from(4u32)),
    ///     (SizeName::new("m").unwrap(), BigUint::from(6u32)),
    /// ]);
    /// assert_eq!(pairs.evaluate(&bindings), Some(BigUint::from(24u32)));
    /// assert_eq!(pairs.to_string(), "$n * $m");
    /// ```
    Product(Vec<Symbolic>),
    /// A constant raised to a count, printed and parsed as `2^$n`. The exponent is bare when it
    /// is a size, `?`, `P`, `C` or `min` and parenthesised otherwise, so `2^(3)` is an
    /// exponential while `2^3` is a power. No stream function produces one yet.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeBindings, SizeName, Symbolic};
    /// use num_bigint::BigUint;
    ///
    /// let subsets: Symbolic = "2^$n".parse().unwrap();
    /// assert!(matches!(&subsets, Symbolic::Exponential { base, .. } if base.get() == 2));
    /// let at_ten = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(10u32))]);
    /// assert_eq!(subsets.evaluate(&at_ten), Some(BigUint::from(1024u32)));
    /// assert_eq!(subsets.to_string(), "2^$n");
    /// ```
    Exponential {
        base: std::num::NonZeroU64,
        exponent: Box<Symbolic>,
    },
    /// The factorial of a count, printed and parsed as `$n!`. No stream function produces one
    /// yet.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeBindings, SizeName, Symbolic};
    /// use num_bigint::BigUint;
    ///
    /// let orderings: Symbolic = "$n!".parse().unwrap();
    /// assert!(matches!(&orderings, Symbolic::Factorial(_)));
    /// let at_five = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(5u32))]);
    /// assert_eq!(orderings.evaluate(&at_five), Some(BigUint::from(120u32)));
    /// assert_eq!(orderings.to_string(), "$n!");
    /// ```
    Factorial(Box<Symbolic>),
}

impl Symbolic {
    /// The deepest tree that [`Symbolic::from_str`](FromStr::from_str) builds, counted in
    /// edges from the root to the farthest leaf: a number, `$n` or `?` is 0 deep, and each
    /// `min`, `P`, `C`, `≤`, `^k`, `c^`, `!`, sum and product adds one level above what it
    /// contains. A grouping parenthesis adds none: `($a + $b) * $c` is 2 deep. A `^k` after a closing
    /// parenthesis sits on top of everything inside it, so `P(P(1, 2)^2, 2)^2` is 4 deep. A
    /// linear scan of the string computes this depth before anything is parsed, and a deeper
    /// string is an error, so every recursive operation on a parsed value (`Display`,
    /// evaluation, `Clone`, `Drop`) stays shallow.
    ///
    /// The parser itself recurses once per parenthesis and once per `≤` prefix. The scan also
    /// rejects a string whose open parentheses (of `min`, `P`, `C` or grouping), counted as 3
    /// each, plus the `≤` prefixes on the current path exceed this limit, so parentheses nest
    /// at most 20 levels and `≤` prefixes at most 60. In a 2 MiB thread of a debug build,
    /// without this limit, parsing a string and then printing, evaluating and cloning the value
    /// overflowed at 104 nested `min(1, 1 + 2 * .. )^2`, 104 nested `≤(1 + 2 * .. )^2`, 281
    /// nested `P(` and 643 nested `≤`, and `Display` of a power chain overflowed at about 1,600
    /// carets. The accepted strings that need the most stack were measured at about 400 KiB
    /// for 20 nested `2^(1 + 2 * .. )`, 340 KiB for 20 nested `(1 + 2 * .. )^2`, 305 KiB for 15
    /// nested `≤(1 + 2 * .. )^2`, 250 KiB for 20 nested `( .. )!`, 225 KiB for 20 nested `2^(`
    /// and 220 KiB for 20 nested `P(`, so every shape keeps more than three quarters of a 2 MiB
    /// debug thread, and more in a release build.
    ///
    /// The analyzer prints at most 3 levels for every program in the repository's corpus. Its
    /// output does not parse back exactly when the printed tree is more than 60 levels deep or
    /// a path costs more than 60 (3 per `min`, `P`, `C` or printed grouping parenthesis, 1 per
    /// `≤`): for example `5` followed by 61 `^2`, or 15 nested `P(` around 16 `≤`.
    ///
    /// ```
    /// use marigold_grammar::complexity::Symbolic;
    ///
    /// assert_eq!(Symbolic::MAX_NOTATION_DEPTH, 60);
    /// let powers = |d: usize| format!("1{}", "^2".repeat(d));
    /// assert!(powers(60).parse::<Symbolic>().is_ok());
    /// assert!(powers(61).parse::<Symbolic>().unwrap_err().contains("nested more than 60"));
    ///
    /// let carried = |d: usize| format!("P(P(1, 2)^2, 2)^2{}", "^2".repeat(d));
    /// assert!(carried(56).parse::<Symbolic>().is_ok());
    /// assert!(carried(57).parse::<Symbolic>().is_err());
    ///
    /// let nested = |d: usize| format!("{}$n{}", "P(".repeat(d), ", 2)".repeat(d));
    /// assert!(nested(20).parse::<Symbolic>().is_ok());
    /// assert!(nested(21).parse::<Symbolic>().is_err());
    ///
    /// let multiplied = |d: usize| format!("{} * $n", powers(d));
    /// assert!(multiplied(59).parse::<Symbolic>().is_ok());
    /// assert!(multiplied(60).parse::<Symbolic>().is_err());
    ///
    /// let grouped = |d: usize| format!("{}{}{}", "(".repeat(d), powers(60), ")".repeat(d));
    /// assert!(grouped(20).parse::<Symbolic>().is_ok());
    /// assert!(grouped(21).parse::<Symbolic>().is_err());
    /// ```
    pub const MAX_NOTATION_DEPTH: usize = 60;

    /// The product of `parts` in its simplest form: nested products are flattened into one,
    /// parts equal to the constant 1 are dropped, a single remaining part is returned as it is,
    /// and no remaining part gives the constant 1. Nothing else is simplified, so a constant 0
    /// and a sum are kept as parts.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeName, Symbolic};
    /// use num_bigint::BigUint;
    ///
    /// let size = |name: &str| Symbolic::Param(SizeName::new(name).unwrap());
    /// let number = |v: u32| Symbolic::Constant(BigUint::from(v));
    ///
    /// let nested = Symbolic::Product(vec![size("m"), number(1), size("k")]);
    /// let flat = Symbolic::product(vec![size("n"), nested]);
    /// assert_eq!(flat, Symbolic::Product(vec![size("n"), size("m"), size("k")]));
    /// assert_eq!(flat.to_string(), "$n * $m * $k");
    ///
    /// assert_eq!(Symbolic::product(vec![number(1), size("n")]), size("n"));
    /// assert_eq!(Symbolic::product(vec![]), number(1));
    /// assert_eq!(Symbolic::product(vec![number(0), size("n")]).to_string(), "0 * $n");
    /// ```
    pub fn product(parts: Vec<Symbolic>) -> Symbolic {
        fn flatten(parts: Vec<Symbolic>, flat: &mut Vec<Symbolic>) {
            for part in parts {
                match part {
                    Symbolic::Product(inner) => flatten(inner, flat),
                    Symbolic::Constant(v) if v.is_one() => {}
                    other => flat.push(other),
                }
            }
        }
        let mut flat = Vec::new();
        flatten(parts, &mut flat);
        match flat.len() {
            0 => Symbolic::Constant(BigUint::one()),
            1 => flat.remove(0),
            _ => Symbolic::Product(flat),
        }
    }

    pub fn try_evaluate(&self) -> Option<BigUint> {
        self.evaluate(&SizeBindings::new())
    }

    /// The exact item count under `bindings`, or `None` when an unbound size or an unknown or
    /// filtered part makes it unknowable. A count is also `None` when its size estimate exceeds
    /// 2^20 bits: `bits(n) × k` for `n^k` and `P(n, k)`, `bits(n) × min(k, n - k)` for `C(n, k)`,
    /// `bits(c) × x` for `c^x`, `bits(x) × x` for `x!`, and the sum of the parts' bit lengths for
    /// a product, after a part equal to 0 has made the product 0. The estimate bounds every
    /// intermediate value, so memory stays bounded for any input. For a power, exponential,
    /// permutation, factorial or combination it can exceed the true size by up to a factor of two
    /// (`3^524289` is about 831,000 bits and is not computed). For a product it can exceed it by
    /// one bit per part, so a product of very many ones is refused. Time is not bounded: it grows
    /// with the number of
    /// multiplications, about `k` per term, so a string of many large terms can take seconds.
    /// `k` above `u32::MAX` never reaches the arithmetic, so it is never truncated.
    ///
    /// In the default analysis a single stage reaches the cap only near its edge (for example
    /// `range(0, 1000000).permutations(52429)` or
    /// `range(0, 3).permutations_with_replacement(524289)`), but two chained combinatorial stages with `k` of a few hundred commonly do:
    /// `range(0, 1000000).combinations(300).combinations(300)`,
    /// `range(0, 10).permutations_with_replacement(1000).permutations(1000)` (`P(10^1000, 1000)`)
    /// or `range(0, 1000).permutations(500).permutations(500)`. Such a count prints as its
    /// expression instead of a number and its stage resolutions evaluate to `None`; the cost
    /// classes do not change, because whether a count is constant is decided from its structure,
    /// not by evaluating it.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeBindings, SizeName, Symbolic};
    /// use num_bigint::BigUint;
    ///
    /// let capped: Symbolic = "min(C($n, 2), 5)".parse().unwrap();
    /// let at = |n: u32| SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))]);
    /// assert_eq!(capped.evaluate(&at(3)), Some(BigUint::from(3u32)));
    /// assert_eq!(capped.evaluate(&at(4)), Some(BigUint::from(5u32)));
    /// assert_eq!(capped.evaluate(&SizeBindings::new()), None);
    ///
    /// let filtered: Symbolic = "\u{2264}$n".parse().unwrap();
    /// assert_eq!(filtered.evaluate(&at(3)), None);
    /// ```
    pub fn evaluate(&self, bindings: &SizeBindings) -> Option<BigUint> {
        match self {
            Symbolic::Constant(v) => Some(v.clone()),
            Symbolic::Param(name) => bindings.get(name).cloned(),
            Symbolic::Unknown => None,
            Symbolic::Filtered(_) => None,
            Symbolic::Permutations { n, k } => {
                let n_val = n.evaluate(bindings)?;
                falling_factorial(&n_val, *k)
            }
            Symbolic::PermutationsWithReplacement { n, k } => {
                let n_val = n.evaluate(bindings)?;
                power(&n_val, *k)
            }
            Symbolic::Combinations { n, k } => {
                let n_val = n.evaluate(bindings)?;
                binomial(&n_val, *k)
            }
            Symbolic::Min(a, b) => {
                let a_val = a.evaluate(bindings)?;
                let b_val = b.evaluate(bindings)?;
                Some(a_val.min(b_val))
            }
            Symbolic::Sum(parts) => {
                let mut total = BigUint::zero();
                for part in parts {
                    total += part.evaluate(bindings)?;
                }
                Some(total)
            }
            Symbolic::Product(parts) => multiply(parts.iter().map(|part| part.evaluate(bindings))),
            Symbolic::Exponential { base, exponent } => {
                let e = u64::try_from(exponent.evaluate(bindings)?);
                match e {
                    Ok(e) => power(&BigUint::from(base.get()), e),
                    Err(_) => (base.get() == 1).then(BigUint::one),
                }
            }
            Symbolic::Factorial(inner) => {
                let n = inner.evaluate(bindings)?;
                falling_factorial(&n, u64::try_from(&n).ok()?)
            }
        }
    }

    pub fn classify_as_time(&self) -> ComplexityClass {
        match self {
            Symbolic::Permutations { n, k }
            | Symbolic::PermutationsWithReplacement { n, k }
            | Symbolic::Combinations { n, k }
                if *k > 0 && has_unclassified_growth(n) =>
            {
                ComplexityClass::Unknown
            }
            Symbolic::Constant(_) | Symbolic::Param(_) => ComplexityClass::O1,
            Symbolic::Unknown => ComplexityClass::Unknown,
            Symbolic::Filtered(inner) => inner.classify_as_time(),
            Symbolic::Permutations { k, .. } => ComplexityClass::OPermutational(*k),
            Symbolic::PermutationsWithReplacement { k, .. } => ComplexityClass::OPolynomial(*k),
            Symbolic::Combinations { k, .. } => ComplexityClass::OCombinatorial(*k),
            Symbolic::Min(a, _) => a.classify_as_time(),
            Symbolic::Sum(parts) => {
                let mut max_class = ComplexityClass::O1;
                for part in parts {
                    let c = part.classify_as_time();
                    if c > max_class {
                        max_class = c;
                    }
                }
                max_class
            }
            Symbolic::Product(parts) => product_time_class(parts),
            Symbolic::Exponential { .. } if is_constant_count(self) => ComplexityClass::O1,
            Symbolic::Exponential { .. } => ComplexityClass::Unknown,
            Symbolic::Factorial(_) if is_constant_count(self) => ComplexityClass::O1,
            Symbolic::Factorial(inner) if is_bare_size(inner) => ComplexityClass::OFactorial,
            Symbolic::Factorial(_) => ComplexityClass::Unknown,
        }
    }

    pub fn contains_unknown(&self) -> bool {
        match self {
            Symbolic::Unknown => true,
            Symbolic::Constant(_) | Symbolic::Param(_) => false,
            Symbolic::Filtered(inner) => inner.contains_unknown(),
            Symbolic::Permutations { n, .. }
            | Symbolic::PermutationsWithReplacement { n, .. }
            | Symbolic::Combinations { n, .. } => n.contains_unknown(),
            Symbolic::Min(a, b) => a.contains_unknown() || b.contains_unknown(),
            Symbolic::Sum(parts) | Symbolic::Product(parts) => {
                parts.iter().any(|p| p.contains_unknown())
            }
            Symbolic::Exponential { exponent: n, .. } | Symbolic::Factorial(n) => {
                n.contains_unknown()
            }
        }
    }

    pub fn upper_bound(&self) -> Option<BigUint> {
        self.upper_bound_with(&SizeBindings::new())
    }

    /// An upper bound on the item count under `bindings`: like [`Symbolic::evaluate`], except a
    /// filtered part contributes the bound of what it filters.
    ///
    /// ```
    /// use marigold_grammar::complexity::{SizeBindings, SizeName, Symbolic};
    /// use num_bigint::BigUint;
    ///
    /// let filtered: Symbolic = "\u{2264}$n".parse().unwrap();
    /// let bindings = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(5u32))]);
    /// assert_eq!(filtered.evaluate(&bindings), None);
    /// assert_eq!(filtered.upper_bound_with(&bindings), Some(BigUint::from(5u32)));
    /// assert_eq!(filtered.upper_bound_with(&SizeBindings::new()), None);
    /// ```
    pub fn upper_bound_with(&self, bindings: &SizeBindings) -> Option<BigUint> {
        match self {
            Symbolic::Constant(v) => Some(v.clone()),
            Symbolic::Param(name) => bindings.get(name).cloned(),
            Symbolic::Unknown => None,
            Symbolic::Filtered(inner) => inner.upper_bound_with(bindings),
            Symbolic::Permutations { n, k } => {
                let n_val = n.upper_bound_with(bindings)?;
                falling_factorial(&n_val, *k)
            }
            Symbolic::PermutationsWithReplacement { n, k } => {
                let n_val = n.upper_bound_with(bindings)?;
                power(&n_val, *k)
            }
            Symbolic::Combinations { n, k } => {
                let n_val = n.upper_bound_with(bindings)?;
                binomial(&n_val, *k)
            }
            Symbolic::Min(a, b) => {
                match (a.upper_bound_with(bindings), b.upper_bound_with(bindings)) {
                    (Some(av), Some(bv)) => Some(av.min(bv)),
                    (Some(v), None) | (None, Some(v)) => Some(v),
                    (None, None) => None,
                }
            }
            Symbolic::Sum(parts) => {
                let mut total = BigUint::zero();
                for part in parts {
                    total += part.upper_bound_with(bindings)?;
                }
                Some(total)
            }
            Symbolic::Product(parts) => {
                multiply(parts.iter().map(|part| part.upper_bound_with(bindings)))
            }
            Symbolic::Exponential { base, exponent } => {
                let e = u64::try_from(exponent.upper_bound_with(bindings)?);
                match e {
                    Ok(e) => power(&BigUint::from(base.get()), e),
                    Err(_) => (base.get() == 1).then(BigUint::one),
                }
            }
            Symbolic::Factorial(inner) => {
                let n = inner.upper_bound_with(bindings)?;
                falling_factorial(&n, u64::try_from(&n).ok()?)
            }
        }
    }

    pub fn classify_as_cardinality(&self) -> Cardinality {
        if self.contains_unknown() {
            return Cardinality::Unknown;
        }
        match self.try_evaluate() {
            Some(v) => Cardinality::Exact(v),
            None => Cardinality::Bounded(self.clone()),
        }
    }
}

impl fmt::Display for Symbolic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Symbolic::Constant(v) => write!(f, "{v}"),
            Symbolic::Param(name) => write!(f, "${name}"),
            Symbolic::Unknown => write!(f, "?"),
            Symbolic::Filtered(inner) => match **inner {
                Symbolic::Sum(_) | Symbolic::Product(_) => write!(f, "\u{2264}({inner})"),
                _ => write!(f, "\u{2264}{inner}"),
            },
            Symbolic::Permutations { n, k } => write!(f, "P({n}, {k})"),
            Symbolic::PermutationsWithReplacement { n, k } => match **n {
                Symbolic::Sum(_) | Symbolic::Product(_) | Symbolic::Exponential { .. } => {
                    write!(f, "({n})^{k}")
                }
                Symbolic::Filtered(_) if filters_an_exponential(n) => write!(f, "({n})^{k}"),
                _ => write!(f, "{n}^{k}"),
            },
            Symbolic::Combinations { n, k } => write!(f, "C({n}, {k})"),
            Symbolic::Min(a, b) => write!(f, "min({a}, {b})"),
            Symbolic::Sum(parts) => {
                let strs: Vec<String> = parts.iter().map(|p| p.to_string()).collect();
                write!(f, "{}", strs.join(" + "))
            }
            Symbolic::Product(parts) => {
                let strs: Vec<String> = parts
                    .iter()
                    .map(|p| match p {
                        Symbolic::Sum(_) | Symbolic::Product(_) => format!("({p})"),
                        _ => p.to_string(),
                    })
                    .collect();
                write!(f, "{}", strs.join(" * "))
            }
            Symbolic::Exponential { base, exponent } => match **exponent {
                Symbolic::Param(_)
                | Symbolic::Unknown
                | Symbolic::Permutations { .. }
                | Symbolic::Combinations { .. }
                | Symbolic::Min(..) => write!(f, "{base}^{exponent}"),
                _ => write!(f, "{base}^({exponent})"),
            },
            Symbolic::Factorial(inner) => match **inner {
                Symbolic::Constant(_)
                | Symbolic::Param(_)
                | Symbolic::Unknown
                | Symbolic::Permutations { .. }
                | Symbolic::Combinations { .. }
                | Symbolic::Min(..) => write!(f, "{inner}!"),
                _ => write!(f, "({inner})!"),
            },
        }
    }
}

const PARENTHESIS_STACK_COST: usize = 3;

#[derive(Default)]
struct NotationFrame {
    levels: usize,
    deepest_part: usize,
    parts: usize,
    deepest_factor: usize,
    factors: usize,
    deepest_argument: usize,
    filters: usize,
    base: usize,
    powers: usize,
}

impl NotationFrame {
    fn term(&self) -> usize {
        self.filters + self.base + self.powers
    }

    fn end_factor(&mut self) {
        self.deepest_factor = self.deepest_factor.max(self.term());
        self.factors += 1;
        self.filters = 0;
        self.base = 0;
        self.powers = 0;
    }

    fn end_term(&mut self) {
        self.end_factor();
        let product = self.deepest_factor + usize::from(self.factors > 1);
        self.deepest_part = self.deepest_part.max(product);
        self.parts += 1;
        self.deepest_factor = 0;
        self.factors = 0;
    }

    fn end_expression(&mut self) -> usize {
        self.end_term();
        let depth = self.deepest_part + usize::from(self.parts > 1);
        self.deepest_part = 0;
        self.parts = 0;
        depth
    }
}

fn notation_depth_error(s: &str) -> Option<String> {
    let limit = Symbolic::MAX_NOTATION_DEPTH;
    let too_deep = || {
        Some(format!(
            "Invalid symbolic notation: notation nested more than {limit} levels"
        ))
    };
    let mut frames = vec![NotationFrame::default()];
    let mut costs: Vec<(usize, usize)> = Vec::new();
    let mut cost = 0usize;
    let mut cost_at_term_start = 0usize;
    let mut enclosing = 0usize;
    let mut previous = ' ';
    for ch in s.chars() {
        match ch {
            '(' => {
                let levels = usize::from(matches!(previous, 'n' | 'P' | 'C'));
                enclosing += levels;
                frames.push(NotationFrame {
                    levels,
                    ..NotationFrame::default()
                });
                costs.push((cost, cost_at_term_start));
                cost += PARENTHESIS_STACK_COST;
                cost_at_term_start = cost;
            }
            ')' => {
                if frames.len() > 1 {
                    if let Some(mut inner) = frames.pop() {
                        let argument = inner.end_expression();
                        let depth = inner.levels + inner.deepest_argument.max(argument);
                        enclosing -= inner.levels;
                        if let Some(outer) = frames.last_mut() {
                            outer.base = depth;
                        }
                    }
                }
                if let Some((outer_cost, outer_start)) = costs.pop() {
                    cost = outer_cost;
                    cost_at_term_start = outer_start;
                }
            }
            ',' => {
                if let Some(frame) = frames.last_mut() {
                    let argument = frame.end_expression();
                    frame.deepest_argument = frame.deepest_argument.max(argument);
                }
                cost = cost_at_term_start;
            }
            '+' => {
                if let Some(frame) = frames.last_mut() {
                    frame.end_term();
                }
                cost = cost_at_term_start;
            }
            '*' => {
                if let Some(frame) = frames.last_mut() {
                    frame.end_factor();
                }
                cost = cost_at_term_start;
            }
            '^' | '!' => {
                if let Some(frame) = frames.last_mut() {
                    frame.powers += 1;
                }
            }
            '\u{2264}' => {
                if let Some(frame) = frames.last_mut() {
                    frame.filters += 1;
                }
                cost += 1;
            }
            _ => {}
        }
        previous = ch;
        let current = frames.last().map_or(0, NotationFrame::term);
        if cost > limit || enclosing + current > limit {
            return too_deep();
        }
    }
    let depth = frames.first_mut().map_or(0, NotationFrame::end_expression);
    if depth > limit {
        return too_deep();
    }
    None
}

impl FromStr for Symbolic {
    type Err = String;

    /// Parses the notation that `Display` prints: `*` binds tighter than `+` and looser than
    /// `^`, `!` and `≤`, and parentheses group, so `(x)` parses to what `x` parses to, except
    /// after `c^`, where `(3)` is an exponent and `3` is a power. A linear scan runs first and rejects a string whose tree would be more than
    /// [`Symbolic::MAX_NOTATION_DEPTH`] levels deep or whose nesting would exhaust the parser's
    /// stack, so untrusted input cannot overflow the stack while parsing or while using the
    /// parsed value. `Display` output deeper than the limit does not round-trip: a printed tree
    /// more than 60 levels deep or with a path costing more than 60 (3 per `min`, `P`, `C` or
    /// printed grouping parenthesis, 1 per `≤`) is rejected.
    ///
    /// ```
    /// use marigold_grammar::complexity::Symbolic;
    ///
    /// let parsed: Symbolic = "\u{2264}$a * $b^2 + $c".parse().unwrap();
    /// assert!(matches!(&parsed, Symbolic::Sum(parts) if matches!(parts[0], Symbolic::Product(_))));
    /// assert_eq!(parsed.to_string(), "\u{2264}$a * $b^2 + $c");
    ///
    /// let grouped: Symbolic = "(($a + $b)) * ($c)".parse().unwrap();
    /// assert_eq!(grouped.to_string(), "($a + $b) * $c");
    /// assert_eq!("($a)".parse::<Symbolic>(), "$a".parse::<Symbolic>());
    /// ```
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if let Some(error) = notation_depth_error(s) {
            return Err(error);
        }
        let pairs = ComplexityNotationParser::parse(Rule::symbolic, s)
            .map_err(|e| format!("Invalid symbolic notation: {e}"))?;

        let pair = pairs
            .into_iter()
            .next()
            .ok_or_else(|| "Empty parse result".to_string())?;

        parse_symbolic_pair(pair)
    }
}

fn parse_symbolic_number(pair: &pest::iterators::Pair<Rule>, what: &str) -> Result<u64, String> {
    pair.as_str()
        .parse()
        .map_err(|_| format!("Invalid {what} k value"))
}

fn parse_symbolic_parts(
    first: pest::iterators::Pair<Rule>,
    rest: pest::iterators::Pairs<Rule>,
) -> Result<Vec<Symbolic>, String> {
    std::iter::once(first)
        .chain(rest)
        .map(parse_symbolic_pair)
        .collect()
}

fn parse_symbolic_powers(
    base: pest::iterators::Pair<Rule>,
    powers: pest::iterators::Pairs<Rule>,
) -> Result<Symbolic, String> {
    let mut result = parse_symbolic_pair(base)?;
    for power in powers {
        result = Symbolic::PermutationsWithReplacement {
            n: Box::new(result),
            k: parse_symbolic_number(&power, "perm_rep")?,
        };
    }
    Ok(result)
}

fn parse_symbolic_pair(mut pair: pest::iterators::Pair<Rule>) -> Result<Symbolic, String> {
    loop {
        let rule = pair.as_rule();
        let mut inner = pair.clone().into_inner();
        let Some(first) = inner.next() else {
            return match rule {
                Rule::symbolic_constant => pair
                    .as_str()
                    .parse()
                    .map(Symbolic::Constant)
                    .map_err(|_| "Invalid constant".to_string()),
                Rule::symbolic_param => SizeName::new(&pair.as_str()[1..])
                    .map(Symbolic::Param)
                    .map_err(|e| e.to_string()),
                Rule::symbolic_unknown => Ok(Symbolic::Unknown),
                _ => Err(format!("Unexpected rule: {rule:?}")),
            };
        };
        match rule {
            Rule::symbolic
            | Rule::symbolic_expr
            | Rule::symbolic_atom
            | Rule::symbolic_rep_base
            | Rule::symbolic_group
            | Rule::symbolic_exponent => pair = first,
            Rule::symbolic_postfix if inner.peek().is_none() => pair = first,
            Rule::symbolic_postfix => {
                return Ok(Symbolic::Factorial(Box::new(parse_symbolic_pair(first)?)))
            }
            Rule::symbolic_exponential => {
                let base = first
                    .as_str()
                    .parse()
                    .map_err(|_| "Invalid exponential base".to_string())?;
                let exponent = inner.next().ok_or_else(|| "Missing exponent".to_string())?;
                return Ok(Symbolic::Exponential {
                    base,
                    exponent: Box::new(parse_symbolic_pair(exponent)?),
                });
            }
            Rule::symbolic_sum | Rule::symbolic_product | Rule::symbolic_perm_rep
                if inner.peek().is_none() =>
            {
                pair = first
            }
            Rule::symbolic_sum => return parse_symbolic_parts(first, inner).map(Symbolic::Sum),
            Rule::symbolic_product => {
                return parse_symbolic_parts(first, inner).map(Symbolic::Product)
            }
            Rule::symbolic_perm_rep => return parse_symbolic_powers(first, inner),
            Rule::symbolic_filtered => {
                return Ok(Symbolic::Filtered(Box::new(parse_symbolic_pair(first)?)))
            }
            Rule::symbolic_min => {
                let second = inner
                    .next()
                    .ok_or_else(|| "Missing min second arg".to_string())?;
                return Ok(Symbolic::Min(
                    Box::new(parse_symbolic_pair(first)?),
                    Box::new(parse_symbolic_pair(second)?),
                ));
            }
            Rule::symbolic_perm | Rule::symbolic_comb => {
                let permutations = rule == Rule::symbolic_perm;
                let what = if permutations { "P" } else { "C" };
                let k_pair = inner
                    .next()
                    .ok_or_else(|| format!("Missing {what} k arg"))?;
                let k = parse_symbolic_number(&k_pair, what)?;
                let n = Box::new(parse_symbolic_pair(first)?);
                return Ok(if permutations {
                    Symbolic::Permutations { n, k }
                } else {
                    Symbolic::Combinations { n, k }
                });
            }
            _ => return Err(format!("Unexpected rule: {rule:?}")),
        }
    }
}

pub(crate) fn fold_program_cardinality(
    cardinalities: impl IntoIterator<Item = Cardinality>,
) -> Cardinality {
    let cardinalities: Vec<Cardinality> = cardinalities.into_iter().collect();
    if !cardinalities.iter().any(Cardinality::mentions_size) {
        return cardinalities
            .into_iter()
            .fold(Cardinality::Exact(BigUint::zero()), Cardinality::max);
    }
    if cardinalities
        .iter()
        .any(|cardinality| matches!(cardinality, Cardinality::Unknown))
    {
        return Cardinality::Unknown;
    }
    cardinalities
        .into_iter()
        .reduce(Cardinality::join_open)
        .unwrap_or(Cardinality::Exact(BigUint::zero()))
}

fn depends_on_bindings(expression: &Symbolic) -> bool {
    match expression {
        Symbolic::Param(_) | Symbolic::Unknown => true,
        Symbolic::Constant(_) => false,
        Symbolic::Filtered(n)
        | Symbolic::Permutations { n, .. }
        | Symbolic::PermutationsWithReplacement { n, .. }
        | Symbolic::Combinations { n, .. } => depends_on_bindings(n),
        Symbolic::Min(a, b) => depends_on_bindings(a) || depends_on_bindings(b),
        Symbolic::Exponential { exponent: n, .. } | Symbolic::Factorial(n) => {
            depends_on_bindings(n)
        }
        Symbolic::Sum(parts) | Symbolic::Product(parts) => parts.iter().any(depends_on_bindings),
    }
}

fn open_term(expression: &Symbolic) -> bool {
    depends_on_bindings(expression) || expression.upper_bound().is_none()
}

fn canonical_key(expression: &Symbolic) -> (String, String) {
    (expression.to_string(), format!("{expression:?}"))
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Cardinality {
    Exact(BigUint),
    Bounded(Symbolic),
    Unknown,
}

impl Cardinality {
    fn ordinal(&self) -> u8 {
        match self {
            Cardinality::Exact(_) => 0,
            Cardinality::Bounded(_) => 1,
            Cardinality::Unknown => 2,
        }
    }

    fn mentions_size(&self) -> bool {
        matches!(self, Cardinality::Bounded(sym) if open_term(sym))
    }

    fn summands(self) -> (Vec<Symbolic>, Option<Symbolic>) {
        fn flatten(expression: Symbolic, open: &mut Vec<Symbolic>, closed: &mut Vec<Symbolic>) {
            match expression {
                Symbolic::Sum(parts) => {
                    for part in parts {
                        flatten(part, open, closed);
                    }
                }
                part if open_term(&part) => open.push(part),
                Symbolic::Constant(v) if v.is_zero() => {}
                part => closed.push(part),
            }
        }
        let mut open = Vec::new();
        let mut closed = Vec::new();
        match self {
            Cardinality::Exact(v) => flatten(Symbolic::Constant(v), &mut open, &mut closed),
            Cardinality::Bounded(sym) => flatten(sym, &mut open, &mut closed),
            Cardinality::Unknown => open.push(Symbolic::Unknown),
        }
        closed.sort_by_cached_key(canonical_key);
        let closed = match closed.len() {
            0 => None,
            1 => closed.pop(),
            _ => Some(Symbolic::Sum(closed)),
        };
        (open, closed)
    }

    fn join_open(self, other: Cardinality) -> Cardinality {
        let (mut left_open, left_closed) = self.summands();
        let (right_open, right_closed) = other.summands();
        let mut parts = Vec::new();
        for part in right_open {
            match left_open.iter().position(|p| *p == part) {
                Some(index) => parts.push(left_open.swap_remove(index)),
                None => parts.push(part),
            }
        }
        parts.append(&mut left_open);
        let closed = match (left_closed, right_closed) {
            (Some(a), Some(b)) => {
                let key = |s: &Symbolic| (s.upper_bound(), std::cmp::Reverse(canonical_key(s)));
                Some(if key(&a) >= key(&b) { a } else { b })
            }
            (a, b) => a.or(b),
        };
        match closed {
            Some(Symbolic::Sum(closed_parts)) => parts.extend(closed_parts),
            Some(part) => parts.push(part),
            None => {}
        }
        parts.sort_by_cached_key(canonical_key);
        match parts.len() {
            1 => Cardinality::Bounded(parts.remove(0)),
            _ => Cardinality::Bounded(Symbolic::Sum(parts)),
        }
    }

    /// The larger of two stream lengths. When either side mentions a named size or `?`, or holds
    /// a count too large to compute (see [`Symbolic::evaluate`]), the result is the sum of both
    /// sides' open terms (those three kinds), counted once when both sides share them, plus
    /// whichever remaining number-valued term has the larger upper bound: it does not depend on
    /// the order of the arguments and is at least each side under every binding. A `?`
    /// inside a bounded value counts as a size-dependent term and is kept, so the result has no
    /// upper bound whenever either side has none; the analyzer never builds such a value (it
    /// reports `Unknown` instead), so this only concerns parsed or hand-built values.
    ///
    /// The result is in canonical form: sums are flattened and their terms sorted by their
    /// notation, so a non-canonical input such as `C(0, 0) + $n` comes back as `$n + C(0, 0)`,
    /// equal in value but not in structure. In the default analysis a count too large to compute
    /// is such an open term as well, so `range(0, 5)` beside
    /// `range(0, 1000000).permutations(52429)` gives `5 + P(1000000, 52429)`: a sound upper
    /// bound, where the exact count would be the larger stream's alone. Two values without any
    /// size keep the default analysis's rule, which is neither commutative on ties nor always
    /// sound (`100` against
    /// `≤3` gives `≤3`); for `program_cardinality` of a program with a bound input, every stream
    /// is joined with the size rule above instead.
    ///
    /// ```
    /// use marigold_grammar::complexity::Cardinality;
    ///
    /// let linear: Cardinality = "$n".parse().unwrap();
    /// let quadratic: Cardinality = "P($n, 2)".parse().unwrap();
    /// let joined = linear.clone().max(quadratic.clone());
    /// assert_eq!(joined, quadratic.clone().max(linear.clone()));
    /// assert_eq!(joined.to_string(), "$n + P($n, 2)");
    /// assert_eq!(linear.clone().max(linear.clone()), linear);
    /// ```
    pub fn max(self, other: Cardinality) -> Cardinality {
        match (&self, &other) {
            (Cardinality::Exact(a), Cardinality::Exact(b)) => {
                Cardinality::Exact(a.clone().max(b.clone()))
            }
            (Cardinality::Unknown, _) | (_, Cardinality::Unknown) => Cardinality::Unknown,
            _ if self.mentions_size() || other.mentions_size() => {
                Cardinality::join_open(self, other)
            }
            (Cardinality::Bounded(a), Cardinality::Bounded(b)) => {
                match (a.upper_bound(), b.upper_bound()) {
                    (Some(av), Some(bv)) => {
                        if av >= bv {
                            self
                        } else {
                            other
                        }
                    }
                    _ => self,
                }
            }
            (Cardinality::Bounded(_), Cardinality::Exact(v)) => match self.clone() {
                Cardinality::Bounded(sym) => match sym.upper_bound() {
                    Some(ub) if ub >= *v => Cardinality::Bounded(sym),
                    _ => Cardinality::Bounded(sym),
                },
                _ => unreachable!(),
            },
            (Cardinality::Exact(v), Cardinality::Bounded(_)) => match other.clone() {
                Cardinality::Bounded(sym) => match sym.upper_bound() {
                    Some(ub) if ub >= *v => Cardinality::Bounded(sym),
                    _ => Cardinality::Bounded(sym),
                },
                _ => unreachable!(),
            },
        }
    }
}

impl_ord_via_ordinal!(Cardinality);

impl fmt::Display for Cardinality {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Cardinality::Exact(n) => write!(f, "{n}"),
            Cardinality::Bounded(sym) => write!(f, "{sym}"),
            Cardinality::Unknown => write!(f, "?"),
        }
    }
}

impl FromStr for Cardinality {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if s == "?" {
            return Ok(Cardinality::Unknown);
        }
        if let Ok(n) = s.parse::<BigUint>() {
            return Ok(Cardinality::Exact(n));
        }
        let sym = Symbolic::from_str(s)?;
        Ok(Cardinality::Bounded(sym))
    }
}

impl Serialize for Cardinality {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        serializer.serialize_str(&self.to_string())
    }
}

impl<'de> Deserialize<'de> for Cardinality {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let s = String::deserialize(deserializer)?;
        Cardinality::from_str(&s).map_err(serde::de::Error::custom)
    }
}

const EVALUATION_BIT_LIMIT: u64 = 1 << 20;

fn within_bit_limit(n: &BigUint, k: u64) -> bool {
    n.bits()
        .checked_mul(k)
        .is_some_and(|bits| bits <= EVALUATION_BIT_LIMIT)
}

fn multiply(values: impl Iterator<Item = Option<BigUint>>) -> Option<BigUint> {
    let mut zero = false;
    let mut bits = 0u64;
    let mut product = Some(BigUint::one());
    for value in values {
        let value = value?;
        zero |= value.is_zero();
        bits = bits.saturating_add(value.bits());
        product = match product {
            Some(product) if !zero && bits <= EVALUATION_BIT_LIMIT => Some(product * value),
            _ => None,
        };
    }
    if zero {
        Some(BigUint::zero())
    } else {
        product
    }
}

/// `n^k`, or `None` past the bit limit. Past the shortcut for `n <= 1`, `bits(n) >= 2`, so the
/// limit leaves `k <= 2^19` and the conversion to `u32` is exact.
fn power(n: &BigUint, k: u64) -> Option<BigUint> {
    if k == 0 || *n <= BigUint::one() {
        return Some(if k == 0 { BigUint::one() } else { n.clone() });
    }
    if !within_bit_limit(n, k) {
        return None;
    }
    Some(n.pow(k as u32))
}

fn falling_factorial(n: &BigUint, k: u64) -> Option<BigUint> {
    if BigUint::from(k) > *n {
        return Some(BigUint::zero());
    }
    if !within_bit_limit(n, k) {
        return None;
    }
    let mut result = BigUint::one();
    let mut current = n.clone();
    for _ in 0..k {
        result *= &current;
        current -= BigUint::one();
    }
    Some(result)
}

fn binomial(n: &BigUint, k: u64) -> Option<BigUint> {
    if BigUint::from(k) > *n {
        return Some(BigUint::zero());
    }
    let k = match u64::try_from(n - BigUint::from(k)) {
        Ok(rest) if rest < k => rest,
        _ => k,
    };
    if k == 0 {
        return Some(BigUint::one());
    }
    let numerator = falling_factorial(n, k)?;
    let mut denominator = BigUint::one();
    for i in 1..=k {
        denominator *= BigUint::from(i);
    }
    Some(numerator / denominator)
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct StreamComplexity {
    pub description: String,
    pub cardinality: Cardinality,
    pub time_class: ComplexityClass,
    pub exact_time: ExactComplexity,
    pub space_class: ComplexityClass,
    pub exact_space: ExactComplexity,
    pub collects_input: bool,
}

/// Complexity of one stream expression, located by name and source range.
///
/// `name` is the declared variable for `x = ...` expressions and `None` for
/// output streams such as `range(0, 3).return` or `x.return`.
///
/// ```
/// use marigold_grammar::marigold_stream_complexities;
///
/// let src = "x = range(0, 5)\nx.return";
/// let nodes = marigold_stream_complexities(src).unwrap();
/// assert_eq!(nodes[0].name.as_deref(), Some("x"));
/// assert_eq!(&src[nodes[0].range.start..nodes[0].range.end], "x = range(0, 5)");
/// assert_eq!(nodes[1].name, None);
/// assert_eq!(nodes[1].expr_index, 1);
/// ```
#[derive(Clone, Debug, Serialize)]
#[non_exhaustive]
pub struct NodeComplexity {
    pub name: Option<String>,
    pub expr_index: usize,
    pub range: crate::diagnostics::ByteRange,
    pub complexity: StreamComplexity,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ProgramComplexity {
    pub streams: Vec<StreamComplexity>,
    pub program_time: ComplexityClass,
    pub program_exact_time: ExactComplexity,
    pub program_space: ComplexityClass,
    pub program_exact_space: ExactComplexity,
    pub program_cardinality: Cardinality,
}

pub(crate) fn input_cardinality(inp: &crate::nodes::InputFunctionNode) -> Symbolic {
    match (&inp.variability, &inp.input_count) {
        (InputVariability::Constant, InputCount::Known(n)) => Symbolic::Constant(n.clone()),
        _ => Symbolic::Unknown,
    }
}

fn propagate_cardinality(cardinality: Symbolic, kind: &StreamFunctionKind) -> Symbolic {
    match kind {
        StreamFunctionKind::Map | StreamFunctionKind::OkOrPanic => cardinality,
        StreamFunctionKind::Filter | StreamFunctionKind::FilterMap | StreamFunctionKind::Ok => {
            match cardinality {
                Symbolic::Filtered(_) => cardinality,
                _ => Symbolic::Filtered(Box::new(cardinality)),
            }
        }
        StreamFunctionKind::Permutations(k) => Symbolic::Permutations {
            n: Box::new(cardinality),
            k: *k,
        },
        StreamFunctionKind::PermutationsWithReplacement(k) => {
            Symbolic::PermutationsWithReplacement {
                n: Box::new(cardinality),
                k: *k,
            }
        }
        StreamFunctionKind::Combinations(k) => Symbolic::Combinations {
            n: Box::new(cardinality),
            k: *k,
        },
        StreamFunctionKind::KeepFirstN(k) => Symbolic::Min(
            Box::new(cardinality),
            Box::new(Symbolic::Constant(BigUint::from(*k))),
        ),
        StreamFunctionKind::Fold => Symbolic::Constant(BigUint::one()),
    }
}

#[cfg(test)]
fn space_for_kind(kind: &StreamFunctionKind) -> ComplexityClass {
    match kind {
        StreamFunctionKind::Permutations(_)
        | StreamFunctionKind::PermutationsWithReplacement(_)
        | StreamFunctionKind::Combinations(_) => ComplexityClass::ON,
        StreamFunctionKind::KeepFirstN(_) => ComplexityClass::O1,
        StreamFunctionKind::Map
        | StreamFunctionKind::Filter
        | StreamFunctionKind::FilterMap
        | StreamFunctionKind::Fold
        | StreamFunctionKind::Ok
        | StreamFunctionKind::OkOrPanic => ComplexityClass::O1,
    }
}

fn filters_an_exponential(expression: &Symbolic) -> bool {
    match expression {
        Symbolic::Filtered(inner) => {
            matches!(**inner, Symbolic::Exponential { .. }) || filters_an_exponential(inner)
        }
        _ => false,
    }
}

fn is_bare_size(expression: &Symbolic) -> bool {
    match expression {
        Symbolic::Param(_) => true,
        Symbolic::Filtered(inner) => is_bare_size(inner),
        _ => false,
    }
}

fn outgrows_every_power(expression: &Symbolic) -> bool {
    match expression {
        Symbolic::Constant(_) | Symbolic::Param(_) | Symbolic::Unknown => false,
        Symbolic::Exponential { base, exponent } => {
            base.get() > 1 && !is_constant_upper_bound(exponent)
        }
        Symbolic::Factorial(n) => !is_constant_upper_bound(n),
        Symbolic::Filtered(n) => outgrows_every_power(n),
        Symbolic::Permutations { n, k }
        | Symbolic::PermutationsWithReplacement { n, k }
        | Symbolic::Combinations { n, k } => *k > 0 && outgrows_every_power(n),
        Symbolic::Min(a, b) => outgrows_every_power(a) && outgrows_every_power(b),
        Symbolic::Sum(parts) | Symbolic::Product(parts) => parts.iter().any(outgrows_every_power),
    }
}

fn has_unclassified_growth(count: &Symbolic) -> bool {
    outgrows_every_power(count)
        || (count_degree(count).is_none() && !count.contains_unknown() && !is_capped(count))
}

fn is_constant_count(expression: &Symbolic) -> bool {
    match expression {
        Symbolic::Exponential { base, exponent } => base.get() == 1 || is_constant_count(exponent),
        Symbolic::Factorial(n) => is_constant_count(n),
        Symbolic::Constant(_) => true,
        Symbolic::Param(_) | Symbolic::Unknown | Symbolic::Filtered(_) => false,
        Symbolic::Permutations { n, .. }
        | Symbolic::PermutationsWithReplacement { n, .. }
        | Symbolic::Combinations { n, .. } => is_constant_count(n),
        Symbolic::Min(a, b) => is_constant_count(a) && is_constant_count(b),
        Symbolic::Sum(parts) | Symbolic::Product(parts) => parts.iter().all(is_constant_count),
    }
}

fn is_constant_upper_bound(expression: &Symbolic) -> bool {
    match expression {
        Symbolic::Exponential { base, exponent } => {
            base.get() == 1 || is_constant_upper_bound(exponent)
        }
        Symbolic::Factorial(n) => is_constant_upper_bound(n),
        Symbolic::Constant(_) => true,
        Symbolic::Param(_) | Symbolic::Unknown => false,
        Symbolic::Filtered(inner) => is_constant_upper_bound(inner),
        Symbolic::Permutations { n, .. }
        | Symbolic::PermutationsWithReplacement { n, .. }
        | Symbolic::Combinations { n, .. } => is_constant_upper_bound(n),
        Symbolic::Min(a, b) => is_constant_upper_bound(a) || is_constant_upper_bound(b),
        Symbolic::Sum(parts) | Symbolic::Product(parts) => {
            parts.iter().all(is_constant_upper_bound)
        }
    }
}

fn class_degree(class: &ComplexityClass) -> Option<u64> {
    match class {
        ComplexityClass::O1 => Some(0),
        ComplexityClass::ON => Some(1),
        ComplexityClass::OPolynomial(k)
        | ComplexityClass::OCombinatorial(k)
        | ComplexityClass::OPermutational(k) => Some(*k),
        _ => None,
    }
}

fn is_capped(count: &Symbolic) -> bool {
    match count {
        Symbolic::Min(a, b) => [a, b]
            .iter()
            .any(|side| is_constant_count(side) || is_capped(side)),
        Symbolic::Filtered(inner) => is_capped(inner),
        Symbolic::Permutations { k: 0, .. } | Symbolic::Combinations { k: 0, .. } => true,
        Symbolic::Permutations { n, .. }
        | Symbolic::PermutationsWithReplacement { n, .. }
        | Symbolic::Combinations { n, .. } => is_capped(n),
        Symbolic::Sum(parts) | Symbolic::Product(parts) => {
            parts.iter().any(is_capped)
                && parts
                    .iter()
                    .all(|part| is_constant_count(part) || is_capped(part))
        }
        _ => false,
    }
}

fn count_degree(count: &Symbolic) -> Option<u64> {
    if is_constant_count(count) {
        return Some(0);
    }
    match count {
        Symbolic::Constant(_) => Some(0),
        Symbolic::Param(_) => Some(1),
        Symbolic::Unknown => None,
        Symbolic::Filtered(inner) => count_degree(inner).map(|degree| degree.max(1)),
        Symbolic::Permutations { n, k }
        | Symbolic::PermutationsWithReplacement { n, k }
        | Symbolic::Combinations { n, k } => {
            if is_capped(n) {
                Some(0)
            } else {
                count_degree(n).map(|degree| degree.saturating_mul(*k))
            }
        }
        Symbolic::Min(a, _) => count_degree(a),
        Symbolic::Sum(parts) => parts
            .iter()
            .try_fold(0u64, |largest, part| Some(largest.max(count_degree(part)?))),
        Symbolic::Product(parts) => parts.iter().try_fold(0u64, |total, part| {
            Some(total.saturating_add(factor_degree(part)?))
        }),
        Symbolic::Exponential { .. } | Symbolic::Factorial(_) => None,
    }
}

fn factor_degree(factor: &Symbolic) -> Option<u64> {
    if is_capped(factor) {
        Some(0)
    } else {
        count_degree(factor)
    }
}

fn product_time_class(parts: &[Symbolic]) -> ComplexityClass {
    if parts.iter().any(outgrows_every_power) {
        let mut varying = parts.iter().filter(|part| !is_constant_upper_bound(part));
        return match (varying.next(), varying.next()) {
            (Some(only), None) => only.classify_as_time(),
            _ => ComplexityClass::Unknown,
        };
    }
    let mut total = 0u64;
    let mut growing = Vec::new();
    for part in parts {
        match factor_degree(part) {
            None => return ComplexityClass::Unknown,
            Some(0) => {}
            Some(degree) => {
                total = total.saturating_add(degree);
                growing.push((part, degree));
            }
        }
    }
    match growing.as_slice() {
        [] => ComplexityClass::O1,
        [(part, degree)] => {
            let class = cardinality_to_time_class(part);
            if class_degree(&class) == Some(*degree) {
                class
            } else {
                ComplexityClass::OPolynomial(*degree)
            }
        }
        _ => ComplexityClass::OPolynomial(total),
    }
}

fn cardinality_to_time_class(cardinality: &Symbolic) -> ComplexityClass {
    if is_constant_count(cardinality) {
        return ComplexityClass::O1;
    }
    let base = cardinality.classify_as_time();
    let base = if base == ComplexityClass::O1 {
        ComplexityClass::ON
    } else {
        base
    };
    match (count_degree(cardinality), class_degree(&base)) {
        (Some(degree), Some(outermost)) if degree > outermost && !is_capped(cardinality) => {
            ComplexityClass::OPolynomial(degree)
        }
        _ => base,
    }
}

fn combinatorial_work_class(input: &Symbolic, k: u64, single: ComplexityClass) -> ComplexityClass {
    if k > 0 && has_unclassified_growth(input) {
        return ComplexityClass::Unknown;
    }
    match count_degree(input) {
        Some(degree) if degree > 1 && k > 0 => {
            ComplexityClass::OPolynomial(degree.saturating_mul(k))
        }
        _ => single,
    }
}

fn step_work_class(cardinality: &Symbolic, kind: &StreamFunctionKind) -> ComplexityClass {
    if is_constant_count(cardinality) || is_capped(cardinality) {
        return ComplexityClass::O1;
    }
    match kind {
        StreamFunctionKind::Permutations(0) | StreamFunctionKind::Combinations(0) => {
            ComplexityClass::O1
        }
        StreamFunctionKind::Permutations(k) => {
            combinatorial_work_class(cardinality, *k, ComplexityClass::OPermutational(*k))
        }
        StreamFunctionKind::PermutationsWithReplacement(k) => {
            combinatorial_work_class(cardinality, *k, ComplexityClass::OPolynomial(*k))
        }
        StreamFunctionKind::Combinations(k) => {
            combinatorial_work_class(cardinality, *k, ComplexityClass::OCombinatorial(*k))
        }
        _ if is_constant_upper_bound(cardinality) => ComplexityClass::O1,
        _ => cardinality_to_time_class(cardinality),
    }
}

fn step_space_class(cardinality: &Symbolic, kind: &StreamFunctionKind) -> ComplexityClass {
    if is_constant_count(cardinality) || is_capped(cardinality) {
        return ComplexityClass::O1;
    }
    match kind {
        StreamFunctionKind::Permutations(_)
        | StreamFunctionKind::PermutationsWithReplacement(_)
        | StreamFunctionKind::Combinations(_) => cardinality_to_time_class(cardinality),
        _ => ComplexityClass::O1,
    }
}

#[cfg(test)]
thread_local! {
    static STEPS_APPLIED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[derive(Clone)]
struct PipelineState {
    cardinality: Symbolic,
    unknown_source: bool,
    exact_time: ExactComplexity,
    exact_space: ExactComplexity,
    collects: bool,
    resolution: Resolution,
    stages: Vec<StageResolution>,
    traced: bool,
}

impl PipelineState {
    fn from_source(cardinality: Symbolic, traced: bool) -> Self {
        let resolution = Resolution::of_source(&cardinality);
        PipelineState::with_resolution(cardinality, resolution, traced)
    }

    fn with_resolution(cardinality: Symbolic, resolution: Resolution, traced: bool) -> Self {
        PipelineState {
            traced,
            cardinality,
            unknown_source: false,
            exact_time: ExactComplexity::new(),
            exact_space: ExactComplexity::new(),
            collects: false,
            stages: vec![StageResolution {
                stage: "input".to_string(),
                resolution: resolution.clone(),
            }],
            resolution,
        }
    }

    fn undeclared(traced: bool) -> Self {
        PipelineState {
            unknown_source: true,
            ..PipelineState::with_resolution(Symbolic::Unknown, Resolution::undeclared(), traced)
        }
    }

    fn step(&mut self, f: &crate::nodes::StreamFunctionNode) {
        #[cfg(test)]
        STEPS_APPLIED.with(|c| c.set(c.get() + 1));

        let time_work = step_work_class(&self.cardinality, &f.kind);
        self.exact_time.add_work(time_work, 1);

        let space_work = if self.unknown_source {
            ComplexityClass::Unknown
        } else {
            step_space_class(&self.cardinality, &f.kind)
        };
        self.exact_space.add_work(space_work, 1);

        if matches!(
            f.kind,
            StreamFunctionKind::Permutations(_)
                | StreamFunctionKind::PermutationsWithReplacement(_)
                | StreamFunctionKind::Combinations(_)
        ) {
            self.collects = true;
        }
        self.cardinality = propagate_cardinality(
            std::mem::replace(&mut self.cardinality, Symbolic::Unknown),
            &f.kind,
        );
        if self.traced {
            self.resolution = self.resolution.after(&f.kind);
            self.stages.push(StageResolution {
                stage: describe_stream_fn(&f.kind),
                resolution: self.resolution.clone(),
            });
        }
    }

    fn extended(&self, funs: &[crate::nodes::StreamFunctionNode]) -> Self {
        let mut extended = self.clone();
        for f in funs {
            extended.step(f);
        }
        extended
    }

    fn finish(&self, description: &str) -> StreamComplexity {
        let mut exact_time = self.exact_time.clone();
        let mut exact_space = self.exact_space.clone();

        if exact_time.is_empty() {
            exact_time.add_work(cardinality_to_time_class(&self.cardinality), 1);
        }

        if self.unknown_source && exact_space.is_empty() {
            exact_space.add_work(ComplexityClass::Unknown, 1);
        }

        StreamComplexity {
            description: description.to_string(),
            cardinality: self.cardinality.classify_as_cardinality(),
            time_class: exact_time.simplified(),
            exact_time,
            space_class: exact_space.simplified(),
            exact_space,
            collects_input: self.collects,
        }
    }
}

fn describe_stream_fn(kind: &StreamFunctionKind) -> String {
    match kind {
        StreamFunctionKind::Map => "map(...)".to_string(),
        StreamFunctionKind::Filter => "filter(...)".to_string(),
        StreamFunctionKind::FilterMap => "filter_map(...)".to_string(),
        StreamFunctionKind::Permutations(k) => format!("permutations({k})"),
        StreamFunctionKind::PermutationsWithReplacement(k) => {
            format!("permutations_with_replacement({k})")
        }
        StreamFunctionKind::Combinations(k) => format!("combinations({k})"),
        StreamFunctionKind::KeepFirstN(k) => format!("keep_first_n({k}, ...)"),
        StreamFunctionKind::Fold => "fold(...)".to_string(),
        StreamFunctionKind::Ok => "ok()".to_string(),
        StreamFunctionKind::OkOrPanic => "ok_or_panic()".to_string(),
    }
}

fn describe_stream_fns(funs: &[crate::nodes::StreamFunctionNode]) -> String {
    funs.iter()
        .map(|f| describe_stream_fn(&f.kind))
        .collect::<Vec<_>>()
        .join(".")
}

/// Analyzes every stream expression in a program.
///
/// A stream variable is analyzed by substitution: each consumer is analyzed as
/// the pipeline obtained by replacing the variable with its definition, so a
/// named stream and the same pipeline written inline report identical
/// cardinality, time, space and `collects_input`. A variable declared from
/// another variable reads the most recent preceding declaration; a consumer
/// reads the last declaration in the program. A variable that is never
/// declared (or is declared only after it is read) is a source the analyzer
/// cannot see, and its streams report unknown (`O(?)`) space and time.
/// For every stream, `space_class` equals `exact_space.simplified()`.
pub fn analyze_program(expressions: &[TypedExpression]) -> ProgramComplexity {
    analyze_nodes(expressions).0
}

pub(crate) fn analyze_nodes(
    expressions: &[TypedExpression],
) -> (
    ProgramComplexity,
    Vec<(usize, Option<String>, StreamComplexity)>,
) {
    let analysis = analyze_nodes_with(expressions, &|_, inp| input_cardinality(inp), false);
    (analysis.program, analysis.nodes)
}

pub(crate) struct TracedAnalysis {
    pub(crate) program: ProgramComplexity,
    pub(crate) nodes: Vec<(usize, Option<String>, StreamComplexity)>,
    pub(crate) traces: Vec<(Option<usize>, Vec<StageResolution>)>,
}

fn expression_input(expr: &TypedExpression) -> Option<&crate::nodes::InputFunctionNode> {
    match expr {
        TypedExpression::StreamVariable(v) => Some(&v.inp),
        TypedExpression::UnnamedReturningStream(s)
        | TypedExpression::UnnamedNonReturningStream(s) => Some(&s.inp_and_funs.inp),
        TypedExpression::StreamVariableFromPriorStreamVariable(_)
        | TypedExpression::NamedReturningStream(_)
        | TypedExpression::NamedNonReturningStream(_)
        | TypedExpression::StructDeclaration(_)
        | TypedExpression::EnumDeclaration(_)
        | TypedExpression::FnDeclaration(_) => None,
    }
}

pub(crate) fn input_nodes(
    expressions: &[TypedExpression],
) -> Vec<&crate::nodes::InputFunctionNode> {
    expressions.iter().filter_map(expression_input).collect()
}

pub(crate) fn analyze_nodes_with(
    expressions: &[TypedExpression],
    source_cardinality: &dyn Fn(usize, &crate::nodes::InputFunctionNode) -> Symbolic,
    traced: bool,
) -> TracedAnalysis {
    let ordinals: Vec<usize> = expressions
        .iter()
        .scan(0, |seen, expr| {
            let ordinal = *seen;
            *seen += usize::from(expression_input(expr).is_some());
            Some(ordinal)
        })
        .collect();
    let mut nodes: Vec<(usize, Option<String>, StreamComplexity)> = Vec::new();
    let mut traces: Vec<(usize, Option<usize>, Vec<StageResolution>)> = Vec::new();
    let mut declared: std::collections::HashMap<String, PipelineState> =
        std::collections::HashMap::new();

    for (expr_index, expr) in expressions.iter().enumerate() {
        match expr {
            TypedExpression::StreamVariable(v) => {
                let ordinal = ordinals[expr_index];
                let state = PipelineState::from_source(source_cardinality(ordinal, &v.inp), traced)
                    .extended(&v.funs);
                let desc = if v.funs.is_empty() {
                    format!("{} = input", v.variable_name)
                } else {
                    format!(
                        "{} = input.{}",
                        v.variable_name,
                        describe_stream_fns(&v.funs)
                    )
                };
                nodes.push((
                    expr_index,
                    Some(v.variable_name.clone()),
                    state.finish(&desc),
                ));
                traces.push((expr_index, None, state.stages.clone()));
                declared.insert(v.variable_name.clone(), state);
            }
            TypedExpression::StreamVariableFromPriorStreamVariable(v) => {
                let state = declared
                    .get(&v.prior_stream_variable)
                    .cloned()
                    .unwrap_or_else(|| PipelineState::undeclared(traced))
                    .extended(&v.funs);
                let desc = if v.funs.is_empty() {
                    format!("{} = {}", v.variable_name, v.prior_stream_variable)
                } else {
                    format!(
                        "{} = {}.{}",
                        v.variable_name,
                        v.prior_stream_variable,
                        describe_stream_fns(&v.funs)
                    )
                };
                nodes.push((
                    expr_index,
                    Some(v.variable_name.clone()),
                    state.finish(&desc),
                ));
                traces.push((expr_index, None, state.stages.clone()));
                declared.insert(v.variable_name.clone(), state);
            }
            _ => {}
        }
    }

    let mut streams = Vec::new();
    let mut program_time = ComplexityClass::O1;
    let mut program_exact_time = ExactComplexity::new();
    let mut program_space = ComplexityClass::O1;
    let mut program_exact_space = ExactComplexity::new();
    let mut stream_cardinalities = Vec::new();

    for (expr_index, expr) in expressions.iter().enumerate() {
        let (sc, trace) = match expr {
            TypedExpression::UnnamedReturningStream(s)
            | TypedExpression::UnnamedNonReturningStream(s) => {
                let funs_desc = describe_stream_fns(&s.inp_and_funs.funs);
                let out_desc = if s.out.returning {
                    "return"
                } else {
                    "write_file(...)"
                };
                let desc = if funs_desc.is_empty() {
                    format!("input.{out_desc}")
                } else {
                    format!("input.{funs_desc}.{out_desc}")
                };
                let ordinal = ordinals[expr_index];
                let state = PipelineState::from_source(
                    source_cardinality(ordinal, &s.inp_and_funs.inp),
                    traced,
                )
                .extended(&s.inp_and_funs.funs);
                (state.finish(&desc), state.stages)
            }
            TypedExpression::NamedReturningStream(s)
            | TypedExpression::NamedNonReturningStream(s) => {
                let funs_desc = describe_stream_fns(&s.funs);
                let out_desc = if s.out.returning {
                    "return"
                } else {
                    "write_file(...)"
                };
                let desc = if funs_desc.is_empty() {
                    format!("{}.{out_desc}", s.stream_variable)
                } else {
                    format!("{}.{funs_desc}.{out_desc}", s.stream_variable)
                };
                let state = declared
                    .get(&s.stream_variable)
                    .cloned()
                    .unwrap_or_else(|| PipelineState::undeclared(traced))
                    .extended(&s.funs);
                (state.finish(&desc), state.stages)
            }
            _ => continue,
        };

        program_time = program_time.max(sc.time_class.clone());
        program_exact_time.merge(&sc.exact_time);
        program_space = program_space.max(sc.space_class.clone());
        program_exact_space.merge(&sc.exact_space);
        stream_cardinalities.push(sc.cardinality.clone());
        nodes.push((expr_index, None, sc.clone()));
        traces.push((expr_index, Some(streams.len()), trace));
        streams.push(sc);
    }
    nodes.sort_by_key(|n| n.0);
    traces.sort_by_key(|t| t.0);
    let program_cardinality = fold_program_cardinality(stream_cardinalities);

    let program = ProgramComplexity {
        streams,
        program_time,
        program_exact_time,
        program_space,
        program_exact_space,
        program_cardinality,
    };
    TracedAnalysis {
        program,
        nodes,
        traces: traces
            .into_iter()
            .map(|(_, program_stream, trace)| (program_stream, trace))
            .collect(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn every_stream_function_kind() -> Vec<StreamFunctionKind> {
        let kinds = vec![
            StreamFunctionKind::Map,
            StreamFunctionKind::Filter,
            StreamFunctionKind::FilterMap,
            StreamFunctionKind::Permutations(2),
            StreamFunctionKind::PermutationsWithReplacement(2),
            StreamFunctionKind::Combinations(2),
            StreamFunctionKind::KeepFirstN(2),
            StreamFunctionKind::Fold,
            StreamFunctionKind::Ok,
            StreamFunctionKind::OkOrPanic,
        ];
        for kind in &kinds {
            match kind {
                StreamFunctionKind::Map
                | StreamFunctionKind::Filter
                | StreamFunctionKind::FilterMap
                | StreamFunctionKind::Permutations(_)
                | StreamFunctionKind::PermutationsWithReplacement(_)
                | StreamFunctionKind::Combinations(_)
                | StreamFunctionKind::KeepFirstN(_)
                | StreamFunctionKind::Fold
                | StreamFunctionKind::Ok
                | StreamFunctionKind::OkOrPanic => {}
            }
        }
        kinds
    }

    #[test]
    fn awaits_whole_input_is_superset_of_analyzer_collects_input() {
        let mut differing = Vec::new();
        for kind in every_stream_function_kind() {
            let node = crate::nodes::StreamFunctionNode {
                kind: kind.clone(),
                code: String::new(),
            };
            let analyzed = PipelineState::from_source(Symbolic::Unknown, true)
                .extended(&[node])
                .finish("t");
            if analyzed.collects_input {
                assert!(
                    kind.awaits_whole_input(),
                    "{kind:?} is reported as collecting but would not be deferred"
                );
            }
            if kind.awaits_whole_input() != analyzed.collects_input {
                differing.push(kind);
            }
        }
        assert_eq!(differing, vec![StreamFunctionKind::KeepFirstN(2)]);
    }

    #[test]
    fn test_parse_o1() {
        assert_eq!(
            ComplexityClass::from_str("O(1)").unwrap(),
            ComplexityClass::O1
        );
    }

    #[test]
    fn test_parse_on() {
        assert_eq!(
            ComplexityClass::from_str("O(n)").unwrap(),
            ComplexityClass::ON
        );
    }

    #[test]
    fn test_parse_ologn() {
        assert_eq!(
            ComplexityClass::from_str("O(log(n))").unwrap(),
            ComplexityClass::OLogN
        );
    }

    #[test]
    fn test_parse_on_squared() {
        assert_eq!(
            ComplexityClass::from_str("O(n^2)").unwrap(),
            ComplexityClass::OPolynomial(2)
        );
    }

    #[test]
    fn test_parse_on_cubed() {
        assert_eq!(
            ComplexityClass::from_str("O(n^3)").unwrap(),
            ComplexityClass::OPolynomial(3)
        );
    }

    #[test]
    fn test_parse_on_factorial() {
        assert_eq!(
            ComplexityClass::from_str("O(n!)").unwrap(),
            ComplexityClass::OFactorial
        );
    }

    #[test]
    fn test_parse_onlogn() {
        assert_eq!(
            ComplexityClass::from_str("O(n*log(n))").unwrap(),
            ComplexityClass::ONLogN
        );
    }

    #[test]
    fn test_parse_onlogk() {
        assert_eq!(
            ComplexityClass::from_str("O(n*log(5))").unwrap(),
            ComplexityClass::ONLogK(5)
        );
    }

    #[test]
    fn test_parse_combinatorial() {
        assert_eq!(
            ComplexityClass::from_str("O(C(n,3))").unwrap(),
            ComplexityClass::OCombinatorial(3)
        );
    }

    #[test]
    fn test_parse_permutational() {
        assert_eq!(
            ComplexityClass::from_str("O(n!/(n-3)!)").unwrap(),
            ComplexityClass::OPermutational(3)
        );
    }

    #[test]
    fn test_parse_unknown() {
        assert_eq!(
            ComplexityClass::from_str("O(?)").unwrap(),
            ComplexityClass::Unknown
        );
    }

    #[test]
    fn test_roundtrip_all_variants() {
        let variants = vec![
            ComplexityClass::O1,
            ComplexityClass::OLogN,
            ComplexityClass::ON,
            ComplexityClass::ONLogK(10),
            ComplexityClass::ONLogN,
            ComplexityClass::OPolynomial(2),
            ComplexityClass::OPolynomial(5),
            ComplexityClass::OCombinatorial(3),
            ComplexityClass::OPermutational(4),
            ComplexityClass::OFactorial,
            ComplexityClass::Unknown,
        ];
        for v in variants {
            let s = v.to_string();
            let parsed = ComplexityClass::from_str(&s).unwrap();
            assert_eq!(v, parsed, "Roundtrip failed for {s}");
        }
    }

    #[test]
    fn test_reject_invalid() {
        assert!(ComplexityClass::from_str("O()").is_err());
        assert!(ComplexityClass::from_str("O(x)").is_err());
        assert!(ComplexityClass::from_str("n").is_err());
        assert!(ComplexityClass::from_str("").is_err());
    }

    #[test]
    fn test_ordering() {
        assert!(ComplexityClass::O1 < ComplexityClass::OLogN);
        assert!(ComplexityClass::OLogN < ComplexityClass::ON);
        assert!(ComplexityClass::ON < ComplexityClass::ONLogN);
        assert!(ComplexityClass::ONLogN < ComplexityClass::OPolynomial(2));
        assert!(ComplexityClass::OPolynomial(2) < ComplexityClass::OPolynomial(3));
        assert!(ComplexityClass::OPolynomial(3) < ComplexityClass::OFactorial);
    }

    #[test]
    fn test_evaluate_constant() {
        let s = Symbolic::Constant(BigUint::from(100u64));
        assert_eq!(s.try_evaluate(), Some(BigUint::from(100u64)));
    }

    #[test]
    fn test_evaluate_unknown() {
        assert_eq!(Symbolic::Unknown.try_evaluate(), None);
    }

    #[test]
    fn test_evaluate_permutations() {
        let s = Symbolic::Permutations {
            n: Box::new(Symbolic::Constant(BigUint::from(10u64))),
            k: 3,
        };
        assert_eq!(s.try_evaluate(), Some(BigUint::from(720u64)));
    }

    #[test]
    fn test_evaluate_combinations() {
        let s = Symbolic::Combinations {
            n: Box::new(Symbolic::Constant(BigUint::from(10u64))),
            k: 2,
        };
        assert_eq!(s.try_evaluate(), Some(BigUint::from(45u64)));
    }

    #[test]
    fn test_evaluate_filtered() {
        let s = Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64))));
        assert_eq!(s.try_evaluate(), None);
    }

    #[test]
    fn test_evaluate_min() {
        let s = Symbolic::Min(
            Box::new(Symbolic::Constant(BigUint::from(100u64))),
            Box::new(Symbolic::Constant(BigUint::from(5u64))),
        );
        assert_eq!(s.try_evaluate(), Some(BigUint::from(5u64)));
    }

    #[test]
    fn test_evaluate_sum() {
        let s = Symbolic::Sum(vec![
            Symbolic::Constant(BigUint::from(10u64)),
            Symbolic::Constant(BigUint::from(20u64)),
        ]);
        assert_eq!(s.try_evaluate(), Some(BigUint::from(30u64)));
    }

    #[test]
    fn test_constant_range_cardinality() {
        let inp = crate::nodes::InputFunctionNode {
            variability: InputVariability::Constant,
            input_count: InputCount::Known(BigUint::from(100u64)),
            code: String::new(),
            layout: vec![],
        };
        let card = input_cardinality(&inp);
        assert_eq!(card, Symbolic::Constant(BigUint::from(100u64)));
    }

    #[test]
    fn test_map_preserves_cardinality() {
        let card = Symbolic::Constant(BigUint::from(100u64));
        let result = propagate_cardinality(card.clone(), &StreamFunctionKind::Map);
        assert_eq!(result, card);
    }

    #[test]
    fn test_filter_wraps_cardinality() {
        let card = Symbolic::Constant(BigUint::from(100u64));
        let result = propagate_cardinality(card.clone(), &StreamFunctionKind::Filter);
        assert_eq!(result, Symbolic::Filtered(Box::new(card)));
    }

    #[test]
    fn test_permutations_cardinality() {
        let card = Symbolic::Constant(BigUint::from(10u64));
        let result = propagate_cardinality(card, &StreamFunctionKind::Permutations(3));
        assert!(matches!(result, Symbolic::Permutations { k: 3, .. }));
    }

    #[test]
    fn test_combinations_cardinality() {
        let card = Symbolic::Constant(BigUint::from(10u64));
        let result = propagate_cardinality(card, &StreamFunctionKind::Combinations(2));
        assert!(matches!(result, Symbolic::Combinations { k: 2, .. }));
    }

    #[test]
    fn test_fold_cardinality() {
        let card = Symbolic::Constant(BigUint::from(100u64));
        let result = propagate_cardinality(card, &StreamFunctionKind::Fold);
        assert_eq!(result, Symbolic::Constant(BigUint::one()));
    }

    #[test]
    fn test_keep_first_n_cardinality() {
        let card = Symbolic::Constant(BigUint::from(100u64));
        let result = propagate_cardinality(card, &StreamFunctionKind::KeepFirstN(5));
        assert!(matches!(result, Symbolic::Min(_, _)));
        assert_eq!(result.try_evaluate(), Some(BigUint::from(5u64)));
    }

    #[test]
    fn linear_steps_over_a_filtered_constant_are_o1_but_combinatorial_steps_are_not() {
        let bounded = Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64))));
        for kind in [
            StreamFunctionKind::Map,
            StreamFunctionKind::Filter,
            StreamFunctionKind::FilterMap,
            StreamFunctionKind::Ok,
            StreamFunctionKind::Fold,
        ] {
            assert_eq!(step_work_class(&bounded, &kind), ComplexityClass::O1);
        }
        assert_eq!(
            step_work_class(&bounded, &StreamFunctionKind::Permutations(2)),
            ComplexityClass::OPermutational(2)
        );
        assert!(!is_constant_count(&bounded));
        let open = Symbolic::Filtered(Box::new(Symbolic::Unknown));
        assert_eq!(
            step_work_class(&open, &StreamFunctionKind::Filter),
            ComplexityClass::Unknown
        );
        let sized = Symbolic::Filtered(Box::new(Symbolic::Param(SizeName::new("rows").unwrap())));
        assert_eq!(
            step_work_class(&sized, &StreamFunctionKind::Map),
            ComplexityClass::ON
        );
    }

    #[test]
    fn linear_steps_over_nested_filtered_constants_are_o1() {
        let hundred = || Symbolic::Constant(BigUint::from(100u64));
        let filtered = || Symbolic::Filtered(Box::new(hundred()));
        let wrapped = [
            Symbolic::Min(
                Box::new(filtered()),
                Box::new(Symbolic::Constant(BigUint::from(5u64))),
            ),
            Symbolic::Combinations {
                n: Box::new(filtered()),
                k: 2,
            },
            Symbolic::Permutations {
                n: Box::new(filtered()),
                k: 2,
            },
            Symbolic::Sum(vec![filtered(), hundred()]),
        ];
        for cardinality in &wrapped {
            assert_eq!(
                step_work_class(cardinality, &StreamFunctionKind::Map),
                ComplexityClass::O1,
                "{cardinality}"
            );
        }
        let five = || Symbolic::Constant(BigUint::from(5u64));
        let open = || Symbolic::Filtered(Box::new(Symbolic::Unknown));
        let size = || Symbolic::Param(SizeName::new("rows").unwrap());
        for (a, b) in [(open(), five()), (size(), five()), (five(), size())] {
            let capped = Symbolic::Min(Box::new(a), Box::new(b));
            assert_eq!(
                step_work_class(&capped, &StreamFunctionKind::Map),
                ComplexityClass::O1,
                "{capped}"
            );
        }
        for (a, b) in [(open(), size()), (size(), size())] {
            let uncapped = Symbolic::Min(Box::new(a), Box::new(b));
            assert_ne!(
                step_work_class(&uncapped, &StreamFunctionKind::Map),
                ComplexityClass::O1,
                "{uncapped}"
            );
        }
    }

    #[test]
    fn test_chained_filters() {
        let card = Symbolic::Constant(BigUint::from(100u64));
        let r1 = propagate_cardinality(card, &StreamFunctionKind::Filter);
        let r2 = propagate_cardinality(r1.clone(), &StreamFunctionKind::Filter);
        assert_eq!(r2, r1);
        assert_eq!(r2.to_string(), "\u{2264}100");
    }

    proptest::proptest! {
        #[test]
        fn repeated_filtering_never_stacks_bound_markers(n in 0u64..1_000_000, filters in 1usize..8) {
            let mut card = Symbolic::Constant(BigUint::from(n));
            for _ in 0..filters {
                card = propagate_cardinality(card, &StreamFunctionKind::Filter);
            }
            proptest::prop_assert_eq!(card.to_string(), format!("\u{2264}{}", n));
        }
    }

    #[test]
    fn test_streaming_ops_space_o1() {
        assert_eq!(
            space_for_kind(&StreamFunctionKind::Map),
            ComplexityClass::O1
        );
        assert_eq!(
            space_for_kind(&StreamFunctionKind::Filter),
            ComplexityClass::O1
        );
        assert_eq!(
            space_for_kind(&StreamFunctionKind::FilterMap),
            ComplexityClass::O1
        );
        assert_eq!(
            space_for_kind(&StreamFunctionKind::Fold),
            ComplexityClass::O1
        );
        assert_eq!(space_for_kind(&StreamFunctionKind::Ok), ComplexityClass::O1);
        assert_eq!(
            space_for_kind(&StreamFunctionKind::OkOrPanic),
            ComplexityClass::O1
        );
    }

    #[test]
    fn test_permutations_space_on() {
        assert_eq!(
            space_for_kind(&StreamFunctionKind::Permutations(3)),
            ComplexityClass::ON
        );
    }

    #[test]
    fn test_combinations_space_on() {
        assert_eq!(
            space_for_kind(&StreamFunctionKind::Combinations(2)),
            ComplexityClass::ON
        );
    }

    #[test]
    fn test_keep_first_n_space_o1() {
        assert_eq!(
            space_for_kind(&StreamFunctionKind::KeepFirstN(5)),
            ComplexityClass::O1
        );
    }

    #[test]
    fn test_serde_roundtrip() {
        let c = ComplexityClass::OPolynomial(3);
        let json = serde_json::to_string(&c).unwrap();
        assert_eq!(json, r#""O(n^3)""#);
        let parsed: ComplexityClass = serde_json::from_str(&json).unwrap();
        assert_eq!(parsed, c);
    }

    #[test]
    fn test_symbolic_display() {
        assert_eq!(Symbolic::Constant(BigUint::from(100u64)).to_string(), "100");
        assert_eq!(Symbolic::Unknown.to_string(), "?");
        assert_eq!(
            Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64)))).to_string(),
            "\u{2264}100"
        );
    }

    #[test]
    fn test_analyze_streaming_pipeline() {
        let result =
            crate::parser::PestParser::analyze("range(0, 100).map(double).filter(is_odd).return")
                .unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].time_class, ComplexityClass::O1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
        assert!(!result.streams[0].collects_input);
    }

    #[test]
    fn test_analyze_collecting_pipeline() {
        let result =
            crate::parser::PestParser::analyze("range(0, 100).permutations(3).return").unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
        assert!(result.streams[0].collects_input);
    }

    #[test]
    fn test_analyze_mixed_pipeline() {
        let result = crate::parser::PestParser::analyze(
            "range(0, 100).filter(is_odd).permutations(3).map(identity).return",
        )
        .unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::ON);
    }

    #[test]
    fn test_analyze_fold_pipeline() {
        let result =
            crate::parser::PestParser::analyze("range(0, 100).fold(0, add).return").unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(
            result.streams[0].cardinality,
            Cardinality::Exact(BigUint::one())
        );
        assert_eq!(result.streams[0].time_class, ComplexityClass::O1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
    }

    #[test]
    fn test_analyze_select_all() {
        let result =
            crate::parser::PestParser::analyze("select_all(range(0, 10), range(0, 20)).return")
                .unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(
            result.streams[0].cardinality,
            Cardinality::Exact(BigUint::from(30u64))
        );
    }

    #[test]
    fn test_analyze_stream_variable() {
        let input =
            "fn double(x: i32) -> i32 { x * 2 }\ndigits = range(0, 10)\ndigits.map(double).return";
        let result = crate::parser::PestParser::analyze(input).unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
    }

    #[test]
    fn test_analyze_program_aggregation() {
        let input = "fn identity(x: i32) -> i32 { x }\nrange(0, 10).map(identity).return\nrange(0, 10).permutations(2).return";
        let result = crate::parser::PestParser::analyze(input).unwrap();
        assert_eq!(result.streams.len(), 2);
        assert_eq!(result.program_space, ComplexityClass::O1);
    }

    #[test]
    fn test_analyze_combinations_pipeline() {
        let result =
            crate::parser::PestParser::analyze("range(0, 10).combinations(2).return").unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
        assert!(result.streams[0].collects_input);
    }

    #[test]
    fn test_analyze_keep_first_n_pipeline() {
        let result =
            crate::parser::PestParser::analyze("range(0, 100).keep_first_n(5, compare).return")
                .unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
    }

    #[test]
    fn test_analyze_chained_collectors() {
        let result = crate::parser::PestParser::analyze(
            "range(0, 10).permutations(2).combinations(2).return",
        )
        .unwrap();
        assert_eq!(result.streams.len(), 1);
        assert_eq!(result.streams[0].space_class, ComplexityClass::O1);
        assert!(result.streams[0].collects_input);
    }

    #[test]
    fn test_exact_complexity_new_is_empty() {
        let ec = ExactComplexity::new();
        assert!(ec.is_empty());
        assert_eq!(ec.simplified(), ComplexityClass::O1);
    }

    #[test]
    fn test_exact_complexity_add_work() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::ON, 1);
        assert!(!ec.is_empty());
        assert_eq!(ec.simplified(), ComplexityClass::ON);
    }

    #[test]
    fn test_exact_complexity_accumulates() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::ON, 1);
        ec.add_work(ComplexityClass::ON, 1);
        assert_eq!(ec.to_string(), "O(2n)");
    }

    #[test]
    fn test_exact_complexity_multiple_tiers() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::OPermutational(2), 1);
        ec.add_work(ComplexityClass::ON, 2);
        assert_eq!(ec.to_string(), "O(n!/(n-2)! + 2n)");
        assert_eq!(ec.simplified(), ComplexityClass::OPermutational(2));
    }

    #[test]
    fn test_exact_complexity_merge() {
        let mut a = ExactComplexity::new();
        a.add_work(ComplexityClass::ON, 2);
        let mut b = ExactComplexity::new();
        b.add_work(ComplexityClass::ON, 1);
        b.add_work(ComplexityClass::OPolynomial(2), 1);
        a.merge(&b);
        assert_eq!(a.to_string(), "O(n^2 + 3n)");
    }

    #[test]
    fn test_exact_complexity_display_single_coeff_1() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::ON, 1);
        assert_eq!(ec.to_string(), "O(n)");
    }

    #[test]
    fn test_exact_complexity_display_o1_only() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::O1, 3);
        assert_eq!(ec.to_string(), "O(3)");
    }

    #[test]
    fn test_exact_complexity_display_omits_o1_when_higher_exists() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::ON, 2);
        ec.add_work(ComplexityClass::O1, 1);
        assert_eq!(ec.to_string(), "O(2n)");
    }

    #[test]
    fn test_exact_complexity_display_empty_is_o1() {
        let ec = ExactComplexity::new();
        assert_eq!(ec.to_string(), "O(1)");
    }

    #[test]
    fn test_exact_complexity_fromstr_simple() {
        let ec = ExactComplexity::from_str("O(n)").unwrap();
        assert_eq!(ec.simplified(), ComplexityClass::ON);
        assert_eq!(ec.to_string(), "O(n)");
    }

    #[test]
    fn test_exact_complexity_fromstr_with_coefficient() {
        let ec = ExactComplexity::from_str("O(2n)").unwrap();
        assert_eq!(ec.to_string(), "O(2n)");
    }

    #[test]
    fn test_exact_complexity_fromstr_multi_term() {
        let ec = ExactComplexity::from_str("O(n^2 + 3n)").unwrap();
        assert_eq!(ec.simplified(), ComplexityClass::OPolynomial(2));
        assert_eq!(ec.to_string(), "O(n^2 + 3n)");
    }

    #[test]
    fn test_exact_complexity_fromstr_permutational() {
        let ec = ExactComplexity::from_str("O(2n!/(n-2)! + n)").unwrap();
        assert_eq!(ec.simplified(), ComplexityClass::OPermutational(2));
        assert_eq!(ec.to_string(), "O(2n!/(n-2)! + n)");
    }

    #[test]
    fn test_exact_complexity_serde_roundtrip() {
        let mut ec = ExactComplexity::new();
        ec.add_work(ComplexityClass::OPermutational(2), 1);
        ec.add_work(ComplexityClass::ON, 3);
        let json = serde_json::to_string(&ec).unwrap();
        let parsed: ExactComplexity = serde_json::from_str(&json).unwrap();
        assert_eq!(ec, parsed);
    }

    #[test]
    fn test_cardinality_display_exact() {
        let c = Cardinality::Exact(BigUint::from(100u64));
        assert_eq!(c.to_string(), "100");
    }

    #[test]
    fn test_cardinality_display_unknown() {
        assert_eq!(Cardinality::Unknown.to_string(), "?");
    }

    #[test]
    fn test_cardinality_display_bounded() {
        let c = Cardinality::Bounded(Symbolic::Filtered(Box::new(Symbolic::Constant(
            BigUint::from(100u64),
        ))));
        assert_eq!(c.to_string(), "\u{2264}100");
    }

    #[test]
    fn test_cardinality_fromstr_exact() {
        assert_eq!(
            Cardinality::from_str("100").unwrap(),
            Cardinality::Exact(BigUint::from(100u64))
        );
    }

    #[test]
    fn test_cardinality_fromstr_unknown() {
        assert_eq!(Cardinality::from_str("?").unwrap(), Cardinality::Unknown);
    }

    #[test]
    fn test_cardinality_fromstr_bounded() {
        let c = Cardinality::from_str("\u{2264}100").unwrap();
        assert!(matches!(c, Cardinality::Bounded(_)));
    }

    #[test]
    fn test_cardinality_ordering() {
        assert!(Cardinality::Exact(BigUint::from(100u64)) < Cardinality::Unknown);
        assert!(
            Cardinality::Exact(BigUint::from(100u64))
                < Cardinality::Bounded(Symbolic::Filtered(Box::new(Symbolic::Constant(
                    BigUint::from(100u64)
                ))))
        );
        assert!(
            Cardinality::Bounded(Symbolic::Filtered(Box::new(Symbolic::Constant(
                BigUint::from(100u64)
            )))) < Cardinality::Unknown
        );
    }

    #[test]
    fn test_cardinality_serde_roundtrip_exact() {
        let c = Cardinality::Exact(BigUint::from(42u64));
        let json = serde_json::to_string(&c).unwrap();
        assert_eq!(json, r#""42""#);
        let parsed: Cardinality = serde_json::from_str(&json).unwrap();
        assert_eq!(parsed, c);
    }

    #[test]
    fn test_cardinality_serde_roundtrip_unknown() {
        let c = Cardinality::Unknown;
        let json = serde_json::to_string(&c).unwrap();
        assert_eq!(json, r#""?""#);
        let parsed: Cardinality = serde_json::from_str(&json).unwrap();
        assert_eq!(parsed, c);
    }

    #[test]
    fn test_cardinality_serde_roundtrip_bounded() {
        let c = Cardinality::Bounded(Symbolic::Filtered(Box::new(Symbolic::Constant(
            BigUint::from(100u64),
        ))));
        let json = serde_json::to_string(&c).unwrap();
        let parsed: Cardinality = serde_json::from_str(&json).unwrap();
        assert_eq!(parsed, c);
    }

    #[test]
    fn test_symbolic_upper_bound_constant() {
        let s = Symbolic::Constant(BigUint::from(100u64));
        assert_eq!(s.upper_bound(), Some(BigUint::from(100u64)));
    }

    #[test]
    fn test_symbolic_upper_bound_filtered() {
        let s = Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64))));
        assert_eq!(s.upper_bound(), Some(BigUint::from(100u64)));
    }

    #[test]
    fn test_symbolic_upper_bound_nested_filtered() {
        let s = Symbolic::Filtered(Box::new(Symbolic::Filtered(Box::new(Symbolic::Constant(
            BigUint::from(100u64),
        )))));
        assert_eq!(s.upper_bound(), Some(BigUint::from(100u64)));
    }

    #[test]
    fn test_symbolic_upper_bound_min_with_filtered() {
        let s = Symbolic::Min(
            Box::new(Symbolic::Filtered(Box::new(Symbolic::Constant(
                BigUint::from(100u64),
            )))),
            Box::new(Symbolic::Constant(BigUint::from(5u64))),
        );
        assert_eq!(s.upper_bound(), Some(BigUint::from(5u64)));
    }

    #[test]
    fn test_symbolic_upper_bound_unknown() {
        assert_eq!(Symbolic::Unknown.upper_bound(), None);
    }

    #[test]
    fn test_symbolic_contains_unknown_false() {
        assert!(!Symbolic::Constant(BigUint::from(100u64)).contains_unknown());
    }

    #[test]
    fn test_symbolic_contains_unknown_true() {
        assert!(Symbolic::Unknown.contains_unknown());
    }

    #[test]
    fn test_symbolic_contains_unknown_nested() {
        let s = Symbolic::Filtered(Box::new(Symbolic::Unknown));
        assert!(s.contains_unknown());
    }

    #[test]
    fn test_classify_as_cardinality_exact() {
        let s = Symbolic::Constant(BigUint::from(100u64));
        assert_eq!(
            s.classify_as_cardinality(),
            Cardinality::Exact(BigUint::from(100u64))
        );
    }

    #[test]
    fn test_classify_as_cardinality_exact_evaluable() {
        let s = Symbolic::Permutations {
            n: Box::new(Symbolic::Constant(BigUint::from(100u64))),
            k: 2,
        };
        assert_eq!(
            s.classify_as_cardinality(),
            Cardinality::Exact(BigUint::from(9900u64))
        );
    }

    #[test]
    fn test_classify_as_cardinality_bounded() {
        let s = Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64))));
        assert!(matches!(
            s.classify_as_cardinality(),
            Cardinality::Bounded(_)
        ));
    }

    #[test]
    fn test_classify_as_cardinality_unknown() {
        assert_eq!(
            Symbolic::Unknown.classify_as_cardinality(),
            Cardinality::Unknown
        );
    }

    #[test]
    fn test_cardinality_max_exact_exact() {
        let a = Cardinality::Exact(BigUint::from(10u64));
        let b = Cardinality::Exact(BigUint::from(20u64));
        assert_eq!(a.max(b), Cardinality::Exact(BigUint::from(20u64)));
    }

    #[test]
    fn test_cardinality_max_exact_unknown() {
        let a = Cardinality::Exact(BigUint::from(10u64));
        let b = Cardinality::Unknown;
        assert_eq!(a.max(b), Cardinality::Unknown);
    }

    #[test]
    fn test_cardinality_max_bounded_exact() {
        let a = Cardinality::Bounded(Symbolic::Filtered(Box::new(Symbolic::Constant(
            BigUint::from(100u64),
        ))));
        let b = Cardinality::Exact(BigUint::from(50u64));
        assert!(matches!(a.max(b), Cardinality::Bounded(_)));
    }

    #[test]
    fn test_symbolic_fromstr_constant() {
        let s = Symbolic::from_str("100").unwrap();
        assert_eq!(s, Symbolic::Constant(BigUint::from(100u64)));
    }

    #[test]
    fn test_symbolic_fromstr_unknown() {
        let s = Symbolic::from_str("?").unwrap();
        assert_eq!(s, Symbolic::Unknown);
    }

    #[test]
    fn test_symbolic_fromstr_filtered() {
        let s = Symbolic::from_str("\u{2264}100").unwrap();
        assert_eq!(
            s,
            Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64))))
        );
    }

    #[test]
    fn test_symbolic_fromstr_permutations() {
        let s = Symbolic::from_str("P(100, 2)").unwrap();
        assert_eq!(
            s,
            Symbolic::Permutations {
                n: Box::new(Symbolic::Constant(BigUint::from(100u64))),
                k: 2
            }
        );
    }

    #[test]
    fn test_symbolic_fromstr_combinations() {
        let s = Symbolic::from_str("C(100, 2)").unwrap();
        assert_eq!(
            s,
            Symbolic::Combinations {
                n: Box::new(Symbolic::Constant(BigUint::from(100u64))),
                k: 2
            }
        );
    }

    #[test]
    fn test_symbolic_fromstr_perm_rep() {
        let s = Symbolic::from_str("100^3").unwrap();
        assert_eq!(
            s,
            Symbolic::PermutationsWithReplacement {
                n: Box::new(Symbolic::Constant(BigUint::from(100u64))),
                k: 3
            }
        );
    }

    #[test]
    fn test_symbolic_fromstr_min() {
        let s = Symbolic::from_str("min(100, 5)").unwrap();
        assert_eq!(
            s,
            Symbolic::Min(
                Box::new(Symbolic::Constant(BigUint::from(100u64))),
                Box::new(Symbolic::Constant(BigUint::from(5u64)))
            )
        );
    }

    #[test]
    fn test_symbolic_fromstr_sum() {
        let s = Symbolic::from_str("10 + 20").unwrap();
        assert_eq!(
            s,
            Symbolic::Sum(vec![
                Symbolic::Constant(BigUint::from(10u64)),
                Symbolic::Constant(BigUint::from(20u64))
            ])
        );
    }

    #[test]
    fn test_symbolic_display_roundtrip() {
        let cases = vec![
            Symbolic::Constant(BigUint::from(100u64)),
            Symbolic::Unknown,
            Symbolic::Filtered(Box::new(Symbolic::Constant(BigUint::from(100u64)))),
            Symbolic::Permutations {
                n: Box::new(Symbolic::Constant(BigUint::from(100u64))),
                k: 2,
            },
            Symbolic::Combinations {
                n: Box::new(Symbolic::Constant(BigUint::from(100u64))),
                k: 3,
            },
            Symbolic::PermutationsWithReplacement {
                n: Box::new(Symbolic::Constant(BigUint::from(10u64))),
                k: 3,
            },
            Symbolic::Min(
                Box::new(Symbolic::Constant(BigUint::from(100u64))),
                Box::new(Symbolic::Constant(BigUint::from(5u64))),
            ),
            Symbolic::Sum(vec![
                Symbolic::Constant(BigUint::from(10u64)),
                Symbolic::Constant(BigUint::from(20u64)),
            ]),
        ];
        for sym in cases {
            let s = sym.to_string();
            let parsed = Symbolic::from_str(&s).unwrap();
            assert_eq!(sym, parsed, "Roundtrip failed for {s}");
        }
    }

    #[test]
    fn test_complexity_class_error_case() {
        assert!(ComplexityClass::from_str("O(invalid)").is_err());
    }

    #[test]
    fn test_exact_complexity_default_is_empty() {
        let ec = ExactComplexity::default();
        assert_eq!(ec.to_string(), "O(1)");
    }

    #[test]
    fn test_exact_complexity_onlogk_factorial_unknown_roundtrip() {
        for (class, expected_multi) in [
            (ComplexityClass::ONLogK(5), "O(n*log(5) + n)"),
            (ComplexityClass::OFactorial, "O(n! + n)"),
            (ComplexityClass::Unknown, "O(? + n)"),
        ] {
            let mut ec = ExactComplexity::new();
            ec.add_work(class.clone(), 1);
            ec.add_work(ComplexityClass::ON, 1);
            assert_eq!(ec.to_string(), expected_multi, "display for {class:?}");
            let parsed = ExactComplexity::from_str(expected_multi).unwrap();
            assert_eq!(
                parsed.to_string(),
                expected_multi,
                "roundtrip for {class:?}"
            );
        }
    }
}

#[cfg(test)]
mod proptests {
    use super::*;
    use proptest::prelude::*;

    fn arb_complexity_class() -> impl Strategy<Value = ComplexityClass> {
        prop_oneof![
            Just(ComplexityClass::O1),
            Just(ComplexityClass::OLogN),
            Just(ComplexityClass::ON),
            (1..100u64).prop_map(ComplexityClass::ONLogK),
            Just(ComplexityClass::ONLogN),
            (2..20u64).prop_map(ComplexityClass::OPolynomial),
            (1..20u64).prop_map(ComplexityClass::OCombinatorial),
            (1..20u64).prop_map(ComplexityClass::OPermutational),
            Just(ComplexityClass::OFactorial),
            Just(ComplexityClass::Unknown),
        ]
    }

    proptest! {
        #[test]
        fn test_complexity_class_ordering_is_total(a in arb_complexity_class(), b in arb_complexity_class()) {
            prop_assert!(a.partial_cmp(&b).is_some());
        }
    }

    proptest! {
        #[test]
        fn test_display_fromstr_roundtrip(c in arb_complexity_class()) {
            let s = c.to_string();
            let parsed = ComplexityClass::from_str(&s).unwrap();
            prop_assert_eq!(c, parsed);
        }
    }

    proptest! {
        #[test]
        fn test_space_monotonicity_collecting_op(k in 1..10u64) {
            let collecting_ops = vec![
                StreamFunctionKind::Permutations(k),
                StreamFunctionKind::Combinations(k),
                StreamFunctionKind::PermutationsWithReplacement(k),
            ];
            for op in &collecting_ops {
                let space = space_for_kind(op);
                prop_assert!(space >= ComplexityClass::ON, "Collecting op {:?} should have space >= O(n)", op);
            }
        }

        #[test]
        fn test_combinatoric_step_work_constant_is_o1(k in 1..10u64, n_val in 1u64..1000) {
            let cardinality = Symbolic::Constant(BigUint::from(n_val));
            prop_assert_eq!(
                step_work_class(&cardinality, &StreamFunctionKind::Permutations(k)),
                ComplexityClass::O1
            );
            prop_assert_eq!(
                step_work_class(&cardinality, &StreamFunctionKind::PermutationsWithReplacement(k)),
                ComplexityClass::O1
            );
            prop_assert_eq!(
                step_work_class(&cardinality, &StreamFunctionKind::Combinations(k)),
                ComplexityClass::O1
            );
        }

        #[test]
        fn test_combinatoric_step_work_unknown_is_asymptotic(k in 1..10u64) {
            let cardinality = Symbolic::Unknown;
            prop_assert_eq!(
                step_work_class(&cardinality, &StreamFunctionKind::Permutations(k)),
                ComplexityClass::OPermutational(k)
            );
            prop_assert_eq!(
                step_work_class(&cardinality, &StreamFunctionKind::PermutationsWithReplacement(k)),
                ComplexityClass::OPolynomial(k)
            );
            prop_assert_eq!(
                step_work_class(&cardinality, &StreamFunctionKind::Combinations(k)),
                ComplexityClass::OCombinatorial(k)
            );
        }
    }

    proptest! {
        #[test]
        fn test_streaming_ops_always_o1_space(_dummy in 0..1i32) {
            let streaming_ops = vec![
                StreamFunctionKind::Map,
                StreamFunctionKind::Filter,
                StreamFunctionKind::FilterMap,
                StreamFunctionKind::Fold,
                StreamFunctionKind::Ok,
                StreamFunctionKind::OkOrPanic,
            ];
            for op in &streaming_ops {
                prop_assert_eq!(space_for_kind(op), ComplexityClass::O1);
            }
        }
    }

    proptest! {
        #[test]
        fn test_serde_roundtrip_proptest(c in arb_complexity_class()) {
            let json = serde_json::to_string(&c).unwrap();
            let parsed: ComplexityClass = serde_json::from_str(&json).unwrap();
            prop_assert_eq!(c, parsed);
        }
    }

    fn arb_exact_complexity() -> impl Strategy<Value = ExactComplexity> {
        proptest::collection::btree_map(
            prop_oneof![
                Just(ComplexityClass::O1),
                Just(ComplexityClass::OLogN),
                Just(ComplexityClass::ON),
                Just(ComplexityClass::ONLogN),
                (1..10u64).prop_map(ComplexityClass::ONLogK),
                (2..10u64).prop_map(ComplexityClass::OPolynomial),
                (1..10u64).prop_map(ComplexityClass::OPermutational),
                (1..10u64).prop_map(ComplexityClass::OCombinatorial),
            ],
            1..10u64,
            1..4,
        )
        .prop_map(|terms| ExactComplexity { terms })
    }

    fn normalize_exact(ec: &ExactComplexity) -> ExactComplexity {
        let has_higher = ec.terms.keys().any(|k| *k > ComplexityClass::O1);
        ExactComplexity {
            terms: ec
                .terms
                .iter()
                .filter(|(class, _)| !has_higher || **class != ComplexityClass::O1)
                .map(|(c, v)| (c.clone(), *v))
                .collect(),
        }
    }

    proptest! {
        #[test]
        fn test_exact_complexity_display_fromstr_roundtrip(ec in arb_exact_complexity()) {
            let s = ec.to_string();
            let parsed = ExactComplexity::from_str(&s).unwrap();
            let expected = normalize_exact(&ec);
            prop_assert_eq!(expected, parsed);
        }
    }

    proptest! {
        #[test]
        fn test_exact_complexity_serde_roundtrip_proptest(ec in arb_exact_complexity()) {
            let json = serde_json::to_string(&ec).unwrap();
            let parsed: ExactComplexity = serde_json::from_str(&json).unwrap();
            let expected = normalize_exact(&ec);
            prop_assert_eq!(expected, parsed);
        }
    }

    proptest! {
        #[test]
        fn test_exact_complexity_simplified_is_max_term(ec in arb_exact_complexity()) {
            let simplified = ec.simplified();
            for class in ec.terms.keys() {
                prop_assert!(simplified >= *class);
            }
        }
    }

    fn arb_symbolic_constant() -> impl Strategy<Value = Symbolic> {
        (1u64..1000).prop_map(|n| Symbolic::Constant(BigUint::from(n)))
    }

    fn arb_symbolic_product_part() -> impl Strategy<Value = Symbolic> {
        prop_oneof![
            arb_symbolic_constant(),
            Just(Symbolic::Unknown),
            arb_symbolic_constant().prop_map(|s| Symbolic::Filtered(Box::new(s))),
            (arb_symbolic_constant(), 1u64..4)
                .prop_map(|(s, k)| Symbolic::PermutationsWithReplacement { n: Box::new(s), k }),
            proptest::collection::vec(arb_symbolic_constant(), 2..4).prop_map(Symbolic::Sum),
            proptest::collection::vec(arb_symbolic_constant(), 2..4).prop_map(Symbolic::Product),
        ]
    }

    fn arb_symbolic() -> impl Strategy<Value = Symbolic> {
        prop_oneof![
            arb_symbolic_constant(),
            Just(Symbolic::Unknown),
            arb_symbolic_constant().prop_map(|s| Symbolic::Filtered(Box::new(s))),
            (arb_symbolic_constant(), 1u64..5)
                .prop_map(|(s, k)| Symbolic::Permutations { n: Box::new(s), k }),
            (arb_symbolic_constant(), 1u64..5)
                .prop_map(|(s, k)| Symbolic::Combinations { n: Box::new(s), k }),
            (arb_symbolic_constant(), 1u64..4)
                .prop_map(|(s, k)| Symbolic::PermutationsWithReplacement { n: Box::new(s), k }),
            (arb_symbolic_constant(), arb_symbolic_constant())
                .prop_map(|(a, b)| Symbolic::Min(Box::new(a), Box::new(b))),
            proptest::collection::vec(arb_symbolic_constant(), 2..4).prop_map(Symbolic::Sum),
            proptest::collection::vec(arb_symbolic_product_part(), 2..4)
                .prop_map(Symbolic::Product),
            proptest::collection::vec(arb_symbolic_constant(), 2..4)
                .prop_map(|parts| Symbolic::Filtered(Box::new(Symbolic::Product(parts)))),
            (
                proptest::collection::vec(arb_symbolic_constant(), 2..4),
                1u64..4
            )
                .prop_map(|(parts, k)| Symbolic::PermutationsWithReplacement {
                    n: Box::new(Symbolic::Product(parts)),
                    k
                }),
        ]
    }

    fn arb_cardinality() -> impl Strategy<Value = Cardinality> {
        prop_oneof![
            (1u64..10000).prop_map(|n| Cardinality::Exact(BigUint::from(n))),
            arb_symbolic_constant()
                .prop_map(|s| Cardinality::Bounded(Symbolic::Filtered(Box::new(s)))),
            Just(Cardinality::Unknown),
        ]
    }

    proptest! {
        #[test]
        fn test_cardinality_display_fromstr_roundtrip(c in arb_cardinality()) {
            let s = c.to_string();
            let parsed = Cardinality::from_str(&s).unwrap();
            prop_assert_eq!(c, parsed);
        }
    }

    proptest! {
        #[test]
        fn test_cardinality_serde_roundtrip_proptest(c in arb_cardinality()) {
            let json = serde_json::to_string(&c).unwrap();
            let parsed: Cardinality = serde_json::from_str(&json).unwrap();
            prop_assert_eq!(c, parsed);
        }
    }

    proptest! {
        #[test]
        fn test_cardinality_max_commutativity_exact(a_val in 1u64..10000, b_val in 1u64..10000) {
            let a = Cardinality::Exact(BigUint::from(a_val));
            let b = Cardinality::Exact(BigUint::from(b_val));
            let ab = a.clone().max(b.clone());
            let ba = b.max(a);
            prop_assert_eq!(ab, ba);
        }
    }

    proptest! {
        #[test]
        fn test_cardinality_ordering_is_total(a in arb_cardinality(), b in arb_cardinality()) {
            prop_assert!(a.partial_cmp(&b).is_some());
        }
    }

    proptest! {
        #[test]
        fn test_symbolic_upper_bound_ge_try_evaluate(sym in arb_symbolic()) {
            if let (Some(exact), Some(upper)) = (sym.try_evaluate(), sym.upper_bound()) {
                prop_assert!(upper >= exact, "upper_bound ({upper}) must be >= try_evaluate ({exact})");
            }
        }
    }

    proptest! {
        #[test]
        fn test_symbolic_display_fromstr_roundtrip(sym in arb_symbolic()) {
            let s = sym.to_string();
            let parsed = Symbolic::from_str(&s).unwrap();
            prop_assert_eq!(sym, parsed);
        }
    }

    fn chain_source(declarations: usize) -> String {
        let mut src = String::from("fn f(a: i32) -> i32 { a }\nv0 = range(0, 3)\n");
        for i in 1..=declarations {
            src.push_str(&format!("v{i} = v{}.map(f)\n", i - 1));
        }
        src.push_str(&format!("v{declarations}.return\n"));
        src
    }

    fn steps_applied_for(src: &str) -> usize {
        STEPS_APPLIED.with(|c| c.set(0));
        crate::parser::PestParser::analyze(src).unwrap();
        STEPS_APPLIED.with(|c| c.get())
    }

    #[test]
    fn variable_chain_applies_each_step_once() {
        for declarations in [1, 10, 100, 1000] {
            assert_eq!(
                steps_applied_for(&chain_source(declarations)),
                declarations,
                "{declarations} chained declarations"
            );
        }
    }

    #[test]
    fn consumers_apply_only_their_own_steps_on_top_of_the_variable() {
        let mut src = chain_source(50);
        src.push_str("v50.map(f).map(f).return\nv50.return\n");
        assert_eq!(steps_applied_for(&src), 50 + 2);
    }

    #[test]
    fn step_count_grows_linearly_with_chain_length() {
        let small = steps_applied_for(&chain_source(500));
        let large = steps_applied_for(&chain_source(2000));
        assert_eq!(large, small * 4);
    }
}

#[cfg(test)]
pub(crate) mod cardinality_join {
    use super::*;
    use proptest::prelude::*;

    fn size(name: &str) -> Symbolic {
        Symbolic::Param(SizeName::new(name).unwrap())
    }

    fn tree(with_sizes: bool) -> BoxedStrategy<Symbolic> {
        let leaf = if with_sizes {
            prop_oneof![
                (0u64..20).prop_map(|v| Symbolic::Constant(BigUint::from(v))),
                Just(size("n")),
                Just(size("m")),
            ]
            .boxed()
        } else {
            (0u64..20)
                .prop_map(|v| Symbolic::Constant(BigUint::from(v)))
                .boxed()
        };
        leaf.prop_recursive(3, 12, 3, |inner| {
            prop_oneof![
                inner.clone().prop_map(|n| Symbolic::Filtered(Box::new(n))),
                (inner.clone(), 0u64..3)
                    .prop_map(|(n, k)| Symbolic::Permutations { n: Box::new(n), k }),
                (inner.clone(), 0u64..3).prop_map(|(n, k)| {
                    Symbolic::PermutationsWithReplacement { n: Box::new(n), k }
                }),
                (inner.clone(), 0u64..3)
                    .prop_map(|(n, k)| Symbolic::Combinations { n: Box::new(n), k }),
                (inner.clone(), inner.clone())
                    .prop_map(|(a, b)| Symbolic::Min(Box::new(a), Box::new(b))),
                prop::collection::vec(inner.clone(), 2..4).prop_map(Symbolic::Sum),
                prop::collection::vec(inner, 0..4).prop_map(Symbolic::Product),
            ]
        })
        .boxed()
    }

    fn open() -> BoxedStrategy<Cardinality> {
        tree(true)
            .prop_filter("mentions a size", depends_on_bindings)
            .prop_map(Cardinality::Bounded)
            .boxed()
    }

    fn closed() -> BoxedStrategy<Cardinality> {
        prop_oneof![
            (0u64..50).prop_map(|v| Cardinality::Exact(BigUint::from(v))),
            tree(false).prop_map(Cardinality::Bounded),
        ]
        .boxed()
    }

    fn any_cardinality() -> BoxedStrategy<Cardinality> {
        prop_oneof![open(), closed()].boxed()
    }

    fn ceiling(cardinality: &Cardinality, bindings: &SizeBindings) -> Option<BigUint> {
        match cardinality {
            Cardinality::Exact(v) => Some(v.clone()),
            Cardinality::Bounded(sym) => sym.upper_bound_with(bindings),
            Cardinality::Unknown => None,
        }
    }

    fn at(n: u64, m: u64) -> SizeBindings {
        SizeBindings::from([
            (SizeName::new("n").unwrap(), BigUint::from(n)),
            (SizeName::new("m").unwrap(), BigUint::from(m)),
        ])
    }

    fn fold(items: &[Cardinality]) -> Cardinality {
        items
            .iter()
            .cloned()
            .fold(Cardinality::Exact(BigUint::zero()), Cardinality::max)
    }

    #[test]
    fn a_bound_variable_consumed_twice_gives_one_program_cardinality_in_either_order() {
        let linear = Cardinality::Bounded(size("n"));
        let quadratic = Cardinality::Bounded(Symbolic::Permutations {
            n: Box::new(size("n")),
            k: 2,
        });
        let forward = fold_program_cardinality([linear.clone(), quadratic.clone()]);
        let backward = fold_program_cardinality([quadratic, linear]);
        assert_eq!(forward, backward);
        assert_eq!(forward.to_string(), "$n + P($n, 2)");
    }

    #[test]
    fn shared_terms_are_counted_once_and_repeated_terms_keep_their_multiplicity() {
        let twice: Cardinality = "$n + $n".parse().unwrap();
        let once: Cardinality = "$n".parse().unwrap();
        assert_eq!(twice.clone().max(once.clone()), twice);
        assert_eq!(once.clone().max(twice.clone()), twice);
        let joined = "$n + 4"
            .parse::<Cardinality>()
            .unwrap()
            .max("$m + \u{2264}9".parse().unwrap());
        assert_eq!(joined.to_string(), "$m + $n + \u{2264}9");
        assert_eq!(
            Cardinality::Exact(BigUint::from(7u32))
                .max("$n".parse().unwrap())
                .to_string(),
            "$n + 7"
        );
        assert_eq!(
            Cardinality::Exact(BigUint::zero()).max("$n".parse().unwrap()),
            "$n".parse().unwrap()
        );
        assert_eq!(
            Cardinality::Unknown.max("$n".parse().unwrap()),
            Cardinality::Unknown
        );
    }

    #[test]
    fn closed_streams_keep_the_default_fold() {
        let cardinalities = [
            Cardinality::Exact(BigUint::from(100u32)),
            Cardinality::Bounded(Symbolic::Filtered(Box::new(Symbolic::Constant(
                BigUint::from(3u32),
            )))),
        ];
        assert_eq!(
            fold_program_cardinality(cardinalities.clone()),
            fold(&cardinalities)
        );
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(512))]

        #[test]
        fn max_with_a_size_is_commutative_and_bounds_both_sides(
            a in any_cardinality(),
            b in any_cardinality(),
        ) {
            prop_assume!(a.mentions_size() || b.mentions_size());
            let ab = a.clone().max(b.clone());
            let ba = b.clone().max(a.clone());
            prop_assert_eq!(&ab, &ba);
            prop_assert_eq!(ab.clone().max(ab.clone()), ab.clone());
            for n in 0..10 {
                for bindings in [at(n, n), at(n, 9 - n)] {
                    let joined = ceiling(&ab, &bindings).expect("every size is bound");
                    for side in [&a, &b] {
                        let side = ceiling(side, &bindings).expect("every size is bound");
                        prop_assert!(joined >= side, "{} < {} at n={}", ab, side, n);
                    }
                }
            }
        }

        #[test]
        fn max_over_sized_streams_does_not_depend_on_their_order(
            items in prop::collection::vec(open(), 1..5),
            reordered in prop::collection::vec(open(), 1..5).prop_flat_map(|v| Just(v).prop_shuffle()),
            rotation in any::<usize>(),
        ) {
            let mut rotated = items.clone();
            let len = rotated.len();
            rotated.rotate_left(rotation % len);
            rotated.reverse();
            prop_assert_eq!(fold(&items), fold(&rotated));
            let mut sorted = reordered.clone();
            sorted.sort_by_cached_key(|c| c.to_string());
            prop_assert_eq!(fold(&reordered), fold(&sorted));
        }

        #[test]
        fn with_a_sized_stream_the_program_fold_ignores_order_and_bounds_every_stream(
            sized in open(),
            others in prop::collection::vec(any_cardinality(), 0..5),
            rotation in any::<usize>(),
        ) {
            let mut streams = others.clone();
            streams.push(sized);
            let forward = fold_program_cardinality(streams.clone());
            let mut reversed = streams.clone();
            reversed.reverse();
            let mut rotated = streams.clone();
            let len = rotated.len();
            rotated.rotate_left(rotation % len);
            prop_assert_eq!(&forward, &fold_program_cardinality(reversed));
            prop_assert_eq!(&forward, &fold_program_cardinality(rotated));
            for n in 0..10 {
                for bindings in [at(n, n), at(n, 9 - n)] {
                    let joined = ceiling(&forward, &bindings).expect("every size is bound");
                    for stream in &streams {
                        let one = ceiling(stream, &bindings).expect("every size is bound");
                        prop_assert!(joined >= one, "{} < {} at n={}", forward, stream, n);
                    }
                }
            }
        }

        #[test]
        fn a_question_mark_in_a_bounded_value_is_kept_as_an_unbounded_term(
            a in unknown_bearing(),
            b in prop_oneof![unknown_bearing(), closed()],
        ) {
            let ab = a.clone().max(b.clone());
            prop_assert_eq!(&ab, &b.clone().max(a.clone()));
            let Cardinality::Bounded(joined) = &ab else {
                return Err(TestCaseError::fail(format!("{ab:?} is not bounded")));
            };
            prop_assert!(depends_on_bindings(joined), "{}", ab);
            prop_assert_eq!(ceiling(&ab, &at(3, 3)), None);
        }
    }

    fn too_large_to_compute() -> BoxedStrategy<Cardinality> {
        prop_oneof![
            (3u64..10, 524_289u64..530_000).prop_map(|(n, k)| {
                Symbolic::PermutationsWithReplacement {
                    n: Box::new(Symbolic::Constant(BigUint::from(n))),
                    k,
                }
            }),
            (52_429u64..60_000).prop_map(|k| Symbolic::Permutations {
                n: Box::new(Symbolic::Constant(BigUint::from(1_000_000u32))),
                k,
            }),
        ]
        .prop_map(Cardinality::Bounded)
        .boxed()
    }

    fn flattened(cardinality: &Cardinality) -> Vec<Symbolic> {
        match cardinality {
            Cardinality::Bounded(Symbolic::Sum(parts)) => parts.clone(),
            Cardinality::Bounded(part) => vec![part.clone()],
            Cardinality::Exact(v) => vec![Symbolic::Constant(v.clone())],
            Cardinality::Unknown => vec![Symbolic::Unknown],
        }
    }

    #[cfg(target_family = "wasm")]
    pub(crate) fn within_deadline(body: fn()) {
        body()
    }

    #[cfg(not(target_family = "wasm"))]
    pub(crate) fn within_deadline(body: fn()) {
        let deadline = std::time::Duration::from_secs(600);
        let (done, finished) = std::sync::mpsc::channel();
        let worker = std::thread::Builder::new()
            .stack_size(2 << 20)
            .spawn(move || {
                body();
                let _ = done.send(());
            })
            .expect("spawn a 2 MiB thread");
        match finished.recv_timeout(deadline) {
            Ok(()) => worker.join().expect("the check panicked"),
            Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {
                panic!("the check did not finish within {deadline:?}")
            }
            Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => {
                let _ = worker.join();
                panic!("the check panicked")
            }
        }
    }

    #[test]
    fn a_count_too_large_to_compute_is_never_dropped_from_a_join() {
        within_deadline(|| {
            let strategy = (
                prop::collection::vec(too_large_to_compute(), 1..3),
                prop::collection::vec(prop_oneof![closed(), open()], 0..4),
                any::<usize>(),
            );
            let mut runner =
                proptest::test_runner::TestRunner::new(ProptestConfig::with_cases(256));
            runner
                .run(&strategy, |(huge, others, rotation)| {
                    let mut streams = others.clone();
                    streams.extend(huge.iter().cloned());
                    let joined = fold_program_cardinality(streams.clone());
                    let len = streams.len();
                    streams.rotate_left(rotation % len);
                    prop_assert_eq!(&joined, &fold_program_cardinality(streams.clone()));
                    let mut parts = flattened(&joined);
                    let mut distinct: Vec<&Cardinality> = Vec::new();
                    for stream in &huge {
                        if !distinct.contains(&stream) {
                            distinct.push(stream);
                        }
                    }
                    for stream in distinct {
                        for term in flattened(stream) {
                            let index = parts.iter().position(|p| *p == term);
                            prop_assert!(index.is_some(), "{} lost {}", joined, term);
                            if let Some(index) = index {
                                parts.swap_remove(index);
                            }
                        }
                    }
                    prop_assert_eq!(ceiling(&joined, &at(3, 3)), None);
                    let pair = huge[0].clone().max(Cardinality::Exact(BigUint::from(5u32)));
                    prop_assert!(flattened(&pair).contains(&flattened(&huge[0])[0]));
                    Ok(())
                })
                .unwrap();
        });
    }

    #[test]
    fn identical_huge_counts_join_to_one_copy_and_keep_it() {
        for huge in [
            Cardinality::Bounded(Symbolic::Permutations {
                n: Box::new(Symbolic::Constant(BigUint::from(1_000_000u32))),
                k: 55789,
            }),
            Cardinality::Bounded(Symbolic::PermutationsWithReplacement {
                n: Box::new(Symbolic::Constant(BigUint::from(8u32))),
                k: 528127,
            }),
        ] {
            let joined = fold_program_cardinality(vec![huge.clone(), huge.clone()]);
            assert_eq!(joined, huge);
            assert_eq!(flattened(&joined), flattened(&huge));
        }
    }

    fn unknown_bearing() -> BoxedStrategy<Cardinality> {
        let leaf = prop_oneof![
            (0u64..20).prop_map(|v| Symbolic::Constant(BigUint::from(v))),
            Just(Symbolic::Unknown),
        ];
        leaf.prop_recursive(3, 12, 3, |inner| {
            prop_oneof![
                inner.clone().prop_map(|n| Symbolic::Filtered(Box::new(n))),
                (inner.clone(), 0u64..3)
                    .prop_map(|(n, k)| Symbolic::Permutations { n: Box::new(n), k }),
                (inner.clone(), inner.clone())
                    .prop_map(|(a, b)| Symbolic::Min(Box::new(a), Box::new(b))),
                prop::collection::vec(inner.clone(), 2..4).prop_map(Symbolic::Sum),
                prop::collection::vec(inner, 0..4).prop_map(Symbolic::Product),
            ]
        })
        .prop_filter("contains ?", |s| {
            s.contains_unknown() && s.upper_bound().is_none()
        })
        .prop_map(Cardinality::Bounded)
        .boxed()
    }

    #[test]
    fn a_question_mark_beside_a_number_keeps_both() {
        let unknown_pair = Symbolic::Min(Box::new(Symbolic::Unknown), Box::new(Symbolic::Unknown));
        assert_eq!(
            Cardinality::Bounded(Symbolic::Constant(BigUint::zero()))
                .max(Cardinality::Bounded(unknown_pair.clone())),
            Cardinality::Bounded(unknown_pair.clone())
        );
        assert_eq!(
            Cardinality::Exact(BigUint::from(4u32))
                .max(Cardinality::Bounded(unknown_pair))
                .to_string(),
            "4 + min(?, ?)"
        );
    }

    #[test]
    fn a_sized_program_bounds_a_large_exact_stream_beside_a_filtered_one() {
        let filtered_seven = Cardinality::Bounded(Symbolic::Filtered(Box::new(
            Symbolic::Constant(BigUint::from(7u32)),
        )));
        let sized = Cardinality::Bounded(Symbolic::Combinations {
            n: Box::new(size("n")),
            k: 2,
        });
        let joined = fold_program_cardinality([
            Cardinality::Exact(BigUint::from(100u32)),
            filtered_seven,
            sized,
        ]);
        assert_eq!(joined.to_string(), "100 + C($n, 2)");
        for n in 0..15 {
            assert!(ceiling(&joined, &at(n, n)).unwrap() >= BigUint::from(100u32));
        }
        assert_eq!(
            fold_program_cardinality([Cardinality::Bounded(size("n")), Cardinality::Unknown]),
            Cardinality::Unknown
        );
    }

    #[test]
    fn the_verifiers_mixed_triple_folds_the_same_in_every_order() {
        let a: Cardinality = "\u{2264}$n".parse().unwrap();
        let b: Cardinality = "\u{2264}\u{2264}0".parse().unwrap();
        let c = Cardinality::Exact(BigUint::one());
        let orders = [
            [a.clone(), b.clone(), c.clone()],
            [a.clone(), c.clone(), b.clone()],
            [b.clone(), a.clone(), c.clone()],
            [b.clone(), c.clone(), a.clone()],
            [c.clone(), a.clone(), b.clone()],
            [c, b, a],
        ];
        let first = fold_program_cardinality(orders[0].clone());
        for order in orders {
            assert_eq!(fold_program_cardinality(order), first);
        }
        assert_eq!(first.to_string(), "1 + \u{2264}$n");
    }
}

#[cfg(test)]
mod product {
    use super::*;

    fn count(text: &str) -> Symbolic {
        Symbolic::from_str(text).unwrap_or_else(|e| panic!("{text}: {e}"))
    }

    #[test]
    fn the_class_of_a_product_adds_the_degrees_of_its_parts() {
        for (text, class) in [
            ("$n * $m", ComplexityClass::OPolynomial(2)),
            ("$n * 5", ComplexityClass::ON),
            ("C($n, 2) * $m", ComplexityClass::OPolynomial(3)),
            ("$n^2 * P($m, 3)", ComplexityClass::OPolynomial(5)),
            ("? * $n", ComplexityClass::Unknown),
            ("3 * 5", ComplexityClass::O1),
        ] {
            assert_eq!(cardinality_to_time_class(&count(text)), class, "{text}");
        }
    }

    #[test]
    fn a_product_with_one_growing_part_keeps_the_class_of_that_part() {
        for (text, class) in [
            ("5 * $n", ComplexityClass::ON),
            ("5 * \u{2264}$n * 2", ComplexityClass::ON),
            ("C($n, 2) * 5", ComplexityClass::OCombinatorial(2)),
            ("3 * P($n, 4)", ComplexityClass::OPermutational(4)),
            ("$n^3 * C(9, 2)", ComplexityClass::OPolynomial(3)),
            ("($n * 5) * 7", ComplexityClass::ON),
            ("(C($n, 2) * 5) * 7", ComplexityClass::OCombinatorial(2)),
            ("$n^0 * $m", ComplexityClass::ON),
        ] {
            assert_eq!(cardinality_to_time_class(&count(text)), class, "{text}");
        }
    }

    #[test]
    fn the_class_of_a_product_is_never_below_a_part_that_grows() {
        for (text, class) in [
            ("$n * $n", ComplexityClass::OPolynomial(2)),
            ("$n * $m * $k", ComplexityClass::OPolynomial(3)),
            ("($n * $m) * $k", ComplexityClass::OPolynomial(3)),
            ("($n * $m) * 5", ComplexityClass::OPolynomial(2)),
            ("($n + P($n, 2)) * $m", ComplexityClass::OPolynomial(3)),
            ("\u{2264}$n * \u{2264}$m", ComplexityClass::OPolynomial(2)),
            ("\u{2264}5 * \u{2264}7", ComplexityClass::OPolynomial(2)),
            ("min($n, 5) * $m", ComplexityClass::ON),
            ("C($n, 2) * C($m, 2)", ComplexityClass::OPolynomial(4)),
            ("($n * $m)^2 * $k", ComplexityClass::OPolynomial(5)),
            ("C(C($n, 3), 2) * $m", ComplexityClass::OPolynomial(7)),
            ("C(C($n, 3), 2) * 5", ComplexityClass::OPolynomial(6)),
            ("P($n^2, 3) * $m", ComplexityClass::OPolynomial(7)),
            ("(C(C($n, 3), 2) + $n) * 5", ComplexityClass::OPolynomial(6)),
            ("min(C($n, 2)^2, $m) * $k", ComplexityClass::OPolynomial(5)),
            ("min(5, ?) * $n", ComplexityClass::ON),
            ("min(?, 5) * $n", ComplexityClass::ON),
            ("($n + ?) * $m", ComplexityClass::Unknown),
            ("\u{2264}C($n, 2) * $m", ComplexityClass::OPolynomial(3)),
            ("$n * ?", ComplexityClass::Unknown),
            ("0 * ?", ComplexityClass::Unknown),
            ("5 * (? * 3)", ComplexityClass::Unknown),
            ("$n * P(?, 2)", ComplexityClass::Unknown),
        ] {
            assert_eq!(cardinality_to_time_class(&count(text)), class, "{text}");
        }
        assert_eq!(
            cardinality_to_time_class(&count("$n * $m + $k")),
            ComplexityClass::OPolynomial(2)
        );
        assert_eq!(
            cardinality_to_time_class(&count("$n^18446744073709551615 * $m * $k")),
            ComplexityClass::OPolynomial(u64::MAX)
        );
    }

    #[test]
    fn a_product_with_one_part_or_none_has_the_class_of_what_it_holds() {
        assert_eq!(
            cardinality_to_time_class(&Symbolic::Product(vec![])),
            ComplexityClass::O1
        );
        assert_eq!(
            Symbolic::Product(vec![]).classify_as_time(),
            ComplexityClass::O1
        );
        assert_eq!(
            cardinality_to_time_class(&Symbolic::Product(vec![count("$n")])),
            ComplexityClass::ON
        );
        assert_eq!(
            Symbolic::Product(vec![count("$n")]).classify_as_time(),
            ComplexityClass::ON
        );
        assert_eq!(
            Symbolic::Product(vec![count("$n^0"), count("5")]).classify_as_time(),
            ComplexityClass::O1
        );
        assert_eq!(
            cardinality_to_time_class(&Symbolic::Product(vec![count("C($n, 3)")])),
            ComplexityClass::OCombinatorial(3)
        );
    }

    #[test]
    fn a_count_without_a_product_takes_at_least_the_class_of_its_degree() {
        for (text, class) in [
            ("C(C($n, 3), 2)", ComplexityClass::OPolynomial(6)),
            ("P($n^2, 3)", ComplexityClass::OPolynomial(6)),
            ("$n + C($n, 2)", ComplexityClass::OCombinatorial(2)),
            ("min($n, 5)", ComplexityClass::ON),
            ("\u{2264}5", ComplexityClass::ON),
        ] {
            assert_eq!(cardinality_to_time_class(&count(text)), class, "{text}");
        }
    }

    #[test]
    fn a_combinatorial_step_over_a_count_of_unclassified_growth_is_unknown() {
        let stage = StreamFunctionKind::Combinations(2);
        for text in ["2^$n", "min(2^$n, $n^3)", "$n!", "\u{2264}2^$n"] {
            assert_eq!(
                step_work_class(&count(text), &stage),
                ComplexityClass::Unknown,
                "{text}"
            );
        }
        for text in ["?", "min(2^$n, 5)"] {
            assert_ne!(
                step_work_class(&count(text), &stage),
                ComplexityClass::Unknown,
                "{text}"
            );
        }
    }

    #[test]
    fn a_count_is_capped_when_a_cap_bounds_every_part_that_grows() {
        for text in [
            "min($n, 5)",
            "min(5, $n)",
            "min(min($n, 5), $m)",
            "C(min($n, 5), 2)",
            "min($n, 5) + 3",
            "min($n, 5) * min($m, 3)",
            "C($n, 0)",
            "P($n, 0)",
            "\u{2264}min($n, 5)",
        ] {
            assert!(is_capped(&count(text)), "{text}");
        }
        for text in [
            "\u{2264}5",
            "C(\u{2264}5, 2)",
            "min($n, $m)",
            "min($n, 5) + $m",
            "min($n, 5) * $m",
            "5",
            "$n^0",
        ] {
            assert!(!is_capped(&count(text)), "{text}");
        }
    }

    #[test]
    fn the_degree_of_a_count_multiplies_through_nested_constructors() {
        for (text, degree) in [
            ("5", Some(0)),
            ("C(5, 2)", Some(0)),
            ("$n", Some(1)),
            ("\u{2264}$n", Some(1)),
            ("\u{2264}5", Some(1)),
            ("\u{2264}C($n, 2)", Some(2)),
            ("C(C($n, 3), 2)", Some(6)),
            ("C(min($n, $m), 2)", Some(2)),
            ("min(C($n, 3), 5)", Some(3)),
            ("C(min(C($n, 3), 5), 2)", Some(0)),
            ("C(\u{2264}min(C($n, 3), 5), 2)", Some(0)),
            ("P($n, 2)^3", Some(6)),
            ("$n^0", Some(0)),
            ("min($n^2, $m)", Some(2)),
            ("$n + $m^3 + 2", Some(3)),
            ("$n * $m^3 * 2", Some(4)),
            ("$n^18446744073709551615^2", Some(u64::MAX)),
            ("?", None),
            ("C(?, 2)", None),
            ("min(?, 2)", None),
            ("$n + ?", None),
            ("$n * ?", None),
            ("\u{2264}?", None),
        ] {
            assert_eq!(count_degree(&count(text)), degree, "{text}");
        }
    }

    #[test]
    fn only_polynomial_classes_have_a_degree() {
        assert_eq!(class_degree(&ComplexityClass::O1), Some(0));
        assert_eq!(class_degree(&ComplexityClass::ON), Some(1));
        assert_eq!(class_degree(&ComplexityClass::OPolynomial(4)), Some(4));
        assert_eq!(class_degree(&ComplexityClass::OCombinatorial(5)), Some(5));
        assert_eq!(class_degree(&ComplexityClass::OPermutational(6)), Some(6));
        for class in [
            ComplexityClass::OLogN,
            ComplexityClass::ONLogK(2),
            ComplexityClass::ONLogN,
            ComplexityClass::OFactorial,
            ComplexityClass::Unknown,
        ] {
            assert_eq!(class_degree(&class), None, "{class}");
        }
    }

    #[test]
    fn a_product_is_constant_only_when_every_part_is() {
        for (text, constant_count, constant_bound, depends) in [
            ("3 * 5", true, true, false),
            ("3 * C(5, 2)", true, true, false),
            ("3 * \u{2264}5", false, true, false),
            ("3 * $n", false, false, true),
            ("\u{2264}5 * $n", false, false, true),
            ("3 * ?", false, false, true),
            ("3 * (5 * $n)", false, false, true),
            ("3 * (5 * \u{2264}7)", false, true, false),
        ] {
            let tree = count(text);
            assert_eq!(is_constant_count(&tree), constant_count, "{text}");
            assert_eq!(is_constant_upper_bound(&tree), constant_bound, "{text}");
            assert_eq!(depends_on_bindings(&tree), depends, "{text}");
        }
        let empty = Symbolic::Product(vec![]);
        assert!(is_constant_count(&empty));
        assert!(is_constant_upper_bound(&empty));
        assert!(!depends_on_bindings(&empty));
    }

    #[test]
    fn the_work_of_a_step_over_a_product_follows_its_class() {
        let map = StreamFunctionKind::Map;
        assert_eq!(
            step_work_class(&count("$n * $m"), &map),
            ComplexityClass::OPolynomial(2)
        );
        assert_eq!(step_work_class(&count("3 * 5"), &map), ComplexityClass::O1);
        assert_eq!(
            step_work_class(&count("3 * \u{2264}5"), &map),
            ComplexityClass::O1
        );
        assert_eq!(
            step_work_class(&count("? * $n"), &map),
            ComplexityClass::Unknown
        );
        assert_eq!(
            step_space_class(&count("$n * $m"), &StreamFunctionKind::Combinations(2)),
            ComplexityClass::OPolynomial(2)
        );
    }

    #[test]
    fn a_product_is_one_term_of_a_cardinality() {
        let pairs: Cardinality = "$n * $m".parse().unwrap();
        let linear: Cardinality = "$n".parse().unwrap();
        let joined = pairs.clone().max(linear.clone());
        assert_eq!(joined, linear.clone().max(pairs.clone()));
        assert_eq!(joined.to_string(), "$n + $n * $m");
        assert_eq!(pairs.clone().max(pairs.clone()), pairs);
        let (open, closed) = pairs.clone().summands();
        assert_eq!(open, vec![count("$n * $m")]);
        assert_eq!(closed, None);

        let fixed: Cardinality = "\u{2264}3 * 5".parse().unwrap();
        let (open, closed) = fixed.clone().summands();
        assert!(open.is_empty());
        assert_eq!(closed, Some(count("\u{2264}3 * 5")));
        assert_eq!(
            fixed.clone().max(linear.clone()).to_string(),
            "$n + \u{2264}3 * 5"
        );
        assert_eq!(
            fixed.clone().max(Cardinality::Exact(BigUint::from(20u32))),
            fixed
        );
        assert_eq!(
            fold_program_cardinality([pairs.clone(), fixed, linear]).to_string(),
            "$n + $n * $m + \u{2264}3 * 5"
        );
        let summed: Cardinality = "($n + 1) * $m".parse().unwrap();
        assert_eq!(summed.summands().0, vec![count("($n + 1) * $m")]);
    }

    #[test]
    fn a_constant_product_classifies_as_an_exact_cardinality() {
        assert_eq!(
            count("3 * 5").classify_as_cardinality(),
            Cardinality::Exact(BigUint::from(15u32))
        );
        assert_eq!(
            count("3 * $n").classify_as_cardinality(),
            Cardinality::Bounded(count("3 * $n"))
        );
        assert_eq!(
            count("3 * ?").classify_as_cardinality(),
            Cardinality::Unknown
        );
        assert_eq!(
            "3 * 5".parse::<Cardinality>().unwrap(),
            Cardinality::Bounded(count("3 * 5"))
        );
    }

    #[test]
    fn a_cardinality_with_a_product_round_trips_through_json() {
        let pairs: Cardinality = "($a + $b) * \u{2264}($c * $d)^2".parse().unwrap();
        let json = serde_json::to_string(&pairs).unwrap();
        assert_eq!(json, "\"($a + $b) * \u{2264}($c * $d)^2\"");
        assert_eq!(serde_json::from_str::<Cardinality>(&json).unwrap(), pairs);
    }

    #[test]
    fn the_scan_counts_a_product_as_one_level_and_a_grouping_parenthesis_as_none() {
        let limit = Symbolic::MAX_NOTATION_DEPTH;
        let powers = |count: usize| format!("1{}", "^2".repeat(count));
        for (text, accepted) in [
            (format!("{} * 2", powers(limit - 1)), true),
            (format!("{} * 2", powers(limit)), false),
            (format!("2 * {}", powers(limit - 1)), true),
            (format!("2 * {}", powers(limit)), false),
            (format!("{} * 2 + 3", powers(limit - 2)), true),
            (format!("{} * 2 + 3", powers(limit - 1)), false),
            (format!("3 + {} * 2", powers(limit - 2)), true),
            (format!("3 + 2 * {}", powers(limit - 1)), false),
            (format!("({})", powers(limit)), true),
            (format!("(({}))", powers(limit)), true),
            (format!("({}^2)", powers(limit)), false),
            (format!("({}){}", powers(30), "^2".repeat(limit - 30)), true),
            (
                format!("({}){}", powers(30), "^2".repeat(limit - 29)),
                false,
            ),
            (
                format!("({} * 2){}", powers(29), "^2".repeat(limit - 30)),
                true,
            ),
            (
                format!("({} * 2){}", powers(30), "^2".repeat(limit - 30)),
                false,
            ),
            (format!("min(({}), 1)", powers(limit - 1)), true),
            (format!("min(({}), 1)", powers(limit)), false),
            (format!("(min({}, 1))", powers(limit - 1)), true),
            (format!("(min({}, 1))", powers(limit)), false),
            (format!("({} + 1) * 2", powers(limit - 2)), true),
            (format!("({} + 1) * 2", powers(limit - 1)), false),
            (format!("({} * 1) * 2", powers(limit - 2)), true),
            (format!("({} * 1) * 2", powers(limit - 1)), false),
            (format!("\u{2264}({} * 2)", powers(limit - 2)), true),
            (format!("\u{2264}({} * 2)", powers(limit - 1)), false),
            (
                format!(
                    "{}1 * {}2",
                    "\u{2264}".repeat(limit - 1),
                    "\u{2264}".repeat(limit - 1)
                ),
                true,
            ),
            (
                format!(
                    "{}1 * {}2",
                    "\u{2264}".repeat(limit - 1),
                    "\u{2264}".repeat(limit)
                ),
                false,
            ),
        ] {
            assert_eq!(notation_depth_error(&text).is_none(), accepted, "{text}");
            assert_eq!(Symbolic::from_str(&text).is_ok(), accepted, "{text}");
        }
    }

    #[test]
    fn the_scan_charges_a_grouping_parenthesis_like_any_other() {
        let limit = Symbolic::MAX_NOTATION_DEPTH;
        let most = limit / PARENTHESIS_STACK_COST;
        let grouped = |count: usize| format!("{}$n{}", "(".repeat(count), ")".repeat(count));
        assert_eq!(Symbolic::from_str(&grouped(most)), Ok(count("$n")));
        assert!(notation_depth_error(&grouped(most + 1)).is_some());
        let mixed = |count: usize| format!("{}$n{}", "(P(".repeat(count), ", 2))".repeat(count));
        assert!(Symbolic::from_str(&mixed(most / 2)).is_ok());
        assert!(notation_depth_error(&mixed(most / 2 + 1)).is_some());
        let filtered =
            |count: usize| format!("{}$n{}", "\u{2264}(".repeat(count), " * 2)".repeat(count));
        let pairs = limit / (PARENTHESIS_STACK_COST + 1);
        assert!(Symbolic::from_str(&filtered(pairs)).is_ok());
        assert!(notation_depth_error(&filtered(pairs + 1)).is_some());
    }
}
