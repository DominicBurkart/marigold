mod common;

use benchmarks_game::block_on;
use benchmarks_game::pidigits::{
    consume, consume_then_produce, extract, plus, produce, run, start, times, Spigot, SOURCE,
};
use num_bigint::BigInt;
use proptest::prelude::*;

const TERMS: i32 = 27;
const DIGITS: u32 = 9;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/pidigits-output.txt";
const PUBLISHED_OUTPUT_BYTES: usize = 45;
const PUBLISHED_OUTPUT_SHA256: &str =
    "dbf95cc20ad23ff1a385d30436f0c63b5ae7f41bb1003cf204f5e4888b74a39c";
const PUBLISHED_FIRST_NINE_DIGITS: u64 = 314_159_265;

fn arctangent_of_one_over(x: u32, scale: &BigInt) -> BigInt {
    let square = BigInt::from(x * x);
    let mut power = scale / x;
    let mut sum = power.clone();
    let mut odd = 3u32;
    let mut negative = true;
    while power != BigInt::from(0) {
        power /= &square;
        let term = &power / odd;
        if negative {
            sum -= term;
        } else {
            sum += term;
        }
        negative = !negative;
        odd += 2;
    }
    sum
}

fn digits_by_machin(count: usize) -> String {
    let guard = 10;
    let scale = BigInt::from(10).pow((count + guard) as u32);
    let pi: BigInt =
        (arctangent_of_one_over(5, &scale) * 4u32 - arctangent_of_one_over(239, &scale)) * 4u32;
    pi.to_string()[..count].to_string()
}

fn ten_to_a_line(digits: &str) -> String {
    let mut text = String::new();
    for (line, chunk) in digits.as_bytes().chunks(10).enumerate() {
        text.push_str(std::str::from_utf8(chunk).unwrap());
        text.push_str(&format!("\t:{}\n", 10 * line + chunk.len()));
    }
    text
}

fn spigot(q: i128, r: i128, t: i128) -> Spigot {
    Spigot {
        q,
        r,
        t,
        digits: 0,
        produced: 0,
    }
}

fn after(terms: i32) -> Spigot {
    (1..=terms).fold(start(), consume_then_produce)
}

#[test]
fn oracle_reproduces_the_thirty_published_digits() {
    let text = ten_to_a_line(&digits_by_machin(30));
    assert_eq!(text.len(), PUBLISHED_OUTPUT_BYTES, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        common::sha256_hex(text.as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn run_returns_the_first_nine_digits() {
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(found[0].produced, DIGITS);
    assert_eq!(
        found[0].digits, PUBLISHED_FIRST_NINE_DIGITS,
        "{PUBLISHED_OUTPUT_URL}"
    );
    assert_eq!(found[0].digits.to_string(), digits_by_machin(9));
    assert_eq!(found[0], after(TERMS));
}

#[test]
fn every_prefix_of_the_terms_gives_a_prefix_of_the_digits() {
    let expected = digits_by_machin(9);
    let mut produced = Vec::new();
    for terms in 0..=TERMS {
        let state = after(terms);
        let digits = if state.produced == 0 {
            String::new()
        } else {
            state.digits.to_string()
        };
        assert_eq!(digits.len(), state.produced as usize);
        assert_eq!(digits, expected[..digits.len()]);
        produced.push(state.produced);
    }
    assert_eq!(produced[..4], [0, 1, 1, 2]);
    assert!(produced.windows(2).all(|pair| pair[1] - pair[0] <= 1));
}

#[test]
fn first_terms_worked_by_hand() {
    let one = consume(start(), 1);
    assert_eq!((one.q, one.r, one.t), (1, 6, 3));
    assert_eq!((extract(&one, 3), extract(&one, 4)), (3, 3));
    let first_digit = produce(one, 3);
    assert_eq!((first_digit.q, first_digit.r, first_digit.t), (10, -30, 3));
    assert_eq!((first_digit.digits, first_digit.produced), (3, 1));
    let two = consume(first_digit, 2);
    assert_eq!((two.q, two.r, two.t), (20, -50, 15));
    assert_eq!((extract(&two, 3), extract(&two, 4)), (0, 2));
    assert_eq!(consume_then_produce(start(), 1), first_digit);
    let unsafe_yet = consume_then_produce(first_digit, 2);
    assert_eq!(unsafe_yet, two);
    assert_eq!((unsafe_yet.digits, unsafe_yet.produced), (3, 1));
}

#[test]
fn extraction_rounds_towards_minus_infinity() {
    assert_eq!(extract(&spigot(1, -7, 2), 3), -2);
    assert_eq!(extract(&spigot(1, -7, 2), 4), -2);
    assert_eq!(extract(&spigot(1, -7, 2), 5), -1);
    assert_eq!(extract(&spigot(2, 1, 4), 3), 1);
    assert_eq!(extract(&spigot(2, 1, 4), 4), 2);
}

#[test]
fn a_digit_is_produced_only_when_both_extractions_agree() {
    let agree = consume_then_produce(spigot(1, 0, 1), 1);
    assert_eq!((agree.digits, agree.produced), (3, 1));
    let disagree = consume_then_produce(spigot(3, 0, 1), 1);
    assert_eq!((disagree.q, disagree.r, disagree.t), (3, 18, 3));
    assert_eq!((extract(&disagree, 3), extract(&disagree, 4)), (9, 10));
    assert_eq!((disagree.digits, disagree.produced), (0, 0));
    let carried = produce(
        Spigot {
            q: 1,
            r: 6,
            t: 3,
            digits: 31,
            produced: 2,
        },
        4,
    );
    assert_eq!((carried.digits, carried.produced), (314, 3));
    assert_eq!((carried.q, carried.r, carried.t), (10, -60, 3));
}

#[test]
#[should_panic(expected = "a product does not fit in 128 bits")]
fn the_twenty_eighth_term_does_not_fit_in_128_bits() {
    consume_then_produce(after(TERMS), TERMS + 1);
}

#[test]
#[should_panic(expected = "a sum does not fit in 128 bits")]
fn a_sum_past_128_bits_panics() {
    plus(i128::MAX, 1);
}

#[test]
fn checked_arithmetic_agrees_with_plain_arithmetic_in_range() {
    assert_eq!(times(-7, 6), -42);
    assert_eq!(plus(-7, 6), -1);
    assert_eq!(times(1 << 63, 1 << 63), 1 << 126);
}

#[test]
fn term_count_is_exact_but_classes_are_constant_gap_issue_415() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(report.stages, ["input: 27", "fold(...): 1"]);
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(1)");
}

#[test]
fn integers_cannot_grow_so_space_is_constant_gap_issue_502_not_proposed() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(1)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(256, 503))]

    #[test]
    fn consuming_a_term_composes_the_two_transformations(
        q in 1i128..1_000_000,
        r in -1_000_000i128..1_000_000,
        t in 1i128..1_000_000,
        term in 1i32..10_000,
        x in 0i128..1_000,
    ) {
        let k = i128::from(term);
        let fed = consume(spigot(q, r, t), term);
        let inner_numerator = k * x + (4 * k + 2);
        let inner_denominator = 2 * k + 1;
        let expected = BigInt::from(q) * inner_numerator + BigInt::from(r) * inner_denominator;
        let found = BigInt::from(fed.q) * x + BigInt::from(fed.r);
        prop_assert_eq!(found, expected);
        prop_assert_eq!(BigInt::from(fed.t), BigInt::from(t) * inner_denominator);
    }

    #[test]
    fn producing_a_digit_takes_it_off_and_shifts_by_ten(
        q in 1i128..1_000_000,
        r in -1_000_000i128..1_000_000,
        t in 1i128..1_000_000,
        digit in 0i128..10,
        x in 0i128..1_000,
    ) {
        let left = produce(spigot(q, r, t), digit);
        prop_assert_eq!(left.q * x + left.r, 10 * (q * x + r - digit * t));
        prop_assert_eq!(left.t, t);
    }
}
