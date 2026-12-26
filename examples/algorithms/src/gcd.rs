#![cfg(feature = "io")]

program!("gcd" => u32);

#[cfg(test)]
mod tests {
    use super::*;

    const PAIRS: &str = include_str!("../data/gcd/pairs.csv");

    fn pairs() -> Vec<(u32, u32)> {
        PAIRS
            .lines()
            .skip(1)
            .map(|line| {
                let (a, b) = line.split_once(',').unwrap();
                (a.parse().unwrap(), b.parse().unwrap())
            })
            .collect()
    }

    fn stein(a: u32, b: u32) -> u32 {
        if a == 0 || b == 0 {
            return a | b;
        }
        let shift = (a | b).trailing_zeros();
        let mut a = a >> a.trailing_zeros();
        let mut b = b;
        while b != 0 {
            b >>= b.trailing_zeros();
            if a > b {
                std::mem::swap(&mut a, &mut b);
            }
            b -= a;
        }
        a << shift
    }

    #[test]
    fn every_pair_matches_binary_gcd() {
        let expected: Vec<u32> = pairs().into_iter().map(|(a, b)| stein(a, b)).collect();
        assert_eq!(crate::runtime().block_on(run()), expected);
    }

    #[test]
    fn instance_holds_ten_thousand_pairs_with_the_boundary_cases() {
        let pairs = pairs();
        assert!(pairs.len() >= 10_000);
        for boundary in [
            (2_971_215_073, 1_836_311_903),
            (1_836_311_903, 2_971_215_073),
            (0, 0),
            (0, 7),
            (7, 0),
        ] {
            assert!(pairs.contains(&boundary), "{boundary:?}");
        }
    }
}
