mod common;

use benchmarks_game::block_on;
use benchmarks_game::mandelbrot::{
    classify, iteration_limit, run, side, stays_bounded, Pixel, SOURCE,
};
use proptest::prelude::*;

const SIDE: i32 = 200;
const ITERATION_LIMIT: u32 = 50;
const PUBLISHED_BITMAP_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/mandelbrot-output.txt";
const PUBLISHED_BITMAP_BYTES: usize = 5011;
const PUBLISHED_BITMAP_SHA256: &str =
    "97610473750700638fc63d13cfa49d339b67c18e7f26b3f9c9acb61e746472d5";

fn portable_bitmap(pixels: &[Pixel]) -> Vec<u8> {
    let side = SIDE as usize;
    assert_eq!(side % 8, 0);
    let mut bitmap = format!("P4\n{side} {side}\n").into_bytes();
    let header = bitmap.len();
    bitmap.resize(header + side * side / 8, 0);
    for pixel in pixels {
        let bit = pixel.row as usize * side + pixel.column as usize;
        if pixel.inside {
            bitmap[header + bit / 8] |= 0x80 >> (bit % 8);
        }
    }
    bitmap
}

fn in_main_cardioid(real: f64, imaginary: f64) -> bool {
    let shifted = real - 0.25;
    let q = shifted * shifted + imaginary * imaginary;
    q * (q + shifted) <= 0.25 * imaginary * imaginary
}

fn in_period_two_bulb(real: f64, imaginary: f64) -> bool {
    (real + 1.0) * (real + 1.0) + imaginary * imaginary <= 0.0625
}

fn point(row: i32, column: i32) -> (f64, f64) {
    (
        -1.5 + 2.0 * f64::from(column) / f64::from(SIDE),
        -1.0 + 2.0 * f64::from(row) / f64::from(SIDE),
    )
}

#[test]
fn constants_are_the_documented_ones() {
    assert_eq!(side(), SIDE);
    assert_eq!(iteration_limit(), ITERATION_LIMIT);
}

#[test]
fn bitmap_of_the_run_has_the_digest_of_the_published_file() {
    let pixels = block_on(run());
    let bitmap = portable_bitmap(&pixels);
    assert_eq!(
        bitmap.len(),
        PUBLISHED_BITMAP_BYTES,
        "{PUBLISHED_BITMAP_URL}"
    );
    assert_eq!(
        common::sha256_hex(&bitmap),
        PUBLISHED_BITMAP_SHA256,
        "{PUBLISHED_BITMAP_URL}"
    );
}

#[test]
fn run_emits_every_pixel_of_the_grid_once() {
    let pixels = block_on(run());
    assert_eq!(pixels.len(), (SIDE * SIDE) as usize);
    let mut seen = vec![false; pixels.len()];
    for pixel in &pixels {
        let at = (pixel.row * SIDE + pixel.column) as usize;
        assert!(!seen[at]);
        seen[at] = true;
    }
}

#[test]
fn every_pixel_inside_the_cardioid_or_the_period_two_bulb_is_inside() {
    let pixels = block_on(run());
    let mut covered = 0;
    for pixel in &pixels {
        let (real, imaginary) = point(pixel.row, pixel.column);
        if in_main_cardioid(real, imaginary) || in_period_two_bulb(real, imaginary) {
            covered += 1;
            assert!(pixel.inside, "row {} column {}", pixel.row, pixel.column);
        }
    }
    assert!(covered > 10_000);
}

#[test]
fn points_beyond_radius_two_are_outside() {
    assert!(!stays_bounded(2.0, 0.5));
    assert!(!stays_bounded(-1.5, 1.5));
    assert!(!stays_bounded(0.0, -2.01));
    assert!(stays_bounded(-2.0, 0.0));
}

#[test]
fn hand_worked_points() {
    assert!(stays_bounded(0.0, 0.0));
    assert!(stays_bounded(-1.0, 0.0));
    assert!(stays_bounded(0.0, 1.0));
    assert!(!stays_bounded(-1.5, -1.0));
    assert!(!stays_bounded(0.5, 0.0));
    assert!(!stays_bounded(1.0, 0.0));
}

#[test]
fn iteration_limit_decides_points_that_leave_slowly() {
    let (real, imaginary) = (0.26, 0.0);
    let mut z = (0.0_f64, 0.0_f64);
    let mut escaped_at = None;
    for iteration in 1..=200 {
        z = (z.0 * z.0 - z.1 * z.1 + real, 2.0 * z.0 * z.1 + imaginary);
        if z.0 * z.0 + z.1 * z.1 > 4.0 {
            escaped_at = Some(iteration);
            break;
        }
    }
    assert_eq!(escaped_at, Some(30));
    assert!(!stays_bounded(real, imaginary));
    let (real, imaginary) = (0.2512, 0.0);
    assert!(stays_bounded(real, imaginary));
    assert!(!in_main_cardioid(real, imaginary));
}

#[test]
fn rows_run_along_the_imaginary_axis_and_columns_along_the_real_axis() {
    let top_left = classify([0, 0]);
    assert_eq!((top_left.row, top_left.column), (0, 0));
    assert!(!top_left.inside);
    let centre_of_cardioid = classify([100, 150]);
    assert_eq!(
        (centre_of_cardioid.row, centre_of_cardioid.column),
        (100, 150)
    );
    assert!(centre_of_cardioid.inside);
    assert!(classify([100, 20]).inside);
    assert!(!classify([20, 100]).inside);
    assert!(!classify([100, 199]).inside);
}

#[test]
fn grid_count_is_exact_but_classes_are_constant_and_iterations_are_not_counted_gap_issues_415_416()
{
    let report = common::analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        [
            "input: 200",
            "permutations_with_replacement(2): 40000",
            "map(...): 40000"
        ]
    );
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
    assert!(report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(512, 503))]

    #[test]
    fn closed_form_regions_are_inside_at_any_point(
        real in -1.5f64..0.5,
        imaginary in -1.0f64..1.0,
    ) {
        if in_main_cardioid(real, imaginary) || in_period_two_bulb(real, imaginary) {
            prop_assert!(stays_bounded(real, imaginary));
        }
        if real * real + imaginary * imaginary > 4.0 {
            prop_assert!(!stays_bounded(real, imaginary));
        }
    }
}
