#![allow(clippy::excessive_precision)]

mod common;

use benchmarks_game::block_on;
use benchmarks_game::n_body::{
    advance, body, days_per_year, energy, initial, mass, position, run, solar_mass, time_step,
    velocity, Body, SOURCE,
};
use proptest::prelude::*;

const BODIES: usize = 5;
const STEPS: usize = 10_000;
const TIME_STEP: f64 = 0.01;
const DAYS_PER_YEAR: f64 = 365.24;
const PUBLISHED_STEPS: usize = 1000;
const PUBLISHED_ENERGY_AT_START: &str = "-0.169075164";
const PUBLISHED_ENERGY_AFTER_1000_STEPS: &str = "-0.169087605";
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/nbody-output.txt";
const DIGITS_THE_PUBLISHED_ENERGIES_FIX: [[i32; 7]; 4] = [
    [8, 7, 5, 7, 8, 4, 8],
    [8, 7, 5, 7, 8, 3, 7],
    [6, 6, 3, 6, 6, 2, 6],
    [6, 6, 2, 6, 6, 3, 6],
];

type Vector = [f64; 3];

const PLANETS: [(Vector, Vector, f64); 4] = [
    (
        [
            4.84143144246472090e+00,
            -1.16032004402742839e+00,
            -1.03622044471123109e-01,
        ],
        [
            1.66007664274403694e-03,
            7.69901118419740425e-03,
            -6.90460016972063023e-05,
        ],
        9.54791938424326609e-04,
    ),
    (
        [
            8.34336671824457987e+00,
            4.12479856412430479e+00,
            -4.03523417114321381e-01,
        ],
        [
            -2.76742510726862411e-03,
            4.99852801234917238e-03,
            2.30417297573763929e-05,
        ],
        2.85885980666130812e-04,
    ),
    (
        [
            1.28943695621391310e+01,
            -1.51111514016986312e+01,
            -2.23307578892655734e-01,
        ],
        [
            2.96460137564761618e-03,
            2.37847173959480950e-03,
            -2.96589568540237556e-05,
        ],
        4.36624404335156298e-05,
    ),
    (
        [
            1.53796971148509165e+01,
            -2.59193146099879641e+01,
            1.79258772950371181e-01,
        ],
        [
            2.68067772490389322e-03,
            1.62824170038242295e-03,
            -9.51592254519715870e-05,
        ],
        5.15138902046611451e-05,
    ),
];

#[derive(Clone, Debug)]
struct Reference {
    positions: Vec<Vector>,
    velocities: Vec<Vector>,
    masses: Vec<f64>,
}

fn solar_mass_by_definition() -> f64 {
    4.0 * std::f64::consts::PI.powi(2)
}

impl Reference {
    fn at_start() -> Reference {
        Reference::starting_from(&PLANETS)
    }

    fn starting_from(planets: &[(Vector, Vector, f64); 4]) -> Reference {
        let sun_mass = solar_mass_by_definition();
        let mut positions = vec![[0.0; 3]];
        let mut velocities = vec![[0.0; 3]];
        let mut masses = vec![sun_mass];
        for &(place, daily, solar_masses) in planets {
            positions.push(place);
            velocities.push(daily.map(|component| component * DAYS_PER_YEAR));
            masses.push(solar_masses * sun_mass);
        }
        velocities[0] = std::array::from_fn(|axis| {
            let momentum: f64 = (1..BODIES).map(|i| velocities[i][axis] * masses[i]).sum();
            -momentum / sun_mass
        });
        Reference {
            positions,
            velocities,
            masses,
        }
    }

    fn of(system: &[Body; BODIES]) -> Reference {
        Reference {
            positions: system.iter().map(position).collect(),
            velocities: system.iter().map(velocity).collect(),
            masses: system.iter().map(mass).collect(),
        }
    }

    fn acceleration(&self, of: usize) -> Vector {
        let mut total = [0.0; 3];
        for other in (0..self.masses.len()).filter(|&other| other != of) {
            let towards: Vector =
                std::array::from_fn(|axis| self.positions[other][axis] - self.positions[of][axis]);
            let distance = towards.iter().map(|d| d * d).sum::<f64>().sqrt();
            for axis in 0..3 {
                total[axis] += self.masses[other] * towards[axis] / distance.powi(3);
            }
        }
        total
    }

    fn kick(&mut self, time: f64) {
        let accelerations: Vec<Vector> = (0..self.masses.len())
            .map(|of| self.acceleration(of))
            .collect();
        for (velocity, acceleration) in self.velocities.iter_mut().zip(accelerations) {
            for axis in 0..3 {
                velocity[axis] += time * acceleration[axis];
            }
        }
    }

    fn drift(&mut self, time: f64) {
        for (position, velocity) in self.positions.iter_mut().zip(&self.velocities) {
            for axis in 0..3 {
                position[axis] += time * velocity[axis];
            }
        }
    }

    fn step_forward(&mut self) {
        self.kick(TIME_STEP);
        self.drift(TIME_STEP);
    }

    fn step_back(&mut self) {
        self.drift(-TIME_STEP);
        self.kick(-TIME_STEP);
    }

    fn momentum(&self) -> Vector {
        std::array::from_fn(|axis| {
            (0..self.masses.len())
                .map(|i| self.masses[i] * self.velocities[i][axis])
                .sum()
        })
    }

    fn energy(&self) -> f64 {
        let n = self.masses.len();
        let kinetic: f64 = (0..n)
            .map(|i| 0.5 * self.masses[i] * self.velocities[i].iter().map(|v| v * v).sum::<f64>())
            .sum();
        let mut potential = 0.0;
        for i in 0..n {
            for j in (0..n).filter(|&j| j != i) {
                let squared: f64 = (0..3)
                    .map(|axis| (self.positions[i][axis] - self.positions[j][axis]).powi(2))
                    .sum();
                potential -= 0.5 * self.masses[i] * self.masses[j] / squared.sqrt();
            }
        }
        kinetic + potential
    }

    fn farthest_from(&self, other: &Reference) -> f64 {
        let pairs = self
            .positions
            .iter()
            .zip(&other.positions)
            .chain(self.velocities.iter().zip(&other.velocities));
        pairs
            .flat_map(|(a, b)| (0..3).map(move |axis| (a[axis] - b[axis]).abs()))
            .fold(0.0, f64::max)
    }
}

fn after(steps: usize) -> [Body; BODIES] {
    (0..steps as i32).fold(initial(), advance)
}

fn nine_decimals(value: f64) -> String {
    format!("{value:.9}")
}

fn energies_from(planets: &[(Vector, Vector, f64); 4]) -> (String, String) {
    let mut reference = Reference::starting_from(planets);
    let at_start = nine_decimals(reference.energy());
    for _ in 0..PUBLISHED_STEPS {
        reference.step_forward();
    }
    (at_start, nine_decimals(reference.energy()))
}

fn changed(
    planet: usize,
    number: usize,
    change: impl Fn(f64) -> f64,
) -> [(Vector, Vector, f64); 4] {
    let mut planets = PLANETS;
    let (place, daily, solar_masses) = &mut planets[planet];
    let value = match number {
        0..=2 => &mut place[number],
        3..=5 => &mut daily[number - 3],
        _ => solar_masses,
    };
    *value = change(*value);
    planets
}

#[test]
fn constants_are_the_documented_ones() {
    assert_eq!(time_step(), TIME_STEP);
    assert_eq!(days_per_year(), DAYS_PER_YEAR);
    assert_eq!(solar_mass(), solar_mass_by_definition());
    assert!((solar_mass() - 39.478_417_604_357_43).abs() < 1e-13);
}

#[test]
fn start_is_the_documented_system_with_no_net_momentum() {
    let reference = Reference::at_start();
    let start = Reference::of(&initial());
    assert_eq!(start.positions, reference.positions);
    assert_eq!(start.velocities, reference.velocities);
    assert_eq!(start.masses, reference.masses);
    for component in start.momentum() {
        assert!(component.abs() < 1e-15);
    }
    assert!(start.velocities[0]
        .iter()
        .all(|component| *component != 0.0));
}

#[test]
fn energies_at_the_start_and_after_1000_steps_are_the_published_ones() {
    assert_eq!(
        nine_decimals(energy(initial())),
        PUBLISHED_ENERGY_AT_START,
        "{PUBLISHED_OUTPUT_URL}"
    );
    assert_eq!(
        nine_decimals(energy(after(PUBLISHED_STEPS))),
        PUBLISHED_ENERGY_AFTER_1000_STEPS,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn run_returns_the_energy_after_ten_thousand_steps() {
    let mut reference = Reference::at_start();
    for _ in 0..STEPS {
        reference.step_forward();
    }
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert!((found[0] - reference.energy()).abs() < 1e-13);
    assert_eq!(found[0], energy(after(STEPS)));
}

#[test]
fn one_step_matches_accelerations_summed_per_body() {
    let mut reference = Reference::at_start();
    let mut system = initial();
    for step in 0..200 {
        reference.step_forward();
        system = advance(system, step);
        assert!(Reference::of(&system).farthest_from(&reference) < 1e-13);
    }
    let unmoved = Reference::of(&initial());
    assert!(Reference::of(&system).farthest_from(&unmoved) > 0.1);
}

#[test]
fn stepping_back_recovers_the_start() {
    let mut reference = Reference::of(&after(500));
    for _ in 0..500 {
        reference.step_back();
    }
    assert!(reference.farthest_from(&Reference::at_start()) < 1e-12);
}

#[test]
fn momentum_stays_zero_and_energy_stays_close() {
    let start = energy(initial());
    let mut system = initial();
    let mut worst = 0.0_f64;
    for step in 0..2000 {
        system = advance(system, step);
        let reference = Reference::of(&system);
        for component in reference.momentum() {
            assert!(component.abs() < 1e-14);
        }
        let drift = (energy(system) - start).abs();
        worst = worst.max(drift);
        assert!((energy(system) - reference.energy()).abs() < 1e-14);
    }
    assert!(worst < 1e-4);
    assert!(worst > 1e-5);
}

#[test]
fn a_body_keeps_the_seven_numbers_it_was_made_from() {
    let made = body([1.5, -2.25, 3.0], [-0.5, 0.125, 8.0], 7.75);
    assert_eq!(position(&made), [1.5, -2.25, 3.0]);
    assert_eq!(velocity(&made), [-0.5, 0.125, 8.0]);
    assert_eq!(mass(&made), 7.75);
}

#[test]
fn two_bodies_at_rest_fall_towards_each_other() {
    let heavy = body([0.0; 3], [0.0; 3], 4.0);
    let light = body([2.0, 0.0, 0.0], [0.0; 3], 1.0);
    let far = |distance: f64| body([0.0, distance, 0.0], [0.0; 3], 0.0);
    let system = [heavy, light, far(1e9), far(2e9), far(3e9)];
    let moved = advance(system, 0);
    let dv_heavy = 0.01 * 1.0 / 4.0;
    let dv_light = -0.01 * 4.0 / 4.0;
    assert!((velocity(&moved[0])[0] - dv_heavy).abs() < 1e-15);
    assert!((velocity(&moved[1])[0] - dv_light).abs() < 1e-15);
    assert!((position(&moved[0])[0] - 0.01 * dv_heavy).abs() < 1e-15);
    assert!((position(&moved[1])[0] - (2.0 + 0.01 * dv_light)).abs() < 1e-15);
    assert_eq!(mass(&moved[0]), 4.0);
    assert_eq!(energy(system), -4.0 * 1.0 / 2.0);
}

#[test]
fn pair_loop_in_a_function_is_not_counted_gap_issue_416() {
    let idle = "fn zero() -> i32 { 0 }
fn same(total: i32, _step: i32) -> i32 { total }
fn out(total: i32) -> i32 { total }
range(0, 10000).fold(zero, same).map(out).return";
    assert_eq!(common::analyze(SOURCE, 0), common::analyze(idle, 0));
}

#[test]
fn published_energies_do_not_reach_the_last_digits_of_any_constant() {
    let published = (
        PUBLISHED_ENERGY_AT_START.to_string(),
        PUBLISHED_ENERGY_AFTER_1000_STEPS.to_string(),
    );
    assert_eq!(energies_from(&PLANETS), published, "{PUBLISHED_OUTPUT_URL}");
    for (planet, fixed) in DIGITS_THE_PUBLISHED_ENERGIES_FIX.iter().enumerate() {
        for (number, &digits) in fixed.iter().enumerate() {
            let last_place = changed(planet, number, f64::next_up);
            assert_eq!(energies_from(&last_place), published);
            let ninth_digit = changed(planet, number, |value| value * (1.0 + 1e-9));
            assert_eq!(energies_from(&ninth_digit), published);
            let caught = changed(planet, number, |value| value * (1.0 + 0.1_f64.powi(digits)));
            assert!(
                energies_from(&caught) != published,
                "planet {planet} number {number}"
            );
            let missed = changed(planet, number, |value| {
                value * (1.0 + 0.1_f64.powi(digits + 1))
            });
            assert_eq!(
                energies_from(&missed),
                published,
                "planet {planet} number {number}"
            );
        }
    }
}

#[test]
fn step_count_is_exact_but_classes_are_constant_gap_issue_415() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        ["input: 10000", "fold(...): 1", "map(...): 1"]
    );
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(64, 503))]

    #[test]
    fn a_step_matches_the_reference_from_random_states(
        places in proptest::array::uniform5(proptest::array::uniform3(-30.0f64..30.0)),
        speeds in proptest::array::uniform5(proptest::array::uniform3(-3.0f64..3.0)),
        masses in proptest::array::uniform5(0.001f64..40.0),
    ) {
        let near = (0..BODIES).any(|i| (0..i).any(|j| {
            (0..3).map(|axis| (places[i][axis] - places[j][axis]).powi(2)).sum::<f64>() < 1.0
        }));
        prop_assume!(!near);
        let system: [Body; BODIES] =
            std::array::from_fn(|i| body(places[i], speeds[i], masses[i]));
        let mut reference = Reference::of(&system);
        reference.step_forward();
        let moved = Reference::of(&advance(system, 0));
        prop_assert!(moved.farthest_from(&reference) < 1e-9);
        prop_assert!((energy(system) - Reference::of(&system).energy()).abs() < 1e-9);
    }
}
