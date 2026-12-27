#![cfg(feature = "io")]

use std::collections::BTreeMap;
use std::fs;
use std::path::Path;

use karp_np_complete::job_sequencing::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;
use proptest::test_runner::{Config, TestRunner};

const JOB_COUNT: usize = 8;
const ORDERINGS: u32 = 40_320;
const BUDGET: i64 = 8;
const WITNESS: [u32; JOB_COUNT] = [1, 2, 6, 4, 5, 7, 3, 0];
const ROWS: [[i64; 3]; JOB_COUNT] = [
    [9, 12, 8],
    [2, 13, 4],
    [3, 26, 4],
    [9, 27, 9],
    [6, 19, 9],
    [2, 19, 3],
    [3, 8, 6],
    [2, 20, 2],
];

#[derive(Clone, Copy, Debug, PartialEq)]
struct Task {
    time: i64,
    deadline: i64,
    penalty: i64,
}

fn read_jobs(dir: &Path) -> (Vec<Task>, Vec<i64>) {
    let text = fs::read_to_string(dir.join("jobs.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,time,deadline,penalty,budget"));
    lines
        .enumerate()
        .map(|(row, line)| {
            let fields: Vec<i64> = line.split(',').map(|f| f.parse().unwrap()).collect();
            assert_eq!(fields.len(), 5);
            assert_eq!(fields[0], row as i64);
            let task = Task {
                time: fields[1],
                deadline: fields[2],
                penalty: fields[3],
            };
            (task, fields[4])
        })
        .unzip()
}

fn write_jobs(dir: &Path, tasks: &[Task], budget: i64) {
    let mut text = String::from("id,time,deadline,penalty,budget\n");
    for (id, task) in tasks.iter().enumerate() {
        text.push_str(&format!(
            "{id},{},{},{},{budget}\n",
            task.time, task.deadline, task.penalty
        ));
    }
    fs::write(dir.join("jobs.csv"), text).unwrap();
}

fn least_penalty_by_deadline_table(tasks: &[Task], start: i64) -> i64 {
    let mut by_deadline = tasks.to_vec();
    by_deadline.sort_by_key(|task| task.deadline);
    let mut saved_by_finish: BTreeMap<i64, i64> = BTreeMap::from([(start, 0)]);
    for task in &by_deadline {
        for (finish, saved) in saved_by_finish.clone() {
            if finish + task.time <= task.deadline {
                let best = saved_by_finish.entry(finish + task.time).or_insert(0);
                *best = (saved + task.penalty).max(*best);
            }
        }
    }
    let all: i64 = tasks.iter().map(|task| task.penalty).sum();
    all - saved_by_finish.values().max().unwrap()
}

fn first_order_by_deadline_table(tasks: &[Task], budget: i64) -> Vec<[u32; JOB_COUNT]> {
    assert_eq!(tasks.len(), JOB_COUNT);
    let mut waiting: Vec<usize> = (0..tasks.len()).collect();
    let mut order = Vec::new();
    let mut elapsed = 0;
    let mut paid = 0;
    while !waiting.is_empty() {
        let next = (0..waiting.len()).find_map(|at| {
            let task = tasks[waiting[at]];
            let finish = elapsed + task.time;
            let fine = if finish > task.deadline {
                task.penalty
            } else {
                0
            };
            let rest: Vec<Task> = waiting
                .iter()
                .filter(|&&id| id != waiting[at])
                .map(|&id| tasks[id])
                .collect();
            let reachable = paid + fine + least_penalty_by_deadline_table(&rest, finish);
            (reachable <= budget).then_some((at, finish, paid + fine))
        });
        let Some((at, finish, total)) = next else {
            return Vec::new();
        };
        order.push(waiting.remove(at) as u32);
        elapsed = finish;
        paid = total;
    }
    vec![std::array::from_fn(|i| order[i])]
}

fn penalty_of(order: &[u32], tasks: &[Task]) -> i64 {
    let mut clock = 0;
    let mut penalty = 0;
    for &id in order {
        let task = tasks[id as usize];
        clock += task.time;
        if clock > task.deadline {
            penalty += task.penalty;
        }
    }
    penalty
}

fn factorial(n: usize) -> u64 {
    (1..=n as u64).product()
}

#[test]
fn instance_has_eight_jobs_and_one_budget() {
    let (tasks, budgets) = read_jobs(Path::new(INSTANCE_DIR));
    assert_eq!(tasks.len(), JOB_COUNT);
    assert!(tasks
        .iter()
        .all(|task| task.time > 0 && task.deadline > 0 && task.penalty > 0));
    assert!(budgets.iter().all(|&budget| budget == BUDGET));
}

#[test]
fn instance_rows_are_the_pinned_jobs() {
    let (tasks, budgets) = read_jobs(Path::new(INSTANCE_DIR));
    let pinned: Vec<Task> = ROWS
        .iter()
        .map(|&[time, deadline, penalty]| Task {
            time,
            deadline,
            penalty,
        })
        .collect();
    assert_eq!(tasks, pinned);
    assert_eq!(budgets, [BUDGET; JOB_COUNT]);
}

#[test]
fn instance_budget_is_the_least_penalty_any_order_pays() {
    let (tasks, _) = read_jobs(Path::new(INSTANCE_DIR));
    assert_eq!(least_penalty_by_deadline_table(&tasks, 0), BUDGET);
}

#[test]
fn returns_the_first_order_that_the_deadline_table_finds() {
    let (tasks, budgets) = read_jobs(Path::new(INSTANCE_DIR));
    let witness = first_order_by_deadline_table(&tasks, budgets[0]);
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn returns_the_pinned_witness() {
    assert_eq!(karp_np_complete::block_on(run()), [WITNESS]);
}

#[test]
fn witness_is_an_order_of_all_jobs_within_the_budget() {
    let (tasks, _) = read_jobs(Path::new(INSTANCE_DIR));
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    let mut sorted = found[0];
    sorted.sort();
    assert_eq!(sorted, [0, 1, 2, 3, 4, 5, 6, 7]);
    assert!(penalty_of(&found[0], &tasks) <= BUDGET);
}

#[test]
fn answers_no_when_the_budget_is_one_lower() {
    let (tasks, _) = read_jobs(Path::new(INSTANCE_DIR));
    let dir = tempfile::tempdir().unwrap();
    write_jobs(dir.path(), &tasks, BUDGET - 1);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert_eq!(found, Vec::<[u32; JOB_COUNT]>::new());
}

#[test]
fn a_job_that_ends_on_its_deadline_is_on_time() {
    let on_time = Task {
        time: 1,
        deadline: 8,
        penalty: 5,
    };
    let dir = tempfile::tempdir().unwrap();
    write_jobs(dir.path(), &[on_time; JOB_COUNT], 0);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert_eq!(found, [[0, 1, 2, 3, 4, 5, 6, 7]]);

    let one_late = Task {
        time: 1,
        deadline: 7,
        penalty: 5,
    };
    write_jobs(dir.path(), &[one_late; JOB_COUNT], 4);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert_eq!(found, Vec::<[u32; JOB_COUNT]>::new());
    write_jobs(dir.path(), &[one_late; JOB_COUNT], 5);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert_eq!(found, [[0, 1, 2, 3, 4, 5, 6, 7]]);
}

#[test]
fn a_late_job_still_delays_the_jobs_after_it() {
    let urgent = Task {
        time: 1,
        deadline: 7,
        penalty: 1,
    };
    let long = Task {
        time: 10,
        deadline: 1,
        penalty: 3,
    };
    let mut tasks = [urgent; JOB_COUNT];
    tasks[0] = long;
    let dir = tempfile::tempdir().unwrap();
    write_jobs(dir.path(), &tasks, 3);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert_eq!(found, [[1, 2, 3, 4, 5, 6, 7, 0]]);
    assert_eq!(penalty_of(&[0, 1, 2, 3, 4, 5, 6, 7], &tasks), 10);
}

#[test]
fn seven_jobs_give_no_candidate_and_no_answer() {
    let easy = Task {
        time: 1,
        deadline: 8,
        penalty: 5,
    };
    let dir = tempfile::tempdir().unwrap();
    write_jobs(dir.path(), &[easy; JOB_COUNT - 1], 0);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert_eq!(found, Vec::<[u32; JOB_COUNT]>::new());
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let (tasks, _) = read_jobs(Path::new(INSTANCE_DIR));
    assert_eq!(factorial(tasks.len()), u64::from(ORDERINGS));
    assert!(factorial(tasks.len()) >= 10_000);
}

#[test]
fn candidate_count_is_p_n_8_because_the_job_count_is_a_literal_gap_issue_499() {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(
        analysis.program.streams[0].time_class,
        ComplexityClass::OPermutational(8)
    );
    let stages = &analysis.streams[0].stages;
    let names: Vec<&str> = stages.iter().map(|s| s.stage.as_str()).collect();
    assert_eq!(
        names,
        [
            "input",
            "ok_or_panic()",
            "permutations(8)",
            "filter(...)",
            "map(...)",
            "keep_first_n(1, ...)"
        ]
    );

    let candidates = &stages[2].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Symbolic);
    assert_eq!(candidates.lo().to_string(), "P($n, 8)");
    assert_eq!(candidates.hi(), Some(candidates.lo()));

    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(JOB_COUNT))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(ORDERINGS)));
    assert_eq!(evaluated.lo, Some(BigUint::from(factorial(JOB_COUNT))));
    assert_eq!(evaluated.hi, evaluated.lo);

    let within_budget = &stages[3].resolution;
    assert_eq!(within_budget.kind(), ResolutionKind::Bounded);
    assert_eq!(within_budget.lo().to_string(), "0");
    assert_eq!(within_budget.hi(), Some(candidates.lo()));
}

#[test]
fn deadline_table_agrees_with_trying_every_order_of_five_jobs() {
    let mut runner = TestRunner::deterministic();
    let task = (0i64..=6, 0i64..=14, 0i64..=9).prop_map(|(time, deadline, penalty)| Task {
        time,
        deadline,
        penalty,
    });
    let instances = (proptest::collection::vec(task, 5), 0i64..=8);
    runner
        .run(&instances, |(tasks, start)| {
            let mut order = [0u32, 1, 2, 3, 4];
            let mut least = i64::MAX;
            let mut counters = [0usize; 5];
            let shifted = |order: &[u32]| {
                let mut clock = start;
                let mut penalty = 0;
                for &id in order {
                    clock += tasks[id as usize].time;
                    if clock > tasks[id as usize].deadline {
                        penalty += tasks[id as usize].penalty;
                    }
                }
                penalty
            };
            least = least.min(shifted(&order));
            let mut at = 0;
            while at < 5 {
                if counters[at] < at {
                    if at % 2 == 0 {
                        order.swap(0, at);
                    } else {
                        order.swap(counters[at], at);
                    }
                    least = least.min(shifted(&order));
                    counters[at] += 1;
                    at = 0;
                } else {
                    counters[at] = 0;
                    at += 1;
                }
            }
            prop_assert_eq!(least_penalty_by_deadline_table(&tasks, start), least);
            Ok(())
        })
        .unwrap();
}

#[test]
fn matches_the_deadline_table_on_random_instances() {
    let mut runner = TestRunner::new_with_rng(
        Config::with_cases(48),
        proptest::test_runner::TestRng::deterministic_rng(
            proptest::test_runner::RngAlgorithm::ChaCha,
        ),
    );
    let task = (1i64..=6, 1i64..=24, 0i64..=9).prop_map(|(time, deadline, penalty)| Task {
        time,
        deadline,
        penalty,
    });
    let instances = (proptest::collection::vec(task, JOB_COUNT), 0i64..=24);
    runner
        .run(&instances, |(tasks, budget)| {
            let dir = tempfile::tempdir().unwrap();
            write_jobs(dir.path(), &tasks, budget);
            prop_assert_eq!(
                read_jobs(dir.path()),
                (tasks.clone(), vec![budget; JOB_COUNT])
            );
            let found = karp_np_complete::block_on(run_in(dir.path()));
            prop_assert_eq!(found, first_order_by_deadline_table(&tasks, budget));
            Ok(())
        })
        .unwrap();
}
