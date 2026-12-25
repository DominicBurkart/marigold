#![cfg(feature = "io")]

mod common;

use std::collections::VecDeque;
use std::fs;
use std::path::Path;

use common::{analyze, assert_committed, cases, csv, instance, letters, table, Generator};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, SizeAnalysisError};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::roundrobin::{run, run_in, Turn, INSTANCE_DIR, SOURCE};

const FILES: [&str; 3] = ["a.csv", "b.csv", "c.csv"];
const ROWS: [usize; 3] = [6000, 1000, 5000];
const HEADER: &str = "source,position,value";

fn generated_sources() -> Vec<Vec<i64>> {
    let mut generator = Generator::new(10);
    ROWS.iter()
        .map(|rows| (0..*rows).map(|_| generator.between(-1000, 1000)).collect())
        .collect()
}

fn entry_rows(source: usize, values: &[i64]) -> String {
    csv(
        HEADER,
        values
            .iter()
            .enumerate()
            .map(|(position, value)| format!("{source},{position},{value}")),
    )
}

fn files(sources: &[Vec<i64>]) -> Vec<(&'static str, String)> {
    sources
        .iter()
        .enumerate()
        .map(|(source, values)| (FILES[source], entry_rows(source, values)))
        .collect()
}

fn read_sources(dir: &Path) -> Vec<Vec<i64>> {
    FILES
        .iter()
        .enumerate()
        .map(|(source, file)| {
            let text = fs::read_to_string(dir.join(file)).unwrap();
            table(&text, HEADER)
                .iter()
                .enumerate()
                .map(|(position, row)| {
                    assert_eq!(row[..2], [source as i64, position as i64]);
                    row[2]
                })
                .collect()
        })
        .collect()
}

fn turns_by_queues(sources: &[Vec<i64>]) -> Vec<Turn> {
    let mut queues: Vec<VecDeque<i64>> = sources.iter().cloned().map(VecDeque::from).collect();
    let mut turns = Vec::new();
    let mut round = 0;
    while queues.iter().any(|queue| !queue.is_empty()) {
        for (source, queue) in queues.iter_mut().enumerate() {
            if let Some(value) = queue.pop_front() {
                turns.push(Turn {
                    round,
                    source: source as u32,
                    value,
                });
            }
        }
        round += 1;
    }
    turns
}

fn sorted_by_label(mut turns: Vec<Turn>) -> Vec<Turn> {
    turns.sort_by_key(|turn| (turn.round, turn.source));
    turns
}

fn values(turns: &[Turn]) -> Vec<i64> {
    turns.iter().map(|turn| turn.value).collect()
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    for (file, text) in files(&generated_sources()) {
        assert_committed(INSTANCE_DIR, file, &text);
    }
}

#[test]
fn labels_every_entry_of_the_instance_with_its_round_and_source() {
    let sources = read_sources(Path::new(INSTANCE_DIR));
    let expected = turns_by_queues(&sources);
    assert_eq!(expected.len(), 12_000);
    assert_eq!(sorted_by_label(block_on(run())), expected);
}

#[test]
fn example_quoted_from_the_python_documentation_after_sorting_by_label() {
    let sources = [letters("ABC"), letters("D"), letters("EF")];
    let dir = instance(&files(&sources));
    let found = sorted_by_label(block_on(run_in(dir.path())));
    assert_eq!(values(&found), letters("ADEBFC"));
    assert_eq!(found, turns_by_queues(&sources));
}

#[test]
fn emits_nothing_for_three_empty_files() {
    let dir = instance(&files(&[vec![], vec![], vec![]]));
    assert_eq!(block_on(run_in(dir.path())), []);
}

#[test]
fn pushes_at_least_ten_thousand_entries() {
    let sources = read_sources(Path::new(INSTANCE_DIR));
    assert!(sources.iter().map(Vec::len).sum::<usize>() >= 10_000);
}

#[test]
fn merge_is_one_input_of_size_n_and_its_order_is_not_analyzed_gap_issue_502() {
    let report = analyze(SOURCE, 1);
    assert_eq!(report.stages, ["input: $n", "map(...): $n"]);
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.space, "O(1)");
    let second_input = InputSizes::new().bind(1, "m").unwrap();
    assert!(matches!(
        marigold_analyze_with_sizes(SOURCE, &second_input),
        Err(SizeAnalysisError::UnknownInput {
            ordinal: 1,
            inputs: 1
        })
    ));
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn labels_match_queues_on_random_files(
        sources in proptest::collection::vec(proptest::collection::vec(-9i64..=9, 0..=6), 3),
    ) {
        let dir = instance(&files(&sources));
        prop_assert_eq!(
            sorted_by_label(block_on(run_in(dir.path()))),
            turns_by_queues(&sources)
        );
    }
}
