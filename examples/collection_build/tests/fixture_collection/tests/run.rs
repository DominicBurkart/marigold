use collection_build_fixture::runtime;

fn sorted<T: Ord>(mut items: Vec<T>) -> Vec<T> {
    items.sort();
    items
}

#[test]
fn a_program_that_ends_in_map_runs() {
    use collection_build_fixture::ends_in_map::{double, run, SOURCE};
    assert_eq!(double(4), 8);
    assert!(SOURCE.ends_with("range(0, 4).map(double).return\n"));
    assert_eq!(sorted(runtime().block_on(run())), [0, 2, 4, 6]);
}

#[test]
fn a_program_that_ends_in_fold_runs() {
    use collection_build_fixture::ends_in_fold::{add, run, zero};
    assert_eq!(add(zero(), 3), 3);
    assert_eq!(runtime().block_on(run()), [10]);
}

#[test]
fn a_program_that_ends_in_filter_map_runs() {
    use collection_build_fixture::ends_in_filter_map::{half_of_even, run};
    assert_eq!(half_of_even(3), None);
    assert_eq!(sorted(runtime().block_on(run())), [0, 1, 2]);
}

#[test]
fn a_program_with_filter_and_keep_first_n_after_map_runs() {
    use collection_build_fixture::filter_after_map::{run, tag, Parity, Tagged};
    assert_eq!(
        tag(2),
        Tagged {
            value: 2,
            parity: Parity::Even
        }
    );
    let values: Vec<i32> = runtime()
        .block_on(run())
        .into_iter()
        .map(|tagged| tagged.value)
        .collect();
    assert_eq!(sorted(values), [7, 9]);
}

#[cfg(feature = "io")]
#[test]
fn a_program_that_reads_a_file_runs_on_its_instance_directory() {
    use collection_build_fixture::reads_file::{run, weight, Row, INSTANCE_DIR};
    assert_eq!(weight(Row { id: 0, weight: 3 }), 3);
    assert!(std::path::Path::new(INSTANCE_DIR)
        .join("rows.csv")
        .is_file());
    assert_eq!(sorted(runtime().block_on(run())), [5, 7, 11]);
}

#[cfg(feature = "io")]
#[test]
fn a_program_that_reads_a_file_runs_in_another_directory() {
    use collection_build_fixture::reads_file::run_in;
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("rows.csv"), "id,weight\n9,1\n8,2\n").unwrap();
    assert_eq!(sorted(runtime().block_on(run_in(dir.path()))), [1, 2]);
}

#[cfg(feature = "io")]
#[test]
fn a_program_with_ok_and_filter_after_read_file_skips_bad_rows() {
    use collection_build_fixture::reads_file_then_filters::run;
    assert_eq!(sorted(runtime().block_on(run())), [0, 2, 4]);
}

#[test]
fn a_program_that_names_ordering_without_a_path_runs() {
    use collection_build_fixture::bare_ordering::{run, smallest};
    assert_eq!(smallest(&1, &2), std::cmp::Ordering::Greater);
    assert_eq!(sorted(runtime().block_on(run())), [0, 2]);
}

#[cfg(feature = "io")]
#[test]
fn a_program_that_returns_the_rows_it_reads_runs() {
    use collection_build_fixture::reads_rows::{run, Row};
    let mut rows: Vec<Row> = runtime().block_on(run());
    rows.sort_by_key(|row| row.id);
    assert_eq!(rows, [Row { id: 1, weight: 7 }, Row { id: 2, weight: 11 }]);
}

#[cfg(feature = "io")]
#[test]
fn two_programs_read_one_shared_instance_directory() {
    use collection_build_fixture::{shared_ids, shared_weights};
    assert_eq!(shared_ids::INSTANCE_DIR, shared_weights::INSTANCE_DIR);
    assert!(shared_ids::INSTANCE_DIR.ends_with("/shared/rows"));
    assert_eq!(sorted(runtime().block_on(shared_ids::run())), [1, 2]);
    assert_eq!(sorted(runtime().block_on(shared_weights::run())), [7, 11]);
}

#[test]
fn a_program_that_filters_permutations_runs() {
    use collection_build_fixture::permutes::{run, starts_low};
    assert!(starts_low([0, 3, 2, 1]));
    let orders: Vec<[i32; 4]> = runtime().block_on(run());
    assert_eq!(orders.len(), 6);
    assert!(orders.into_iter().all(starts_low));
}
