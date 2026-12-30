#![cfg(feature = "io")]

fn answers(rows: usize) -> usize {
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/tsp");
    std::fs::create_dir_all(&data).unwrap();
    let cities: String = (0..rows)
        .map(|id| format!("{id},{},{}\n", id * 7 % 11, id * 5 % 13))
        .collect();
    std::fs::write(data.join("cities.csv"), format!("id,x,y\n{cities}")).unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    std::panic::catch_unwind(|| {
        algorithms::runtime()
            .block_on(algorithms::tsp_brute_force::run())
            .len()
    })
    .unwrap_or(0)
}

#[test]
fn only_ten_rows_give_an_answer() {
    assert_eq!(answers(10), 1);
    assert_eq!(answers(9), 0, "nine rows");
    assert_eq!(answers(11), 0, "eleven rows");
}
