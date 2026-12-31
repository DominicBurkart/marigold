#![cfg(feature = "io")]

#[test]
fn starts_at_the_first_row_when_rows_are_out_of_id_order() {
    let cities = [(0, 0), (4, 1), (1, 5), (6, 6), (2, 2)];
    let order = [3, 0, 4, 1, 2];
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/tsp");
    std::fs::create_dir_all(&data).unwrap();
    let rows: String = order
        .iter()
        .map(|&id| format!("{id},{},{}\n", cities[id].0, cities[id].1))
        .collect();
    std::fs::write(data.join("cities.csv"), format!("id,x,y\n{rows}")).unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    let mut out = algorithms::runtime().block_on(algorithms::tsp_christofides::run());
    assert_eq!(out.len(), 1);
    let (tour, tree, matching) = *out.remove(0);
    assert_eq!(
        algorithms::tsp_christofides::oracle::check(&cities, order[0], &tour, &tree, &matching),
        Ok(())
    );
}
