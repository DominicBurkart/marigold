#![cfg(feature = "io")]

fn solve(vertices: &str, edges: &str) -> Vec<Vec<u64>> {
    std::fs::write("data/dijkstra/vertices.csv", format!("id\n{vertices}")).unwrap();
    std::fs::write("data/dijkstra/edges.csv", format!("u,v,weight\n{edges}")).unwrap();
    algorithms::runtime().block_on(algorithms::dijkstra::run())
}

#[test]
fn starts_at_the_first_vertex_of_the_file_and_saturates_long_paths() {
    let directory = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(directory.path().join("data/dijkstra")).unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    assert_eq!(solve("2\n0\n1\n", "0,1,1\n2,0,5\n"), [[5, 6, 0]]);
    let longest = u64::MAX - 1;
    assert_eq!(
        solve("0\n1\n2\n", &format!("0,1,{longest}\n1,2,5\n")),
        [[0, longest, u64::MAX]]
    );
}
