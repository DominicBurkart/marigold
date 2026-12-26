#[test]
fn readme_lists_the_ten_programs_and_each_is_tested_and_documented() {
    collection_build::assert_layout(env!("CARGO_MANIFEST_DIR"), 10);
}
