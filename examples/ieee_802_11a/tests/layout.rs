#[test]
fn readme_lists_the_six_members_and_every_program_is_listed_tested_and_documented() {
    collection_build::assert_layout(env!("CARGO_MANIFEST_DIR"), 6);
}
