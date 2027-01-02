#[test]
fn readme_lists_the_ten_summaries_and_every_program_is_listed_tested_and_documented() {
    collection_build::assert_layout(env!("CARGO_MANIFEST_DIR"), 10);
}

#[test]
fn the_programs_agree_with_the_shared_prelude() {
    collection_build::assert_prelude_in_sync(env!("CARGO_MANIFEST_DIR"));
}
