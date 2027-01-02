#[test]
fn readme_lists_eleven_programs_for_the_ten_members_each_tested_and_documented() {
    collection_build::assert_layout(env!("CARGO_MANIFEST_DIR"), 11);
}

#[test]
fn the_programs_agree_with_the_shared_prelude() {
    collection_build::assert_prelude_in_sync(env!("CARGO_MANIFEST_DIR"));
}
