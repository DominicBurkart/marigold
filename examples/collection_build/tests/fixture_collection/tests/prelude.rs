#[test]
fn the_programs_agree_with_the_shared_prelude() {
    collection_build::assert_prelude_in_sync(env!("CARGO_MANIFEST_DIR"));
}
