//! A small collection that checks the code `collection_build` generates
//! compiles and runs. See `tests/run.rs`.

/// The runtime the generated benches run the programs on.
///
/// ```
/// let items = collection_build_fixture::runtime()
///     .block_on(collection_build_fixture::ends_in_map::run());
/// assert_eq!(items, [0, 2, 4, 6]);
/// ```
#[cfg(feature = "tokio")]
pub fn runtime() -> tokio::runtime::Runtime {
    tokio::runtime::Runtime::new().expect("could not build tokio runtime")
}

/// The runtime the generated benches run the programs on.
///
/// ```
/// let items = collection_build_fixture::runtime()
///     .block_on(collection_build_fixture::ends_in_map::run());
/// assert_eq!(items, [0, 2, 4, 6]);
/// ```
#[cfg(not(feature = "tokio"))]
pub fn runtime() -> tokio::runtime::Runtime {
    tokio::runtime::Builder::new_current_thread()
        .build()
        .expect("could not build tokio runtime")
}

include!(concat!(env!("OUT_DIR"), "/discovered_programs.rs"));
