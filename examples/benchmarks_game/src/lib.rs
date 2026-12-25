use std::future::Future;

#[cfg(feature = "tokio")]
pub fn runtime() -> tokio::runtime::Runtime {
    tokio::runtime::Runtime::new().expect("could not build tokio runtime")
}

#[cfg(not(feature = "tokio"))]
pub fn runtime() -> tokio::runtime::Runtime {
    tokio::runtime::Builder::new_current_thread()
        .build()
        .expect("could not build tokio runtime")
}

#[cfg(all(feature = "async-std", not(feature = "tokio")))]
pub fn block_on<F: Future>(future: F) -> F::Output {
    #[cfg(feature = "io")]
    let file_io = runtime();
    #[cfg(feature = "io")]
    let _file_io = file_io.enter();
    async_std::task::block_on(future)
}

#[cfg(not(all(feature = "async-std", not(feature = "tokio"))))]
pub fn block_on<F: Future>(future: F) -> F::Output {
    runtime().block_on(future)
}

include!(concat!(env!("OUT_DIR"), "/discovered_programs.rs"));
