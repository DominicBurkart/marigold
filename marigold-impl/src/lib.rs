#![forbid(unsafe_code)]

pub use futures;
pub use std::cmp::Ordering;
mod async_runtime;
pub mod collect_and_apply;
pub mod combinations;
pub mod keep_first_n;
pub mod marifold;
pub mod multi_consumer_stream;
pub mod permutations;
#[cfg(feature = "protobuf")]
pub mod protobuf;
pub mod run_stream;
#[cfg(feature = "otel")]
pub mod telemetry;

pub use collect_and_apply::CollectAndAppliable;
pub use combinations::Combinable;
pub use keep_first_n::KeepFirstN;
pub use marifold::Marifold;
pub use permutations::Permutable;

pub use arrayvec;
pub use futures::StreamExt;
pub use gen_nested_iter_yield;
pub use genawaiter;
pub use once_cell;

#[cfg(any(feature = "tokio", feature = "async-std"))]
pub use num_cpus;

#[cfg(feature = "io")]
pub use async_compression;
#[cfg(feature = "io")]
pub use csv_async;
#[cfg(feature = "io")]
pub use flate2;
#[cfg(feature = "json")]
pub use serde;
#[cfg(all(feature = "io", not(target_family = "wasm")))]
pub use tokio;
#[cfg(all(feature = "io", target_family = "wasm"))]
pub mod tokio {
    pub use crate::blocking_fs as fs;
    pub use ::tokio::*;
}
#[cfg(feature = "io")]
pub use tokio::io::AsyncWriteExt;
#[cfg(feature = "io")]
pub use tokio_util;
#[cfg(feature = "io")]
pub use tokio_util::compat::TokioAsyncReadCompatExt;
#[cfg(feature = "io")]
pub use tokio_util::compat::TokioAsyncWriteCompatExt;
#[cfg(feature = "io")]
pub mod writer;

#[cfg(feature = "json")]
pub mod json;
#[cfg(feature = "json")]
pub mod jsonapi;
#[cfg(feature = "net")]
pub mod net;

#[cfg(feature = "io")]
pub mod jsonl;
#[cfg(all(feature = "parquet", not(target_family = "wasm")))]
pub mod parquet_format;
#[cfg(all(feature = "vortex", not(target_family = "wasm")))]
pub mod vortex_io;

#[cfg(all(feature = "io", any(test, target_family = "wasm")))]
pub mod blocking_fs;

#[cfg(all(test, feature = "io"))]
fn test_scratch_dir() -> std::path::PathBuf {
    if cfg!(target_family = "wasm") {
        "/tmp".into()
    } else {
        std::env::temp_dir()
    }
}
