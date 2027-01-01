//! Everything behind `std.net`. The `net` feature turns it on; without it nothing in
//! Marigold reaches the network. It is not available on wasm targets.

#[cfg(feature = "net-grpc")]
pub mod grpc;
