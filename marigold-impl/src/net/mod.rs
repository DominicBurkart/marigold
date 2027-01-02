//! The runtime behind Marigold's `std.net`.

#[cfg(target_family = "wasm")]
compile_error!(
    "Marigold's std.net needs sockets, which WebAssembly targets do not have: build for a \
     native target, or remove std.net and the `net` features from the program"
);

#[cfg(all(feature = "net-grpc", not(target_family = "wasm")))]
pub mod grpc;
#[cfg(all(feature = "net-kafka", not(target_family = "wasm")))]
pub mod kafka;
#[cfg(not(target_family = "wasm"))]
pub mod tls;

#[cfg(all(
    any(feature = "net-http", feature = "net-http-server"),
    not(target_family = "wasm")
))]
pub mod http;
