//! Bounds which keep file access from building on targets without a host file system.
//!
//! They exist on every target, so that a function which is generic over a path can name them:
//! `fn load<P: AsRef<Path> + HostReads>(path: P)`.

/// Implemented for every path type on targets with a host file system, and for none on
/// WebAssembly without WASI or Emscripten, so that a program which reads a file does not
/// build there.
#[diagnostic::on_unimplemented(
    message = "marigold: `read_file` needs `fs.read`, which this target does not provide"
)]
pub trait HostReads {}

/// [`HostReads`], for writing.
#[diagnostic::on_unimplemented(
    message = "marigold: `write_file` needs `fs.write`, which this target does not provide"
)]
pub trait HostWrites {}

#[cfg(not(all(
    target_family = "wasm",
    not(any(target_os = "wasi", target_os = "emscripten"))
)))]
impl<T: ?Sized> HostReads for T {}

#[cfg(not(all(
    target_family = "wasm",
    not(any(target_os = "wasi", target_os = "emscripten"))
)))]
impl<T: ?Sized> HostWrites for T {}
