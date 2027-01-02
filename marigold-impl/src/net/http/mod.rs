//! `std.net.http`. The `server` module is the runtime behind `std.net.http.serve` and
//! `std.net.http.publish` (feature `net-http-server`), the `client` module the one behind
//! `std.net.http.get` and `std.net.http.post` (feature `net-http`).

use std::fmt;
use std::pin::Pin;

use futures::stream::Stream;

#[cfg(feature = "net-http")]
pub mod client;
// Each side uses a part of it.
#[cfg_attr(
    not(all(feature = "net-http", feature = "net-http-server")),
    allow(dead_code)
)]
mod codec;
#[cfg(feature = "net-http-server")]
pub mod server;

/// A boxed stream of items or errors, as returned by the inputs.
pub type ItemStream<T> = Pin<Box<dyn Stream<Item = Result<T, Error>> + Send>>;

/// The HTTP versions to speak.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub enum Version {
    /// Every version available over TCP: HTTP/1.1, and HTTP/2 with the `net-http2` feature.
    #[default]
    Auto,
    /// HTTP/1.1 only.
    Http1,
    /// HTTP/2 only: negotiated by ALPN over TLS, and by prior knowledge without it.
    #[cfg(feature = "net-http2")]
    Http2,
    /// HTTP/3 only, over QUIC on UDP. Needs TLS.
    #[cfg(feature = "net-http3")]
    Http3,
}

/// Why an HTTP input or output failed.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Error {
    /// The configuration is unusable: a bad path, limit or certificate file.
    Config(String),
    /// Binding or serving a socket failed.
    Transport(String),
    /// A value could not be encoded.
    Encode(String),
    /// A body could not be decoded, or is larger than allowed.
    Decode(String),
    /// The server answered with a status other than 2xx.
    Status {
        /// The status code.
        status: u16,
        /// The URL, without credentials or query.
        url: String,
    },
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Config(message) => write!(f, "invalid HTTP configuration: {message}"),
            Error::Transport(message) => write!(f, "HTTP transport error: {message}"),
            Error::Encode(message) => write!(f, "could not encode an HTTP body: {message}"),
            Error::Decode(message) => write!(f, "could not decode an HTTP body: {message}"),
            Error::Status { status, url } => write!(f, "HTTP status {status} from {url}"),
        }
    }
}

impl std::error::Error for Error {}
