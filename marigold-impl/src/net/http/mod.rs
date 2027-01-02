//! `std.net.http`. [`server`] is the runtime behind `std.net.http.serve` and
//! `std.net.http.publish`.

use std::fmt;
use std::pin::Pin;

use futures::stream::Stream;

mod codec;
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
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Config(message) => write!(f, "invalid HTTP configuration: {message}"),
            Error::Transport(message) => write!(f, "HTTP transport error: {message}"),
            Error::Encode(message) => write!(f, "could not encode an HTTP body: {message}"),
        }
    }
}

impl std::error::Error for Error {}
