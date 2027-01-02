//! gRPC support for Marigold programs, `std.net.grpc`.
//!
//! Messages are encoded with [`crate::protobuf`], whose module documentation says how a
//! Marigold struct maps to a protobuf message. Everything here needs a Tokio runtime, and
//! nothing here panics when the network fails: failures are [`Error`] values.

use std::fmt;

pub mod client;
mod codec;
mod incoming;
mod request;
pub mod server;

pub use request::{ReplyError, ReplyHandle, Request};
pub use tonic::Code;

/// Why a gRPC source or sink failed.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Error {
    /// The target is not of the form `host:port/package.Service/Method`.
    Address(String),
    /// The address could not be listened on.
    Bind(String),
    /// The certificate or key could not be loaded or used.
    Tls(crate::net::tls::TlsError),
    /// The server stopped with an error.
    Serve(String),
    /// A server could not be connected to.
    Connect(String),
    /// A call ended with a status other than `OK`.
    Status {
        /// The gRPC status code.
        code: Code,
        /// What the peer, or this end, said about it.
        message: String,
    },
    /// The server answered a sink before every item was sent.
    Incomplete,
    /// A reply did not decode as the expected struct.
    Decode(String),
    /// An item could not be sent as a message.
    Encode(String),
    /// No caller connected within this time, so items could not be delivered.
    NoCaller(std::time::Duration),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Address(m) => write!(f, "invalid gRPC target: {m}"),
            Error::Bind(m) => write!(f, "could not listen: {m}"),
            Error::Tls(e) => write!(f, "TLS error: {e}"),
            Error::Serve(m) => write!(f, "gRPC server failed: {m}"),
            Error::Connect(m) => write!(f, "could not connect: {m}"),
            Error::Status { code, message } => write!(f, "gRPC call failed: {code:?}: {message}"),
            Error::Incomplete => write!(f, "the server answered before every item was sent"),
            Error::Decode(m) => write!(f, "could not decode a reply: {m}"),
            Error::Encode(m) => write!(f, "could not send an item: {m}"),
            Error::NoCaller(wait) => write!(f, "no caller connected within {wait:?}"),
        }
    }
}

impl std::error::Error for Error {}

/// An error with its causes, which tonic's `Display` leaves out.
fn describe(error: &dyn std::error::Error) -> String {
    let mut text = error.to_string();
    let mut source = error.source();
    while let Some(cause) = source {
        text.push_str(": ");
        text.push_str(&cause.to_string());
        source = cause.source();
    }
    text
}

/// Split `address/package.Service/Method` into the address and the request path. A bare
/// `:port` address listens on the loopback interface only.
fn split_target(target: &str) -> Result<(String, String), Error> {
    let invalid = || {
        Error::Address(format!(
            "`{target}` is not of the form `host:port/package.Service/Method`"
        ))
    };
    let (address, path) = target.split_once('/').ok_or_else(invalid)?;
    let (service, method) = path.split_once('/').ok_or_else(invalid)?;
    if address.is_empty() || service.is_empty() || method.is_empty() || method.contains('/') {
        return Err(invalid());
    }
    let address = if address.starts_with(':') {
        format!("127.0.0.1{address}")
    } else {
        address.to_string()
    };
    Ok((address, format!("/{path}")))
}

#[cfg(test)]
mod tests {
    use super::split_target;

    #[test]
    fn splits_the_address_from_the_path() {
        assert_eq!(
            split_target("0.0.0.0:50051/a.b.Service/Method").unwrap(),
            ("0.0.0.0:50051".into(), "/a.b.Service/Method".into())
        );
        assert_eq!(split_target(":80/S/M").unwrap().0, "127.0.0.1:80");
        for bad in [
            "",
            "h:1",
            "h:1/Service",
            "h:1//Method",
            "h:1/S/",
            "h:1/S/M/x",
            "/S/M",
        ] {
            assert!(split_target(bad).is_err(), "{bad}");
        }
    }
}
