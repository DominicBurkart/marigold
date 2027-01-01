//! gRPC support for Marigold programs.
//!
//! Messages are encoded with [`crate::protobuf`], whose module documentation says how a
//! Marigold struct maps to a protobuf message. Everything here needs a Tokio runtime.

use std::fmt;

mod codec;
pub mod server;

/// Why a gRPC input or output failed.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Error {
    /// The target is not of the form `host:port/package.Service/Method`.
    Address(String),
    /// The address could not be listened on.
    Bind(String),
    /// A certificate or key could not be read or used.
    Tls(String),
    /// The server stopped with an error.
    Serve(String),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Address(m) => write!(f, "invalid gRPC target: {m}"),
            Error::Bind(m) => write!(f, "could not listen: {m}"),
            Error::Tls(m) => write!(f, "TLS error: {m}"),
            Error::Serve(m) => write!(f, "gRPC server failed: {m}"),
        }
    }
}

impl std::error::Error for Error {}

/// Split `address/package.Service/Method` into the address and the request path.
fn split_target(target: &str) -> Result<(&str, String), Error> {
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
    Ok((address, format!("/{path}")))
}

#[cfg(test)]
mod tests {
    use super::split_target;

    #[test]
    fn splits_the_address_from_the_path() {
        assert_eq!(
            split_target("127.0.0.1:50051/a.b.Service/Method").unwrap(),
            ("127.0.0.1:50051", "/a.b.Service/Method".to_string())
        );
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
