//! TLS configuration shared by every Marigold network protocol.
//!
//! Every configuration built here uses [`provider`] explicitly, so it does not depend on the
//! process default, which another dependency may have set or left ambiguous. Certificate
//! verification cannot be turned off.

use std::fmt;
use std::path::Path;
use std::sync::Arc;

pub use rustls;
pub use rustls::pki_types;

use rustls::crypto::CryptoProvider;
use rustls::pki_types::pem::PemObject;
use rustls::pki_types::{CertificateDer, PrivateKeyDer};

/// A certificate or key could not be loaded or used.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TlsError(String);

impl fmt::Display for TlsError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for TlsError {}

fn load_error(path: &Path, error: impl fmt::Display) -> TlsError {
    TlsError(format!("could not load {}: {error}", path.display()))
}

/// The cryptography provider of Marigold's networking.
pub fn provider() -> Arc<CryptoProvider> {
    Arc::new(rustls::crypto::aws_lc_rs::default_provider())
}

/// Every certificate in a PEM file, which must hold at least one.
pub fn certificates(path: &Path) -> Result<Vec<CertificateDer<'static>>, TlsError> {
    let certificates = CertificateDer::pem_file_iter(path)
        .and_then(Iterator::collect::<Result<Vec<_>, _>>)
        .map_err(|e| load_error(path, e))?;
    if certificates.is_empty() {
        return Err(load_error(path, "no certificates in file"));
    }
    Ok(certificates)
}

/// A server configuration from a PEM certificate chain and private key, offering the
/// protocols `alpn` in order of preference.
pub fn server_config(
    certificate: &Path,
    key: &Path,
    alpn: &[&[u8]],
) -> Result<rustls::ServerConfig, TlsError> {
    let chain = certificates(certificate)?;
    let private_key = PrivateKeyDer::from_pem_file(key).map_err(|e| load_error(key, e))?;
    let mut config = rustls::ServerConfig::builder_with_provider(provider())
        .with_safe_default_protocol_versions()
        .and_then(|builder| {
            builder
                .with_no_client_auth()
                .with_single_cert(chain, private_key)
        })
        .map_err(|e| load_error(certificate, e))?;
    config.alpn_protocols = alpn.iter().map(|protocol| protocol.to_vec()).collect();
    Ok(config)
}

/// A client configuration which trusts the platform's certificates and, in addition, those
/// of the PEM file `ca`.
pub fn client_config(ca: Option<&Path>, alpn: &[&[u8]]) -> Result<rustls::ClientConfig, TlsError> {
    let extra = match ca {
        Some(path) => certificates(path)?,
        None => Vec::new(),
    };
    let verifier = rustls_platform_verifier::Verifier::new_with_extra_roots(extra, provider())
        .map_err(|e| TlsError(format!("could not set up certificate verification: {e}")))?;
    let mut config = rustls::ClientConfig::builder_with_provider(provider())
        .with_safe_default_protocol_versions()
        .map_err(|e| TlsError(e.to_string()))?
        // "Dangerous" in rustls means a verifier of one's own choosing; this one verifies.
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(verifier))
        .with_no_client_auth();
    config.alpn_protocols = alpn.iter().map(|protocol| protocol.to_vec()).collect();
    Ok(config)
}
