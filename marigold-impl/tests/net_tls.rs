#![cfg(all(feature = "net", not(target_family = "wasm")))]

use std::path::PathBuf;
use std::sync::Arc;

use marigold_impl::net::tls;
use marigold_impl::net::tls::pki_types::ServerName;
use tokio::io::{AsyncReadExt, AsyncWriteExt};

/// Write a self-signed certificate for `localhost` and its key to files.
fn self_signed(name: &str) -> (PathBuf, PathBuf) {
    let certified = rcgen::generate_simple_self_signed(vec!["localhost".to_string()]).unwrap();
    let directory = std::env::temp_dir();
    let certificate = directory.join(format!("marigold-{name}-{}.pem", std::process::id()));
    let key = certificate.with_extension("key");
    std::fs::write(&certificate, certified.cert.pem()).unwrap();
    std::fs::write(&key, certified.signing_key.serialize_pem()).unwrap();
    (certificate, key)
}

/// Handshake over an in-memory connection and send a message from client to server.
async fn exchange(
    server: tls::rustls::ServerConfig,
    client: tls::rustls::ClientConfig,
) -> Result<(Vec<u8>, Option<Vec<u8>>), String> {
    let (near, far) = tokio::io::duplex(4096);
    let acceptor = tokio_rustls::TlsAcceptor::from(Arc::new(server));
    let connector = tokio_rustls::TlsConnector::from(Arc::new(client));
    let server = async {
        let mut socket = acceptor.accept(far).await.map_err(|e| e.to_string())?;
        let mut received = Vec::new();
        socket
            .read_to_end(&mut received)
            .await
            .map_err(|e| e.to_string())?;
        let alpn = socket.get_ref().1.alpn_protocol().map(<[u8]>::to_vec);
        Ok::<_, String>((received, alpn))
    };
    let client = async {
        let name = ServerName::try_from("localhost").unwrap();
        let mut socket = connector
            .connect(name, near)
            .await
            .map_err(|e| e.to_string())?;
        socket
            .write_all(b"hello")
            .await
            .map_err(|e| e.to_string())?;
        socket.shutdown().await.map_err(|e| e.to_string())?;
        // Closing now would break the pipe the server writes its session tickets to.
        Ok::<_, String>(socket)
    };
    let (server, client) = tokio::join!(server, client);
    client?;
    server
}

#[tokio::test]
async fn a_trusted_certificate_connects_and_negotiates_alpn() {
    let (certificate, key) = self_signed("trusted");
    let server = tls::server_config(&certificate, &key, &[b"h2", b"http/1.1"]).unwrap();
    let client = tls::client_config(Some(&certificate), &[b"h2"]).unwrap();
    assert_eq!(
        exchange(server, client).await,
        Ok((b"hello".to_vec(), Some(b"h2".to_vec())))
    );
}

#[tokio::test]
async fn an_untrusted_certificate_is_refused() {
    let (certificate, key) = self_signed("untrusted");
    let server = tls::server_config(&certificate, &key, &[]).unwrap();
    let client = tls::client_config(None, &[]).unwrap();
    let error = exchange(server, client).await.unwrap_err();
    assert!(error.contains("certificate"), "{error}");
}

#[test]
fn unusable_files_are_errors() {
    let (certificate, key) = self_signed("unusable");
    let missing = PathBuf::from("/does/not/exist.pem");
    assert!(tls::server_config(&missing, &key, &[]).is_err());
    assert!(tls::server_config(&certificate, &missing, &[]).is_err());
    // A key file holds no certificate.
    assert!(tls::server_config(&key, &key, &[]).is_err());
    assert!(tls::client_config(Some(&key), &[]).is_err());
}
