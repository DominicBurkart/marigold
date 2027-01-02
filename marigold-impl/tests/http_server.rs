#![cfg(all(feature = "net-http-server", not(target_family = "wasm")))]

use std::net::SocketAddr;
use std::time::Duration;

use futures::{Stream, StreamExt};
use http_body_util::{BodyExt, Full};
use hyper::body::{Bytes, Incoming};
use hyper_util::rt::TokioIo;
use marigold_impl::net::http::server::{self, Config, Server};
use marigold_impl::net::http::Error;
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;
use tokio::task::JoinHandle;

mod certificate;

#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
struct Row {
    a: u32,
    b: String,
}

fn row(a: u32, b: &str) -> Row {
    Row { a, b: b.into() }
}

fn config() -> Config {
    Config::new("127.0.0.1:0")
}

async fn bind(config: Config) -> (Server, SocketAddr) {
    let server = Server::bind(config).await.unwrap();
    let address = server.local_addr().unwrap();
    (server, address)
}

/// Send one request on a new connection.
async fn request(
    address: SocketAddr,
    method: &str,
    path: &str,
    body: impl Into<Bytes>,
) -> hyper::Response<Incoming> {
    let socket = TcpStream::connect(address).await.unwrap();
    let (mut sender, connection) = hyper::client::conn::http1::handshake(TokioIo::new(socket))
        .await
        .unwrap();
    tokio::spawn(connection);
    let request = hyper::Request::builder()
        .method(method)
        .uri(path)
        .header("host", address.to_string())
        .body(Full::new(body.into()))
        .unwrap();
    sender.send_request(request).await.unwrap()
}

async fn status(address: SocketAddr, method: &str, path: &str, body: &str) -> u16 {
    request(address, method, path, body.to_string())
        .await
        .status()
        .as_u16()
}

async fn text(response: hyper::Response<Incoming>) -> String {
    let bytes = response.into_body().collect().await.unwrap().to_bytes();
    String::from_utf8(bytes.to_vec()).unwrap()
}

fn collect<T: Send + 'static>(
    items: impl Stream<Item = Result<T, Error>> + Send + Unpin + 'static,
) -> JoinHandle<Vec<T>> {
    tokio::spawn(items.map(Result::unwrap).collect())
}

async fn finished<T>(handle: JoinHandle<T>) -> T {
    tokio::time::timeout(Duration::from_secs(20), handle)
        .await
        .expect("timed out")
        .unwrap()
}

#[tokio::test]
async fn raw_bodies_are_items_and_the_request_limit_ends_the_stream() {
    let (server, address) = bind(config().max_requests(3)).await;
    let items = collect(server.ingest_raw());
    let binary = [0_u8, 159, 146, 150, b'\n'];
    for body in [&binary[..], b"{not json", b""] {
        let response = request(address, "POST", "/", body.to_vec()).await;
        assert_eq!(response.status(), 200);
    }
    assert_eq!(
        finished(items).await,
        vec![binary.to_vec(), b"{not json".to_vec(), Vec::new()]
    );
    assert!(TcpStream::connect(address).await.is_err());
}

#[tokio::test]
async fn bad_requests_get_a_status_and_add_nothing() {
    let (server, address) = bind(
        config()
            .route("POST", "/rows")
            .max_body_bytes(64)
            .max_requests(2),
    )
    .await;
    let items = collect(server.ingest_json::<Row>());
    assert_eq!(status(address, "POST", "/", "[]").await, 404);
    assert_eq!(status(address, "GET", "/rows", "").await, 405);
    assert_eq!(status(address, "POST", "/rows", "nope").await, 400);
    assert_eq!(
        status(address, "POST", "/rows", r#"[{"a":1,"b":"x"},{"a":"2"}]"#).await,
        400
    );
    assert_eq!(status(address, "POST", "/rows", &" ".repeat(65)).await, 413);
    assert_eq!(
        status(
            address,
            "POST",
            "/rows",
            r#"[{"a":1,"b":"x"},{"a":2,"b":"y"}]"#
        )
        .await,
        200
    );
    assert_eq!(
        status(address, "POST", "/rows?q=1", r#"{"a":3,"b":"z"}"#).await,
        200
    );
    assert_eq!(
        finished(items).await,
        vec![row(1, "x"), row(2, "y"), row(3, "z")]
    );
}

/// A chunked body has no declared length, so the limit is applied while reading.
#[tokio::test]
async fn a_chunked_body_over_the_limit_is_refused() {
    let (server, address) = bind(config().max_body_bytes(8)).await;
    let _items = server.ingest_raw();
    let mut socket = TcpStream::connect(address).await.unwrap();
    socket
        .write_all(b"POST / HTTP/1.1\r\nhost: x\r\ntransfer-encoding: chunked\r\n\r\n10\r\n0123456789abcdef\r\n0\r\n\r\n")
        .await
        .unwrap();
    let mut response = [0; 12];
    socket.read_exact(&mut response).await.unwrap();
    assert_eq!(&response, b"HTTP/1.1 413");
}

#[tokio::test]
async fn csv_bodies_have_their_own_headers() {
    let (server, address) = bind(config().max_requests(2)).await;
    let items = collect(server.ingest_csv::<Row>());
    assert_eq!(status(address, "POST", "/", "a,b\nno,x\n").await, 400);
    assert_eq!(status(address, "POST", "/", "a,b\n1,x\n2,y\n").await, 200);
    assert_eq!(status(address, "POST", "/", "b,a\nz,3\n").await, 200);
    assert_eq!(
        finished(items).await,
        vec![row(1, "x"), row(2, "y"), row(3, "z")]
    );
}

#[tokio::test]
async fn concurrent_callers_are_all_accepted() {
    let (server, address) = bind(config().max_requests(100)).await;
    let items = collect(server.ingest_json::<u32>());
    let callers: Vec<_> = (0..100)
        .map(|i| tokio::spawn(async move { status(address, "POST", "/", &i.to_string()).await }))
        .collect();
    for caller in callers {
        assert_eq!(finished(caller).await, 200);
    }
    let mut items = finished(items).await;
    items.sort_unstable();
    assert_eq!(items, (0..100).collect::<Vec<_>>());
}

#[tokio::test]
async fn a_slow_pipeline_delays_responses() {
    let (server, address) = bind(config()).await;
    let mut items = server.ingest_json::<u32>();
    let mut accepted = 0;
    let blocked = loop {
        let mut caller = tokio::spawn(async move { status(address, "POST", "/", "1").await });
        match tokio::time::timeout(Duration::from_millis(500), &mut caller).await {
            Ok(status) => assert_eq!(status.unwrap(), 200),
            Err(_) => break caller,
        }
        accepted += 1;
        assert!(accepted < 100, "the queue is not bounded");
    };
    items.next().await.unwrap().unwrap();
    assert_eq!(finished(blocked).await, 200);
}

#[tokio::test]
async fn dropping_the_input_stops_the_server() {
    let (server, address) = bind(config()).await;
    drop(server.ingest_raw());
    tokio::time::timeout(Duration::from_secs(20), async {
        while TcpStream::connect(address).await.is_ok() {
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
    })
    .await
    .expect("still listening");
}

#[tokio::test]
async fn the_output_serves_the_stream_once() {
    let (server, address) = bind(config().route("POST", "/out")).await;
    let output = tokio::spawn(server.publish_json(futures::stream::iter(0..1000_u32)));
    assert_eq!(status(address, "GET", "/", "").await, 404);
    assert_eq!(status(address, "POST", "/out", "").await, 405);
    let response = request(address, "GET", "/out", "").await;
    assert_eq!(response.status(), 200);
    assert_eq!(response.headers()["content-type"], "application/json");
    let items: Vec<u32> = serde_json::from_str(&text(response).await).unwrap();
    assert_eq!(items, (0..1000).collect::<Vec<_>>());
    finished(output).await.unwrap();
}

#[tokio::test]
async fn the_output_waits_for_its_callers_and_sends_each_everything() {
    let (server, address) = bind(config().callers(3)).await;
    let rows = vec![row(1, "x"), row(2, "y")];
    let output = tokio::spawn(server.publish_csv(futures::stream::iter(rows)));
    let callers: Vec<_> = (0..3)
        .map(|_| tokio::spawn(async move { text(request(address, "GET", "/", "").await).await }))
        .collect();
    for caller in callers {
        assert_eq!(finished(caller).await, "a,b\n1,x\n2,y\n");
    }
    finished(output).await.unwrap();
}

#[tokio::test]
async fn late_callers_are_refused_and_live_items_are_not_held_back() {
    let (server, address) = bind(config()).await;
    let (sender, receiver) = futures::channel::mpsc::unbounded::<&str>();
    let output = tokio::spawn(server.publish_raw(receiver));
    let mut first = request(address, "GET", "/", "").await.into_body();
    sender.unbounded_send("one").unwrap();
    let frame = tokio::time::timeout(Duration::from_secs(20), first.frame())
        .await
        .expect("timed out")
        .unwrap()
        .unwrap();
    assert_eq!(frame.into_data().unwrap(), "one");
    assert_eq!(status(address, "GET", "/", "").await, 409);
    drop(sender);
    assert!(first.frame().await.is_none());
    finished(output).await.unwrap();
}

#[tokio::test]
async fn an_abandoned_output_does_not_look_complete() {
    let (server, address) = bind(config()).await;
    let items = futures::stream::iter(["one"]).chain(futures::stream::pending());
    let output = tokio::spawn(server.publish_raw(items));
    let mut body = request(address, "GET", "/", "").await.into_body();
    assert!(body.frame().await.unwrap().is_ok());
    output.abort();
    assert!(body.collect().await.is_err());
}

#[tokio::test]
async fn an_output_whose_callers_leave_finishes() {
    let (server, address) = bind(config()).await;
    let items = futures::stream::repeat_with(|| vec![0_u8; 1 << 16]);
    let output = tokio::spawn(server.publish_raw(items));
    let response = request(address, "GET", "/", "").await;
    drop(response);
    assert!(matches!(finished(output).await, Err(Error::Transport(_))));
}

#[tokio::test]
async fn configuration_errors() {
    let taken = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let address = taken.local_addr().unwrap().to_string();
    assert!(matches!(
        Server::bind(Config::new(&address)).await,
        Err(Error::Transport(_))
    ));
    for bad in [
        config().route("POST", "rows"),
        config().route("PO ST", "/"),
        config().max_in_flight(0),
        config().max_requests(0),
        config().callers(0),
        config().tls("/does/not/exist.pem", "/does/not/exist.pem"),
    ] {
        assert!(matches!(Server::bind(bad).await, Err(Error::Config(_))));
    }
}

#[tokio::test]
async fn startup_failures_are_errors_not_panics() {
    let items: Vec<_> = server::ingest_raw(Config::new("not an address"))
        .await
        .collect()
        .await;
    assert!(matches!(items[..], [Err(Error::Transport(_))]));
    assert_eq!(
        server::exchange_raw(Config::new("not an address"))
            .await
            .count()
            .await,
        0
    );
    server::publish_raw(futures::stream::iter(["x"]), Config::new("not an address"))
        .count()
        .await;
}

#[tokio::test]
async fn each_caller_gets_the_reply_to_its_own_request() {
    let (server, address) = bind(config().max_requests(50)).await;
    let exchanges = server.exchange_json::<u32>();
    // Answer out of order, so that replies cannot be matched by position.
    let pipeline = tokio::spawn(async move {
        let doubled = exchanges
            .map(|exchange| async move {
                let exchange = exchange.map(|n| n * 2);
                tokio::time::sleep(Duration::from_millis(5)).await;
                exchange
            })
            .buffer_unordered(16);
        server::respond_json(doubled, 201).count().await
    });
    let callers: Vec<_> = (0..50_u32)
        .map(|i| {
            tokio::spawn(async move {
                let response = request(address, "POST", "/", i.to_string()).await;
                assert_eq!(response.status(), 201);
                assert_eq!(response.headers()["content-type"], "application/json");
                assert_eq!(text(response).await, (i * 2).to_string());
            })
        })
        .collect();
    for caller in callers {
        finished(caller).await;
    }
    finished(pipeline).await;
}

#[tokio::test]
async fn dropped_and_late_requests_get_a_status() {
    let (server, address) = bind(config().timeout(Duration::from_millis(300))).await;
    let mut exchanges = server.exchange_raw();
    let dropped = tokio::spawn(async move { status(address, "POST", "/", "a").await });
    drop(exchanges.next().await.unwrap());
    assert_eq!(finished(dropped).await, 500);
    let late = tokio::spawn(async move { status(address, "POST", "/", "b").await });
    let exchange = exchanges.next().await.unwrap();
    assert_eq!(finished(late).await, 504);
    server::respond_raw(futures::stream::iter([exchange]), 200)
        .count()
        .await;
}

#[tokio::test]
async fn a_slow_body_is_cut_off() {
    let (server, address) = bind(config().timeout(Duration::from_millis(300))).await;
    let _items = server.ingest_raw();
    let mut socket = TcpStream::connect(address).await.unwrap();
    socket
        .write_all(b"POST / HTTP/1.1\r\nhost: x\r\ncontent-length: 4\r\n\r\na")
        .await
        .unwrap();
    let mut response = [0; 12];
    socket.read_exact(&mut response).await.unwrap();
    assert_eq!(&response, b"HTTP/1.1 408");
}

#[tokio::test]
async fn tls() {
    use tokio_rustls::rustls;
    use tokio_rustls::rustls::pki_types::pem::PemObject;
    use tokio_rustls::rustls::pki_types::{CertificateDer, ServerName};

    let directory = std::env::temp_dir().join(format!("marigold-tls-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let certificate = directory.join("cert.pem");
    let key = directory.join("key.pem");
    std::fs::write(&certificate, certificate::CERTIFICATE).unwrap();
    std::fs::write(&key, certificate::KEY).unwrap();

    let (server, address) = bind(config().tls(&certificate, &key).max_requests(1)).await;
    let items = collect(server.ingest_raw());

    let mut roots = rustls::RootCertStore::empty();
    roots
        .add(CertificateDer::from_pem_slice(certificate::CERTIFICATE.as_bytes()).unwrap())
        .unwrap();
    let client = rustls::ClientConfig::builder_with_provider(std::sync::Arc::new(
        rustls::crypto::aws_lc_rs::default_provider(),
    ))
    .with_safe_default_protocol_versions()
    .unwrap()
    .with_root_certificates(roots)
    .with_no_client_auth();
    let socket = TcpStream::connect(address).await.unwrap();
    let mut socket = tokio_rustls::TlsConnector::from(std::sync::Arc::new(client))
        .connect(ServerName::try_from("localhost").unwrap(), socket)
        .await
        .unwrap();
    socket
        .write_all(b"POST / HTTP/1.1\r\nhost: localhost\r\nconnection: close\r\ncontent-length: 6\r\n\r\nsecret")
        .await
        .unwrap();
    let mut response = Vec::new();
    let _ = socket.read_to_end(&mut response).await;
    assert!(response.starts_with(b"HTTP/1.1 200"), "{response:?}");
    assert_eq!(finished(items).await, vec![b"secret".to_vec()]);
    std::fs::remove_dir_all(directory).unwrap();
}

#[cfg(feature = "net-http2")]
mod http2 {
    use super::*;
    use hyper_util::rt::TokioExecutor;
    use marigold_impl::net::http::Version;
    use tokio::io::{AsyncRead, AsyncWrite};

    type Sender = hyper::client::conn::http2::SendRequest<Full<Bytes>>;

    async fn connect<I>(socket: I) -> Sender
    where
        I: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    {
        let (sender, connection) =
            hyper::client::conn::http2::handshake(TokioExecutor::new(), TokioIo::new(socket))
                .await
                .unwrap();
        tokio::spawn(connection);
        sender
    }

    async fn send(
        mut sender: Sender,
        method: &str,
        uri: String,
        body: impl Into<Bytes>,
    ) -> hyper::Response<Incoming> {
        let request = hyper::Request::builder()
            .method(method)
            .uri(uri)
            .body(Full::new(body.into()))
            .unwrap();
        let response = sender.send_request(request).await.unwrap();
        assert_eq!(response.version(), hyper::Version::HTTP_2);
        response
    }

    /// Replies find their request among the streams of one connection.
    #[tokio::test]
    async fn streams_of_one_connection_get_their_own_replies() {
        for version in [Version::Auto, Version::Http2] {
            let (server, address) = bind(config().version(version).max_requests(20)).await;
            let exchanges = server.exchange_json::<u32>();
            let pipeline = tokio::spawn(server::respond_json(exchanges, 200).count());
            let sender = connect(TcpStream::connect(address).await.unwrap()).await;
            let callers = (0..20_u32).map(|i| {
                let sender = sender.clone();
                async move {
                    let uri = format!("http://{address}/");
                    let response = send(sender, "POST", uri, i.to_string()).await;
                    assert_eq!(text(response).await, i.to_string());
                }
            });
            futures::future::join_all(callers).await;
            finished(pipeline).await;
        }
    }

    #[tokio::test]
    async fn the_version_asked_for_is_the_only_one() {
        let (server, address) = bind(config().version(Version::Http2)).await;
        let _items = server.ingest_raw();
        let mut socket = TcpStream::connect(address).await.unwrap();
        socket
            .write_all(b"POST / HTTP/1.1\r\nhost: x\r\ncontent-length: 0\r\n\r\n")
            .await
            .unwrap();
        let mut response = Vec::new();
        let _ = socket.read_to_end(&mut response).await;
        assert!(!response.starts_with(b"HTTP/1.1 200"), "{response:?}");

        // Auto still serves HTTP/1.1.
        let (server, address) = bind(config().max_requests(1)).await;
        let _items = server.ingest_raw();
        assert_eq!(status(address, "POST", "/", "x").await, 200);
    }

    #[tokio::test]
    async fn publishing() {
        let (server, address) = bind(config().version(Version::Http2)).await;
        let output = tokio::spawn(server.publish_json(futures::stream::iter(0..100_000_u32)));
        let sender = connect(TcpStream::connect(address).await.unwrap()).await;
        let response = send(sender, "GET", format!("http://{address}/"), "").await;
        let items: Vec<u32> = serde_json::from_str(&text(response).await).unwrap();
        assert_eq!(items.len(), 100_000);
        finished(output).await.unwrap();
    }

    #[tokio::test]
    async fn over_tls_alpn_selects_it() {
        use tokio_rustls::rustls;
        use tokio_rustls::rustls::pki_types::pem::PemObject;
        use tokio_rustls::rustls::pki_types::{CertificateDer, ServerName};

        let directory = std::env::temp_dir().join(format!("marigold-h2-{}", std::process::id()));
        std::fs::create_dir_all(&directory).unwrap();
        let certificate = directory.join("cert.pem");
        let key = directory.join("key.pem");
        std::fs::write(&certificate, certificate::CERTIFICATE).unwrap();
        std::fs::write(&key, certificate::KEY).unwrap();

        let (server, address) = bind(config().tls(&certificate, &key).max_requests(1)).await;
        let items = collect(server.ingest_raw());

        let mut roots = rustls::RootCertStore::empty();
        roots
            .add(CertificateDer::from_pem_slice(certificate::CERTIFICATE.as_bytes()).unwrap())
            .unwrap();
        let mut client =
            rustls::ClientConfig::builder_with_provider(marigold_impl::net::tls::provider())
                .with_safe_default_protocol_versions()
                .unwrap()
                .with_root_certificates(roots)
                .with_no_client_auth();
        client.alpn_protocols = vec![b"h2".to_vec(), b"http/1.1".to_vec()];
        let socket = TcpStream::connect(address).await.unwrap();
        let socket = tokio_rustls::TlsConnector::from(std::sync::Arc::new(client))
            .connect(ServerName::try_from("localhost").unwrap(), socket)
            .await
            .unwrap();
        assert_eq!(socket.get_ref().1.alpn_protocol(), Some(&b"h2"[..]));
        let uri = "https://localhost/".to_string();
        let response = send(connect(socket).await, "POST", uri, "secret").await;
        assert_eq!(response.status(), 200);
        assert_eq!(finished(items).await, vec![b"secret".to_vec()]);
        std::fs::remove_dir_all(directory).unwrap();
    }
}

#[cfg(feature = "net-http3")]
mod http3 {
    use super::*;
    use bytes::Buf;
    use marigold_impl::net::http::Version;
    use quinn::crypto::rustls::QuicClientConfig;
    use std::path::PathBuf;
    use std::sync::Arc;

    type Sender = h3::client::SendRequest<h3_quinn::OpenStreams, Bytes>;

    /// A server with a certificate only this test's client trusts.
    struct Certified {
        directory: PathBuf,
        der: tokio_rustls::rustls::pki_types::CertificateDer<'static>,
    }

    impl Certified {
        fn new(name: &str) -> Self {
            let certified =
                rcgen::generate_simple_self_signed(vec!["localhost".to_string()]).unwrap();
            let directory =
                std::env::temp_dir().join(format!("marigold-h3-{name}-{}", std::process::id()));
            std::fs::create_dir_all(&directory).unwrap();
            std::fs::write(directory.join("cert.pem"), certified.cert.pem()).unwrap();
            std::fs::write(
                directory.join("key.pem"),
                certified.signing_key.serialize_pem(),
            )
            .unwrap();
            let der = certified.cert.der().clone();
            Certified { directory, der }
        }

        fn config(&self) -> Config {
            config().version(Version::Http3).tls(
                self.directory.join("cert.pem"),
                self.directory.join("key.pem"),
            )
        }

        async fn connect(&self, address: SocketAddr) -> (quinn::Endpoint, Sender) {
            use tokio_rustls::rustls;
            let mut roots = rustls::RootCertStore::empty();
            roots.add(self.der.clone()).unwrap();
            let mut tls =
                rustls::ClientConfig::builder_with_provider(marigold_impl::net::tls::provider())
                    .with_safe_default_protocol_versions()
                    .unwrap()
                    .with_root_certificates(roots)
                    .with_no_client_auth();
            tls.alpn_protocols = vec![b"h3".to_vec()];
            let mut endpoint = quinn::Endpoint::client("127.0.0.1:0".parse().unwrap()).unwrap();
            endpoint.set_default_client_config(quinn::ClientConfig::new(Arc::new(
                QuicClientConfig::try_from(tls).unwrap(),
            )));
            let connection = endpoint
                .connect(address, "localhost")
                .unwrap()
                .await
                .unwrap();
            let (mut driver, sender) = h3::client::new(h3_quinn::Connection::new(connection))
                .await
                .unwrap();
            tokio::spawn(async move {
                let _ = std::future::poll_fn(|cx| driver.poll_close(cx)).await;
            });
            (endpoint, sender)
        }
    }

    impl Drop for Certified {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.directory);
        }
    }

    /// The status and body of one request; `Err` if the response was cut off.
    async fn send(
        mut sender: Sender,
        method: &str,
        body: impl Into<Bytes>,
    ) -> (u16, Result<Vec<u8>, String>) {
        let request = hyper::Request::builder()
            .method(method)
            .uri("https://localhost/")
            .body(())
            .unwrap();
        let mut stream = sender.send_request(request).await.unwrap();
        // The server may answer, and stop reading, before the body is out.
        let _ = stream.send_data(body.into()).await;
        let _ = stream.finish().await;
        let status = stream.recv_response().await.unwrap().status().as_u16();
        let mut received = Vec::new();
        loop {
            match stream.recv_data().await {
                Ok(Some(mut data)) => {
                    received.extend_from_slice(&data.copy_to_bytes(data.remaining()))
                }
                Ok(None) => return (status, Ok(received)),
                Err(error) => return (status, Err(error.to_string())),
            }
        }
    }

    #[tokio::test]
    async fn replies_reach_their_requests() {
        let certified = Certified::new("replies");
        let (server, address) = bind(certified.config().max_requests(20)).await;
        let exchanges = server.exchange_json::<u32>();
        let pipeline = tokio::spawn(server::respond_json(exchanges, 201).count());
        let (_endpoint, sender) = certified.connect(address).await;
        let callers = (0..20_u32).map(|i| {
            let sender = sender.clone();
            async move {
                let (status, body) = send(sender, "POST", i.to_string()).await;
                assert_eq!((status, body), (201, Ok(i.to_string().into_bytes())));
            }
        });
        futures::future::join_all(callers).await;
        finished(pipeline).await;
    }

    #[tokio::test]
    async fn statuses_and_limits() {
        let certified = Certified::new("statuses");
        let (server, address) = bind(certified.config().max_body_bytes(8).max_requests(1)).await;
        let items = collect(server.ingest_json::<u32>());
        let (_endpoint, sender) = certified.connect(address).await;
        assert_eq!(send(sender.clone(), "GET", "").await.0, 405);
        assert_eq!(send(sender.clone(), "POST", "no").await.0, 400);
        assert_eq!(send(sender.clone(), "POST", "123456789").await.0, 413);
        assert_eq!(send(sender, "POST", "7").await.0, 200);
        assert_eq!(finished(items).await, vec![7]);
    }

    #[tokio::test]
    async fn a_published_stream_arrives_whole_although_the_server_then_stops() {
        let certified = Certified::new("publish");
        let (server, address) = bind(certified.config()).await;
        let items = futures::stream::iter(std::iter::repeat_n([7_u8; 1024], 4096));
        let output = tokio::spawn(server.publish_raw(items));
        let (_endpoint, sender) = certified.connect(address).await;
        let (status, body) = send(sender, "GET", "").await;
        assert_eq!((status, body.unwrap().len()), (200, 4 << 20));
        finished(output).await.unwrap();
    }

    #[tokio::test]
    async fn an_abandoned_stream_does_not_look_complete() {
        let certified = Certified::new("abandoned");
        let (server, address) = bind(certified.config()).await;
        let items = futures::stream::iter(["one"]).chain(futures::stream::pending());
        let output = tokio::spawn(server.publish_raw(items));
        let (_endpoint, sender) = certified.connect(address).await;
        let caller = tokio::spawn(send(sender, "GET", ""));
        tokio::time::sleep(Duration::from_millis(500)).await;
        output.abort();
        assert!(finished(caller).await.1.is_err());
    }

    #[tokio::test]
    async fn it_needs_a_certificate() {
        assert!(matches!(
            Server::bind(config().version(Version::Http3)).await,
            Err(Error::Config(_))
        ));
    }
}
