//! The client against Marigold's own server, and against hand-written responses.
#![cfg(all(
    feature = "net-http",
    feature = "net-http-server",
    not(target_family = "wasm")
))]

use std::net::SocketAddr;
use std::path::PathBuf;
use std::time::Duration;

use futures::StreamExt;
use marigold_impl::net::http::client::Request;
use marigold_impl::net::http::server::{Config, Server};
use marigold_impl::net::http::{Error, Version};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpListener;

#[derive(Debug, Clone, PartialEq, serde::Serialize, serde::Deserialize)]
struct Row {
    a: u32,
    b: String,
}

fn rows(count: u32) -> Vec<Row> {
    (0..count)
        .map(|a| Row {
            a,
            b: "x".repeat(20),
        })
        .collect()
}

mod certificate;

/// A certificate which did not sign the one the servers use.
const OTHER_CERTIFICATE: &str = include_str!("certificate/other.cert.pem");

/// A certificate for `localhost` which only these tests trust.
struct Certified(PathBuf);

impl Certified {
    fn new(name: &str) -> Self {
        Certified::with(name, certificate::CERTIFICATE)
    }

    fn with(name: &str, certificate: &str) -> Self {
        let directory =
            std::env::temp_dir().join(format!("marigold-client-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&directory).unwrap();
        std::fs::write(directory.join("cert.pem"), certificate).unwrap();
        std::fs::write(directory.join("key.pem"), certificate::KEY).unwrap();
        Certified(directory)
    }

    fn certificate(&self) -> PathBuf {
        self.0.join("cert.pem")
    }

    fn key(&self) -> PathBuf {
        self.0.join("key.pem")
    }
}

impl Drop for Certified {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// The versions built in, each with whether to use TLS.
fn transports() -> Vec<(Version, bool)> {
    vec![
        (Version::Http1, false),
        (Version::Http1, true),
        #[cfg(feature = "net-http2")]
        (Version::Http2, false),
        #[cfg(feature = "net-http2")]
        (Version::Http2, true),
        #[cfg(feature = "net-http2")]
        (Version::Auto, true),
        #[cfg(feature = "net-http3")]
        (Version::Http3, true),
    ]
}

async fn serve(
    version: Version,
    tls: bool,
    certified: &Certified,
    config: Config,
) -> (Server, Request) {
    let mut config = config.version(version);
    if tls {
        config = config.tls(certified.certificate(), certified.key());
    }
    let server = Server::bind(config).await.unwrap();
    let port = server.local_addr().unwrap().port();
    let request = if tls {
        Request::new(format!("https://localhost:{port}/")).ca(certified.certificate())
    } else {
        Request::new(format!("http://127.0.0.1:{port}/"))
    };
    (server, request.version(version))
}

/// The server's address is 127.0.0.1, as `localhost` is here.
fn config() -> Config {
    Config::new("127.0.0.1:0")
}

async fn within<T>(future: impl std::future::Future<Output = T>) -> T {
    tokio::time::timeout(Duration::from_secs(30), future)
        .await
        .expect("timed out")
}

#[tokio::test]
async fn reads_in_every_format_and_version() {
    let certified = Certified::new("reads");
    for (version, tls) in transports() {
        let (server, request) = serve(version, tls, &certified, config()).await;
        let output = tokio::spawn(server.publish_json(futures::stream::iter(rows(5000))));
        let items: Vec<_> = within(request.get_json::<Row>().collect()).await;
        let items: Result<Vec<_>, _> = items.into_iter().collect();
        assert_eq!(items.unwrap(), rows(5000), "{version:?} {tls}");
        within(output).await.unwrap().unwrap();

        let (server, request) = serve(version, tls, &certified, config()).await;
        let output = tokio::spawn(server.publish_csv(futures::stream::iter(rows(5000))));
        let items: Vec<_> = within(request.get_csv::<Row>().collect()).await;
        let items: Result<Vec<_>, _> = items.into_iter().collect();
        assert_eq!(items.unwrap(), rows(5000), "{version:?} {tls}");
        within(output).await.unwrap().unwrap();

        let (server, request) = serve(version, tls, &certified, config()).await;
        let output = tokio::spawn(server.publish_raw(futures::stream::iter(["ab", "cd"])));
        let items: Vec<_> = within(request.get_raw().collect()).await;
        assert_eq!(items, vec![Ok(b"abcd".to_vec())], "{version:?} {tls}");
        within(output).await.unwrap().unwrap();
    }
}

#[tokio::test]
async fn writes_in_every_format_and_version() {
    let certified = Certified::new("writes");
    for (version, tls) in transports() {
        let limits = config().max_requests(1).max_body_bytes(1 << 20);
        let (server, request) = serve(version, tls, &certified, limits.clone()).await;
        let items = tokio::spawn(server.ingest_json::<Row>().collect::<Vec<_>>());
        within(request.post_json(futures::stream::iter(rows(2000))))
            .await
            .unwrap_or_else(|e| panic!("{version:?} {tls}: {e}"));
        let items: Result<Vec<_>, _> = within(items).await.unwrap().into_iter().collect();
        assert_eq!(items.unwrap(), rows(2000), "{version:?} {tls}");

        let (server, request) = serve(version, tls, &certified, limits.clone()).await;
        let items = tokio::spawn(server.ingest_csv::<Row>().collect::<Vec<_>>());
        within(request.post_csv(futures::stream::iter(rows(2000))))
            .await
            .unwrap();
        let items: Result<Vec<_>, _> = within(items).await.unwrap().into_iter().collect();
        assert_eq!(items.unwrap(), rows(2000), "{version:?} {tls}");

        let (server, request) = serve(version, tls, &certified, limits).await;
        let items = tokio::spawn(server.ingest_raw().collect::<Vec<_>>());
        within(request.post_raw(futures::stream::iter(["ab", "", "cd"])))
            .await
            .unwrap();
        assert_eq!(within(items).await.unwrap(), vec![Ok(b"abcd".to_vec())]);
    }
}

#[tokio::test]
async fn an_untrusted_certificate_is_refused() {
    let certified = Certified::new("untrusted");
    let other = Certified::with("other", OTHER_CERTIFICATE);
    for (version, tls) in transports() {
        if !tls {
            continue;
        }
        let (server, request) = serve(version, tls, &certified, config()).await;
        let _output = tokio::spawn(server.publish_raw(futures::stream::iter(["x"])));
        // The last `ca` wins: trust a certificate which did not sign the server's.
        let items: Vec<_> = within(request.ca(other.certificate()).get_raw().collect()).await;
        assert!(
            matches!(items[..], [Err(Error::Transport(_))]),
            "{version:?}: {items:?}"
        );
    }
}

#[tokio::test]
async fn statuses_are_errors() {
    let certified = Certified::new("statuses");
    for (version, tls) in transports() {
        let limits = config().route("PUT", "/").max_body_bytes(8);
        let (server, request) = serve(version, tls, &certified, limits).await;
        let _items = server.ingest_raw();
        let error = within(request.clone().post_raw(futures::stream::iter(["x"]))).await;
        assert!(
            matches!(error, Err(Error::Status { status: 405, .. })),
            "{version:?} {tls}: {error:?}"
        );
        let items: Vec<_> = within(request.get_json::<u32>().collect()).await;
        assert!(
            matches!(items[..], [Err(Error::Status { status: 405, .. })]),
            "{version:?} {tls}: {items:?}"
        );
    }
}

#[tokio::test]
async fn a_response_which_is_cut_off_is_an_error() {
    let certified = Certified::new("cut");
    for (version, tls) in transports() {
        let (server, request) = serve(version, tls, &certified, config()).await;
        // A number ends only where something follows it, so send two.
        let items = futures::stream::iter([1_u32, 2]).chain(futures::stream::pending());
        let output = tokio::spawn(server.publish_json(items));
        let mut items = request.get_json::<u32>();
        assert_eq!(within(items.next()).await, Some(Ok(1)), "{version:?} {tls}");
        output.abort();
        let rest: Vec<_> = within(items.collect()).await;
        assert!(
            rest.iter().any(Result::is_err),
            "{version:?} {tls}: {rest:?}"
        );
    }
}

/// Answer one connection with `response`, returning what was asked.
async fn canned(response: &'static str) -> (SocketAddr, tokio::task::JoinHandle<String>) {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let asked = tokio::spawn(async move {
        let (mut socket, _) = listener.accept().await.unwrap();
        let mut request = vec![0; 4096];
        let read = socket.read(&mut request).await.unwrap();
        socket.write_all(response.as_bytes()).await.unwrap();
        String::from_utf8_lossy(&request[..read]).into_owned()
    });
    (address, asked)
}

fn ok(body: &str) -> &'static str {
    Box::leak(
        format!(
            "HTTP/1.1 200 OK\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{body}",
            body.len()
        )
        .into_boxed_str(),
    )
}

#[tokio::test]
async fn single_values_limits_and_bad_bodies() {
    let get = |address| Request::new(format!("http://{address}/")).max_bytes(16);

    let (address, _) = canned(ok(r#"{"a":1,"b":"x"}"#)).await;
    let items: Vec<_> = within(get(address).get_json::<Row>().collect()).await;
    assert_eq!(
        items,
        vec![Ok(Row {
            a: 1,
            b: "x".into()
        })]
    );

    for body in ["<html>", "[1,", r#"["0123456789abcdefgh"]"#] {
        let (address, _) = canned(ok(body)).await;
        let items: Vec<_> = within(get(address).get_json::<serde_json::Value>().collect()).await;
        assert!(
            matches!(items.last(), Some(Err(Error::Decode(_)))),
            "{body}: {items:?}"
        );
    }

    let (address, _) = canned(ok("0123456789abcdefg")).await;
    let items: Vec<_> = within(get(address).get_raw().collect()).await;
    assert!(matches!(items[..], [Err(Error::Decode(_))]), "{items:?}");

    let (address, _) = canned("HTTP/1.1 200 OK\r\ncontent-length: 10\r\n\r\nab").await;
    let items: Vec<_> = within(get(address).get_raw().collect()).await;
    assert!(matches!(items[..], [Err(Error::Transport(_))]), "{items:?}");
}

#[tokio::test]
async fn an_endless_csv_record_is_cut_off() {
    let (server, request) =
        serve(Version::Http1, false, &Certified::new("endless"), config()).await;
    let chunks = futures::stream::iter([b"a,b\n1,\"".to_vec()])
        .chain(futures::stream::repeat_with(|| vec![b'x'; 4096]));
    let _output = tokio::spawn(server.publish_raw(chunks));
    let items: Vec<_> = within(request.max_bytes(1024).get_csv::<Row>().take(1).collect()).await;
    assert!(matches!(items[..], [Err(Error::Decode(_))]), "{items:?}");
}

#[tokio::test]
async fn reads_follow_redirects_and_writes_do_not() {
    let (target, asked) = canned(ok("[7]")).await;
    let redirect: &'static str = Box::leak(
        format!("HTTP/1.1 302 Found\r\nlocation: http://{target}/next\r\ncontent-length: 0\r\nconnection: close\r\n\r\n")
            .into_boxed_str(),
    );
    let (address, _) = canned(redirect).await;
    let request = Request::new(format!("http://{address}/"));
    let items: Vec<_> = within(request.get_json::<u32>().collect()).await;
    assert_eq!(items, vec![Ok(7)]);
    assert!(asked.await.unwrap().starts_with("GET /next"));

    let (address, _) = canned(redirect).await;
    let request = Request::new(format!("http://{address}/"));
    let error = within(request.post_raw(futures::stream::iter(["x"]))).await;
    assert!(
        matches!(error, Err(Error::Status { status: 302, .. })),
        "{error:?}"
    );
}

#[tokio::test]
async fn errors_do_not_show_credentials() {
    // Nothing listens on port 1.
    let items: Vec<_> = within(
        Request::new("http://user:hunter2@127.0.0.1:1/p?token=hunter2")
            .get_raw()
            .collect(),
    )
    .await;
    let [Err(error @ Error::Transport(_))] = &items[..] else {
        panic!("{items:?}");
    };
    assert!(!error.to_string().contains("hunter2"), "{error}");
    let items: Vec<_> = Request::new("ftp://x/").get_raw().collect().await;
    assert!(matches!(items[..], [Err(Error::Config(_))]), "{items:?}");
}

#[tokio::test]
async fn a_silent_server_times_out() {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let request = Request::new(format!("http://{address}/")).timeout(Duration::from_millis(300));
    let items: Vec<_> = within(request.clone().get_raw().collect()).await;
    assert!(matches!(items[..], [Err(Error::Transport(_))]), "{items:?}");
    let error = within(request.post_raw(futures::stream::iter(["x"]))).await;
    assert!(matches!(error, Err(Error::Transport(_))), "{error:?}");
}

#[tokio::test]
async fn a_slow_upload_is_not_timed_out() {
    let (server, request) = serve(
        Version::Http1,
        false,
        &Certified::new("slow"),
        config().max_requests(1),
    )
    .await;
    let items = tokio::spawn(server.ingest_raw().collect::<Vec<_>>());
    let slow = futures::stream::iter(["a", "b"]).then(|part| async move {
        tokio::time::sleep(Duration::from_millis(400)).await;
        part
    });
    within(request.timeout(Duration::from_millis(300)).post_raw(slow))
        .await
        .unwrap();
    within(items).await.unwrap();
}
