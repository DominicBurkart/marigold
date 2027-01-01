//! Marigold as an HTTP server.
//!
//! # Input
//!
//! [`read_raw`], [`read_csv`] and [`read_json`] accept `POST` and `PUT` requests on one
//! path. A raw body is one item; a CSV or JSON body is one item per record. The caller gets
//!
//! * `200` once the items of its request are queued for the pipeline,
//! * `400` if the body does not decode, in which case none of it enters the pipeline,
//! * `404` or `405` for another path or method,
//! * `408` if the body takes longer than 30 seconds to arrive,
//! * `413` if the body is larger than [`Config::max_body_bytes`] (2 MiB by default),
//! * `503` if [`Config::max_requests`] has been reached.
//!
//! Replying with the result of the pipeline is not possible: stages such as `filter`,
//! `fold` or `combinations` do not keep track of which request an item came from.
//!
//! The queue is bounded, so a slow pipeline delays responses. At most 64 requests are
//! processed at once. The stream ends after [`Config::max_requests`] accepted requests, and
//! never ends without that limit.
//!
//! # Output
//!
//! [`write_raw`], [`write_csv`] and [`write_json`] serve the stream as the response body of
//! a `GET` request. Items are not consumed until [`Config::callers`] callers (1 by default)
//! are connected, then each of them receives every item, as it is produced, at the pace of
//! the slowest. Later callers get `409`. The server stops once the stream has been sent. A
//! caller which disconnects, or reads nothing for 60 seconds, is dropped; if none are left,
//! the rest of the stream is discarded.
//!
//! # Failures
//!
//! Failing to bind the address or to load the certificate panics, as failing to open a file
//! does for `read_file`. Nothing a caller sends causes a panic.
//!
//! These functions need a Tokio runtime.

use std::convert::Infallible;
use std::future::Future;
use std::net::SocketAddr;
use std::path::{Path, PathBuf};
use std::pin::Pin;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use bytes::Bytes;
use futures::stream::{self, Stream, StreamExt};
use http_body_util::combinators::UnsyncBoxBody;
use http_body_util::{BodyExt, Full, StreamBody};
use hyper::body::{Frame, Incoming};
use hyper::{Method, StatusCode};
use hyper_util::rt::{TokioExecutor, TokioIo, TokioTimer};
use hyper_util::server::conn::auto;
use serde::de::DeserializeOwned;
use serde::Serialize;
use tokio::io::{AsyncRead, AsyncWrite};
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::{mpsc, watch, Notify, Semaphore};
use tokio::task::{JoinHandle, JoinSet};
use tokio::time::timeout;
use tokio_rustls::rustls;
use tokio_rustls::rustls::pki_types::pem::PemObject;
use tokio_rustls::rustls::pki_types::{CertificateDer, PrivateKeyDer};
use tokio_rustls::TlsAcceptor;

use super::{codec, Error, ItemStream, Version};

const DEFAULT_MAX_BODY_BYTES: usize = 2 * 1024 * 1024;
const MAX_REQUESTS_IN_FLIGHT: usize = 64;
const MAX_CONNECTIONS: usize = 256;
/// Decoded request bodies waiting for the pipeline.
const QUEUED_REQUESTS: usize = 16;
/// Chunks waiting to be sent to one caller.
const QUEUED_CHUNKS: usize = 16;
const ITEMS_PER_CHUNK: usize = 128;
const HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(10);
const BODY_TIMEOUT: Duration = Duration::from_secs(30);
const STALL_TIMEOUT: Duration = Duration::from_secs(60);
const DRAIN_TIMEOUT: Duration = Duration::from_secs(30);

/// Where and how to serve.
#[derive(Debug, Clone)]
pub struct Config {
    address: String,
    path: String,
    version: Version,
    tls: Option<(PathBuf, PathBuf)>,
    max_requests: Option<u64>,
    max_body_bytes: usize,
    callers: usize,
}

impl Config {
    /// Serve `path` `/` on `address`, which is a `host:port` to bind.
    pub fn new(address: impl Into<String>) -> Self {
        Self {
            address: address.into(),
            path: "/".to_string(),
            version: Version::Auto,
            tls: None,
            max_requests: None,
            max_body_bytes: DEFAULT_MAX_BODY_BYTES,
            callers: 1,
        }
    }

    /// The only path which is served.
    pub fn path(mut self, path: impl Into<String>) -> Self {
        self.path = path.into();
        self
    }

    /// Require a specific HTTP version.
    pub fn version(mut self, version: Version) -> Self {
        self.version = version;
        self
    }

    /// Serve over TLS, with a PEM certificate chain and private key.
    pub fn tls(mut self, certificate: impl Into<PathBuf>, key: impl Into<PathBuf>) -> Self {
        self.tls = Some((certificate.into(), key.into()));
        self
    }

    /// End the input after this many accepted requests.
    pub fn max_requests(mut self, requests: u64) -> Self {
        self.max_requests = Some(requests);
        self
    }

    /// The largest request body the input accepts.
    pub fn max_body_bytes(mut self, bytes: usize) -> Self {
        self.max_body_bytes = bytes;
        self
    }

    /// How many callers the output waits for before it starts.
    pub fn callers(mut self, callers: usize) -> Self {
        self.callers = callers;
        self
    }
}

type ReplyBody = UnsyncBoxBody<Bytes, std::io::Error>;

struct Reply {
    status: StatusCode,
    content_type: &'static str,
    body: ReplyBody,
}

impl Reply {
    fn text(status: StatusCode, message: impl Into<String>) -> Self {
        Reply {
            status,
            content_type: "text/plain; charset=utf-8",
            body: Full::new(Bytes::from(message.into()))
                .map_err(|never: Infallible| match never {})
                .boxed_unsync(),
        }
    }
}

/// A request body, independent of the transport which carries it.
type RequestBody = Pin<Box<dyn Stream<Item = Result<Bytes, String>> + Send>>;

struct Call {
    method: Method,
    path: String,
    content_length: Option<u64>,
    body: RequestBody,
}

trait Handler: Send + Sync + 'static {
    fn handle(self: Arc<Self>, request: Call) -> impl Future<Output = Reply> + Send;
}

/// A bound server which is not accepting yet.
pub struct Server {
    config: Config,
    listener: TcpListener,
    tls: Option<TlsAcceptor>,
}

fn load_tls(certificate: &Path, key: &Path, version: Version) -> Result<TlsAcceptor, Error> {
    let error = |path: &Path, e: &dyn std::fmt::Display| {
        Error::Config(format!("could not load {}: {e}", path.display()))
    };
    let chain = CertificateDer::pem_file_iter(certificate)
        .and_then(Iterator::collect::<Result<Vec<_>, _>>)
        .map_err(|e| error(certificate, &e))?;
    if chain.is_empty() {
        return Err(error(certificate, &"no certificates in file"));
    }
    let private_key = PrivateKeyDer::from_pem_file(key).map_err(|e| error(key, &e))?;
    let provider = Arc::new(rustls::crypto::aws_lc_rs::default_provider());
    let mut tls = rustls::ServerConfig::builder_with_provider(provider)
        .with_safe_default_protocol_versions()
        .and_then(|builder| {
            builder
                .with_no_client_auth()
                .with_single_cert(chain, private_key)
        })
        .map_err(|e| error(certificate, &e))?;
    tls.alpn_protocols = match version {
        Version::Auto | Version::Http1 => vec![b"http/1.1".to_vec()],
    };
    Ok(TlsAcceptor::from(Arc::new(tls)))
}

impl Server {
    /// Load the certificate and bind the address.
    pub async fn bind(config: Config) -> Result<Self, Error> {
        if !config.path.starts_with('/') {
            return Err(Error::Config("the path must start with '/'".to_string()));
        }
        if config.callers == 0 || config.max_requests == Some(0) || config.max_body_bytes == 0 {
            return Err(Error::Config("limits must be at least 1".to_string()));
        }
        let tls = match &config.tls {
            Some((certificate, key)) => Some(load_tls(certificate, key, config.version)?),
            None => None,
        };
        let listener = TcpListener::bind(&config.address)
            .await
            .map_err(|e| Error::Transport(format!("could not bind {}: {e}", config.address)))?;
        Ok(Server {
            config,
            listener,
            tls,
        })
    }

    /// The bound address, which tells the port chosen for port 0.
    pub fn local_addr(&self) -> Result<SocketAddr, Error> {
        self.listener
            .local_addr()
            .map_err(|e| Error::Transport(e.to_string()))
    }

    /// Accept connections until `stop` is set, then let the responses in progress finish.
    fn run<H: Handler>(self, handler: Arc<H>, stop: watch::Receiver<bool>) -> JoinHandle<()> {
        tokio::spawn(accept_tcp(self, handler, stop))
    }

    /// The input stream: `decode` turns a request body into items.
    pub fn receive_with<T, D, F>(self, decode: D) -> ItemStream<T>
    where
        T: Send + 'static,
        D: Fn(Bytes) -> F + Send + Sync + 'static,
        F: Future<Output = Result<Vec<T>, String>> + Send + 'static,
    {
        let (queue, batches) = mpsc::channel(QUEUED_REQUESTS);
        let (stop, stopped) = watch::channel(false);
        let handler = Arc::new(Receiver {
            path: self.config.path.clone(),
            max_requests: self.config.max_requests,
            max_body_bytes: self.config.max_body_bytes,
            accepted: Mutex::new(0),
            in_flight: Semaphore::new(MAX_REQUESTS_IN_FLIGHT),
            queue: Mutex::new(Some(queue.clone())),
            stop,
            decode,
        });
        let server = self.run(handler.clone(), stopped);
        tokio::spawn(async move {
            let mut stop = handler.stop.subscribe();
            tokio::select! {
                // Dropping the stream stops the server.
                _ = queue.closed() => {}
                _ = stopping(&mut stop) => {}
            }
            handler.stop.send_replace(true);
            // The queue closes, ending the stream, once the responses are out.
            let _ = server.await;
            handler.queue.lock().expect("queue lock").take();
        });
        Box::pin(
            stream::unfold(batches, |mut batches| async {
                batches.recv().await.map(|batch| (batch, batches))
            })
            .flat_map(|batch: Vec<T>| stream::iter(batch.into_iter().map(Ok))),
        )
    }

    /// Serve `chunks` to the callers of the output, then stop.
    pub async fn serve_chunks<S>(self, content_type: &'static str, chunks: S)
    where
        S: Stream<Item = Vec<u8>>,
    {
        let callers = self.config.callers;
        let sender = Arc::new(Sender {
            path: self.config.path.clone(),
            content_type,
            waiting: Mutex::new(Some(Vec::new())),
            joined: Notify::new(),
        });
        let (stop, stopped) = watch::channel(false);
        let server = self.run(sender.clone(), stopped);

        let mut connected = loop {
            {
                let mut waiting = sender.waiting.lock().expect("callers lock");
                let list = waiting.as_mut().expect("not started");
                list.retain(|caller| !caller.is_closed());
                if list.len() >= callers {
                    break waiting.take().expect("not started");
                }
            }
            sender.joined.notified().await;
        };

        let mut chunks = std::pin::pin!(chunks);
        while let Some(chunk) = chunks.next().await {
            if chunk.is_empty() {
                continue;
            }
            connected = broadcast(connected, Chunk::Data(Bytes::from(chunk))).await;
            if connected.is_empty() {
                tracing::warn!("every HTTP caller left: discarding the rest of the stream");
                break;
            }
        }
        broadcast(connected, Chunk::End).await;
        stop.send_replace(true);
        let _ = server.await;
    }
}

/// Resolve once `stop` is set, or can no longer be.
async fn stopping(stop: &mut watch::Receiver<bool>) {
    let _ = stop.wait_for(|stop| *stop).await;
}

async fn accept_tcp<H: Handler>(server: Server, handler: Arc<H>, mut stop: watch::Receiver<bool>) {
    let slots = Arc::new(Semaphore::new(MAX_CONNECTIONS));
    let mut connections = JoinSet::new();
    let signal = stop.clone();
    loop {
        let accept = async {
            let slot = slots.clone().acquire_owned().await;
            (slot, server.listener.accept().await)
        };
        tokio::select! {
            _ = stopping(&mut stop) => break,
            (slot, accepted) = accept => match accepted {
                Ok((socket, _)) => {
                    let connection = connect(
                        socket,
                        server.tls.clone(),
                        server.config.version,
                        handler.clone(),
                        signal.clone(),
                    );
                    connections.spawn(async move {
                        connection.await;
                        drop(slot);
                    });
                }
                // Usually out of file descriptors: wait for some to be released.
                Err(error) => {
                    tracing::warn!("could not accept a connection: {error}");
                    tokio::time::sleep(Duration::from_millis(100)).await;
                }
            },
            Some(_) = connections.join_next() => {}
        }
    }
    drop(server.listener);
    // Dropping the set aborts whatever has not finished in time.
    let _ = timeout(DRAIN_TIMEOUT, async {
        while connections.join_next().await.is_some() {}
    })
    .await;
}

async fn connect<H: Handler>(
    socket: TcpStream,
    tls: Option<TlsAcceptor>,
    version: Version,
    handler: Arc<H>,
    stop: watch::Receiver<bool>,
) {
    match tls {
        None => serve_connection(socket, version, handler, stop).await,
        Some(tls) => {
            if let Ok(Ok(socket)) = timeout(HANDSHAKE_TIMEOUT, tls.accept(socket)).await {
                serve_connection(socket, version, handler, stop).await;
            }
        }
    }
}

async fn serve_connection<I, H>(
    socket: I,
    version: Version,
    handler: Arc<H>,
    mut stop: watch::Receiver<bool>,
) where
    I: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    H: Handler,
{
    let service = hyper::service::service_fn(move |request: hyper::Request<Incoming>| {
        let handler = handler.clone();
        async move {
            let (parts, body) = request.into_parts();
            let reply = handler
                .handle(Call {
                    method: parts.method,
                    path: parts.uri.path().to_string(),
                    content_length: parts
                        .headers
                        .get(hyper::header::CONTENT_LENGTH)
                        .and_then(|value| value.to_str().ok()?.parse().ok()),
                    body: Box::pin(http_body_util::BodyStream::new(body).filter_map(
                        |frame| async {
                            match frame {
                                Ok(frame) => frame.into_data().ok().map(Ok),
                                Err(error) => Some(Err(error.to_string())),
                            }
                        },
                    )),
                })
                .await;
            let mut response = hyper::Response::new(reply.body);
            *response.status_mut() = reply.status;
            response.headers_mut().insert(
                hyper::header::CONTENT_TYPE,
                hyper::header::HeaderValue::from_static(reply.content_type),
            );
            Ok::<_, Infallible>(response)
        }
    });
    let mut builder = auto::Builder::new(TokioExecutor::new());
    builder = match version {
        Version::Auto | Version::Http1 => builder.http1_only(),
    };
    builder.http1().timer(TokioTimer::new());
    let connection = builder.serve_connection(TokioIo::new(socket), service);
    let mut connection = std::pin::pin!(connection);
    tokio::select! {
        _ = connection.as_mut() => return,
        _ = stopping(&mut stop) => connection.as_mut().graceful_shutdown(),
    }
    let _ = connection.await;
}

/// The handler of an input.
struct Receiver<T, D> {
    path: String,
    max_requests: Option<u64>,
    max_body_bytes: usize,
    accepted: Mutex<u64>,
    in_flight: Semaphore,
    /// Taken once the server has stopped, which ends the stream.
    queue: Mutex<Option<mpsc::Sender<Vec<T>>>>,
    stop: watch::Sender<bool>,
    decode: D,
}

impl<T, D> Receiver<T, D> {
    fn full(&self) -> bool {
        self.max_requests
            .is_some_and(|max| *self.accepted.lock().expect("count lock") >= max)
    }

    /// Count one more accepted request, returning whether it is the last, or `None` if
    /// there is no room for it.
    fn accept(&self) -> Option<bool> {
        let mut accepted = self.accepted.lock().expect("count lock");
        let max = self.max_requests.unwrap_or(u64::MAX);
        (*accepted < max).then(|| {
            *accepted += 1;
            *accepted == max
        })
    }

    fn unavailable() -> Reply {
        Reply::text(
            StatusCode::SERVICE_UNAVAILABLE,
            "not accepting more requests",
        )
    }

    fn too_large(&self) -> Reply {
        Reply::text(
            StatusCode::PAYLOAD_TOO_LARGE,
            format!("the body is limited to {} bytes", self.max_body_bytes),
        )
    }

    async fn read_body(&self, mut body: RequestBody) -> Result<Bytes, Reply> {
        let read = async {
            let mut buffer = Vec::new();
            while let Some(chunk) = body.next().await {
                let chunk = chunk.map_err(|e| Reply::text(StatusCode::BAD_REQUEST, e))?;
                if chunk.len() > self.max_body_bytes - buffer.len() {
                    return Err(self.too_large());
                }
                buffer.extend_from_slice(&chunk);
            }
            Ok(Bytes::from(buffer))
        };
        timeout(BODY_TIMEOUT, read).await.unwrap_or_else(|_| {
            Err(Reply::text(
                StatusCode::REQUEST_TIMEOUT,
                "the body took too long",
            ))
        })
    }
}

impl<T, D, F> Handler for Receiver<T, D>
where
    T: Send + 'static,
    D: Fn(Bytes) -> F + Send + Sync + 'static,
    F: Future<Output = Result<Vec<T>, String>> + Send + 'static,
{
    async fn handle(self: Arc<Self>, request: Call) -> Reply {
        if request.path != self.path {
            return Reply::text(StatusCode::NOT_FOUND, "not found");
        }
        if request.method != Method::POST && request.method != Method::PUT {
            return Reply::text(StatusCode::METHOD_NOT_ALLOWED, "use POST or PUT");
        }
        if self.full() {
            return Self::unavailable();
        }
        if request
            .content_length
            .is_some_and(|length| length > self.max_body_bytes as u64)
        {
            return self.too_large();
        }
        let Ok(_permit) = self.in_flight.acquire().await else {
            return Self::unavailable();
        };
        let body = match self.read_body(request.body).await {
            Ok(body) => body,
            Err(reply) => return reply,
        };
        let items = match (self.decode)(body).await {
            Ok(items) => items,
            Err(message) => return Reply::text(StatusCode::BAD_REQUEST, message),
        };
        let Some(last) = self.accept() else {
            return Self::unavailable();
        };
        let queue = self.queue.lock().expect("queue lock").clone();
        let queued = match queue {
            Some(queue) => queue.send(items).await.is_ok(),
            None => false,
        };
        if last {
            self.stop.send_replace(true);
        }
        if queued {
            Reply::text(StatusCode::OK, "")
        } else {
            Self::unavailable()
        }
    }
}

enum Chunk {
    Data(Bytes),
    End,
}

/// The handler of an output.
struct Sender {
    path: String,
    content_type: &'static str,
    /// The callers waiting for the stream to start, which is over once this is taken.
    waiting: Mutex<Option<Vec<mpsc::Sender<Chunk>>>>,
    joined: Notify,
}

/// The response body of one caller. If the channel closes before [`Chunk::End`], the
/// output was abandoned, and the body fails so that it cannot pass for complete.
fn reply_body(chunks: mpsc::Receiver<Chunk>) -> ReplyBody {
    let body = stream::unfold(Some(chunks), |chunks| async {
        let mut chunks = chunks?;
        match chunks.recv().await {
            Some(Chunk::Data(data)) => Some((Ok(Frame::data(data)), Some(chunks))),
            Some(Chunk::End) => None,
            None => Some((Err(std::io::Error::other("the stream was abandoned")), None)),
        }
    });
    StreamBody::new(body.boxed()).boxed_unsync()
}

impl Handler for Sender {
    async fn handle(self: Arc<Self>, request: Call) -> Reply {
        if request.path != self.path {
            return Reply::text(StatusCode::NOT_FOUND, "not found");
        }
        if request.method != Method::GET {
            return Reply::text(StatusCode::METHOD_NOT_ALLOWED, "use GET");
        }
        let (sender, receiver) = mpsc::channel(QUEUED_CHUNKS);
        match self.waiting.lock().expect("callers lock").as_mut() {
            Some(waiting) => waiting.push(sender),
            None => return Reply::text(StatusCode::CONFLICT, "the stream has already started"),
        }
        self.joined.notify_one();
        Reply {
            status: StatusCode::OK,
            content_type: self.content_type,
            body: reply_body(receiver),
        }
    }
}

/// Send a chunk to every caller, returning the ones which took it.
async fn broadcast(callers: Vec<mpsc::Sender<Chunk>>, chunk: Chunk) -> Vec<mpsc::Sender<Chunk>> {
    let sends = callers.into_iter().map(|caller| {
        let chunk = match &chunk {
            Chunk::Data(data) => Chunk::Data(data.clone()),
            Chunk::End => Chunk::End,
        };
        async move {
            match timeout(STALL_TIMEOUT, caller.send(chunk)).await {
                Ok(Ok(())) => Some(caller),
                _ => None,
            }
        }
    });
    futures::future::join_all(sends)
        .await
        .into_iter()
        .flatten()
        .collect()
}

async fn bind_or_panic(config: Config) -> Server {
    match Server::bind(config).await {
        Ok(server) => server,
        Err(error) => panic!("marigold could not start an HTTP server: {error}"),
    }
}

/// Serve an input whose items are whole request bodies. Panics if it cannot bind.
pub async fn read_raw(config: Config) -> ItemStream<Vec<u8>> {
    bind_or_panic(config).await.receive_raw()
}

/// Serve an input whose items are the records of CSV request bodies, each with its own
/// header row. Panics if it cannot bind.
pub async fn read_csv<T>(config: Config) -> ItemStream<T>
where
    T: DeserializeOwned + Send + 'static,
{
    bind_or_panic(config).await.receive_csv()
}

/// Serve an input whose items are the elements of JSON array request bodies, or single
/// JSON values. Panics if it cannot bind.
pub async fn read_json<T>(config: Config) -> ItemStream<T>
where
    T: DeserializeOwned + Send + 'static,
{
    bind_or_panic(config).await.receive_json()
}

impl Server {
    /// Like [`read_raw`].
    pub fn receive_raw(self) -> ItemStream<Vec<u8>> {
        self.receive_with(|body| futures::future::ready(Ok(vec![body.to_vec()])))
    }

    /// Like [`read_csv`].
    pub fn receive_csv<T>(self) -> ItemStream<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        self.receive_with(|body| async move { codec::decode_csv(&body).await })
    }

    /// Like [`read_json`].
    pub fn receive_json<T>(self) -> ItemStream<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        self.receive_with(|body| futures::future::ready(codec::decode_json(&body)))
    }

    /// Like [`write_raw`].
    pub async fn serve_raw<S>(self, items: S)
    where
        S: Stream,
        S::Item: AsRef<[u8]>,
    {
        let chunks = codec::encode_raw(items.ready_chunks(ITEMS_PER_CHUNK));
        self.serve_chunks("application/octet-stream", chunks).await
    }

    /// Like [`write_csv`].
    pub async fn serve_csv<S>(self, items: S)
    where
        S: Stream,
        S::Item: Serialize,
    {
        let chunks = codec::encode_csv(items.ready_chunks(ITEMS_PER_CHUNK));
        self.serve_chunks("text/csv", chunks).await
    }

    /// Like [`write_json`].
    pub async fn serve_json<S>(self, items: S)
    where
        S: Stream,
        S::Item: Serialize,
    {
        let chunks = codec::encode_json(items.ready_chunks(ITEMS_PER_CHUNK));
        self.serve_chunks("application/json", chunks).await
    }
}

/// A stream with no items which runs `serve` when it is polled.
fn sink(serve: impl Future<Output = ()>) -> impl Stream<Item = ()> + Unpin {
    Box::pin(stream::once(serve).filter_map(|()| futures::future::ready(None)))
}

/// Serve the bytes of the items, unchanged and with nothing between them.
pub fn write_raw<S>(items: S, config: Config) -> impl Stream<Item = ()> + Unpin
where
    S: Stream,
    S::Item: AsRef<[u8]>,
{
    sink(async move { bind_or_panic(config).await.serve_raw(items).await })
}

/// Serve the items as CSV with a header row.
pub fn write_csv<S>(items: S, config: Config) -> impl Stream<Item = ()> + Unpin
where
    S: Stream,
    S::Item: Serialize,
{
    sink(async move { bind_or_panic(config).await.serve_csv(items).await })
}

/// Serve the items as one JSON array, even if there is only one item or none.
pub fn write_json<S>(items: S, config: Config) -> impl Stream<Item = ()> + Unpin
where
    S: Stream,
    S::Item: Serialize,
{
    sink(async move { bind_or_panic(config).await.serve_json(items).await })
}
