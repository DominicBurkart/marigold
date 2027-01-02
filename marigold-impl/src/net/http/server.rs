//! Marigold as an HTTP server: `std.net.http.serve` and `std.net.http.publish`.
//!
//! # Requests
//!
//! One route, a method and a path, is served. There are two ways to consume its requests:
//!
//! * **Request and response** ([`exchange_raw`], [`exchange_json`]): every item is an
//!   [`Exchange`], which carries the body and the means to answer that caller.
//!   [`Exchange::map`] keeps the reply attached, and [`respond_raw`] or [`respond_json`]
//!   answers. An exchange which is dropped answers `500`.
//! * **Ingest** ([`ingest_raw`], [`ingest_csv`], [`ingest_json`]): the caller gets `200` as
//!   soon as its body is queued, and the items are plain values. A CSV body gives one item
//!   per record, a JSON body one per element of an array or else the single value.
//!
//! | status | when |
//! | --- | --- |
//! | 400 | the body does not decode; none of it enters the pipeline |
//! | 404 / 405 | another path / another method |
//! | 408 | the body does not arrive within the deadline |
//! | 413 | the body is larger than [`Config::max_body_bytes`] (64 KiB) |
//! | 500 | the pipeline dropped the request, or its reply could not be encoded |
//! | 503 | [`Config::max_requests`] has been reached |
//! | 504 | the pipeline did not answer within [`Config::timeout`] (30 s) |
//!
//! At most [`Config::max_in_flight`] (1024) requests and connections are handled at once,
//! and the queue to the pipeline is bounded. The stream ends after
//! [`Config::max_requests`] requests, and never ends without that limit.
//!
//! # Publishing
//!
//! [`publish_raw`], [`publish_csv`] and [`publish_json`] serve a stream as the response
//! body of a `GET` request. Items are not consumed until [`Config::callers`] callers (1 by
//! default) are connected, then each of them receives every item, as it is produced, at
//! the pace of the slowest. Later callers get `409`. The server stops once the stream has
//! been sent. A caller which disconnects, or reads nothing for 60 seconds, is dropped; if
//! none are left, the rest of the stream is discarded.
//!
//! # Failures
//!
//! Nothing here panics because of the network or a caller. [`Server::bind`] returns
//! configuration, certificate and bind errors. The functions which back the language, having
//! no way to return them, print them to standard error; an ingest stream then yields the
//! error as its only item, and the others end.
//!
//! These functions need a Tokio runtime.

use std::convert::Infallible;
use std::fmt;
use std::future::Future;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, Ordering};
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
use tokio::sync::{mpsc, oneshot, watch, Notify, Semaphore};
use tokio::task::{JoinHandle, JoinSet};
use tokio::time::{timeout, timeout_at, Instant};
use tokio_rustls::TlsAcceptor;

#[cfg(feature = "net-http3")]
mod quic;

use super::{codec, Error, ItemStream, Version};
use crate::net::tls;

const DEFAULT_MAX_BODY_BYTES: usize = 64 * 1024;
const DEFAULT_MAX_IN_FLIGHT: usize = 1024;
const DEFAULT_TIMEOUT: Duration = Duration::from_secs(30);
/// Decoded request bodies waiting for the pipeline.
const QUEUED_REQUESTS: usize = 64;
/// Chunks waiting to be sent to one caller.
const QUEUED_CHUNKS: usize = 16;
const ITEMS_PER_CHUNK: usize = 128;
const HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(10);
const STALL_TIMEOUT: Duration = Duration::from_secs(60);
#[cfg(feature = "net-http2")]
const KEEP_ALIVE_INTERVAL: Duration = Duration::from_secs(30);

/// Where and how to serve.
#[derive(Debug, Clone)]
pub struct Config {
    address: String,
    method: String,
    path: String,
    version: Version,
    tls: Option<(PathBuf, PathBuf)>,
    max_requests: Option<u64>,
    max_body_bytes: usize,
    max_in_flight: usize,
    timeout: Duration,
    callers: usize,
}

impl Config {
    /// Serve `POST /` on `address`, which is a `host:port` to bind. `:port` binds every
    /// IPv4 interface.
    pub fn new(address: impl Into<String>) -> Self {
        let mut address = address.into();
        if address.starts_with(':') {
            address.insert_str(0, "0.0.0.0");
        }
        Self {
            address,
            method: "POST".to_string(),
            path: "/".to_string(),
            version: Version::Auto,
            tls: None,
            max_requests: None,
            max_body_bytes: DEFAULT_MAX_BODY_BYTES,
            max_in_flight: DEFAULT_MAX_IN_FLIGHT,
            timeout: DEFAULT_TIMEOUT,
            callers: 1,
        }
    }

    /// The method and path of the requests to consume. Publishing ignores the method.
    pub fn route(mut self, method: impl Into<String>, path: impl Into<String>) -> Self {
        self.method = method.into();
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

    /// End the stream after this many requests.
    pub fn max_requests(mut self, requests: u64) -> Self {
        self.max_requests = Some(requests);
        self
    }

    /// The largest request body accepted.
    pub fn max_body_bytes(mut self, bytes: usize) -> Self {
        self.max_body_bytes = bytes;
        self
    }

    /// How many requests, and how many connections, are handled at once.
    pub fn max_in_flight(mut self, requests: usize) -> Self {
        self.max_in_flight = requests;
        self
    }

    /// The deadline for one request, from its arrival to its response.
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = timeout;
        self
    }

    /// How many callers publishing waits for before it starts.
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
    fn new(status: StatusCode, content_type: &'static str, body: Bytes) -> Self {
        Reply {
            status,
            content_type,
            body: Full::new(body)
                .map_err(|never: Infallible| match never {})
                .boxed_unsync(),
        }
    }

    fn text(status: StatusCode, message: impl Into<String>) -> Self {
        Reply::new(
            status,
            "text/plain; charset=utf-8",
            Bytes::from(message.into()),
        )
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
    listener: Listener,
}

enum Listener {
    Tcp(TcpListener, Option<TlsAcceptor>),
    #[cfg(feature = "net-http3")]
    Quic(quinn::Endpoint),
}

impl Server {
    /// Load the certificate and bind the address.
    pub async fn bind(config: Config) -> Result<Self, Error> {
        if !config.path.starts_with('/') {
            return Err(Error::Config("the path must start with '/'".to_string()));
        }
        if Method::from_bytes(config.method.as_bytes()).is_err() {
            return Err(Error::Config(format!("invalid method '{}'", config.method)));
        }
        if config.callers == 0
            || config.max_requests == Some(0)
            || config.max_body_bytes == 0
            || config.max_in_flight == 0
            || config.max_in_flight > Semaphore::MAX_PERMITS
            || config.timeout.is_zero()
        {
            return Err(Error::Config("a limit is out of range".to_string()));
        }
        #[cfg(feature = "net-http3")]
        if config.version == Version::Http3 {
            let Some((certificate, key)) = &config.tls else {
                return Err(Error::Config(
                    "HTTP/3 needs a certificate and a key".to_string(),
                ));
            };
            let listener = Listener::Quic(quic::bind(&config.address, certificate, key).await?);
            return Ok(Server { config, listener });
        }
        let tls = match &config.tls {
            Some((certificate, key)) => {
                let alpn: &[&[u8]] = match config.version {
                    #[cfg(feature = "net-http2")]
                    Version::Auto => &[b"h2", b"http/1.1"],
                    #[cfg(not(feature = "net-http2"))]
                    Version::Auto => &[b"http/1.1"],
                    Version::Http1 => &[b"http/1.1"],
                    #[cfg(feature = "net-http2")]
                    Version::Http2 => &[b"h2"],
                    // Served over QUIC, above.
                    #[cfg(feature = "net-http3")]
                    Version::Http3 => &[],
                };
                let tls = tls::server_config(certificate, key, alpn)
                    .map_err(|e| Error::Config(e.to_string()))?;
                Some(TlsAcceptor::from(Arc::new(tls)))
            }
            None => None,
        };
        let listener = TcpListener::bind(&config.address)
            .await
            .map_err(|e| Error::Transport(format!("could not bind {}: {e}", config.address)))?;
        Ok(Server {
            config,
            listener: Listener::Tcp(listener, tls),
        })
    }

    /// The bound address, which tells the port chosen for port 0.
    pub fn local_addr(&self) -> Result<SocketAddr, Error> {
        match &self.listener {
            Listener::Tcp(listener, _) => listener.local_addr(),
            #[cfg(feature = "net-http3")]
            Listener::Quic(endpoint) => endpoint.local_addr(),
        }
        .map_err(|e| Error::Transport(e.to_string()))
    }

    /// Accept connections until `stop` is set, then let the responses in progress finish.
    fn run<H: Handler>(self, handler: Arc<H>, stop: watch::Receiver<bool>) -> JoinHandle<()> {
        let Server { config, listener } = self;
        match listener {
            Listener::Tcp(listener, tls) => {
                tokio::spawn(accept_tcp(config, listener, tls, handler, stop))
            }
            #[cfg(feature = "net-http3")]
            Listener::Quic(endpoint) => tokio::spawn(quic::accept(
                endpoint,
                handler,
                stop,
                config.max_in_flight,
                config.timeout + HANDSHAKE_TIMEOUT,
            )),
        }
    }

    /// Queue what `decode` makes of each accepted request body. A `decode` failure is the
    /// message of a `400` response.
    fn receive<Q, D, F>(self, decode: D) -> ItemStream<Q>
    where
        Q: Send + 'static,
        D: Fn(Bytes) -> F + Send + Sync + 'static,
        F: Future<Output = Result<(Q, Answer), String>> + Send + 'static,
    {
        let config = &self.config;
        let (queue, items) = mpsc::channel(QUEUED_REQUESTS.min(config.max_in_flight));
        let (stop, stopped) = watch::channel(false);
        let handler = Arc::new(Receiver {
            method: config.method.clone(),
            path: config.path.clone(),
            max_requests: config.max_requests,
            max_body_bytes: config.max_body_bytes,
            timeout: config.timeout,
            accepted: Mutex::new(0),
            in_flight: Semaphore::new(config.max_in_flight),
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
        Box::pin(stream::unfold(items, |mut items| async {
            items.recv().await.map(|item| (Ok(item), items))
        }))
    }

    /// Queue the items of each request, answering `200`.
    fn ingest<T, D, F>(self, decode: D) -> ItemStream<T>
    where
        T: Send + 'static,
        D: Fn(Bytes) -> F + Send + Sync + 'static,
        F: Future<Output = Result<Vec<T>, String>> + Send + 'static,
    {
        let batches = self.receive(move |body| {
            let items = decode(body);
            async move { items.await.map(|items| (items, Answer::Queued)) }
        });
        Box::pin(batches.flat_map(|batch: Result<Vec<T>, Error>| {
            stream::iter(match batch {
                Ok(items) => items.into_iter().map(Ok).collect(),
                Err(error) => vec![Err(error)],
            })
        }))
    }

    /// Queue each request with its reply handle.
    fn exchange<B, D>(self, decode: D) -> Pin<Box<dyn Stream<Item = Exchange<B>> + Send>>
    where
        B: Send + 'static,
        D: Fn(Bytes) -> Result<B, String> + Send + Sync + 'static,
    {
        let exchanges = self.receive(move |body| {
            let exchange = decode(body).map(|body| {
                let (reply, answer) = oneshot::channel();
                (Exchange { body, reply }, Answer::Later(answer))
            });
            futures::future::ready(exchange)
        });
        Box::pin(exchanges.filter_map(|item| futures::future::ready(item.ok())))
    }

    /// Serve `chunks` to the callers, then stop. A failed chunk abandons the responses.
    async fn publish_chunks<S>(self, content_type: &'static str, chunks: S) -> Result<(), Error>
    where
        S: Stream<Item = Result<Vec<u8>, String>>,
    {
        let callers = self.config.callers;
        let sender = Arc::new(Publisher {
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

        let mut result = Ok(());
        let mut chunks = std::pin::pin!(chunks);
        while let Some(chunk) = chunks.next().await {
            let chunk = match chunk {
                Ok(chunk) => chunk,
                Err(message) => {
                    result = Err(Error::Encode(message));
                    break;
                }
            };
            if chunk.is_empty() {
                continue;
            }
            connected = broadcast(connected, Chunk::Data(Bytes::from(chunk))).await;
            if connected.is_empty() {
                result = Err(Error::Transport(
                    "every caller left: the rest of the stream was discarded".to_string(),
                ));
                break;
            }
        }
        if result.is_ok() {
            broadcast(connected, Chunk::End).await;
        } else {
            drop(connected);
        }
        stop.send_replace(true);
        let _ = server.await;
        result
    }
}

/// Resolve once `stop` is set, or can no longer be.
async fn stopping(stop: &mut watch::Receiver<bool>) {
    let _ = stop.wait_for(|stop| *stop).await;
}

async fn accept_tcp<H: Handler>(
    config: Config,
    listener: TcpListener,
    tls: Option<TlsAcceptor>,
    handler: Arc<H>,
    mut stop: watch::Receiver<bool>,
) {
    let slots = Arc::new(Semaphore::new(config.max_in_flight));
    let mut connections = JoinSet::new();
    let signal = stop.clone();
    loop {
        let accept = async {
            let slot = slots.clone().acquire_owned().await;
            (slot, listener.accept().await)
        };
        tokio::select! {
            _ = stopping(&mut stop) => break,
            (slot, accepted) = accept => match accepted {
                Ok((socket, _)) => {
                    let connection = connect(
                        socket,
                        tls.clone(),
                        config.version,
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
    drop(listener);
    // Dropping the set aborts whatever has not finished in time.
    let _ = timeout(config.timeout + HANDSHAKE_TIMEOUT, async {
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
    let requested = Arc::new(AtomicBool::new(false));
    let seen = requested.clone();
    let service = hyper::service::service_fn(move |request: hyper::Request<Incoming>| {
        seen.store(true, Ordering::Relaxed);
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
        // With HTTP/2, the first bytes of the connection tell which version it speaks.
        #[cfg(feature = "net-http2")]
        Version::Auto => builder,
        #[cfg(not(feature = "net-http2"))]
        Version::Auto => builder.http1_only(),
        Version::Http1 => builder.http1_only(),
        #[cfg(feature = "net-http2")]
        Version::Http2 => builder.http2_only(),
        // Never over TCP.
        #[cfg(feature = "net-http3")]
        Version::Http3 => return,
    };
    builder.http1().timer(TokioTimer::new());
    #[cfg(feature = "net-http2")]
    builder
        .http2()
        .timer(TokioTimer::new())
        // Drop a peer which has gone without closing its connection.
        .keep_alive_interval(Some(KEEP_ALIVE_INTERVAL));
    let connection = builder.serve_connection(TokioIo::new(socket), service);
    let mut connection = std::pin::pin!(connection);
    let first_request = tokio::time::sleep(HANDSHAKE_TIMEOUT);
    let mut first_request = std::pin::pin!(first_request);
    loop {
        tokio::select! {
            _ = connection.as_mut() => return,
            _ = stopping(&mut stop) => break,
            // A peer which asks for nothing must not hold a connection slot.
            _ = first_request.as_mut(), if !first_request.is_elapsed() => {
                if !requested.load(Ordering::Relaxed) {
                    return;
                }
            }
        }
    }
    connection.as_mut().graceful_shutdown();
    let _ = connection.await;
}

/// When the response to a queued request is known.
enum Answer {
    Queued,
    Later(oneshot::Receiver<Response>),
}

/// The response chosen by the pipeline.
struct Response {
    status: StatusCode,
    content_type: &'static str,
    body: Vec<u8>,
}

/// A request awaiting its response: the decoded body, and the way back to the caller.
pub struct Exchange<B> {
    body: B,
    reply: oneshot::Sender<Response>,
}

impl<B: fmt::Debug> fmt::Debug for Exchange<B> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Exchange")
            .field("body", &self.body)
            .finish_non_exhaustive()
    }
}

impl<B> Exchange<B> {
    /// Transform the body, keeping the reply handle.
    pub fn map<C>(self, transform: impl FnOnce(B) -> C) -> Exchange<C> {
        Exchange {
            body: transform(self.body),
            reply: self.reply,
        }
    }

    fn answer(
        self,
        status: StatusCode,
        content_type: &'static str,
        encode: impl FnOnce(&B, &mut Vec<u8>) -> Result<(), String>,
    ) {
        let mut body = Vec::new();
        let response = match encode(&self.body, &mut body) {
            Ok(()) => Response {
                status,
                content_type,
                body,
            },
            Err(message) => {
                report(&Error::Encode(message));
                Response {
                    status: StatusCode::INTERNAL_SERVER_ERROR,
                    content_type: "text/plain; charset=utf-8",
                    body: b"the reply could not be encoded".to_vec(),
                }
            }
        };
        // The caller may be gone, or its deadline past.
        let _ = self.reply.send(response);
    }
}

/// The handler of a route.
struct Receiver<Q, D> {
    method: String,
    path: String,
    max_requests: Option<u64>,
    max_body_bytes: usize,
    timeout: Duration,
    accepted: Mutex<u64>,
    in_flight: Semaphore,
    /// Taken once the server has stopped, which ends the stream.
    queue: Mutex<Option<mpsc::Sender<Q>>>,
    stop: watch::Sender<bool>,
    decode: D,
}

fn unavailable() -> Reply {
    Reply::text(
        StatusCode::SERVICE_UNAVAILABLE,
        "not accepting more requests",
    )
}

fn deadline_passed() -> Reply {
    Reply::text(StatusCode::GATEWAY_TIMEOUT, "the deadline has passed")
}

impl<Q, D> Receiver<Q, D> {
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

    fn too_large(&self) -> Reply {
        Reply::text(
            StatusCode::PAYLOAD_TOO_LARGE,
            format!("the body is limited to {} bytes", self.max_body_bytes),
        )
    }

    async fn read_body(&self, mut body: RequestBody) -> Result<Bytes, Reply> {
        let mut buffer = Vec::new();
        while let Some(chunk) = body.next().await {
            let chunk = chunk.map_err(|e| Reply::text(StatusCode::BAD_REQUEST, e))?;
            if chunk.len() > self.max_body_bytes - buffer.len() {
                return Err(self.too_large());
            }
            buffer.extend_from_slice(&chunk);
        }
        Ok(Bytes::from(buffer))
    }
}

impl<Q, D, F> Handler for Receiver<Q, D>
where
    Q: Send + 'static,
    D: Fn(Bytes) -> F + Send + Sync + 'static,
    F: Future<Output = Result<(Q, Answer), String>> + Send + 'static,
{
    async fn handle(self: Arc<Self>, request: Call) -> Reply {
        if request.path != self.path {
            return Reply::text(StatusCode::NOT_FOUND, "not found");
        }
        if request.method.as_str() != self.method {
            return Reply::text(
                StatusCode::METHOD_NOT_ALLOWED,
                format!("use {}", self.method),
            );
        }
        if self.full() {
            return unavailable();
        }
        if request
            .content_length
            .is_some_and(|length| length > self.max_body_bytes as u64)
        {
            return self.too_large();
        }
        let deadline = Instant::now() + self.timeout;
        let Ok(Ok(_permit)) = timeout_at(deadline, self.in_flight.acquire()).await else {
            return unavailable();
        };
        let body = match timeout_at(deadline, self.read_body(request.body)).await {
            Ok(Ok(body)) => body,
            Ok(Err(reply)) => return reply,
            Err(_) => return Reply::text(StatusCode::REQUEST_TIMEOUT, "the body took too long"),
        };
        let (item, answer) = match (self.decode)(body).await {
            Ok(decoded) => decoded,
            Err(message) => return Reply::text(StatusCode::BAD_REQUEST, message),
        };
        let queue = self.queue.lock().expect("queue lock").clone();
        let Some(queue) = queue else {
            return unavailable();
        };
        // Wait for room before counting the request, so that a request which is counted is
        // also queued.
        let Ok(Ok(slot)) = timeout_at(deadline, queue.reserve()).await else {
            return deadline_passed();
        };
        let Some(last) = self.accept() else {
            return unavailable();
        };
        slot.send(item);
        if last {
            self.stop.send_replace(true);
        }
        match answer {
            Answer::Queued => Reply::text(StatusCode::OK, ""),
            Answer::Later(response) => match timeout_at(deadline, response).await {
                Ok(Ok(response)) => Reply::new(
                    response.status,
                    response.content_type,
                    Bytes::from(response.body),
                ),
                Ok(Err(_)) => Reply::text(
                    StatusCode::INTERNAL_SERVER_ERROR,
                    "the request was not answered",
                ),
                Err(_) => deadline_passed(),
            },
        }
    }
}

enum Chunk {
    Data(Bytes),
    End,
}

/// The handler of a published stream.
struct Publisher {
    path: String,
    content_type: &'static str,
    /// The callers waiting for the stream to start, which is over once this is taken.
    waiting: Mutex<Option<Vec<mpsc::Sender<Chunk>>>>,
    joined: Notify,
}

/// The response body of one caller. If the channel closes before [`Chunk::End`], the
/// stream was abandoned, and the body fails so that it cannot pass for complete.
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

impl Handler for Publisher {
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

/// For the functions which have nobody to return an error to.
fn report(error: &Error) {
    tracing::error!("{error}");
    eprintln!("marigold: {error}");
}

async fn bind_and_report(config: Config) -> Result<Server, Error> {
    Server::bind(config).await.inspect_err(report)
}

fn failed<T: Send + 'static>(error: Error) -> ItemStream<T> {
    Box::pin(stream::iter([Err(error)]))
}

/// Consume request bodies as items.
pub async fn ingest_raw(config: Config) -> ItemStream<Vec<u8>> {
    match bind_and_report(config).await {
        Ok(server) => server.ingest_raw(),
        Err(error) => failed(error),
    }
}

/// Consume the records of CSV request bodies, each with its own header row.
pub async fn ingest_csv<T>(config: Config) -> ItemStream<T>
where
    T: DeserializeOwned + Send + 'static,
{
    match bind_and_report(config).await {
        Ok(server) => server.ingest_csv(),
        Err(error) => failed(error),
    }
}

/// Consume the elements of JSON array request bodies, or single JSON values.
pub async fn ingest_json<T>(config: Config) -> ItemStream<T>
where
    T: DeserializeOwned + Send + 'static,
{
    match bind_and_report(config).await {
        Ok(server) => server.ingest_json(),
        Err(error) => failed(error),
    }
}

/// A stream of requests to answer.
pub type Exchanges<B> = Pin<Box<dyn Stream<Item = Exchange<B>> + Send>>;

/// Requests with their bodies as bytes. Empty if the server cannot start.
pub async fn exchange_raw(config: Config) -> Exchanges<Vec<u8>> {
    match bind_and_report(config).await {
        Ok(server) => server.exchange_raw(),
        Err(_) => Box::pin(stream::empty()),
    }
}

/// Requests with their bodies as one JSON value. Empty if the server cannot start.
pub async fn exchange_json<T>(config: Config) -> Exchanges<T>
where
    T: DeserializeOwned + Send + 'static,
{
    match bind_and_report(config).await {
        Ok(server) => server.exchange_json(),
        Err(_) => Box::pin(stream::empty()),
    }
}

impl Server {
    /// Like [`ingest_raw`].
    pub fn ingest_raw(self) -> ItemStream<Vec<u8>> {
        self.ingest(|body| futures::future::ready(Ok(vec![body.to_vec()])))
    }

    /// Like [`ingest_csv`].
    pub fn ingest_csv<T>(self) -> ItemStream<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        self.ingest(|body| async move { codec::decode_csv(&body).await })
    }

    /// Like [`ingest_json`].
    pub fn ingest_json<T>(self) -> ItemStream<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        let limit = self.config.max_body_bytes;
        self.ingest(move |body| async move { codec::decode_json_records(&body, limit).await })
    }

    /// Like [`exchange_raw`].
    pub fn exchange_raw(self) -> Exchanges<Vec<u8>> {
        self.exchange(|body| Ok(body.to_vec()))
    }

    /// Like [`exchange_json`].
    pub fn exchange_json<T>(self) -> Exchanges<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        self.exchange(|body| codec::decode_json(&body))
    }

    /// Like [`publish_raw`].
    pub async fn publish_raw<S>(self, items: S) -> Result<(), Error>
    where
        S: Stream,
        S::Item: AsRef<[u8]>,
    {
        let chunks = codec::encode_raw(items.ready_chunks(ITEMS_PER_CHUNK));
        self.publish_chunks("application/octet-stream", chunks)
            .await
    }

    /// Like [`publish_csv`].
    pub async fn publish_csv<S>(self, items: S) -> Result<(), Error>
    where
        S: Stream,
        S::Item: Serialize,
    {
        let chunks = codec::encode_csv(items.ready_chunks(ITEMS_PER_CHUNK));
        self.publish_chunks("text/csv", chunks).await
    }

    /// Like [`publish_json`].
    pub async fn publish_json<S>(self, items: S) -> Result<(), Error>
    where
        S: Stream,
        S::Item: Serialize,
    {
        let chunks = codec::encode_json(items.ready_chunks(ITEMS_PER_CHUNK));
        self.publish_chunks("application/json", chunks).await
    }
}

/// A stream with no items which runs `work` when it is polled.
fn sink(work: impl Future<Output = ()>) -> impl Stream<Item = ()> + Unpin {
    Box::pin(stream::once(work).filter_map(|()| futures::future::ready(None)))
}

/// Answer every exchange with the bytes of its body, unchanged.
pub fn respond_raw<S, B>(exchanges: S, status: u16) -> impl Stream<Item = ()> + Unpin
where
    S: Stream<Item = Exchange<B>>,
    B: AsRef<[u8]>,
{
    respond(
        exchanges,
        status,
        "application/octet-stream",
        |body: &B, out| {
            out.extend_from_slice(body.as_ref());
            Ok(())
        },
    )
}

/// Answer every exchange with its body as JSON.
pub fn respond_json<S, B>(exchanges: S, status: u16) -> impl Stream<Item = ()> + Unpin
where
    S: Stream<Item = Exchange<B>>,
    B: Serialize,
{
    respond(exchanges, status, "application/json", |body: &B, out| {
        codec::encode_value(body, out)
    })
}

fn respond<S, B>(
    exchanges: S,
    status: u16,
    content_type: &'static str,
    encode: impl Fn(&B, &mut Vec<u8>) -> Result<(), String>,
) -> impl Stream<Item = ()> + Unpin
where
    S: Stream<Item = Exchange<B>>,
{
    let status = StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR);
    sink(async move {
        let mut exchanges = std::pin::pin!(exchanges);
        while let Some(exchange) = exchanges.next().await {
            exchange.answer(status, content_type, &encode);
        }
    })
}

async fn publish<F>(config: Config, publish: impl FnOnce(Server) -> F)
where
    F: Future<Output = Result<(), Error>>,
{
    if let Ok(server) = bind_and_report(config).await {
        if let Err(error) = publish(server).await {
            report(&error);
        }
    }
}

/// Serve the bytes of the items, unchanged and with nothing between them.
pub fn publish_raw<S>(items: S, config: Config) -> impl Stream<Item = ()> + Unpin
where
    S: Stream,
    S::Item: AsRef<[u8]>,
{
    sink(publish(config, |server| server.publish_raw(items)))
}

/// Serve the items as CSV with a header row.
pub fn publish_csv<S>(items: S, config: Config) -> impl Stream<Item = ()> + Unpin
where
    S: Stream,
    S::Item: Serialize,
{
    sink(publish(config, |server| server.publish_csv(items)))
}

/// Serve the items as one JSON array, even if there is only one item or none.
pub fn publish_json<S>(items: S, config: Config) -> impl Stream<Item = ()> + Unpin
where
    S: Stream,
    S::Item: Serialize,
{
    sink(publish(config, |server| server.publish_json(items)))
}
