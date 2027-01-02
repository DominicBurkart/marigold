//! gRPC servers as Marigold sources.
//!
//! # Source: [`listen`]
//!
//! Serves one method. Every request message of every call to it becomes a [`Request`]
//! item, in the order this server reads them; messages of concurrent calls interleave.
//! [`InputOptions::reply`] says how calls are answered:
//!
//! * [`Reply::Acknowledge`] (the default): unary and client-streaming callers both work.
//!   When the caller has sent its last message and every message is queued for the
//!   pipeline, it receives one empty message (which decodes as `google.protobuf.Empty`, or
//!   as any message with every field at its default) and status `OK`.
//! * [`Reply::FromPipeline`]: unary only. The call waits until the pipeline answers it
//!   with the item's [`ReplyHandle`](super::ReplyHandle). A call that is never answered,
//!   for example because a stage dropped its item, fails with `DEADLINE_EXCEEDED`.
//!
//! * **End of the stream.** A server has no natural end, so without a limit the stream
//!   never finishes. [`InputOptions::max_calls`] ends it once that many calls have been
//!   accepted and have finished; [`InputOptions::idle_timeout`] ends it once no call has
//!   been in progress for that long. Then the server stops listening.
//! * **Limits.** A request message may be at most [`InputOptions::max_message_bytes`]
//!   (64 KiB); at most [`InputOptions::max_in_flight`] (1024) calls are in progress, and
//!   further ones fail with `RESOURCE_EXHAUSTED`; a call has
//!   [`InputOptions::deadline`] (30 s) to finish.
//! * **Backpressure.** Messages wait in a bounded queue. While it is full the server does
//!   not read from its callers, and HTTP/2 flow control makes them wait.
//! * **Bad messages.** A message that does not decode ends that call with
//!   `INVALID_ARGUMENT`. It does not become an item, so a caller cannot make a pipeline
//!   using `ok_or_panic` panic. Messages the call sent before it stay in the stream.
//! * Other methods are answered with `UNIMPLEMENTED`.
//!
//! An `Err` item means the server itself failed; the stream ends after it.
//!
//! The server speaks plaintext unless [`InputOptions::tls`] is given. It does not
//! authenticate callers, so choose the address to listen on accordingly.

use std::convert::Infallible;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::{Arc, Mutex, PoisonError};
use std::task::{Context, Poll};
use std::time::Duration;

use futures::future::BoxFuture;
use futures::stream::{Stream, StreamExt};
use serde::de::DeserializeOwned;
use tokio::sync::{mpsc, oneshot, watch};
use tokio::task::JoinHandle;
use tokio_rustls::TlsAcceptor;
use tonic::body::Body;
use tonic::codegen::{http, Bytes, Service};
use tonic::server::Grpc;
use tonic::transport::Server;
use tonic::{Code, Response, Status, Streaming};

use super::codec::RawCodec;
use super::incoming::incoming;
use super::request::Pending;
use super::{split_target, Error, ReplyHandle, Request};
use crate::protobuf::Message;

const DEFAULT_BUFFER: usize = 64;
const DRAIN_TIMEOUT: Duration = Duration::from_secs(5);
const STREAMS_PER_CONNECTION: u32 = 128;
const DEFAULT_MAX_MESSAGE_BYTES: usize = 64 * 1024;
const DEFAULT_MAX_IN_FLIGHT: usize = 1024;
const DEFAULT_DEADLINE: Duration = Duration::from_secs(30);

/// How the calls of an input are answered.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub enum Reply {
    /// The server answers with an empty message once the requests are queued.
    #[default]
    Acknowledge,
    /// The pipeline answers each unary call through its item.
    FromPipeline,
}

/// Options for [`listen`].
#[derive(Debug, Clone, Default)]
pub struct InputOptions {
    max_calls: Option<u64>,
    idle_timeout: Option<Duration>,
    buffer: Option<usize>,
    reply: Reply,
    max_message_bytes: Option<usize>,
    max_in_flight: Option<usize>,
    deadline: Option<Duration>,
    tls: Option<(PathBuf, PathBuf)>,
}

impl InputOptions {
    /// Accept this many calls, then end the stream once they have finished. Later calls are
    /// refused with `UNAVAILABLE`. Zero ends the stream without accepting any.
    pub fn max_calls(mut self, calls: u64) -> Self {
        self.max_calls = Some(calls);
        self
    }

    /// End the stream once no call has been in progress for this long, counted from the
    /// start if none has arrived.
    pub fn idle_timeout(mut self, timeout: Duration) -> Self {
        self.idle_timeout = Some(timeout);
        self
    }

    /// How many decoded messages may wait for the pipeline (default 64).
    pub fn buffer(mut self, messages: usize) -> Self {
        self.buffer = Some(messages);
        self
    }

    /// Who answers the calls (default [`Reply::Acknowledge`]).
    pub fn reply(mut self, reply: Reply) -> Self {
        self.reply = reply;
        self
    }

    /// The largest request message accepted (default 64 KiB).
    pub fn max_message_bytes(mut self, bytes: usize) -> Self {
        self.max_message_bytes = Some(bytes);
        self
    }

    /// How many calls may be in progress at once (default 1024).
    pub fn max_in_flight(mut self, calls: usize) -> Self {
        self.max_in_flight = Some(calls);
        self
    }

    /// How long a call may take, from its start to its answer (default 30 seconds).
    pub fn deadline(mut self, deadline: Duration) -> Self {
        self.deadline = Some(deadline);
        self
    }

    /// Serve TLS with this PEM certificate chain and private key.
    pub fn tls(mut self, certificate: impl Into<PathBuf>, key: impl Into<PathBuf>) -> Self {
        self.tls = Some((certificate.into(), key.into()));
        self
    }
}

/// The stream returned by [`listen`]. Dropping it stops the server.
pub struct Input<T> {
    items: Items<T>,
    local_addr: SocketAddr,
}

impl<T> Input<T> {
    /// The address listened on, which tells the port chosen for port 0.
    pub fn local_addr(&self) -> SocketAddr {
        self.local_addr
    }
}

/// The items of a gRPC source.
pub type Items<T> = Pin<Box<dyn Stream<Item = Result<Request<T>, Error>> + Send>>;

/// [`listen`] on first poll, as `std.net.grpc.serve` does: if the server cannot be started,
/// the stream's only item is the error.
pub fn source<T>(target: &'static str, options: InputOptions) -> Items<T>
where
    T: DeserializeOwned + Message + Send + 'static,
{
    Box::pin(
        futures::stream::once(async move {
            match listen::<T>(target, options).await {
                Ok(input) => input.items,
                Err(error) => Box::pin(futures::stream::iter([Err(error)])),
            }
        })
        .flatten(),
    )
}

impl<T> Stream for Input<T> {
    type Item = Result<Request<T>, Error>;

    fn poll_next(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        self.items.poll_next_unpin(cx)
    }
}

/// Listen on `target`, of the form `host:port/package.Service/Method`.
pub async fn listen<T>(target: &str, options: InputOptions) -> Result<Input<T>, Error>
where
    T: DeserializeOwned + Message + Send + 'static,
{
    let (address, path) = split_target(target)?;
    let (sender, receiver) = mpsc::channel(options.buffer.unwrap_or(DEFAULT_BUFFER).max(1));
    // The only long-lived sender: dropping it (`State::close`) lets the stream end once
    // the calls holding clones of it have finished.
    let state = Arc::new(State {
        admission: Mutex::new(Admission {
            sender: (options.max_calls != Some(0)).then_some(sender),
            accepted: 0,
            in_flight: 0,
        }),
        max_calls: options.max_calls,
        in_flight: watch::Sender::new(0),
    });
    let service = InputService {
        path: path.into(),
        state: state.clone(),
        limits: Limits {
            reply: options.reply,
            max_message_bytes: options
                .max_message_bytes
                .unwrap_or(DEFAULT_MAX_MESSAGE_BYTES),
            max_in_flight: options.max_in_flight.unwrap_or(DEFAULT_MAX_IN_FLIGHT),
            deadline: options.deadline.unwrap_or(DEFAULT_DEADLINE),
        },
    };
    let watched = state.clone();
    let idle_timeout = options.idle_timeout;
    let running = Running::start(&address, options.tls, service, move |server| async move {
        let watcher = async {
            match idle_timeout {
                Some(idle) => close_when_idle(&watched, idle).await,
                None => futures::future::pending().await,
            }
        };
        let mut server = std::pin::pin!(server);
        let result = tokio::select! {
            result = &mut server => result,
            () = watcher => server.await,
        };
        if let Err(error) = result {
            if let Some(sender) = watched.close() {
                // The receiver may be gone, in which case nobody wants to know.
                let _ = sender.send(Err(error)).await;
            }
        }
    })
    .await?;
    let local_addr = running.local_addr;

    let items = futures::stream::unfold(
        (receiver, Some(running)),
        |(mut receiver, mut running)| async move {
            match receiver.recv().await {
                Some(item) => Some((item, (receiver, running))),
                None => {
                    if let Some(running) = running.take() {
                        running.stop(DRAIN_TIMEOUT).await;
                    }
                    None
                }
            }
        },
    );
    Ok(Input {
        items: Box::pin(items),
        local_addr,
    })
}

/// A spawned tonic server. Dropping it shuts the server down gracefully.
struct Running {
    local_addr: SocketAddr,
    shutdown: oneshot::Sender<()>,
    task: JoinHandle<()>,
}

impl Running {
    /// Bind `address` and serve `service` on it. `supervise` is given the server future
    /// and runs in its own task.
    async fn start<S, F, Fut>(
        address: &str,
        tls: Option<(PathBuf, PathBuf)>,
        service: S,
        supervise: F,
    ) -> Result<Running, Error>
    where
        S: Service<http::Request<Body>, Response = http::Response<Body>, Error = Infallible>
            + Clone
            + Send
            + 'static,
        S::Future: Send + 'static,
        F: FnOnce(BoxFuture<'static, Result<(), Error>>) -> Fut,
        Fut: std::future::Future<Output = ()> + Send + 'static,
    {
        let builder = Server::builder().max_concurrent_streams(STREAMS_PER_CONNECTION);
        let tls = match tls {
            Some((certificate, key)) => {
                let config = crate::net::tls::server_config(&certificate, &key, &[b"h2"])
                    .map_err(Error::Tls)?;
                Some(TlsAcceptor::from(Arc::new(config)))
            }
            None => None,
        };
        let listener = tokio::net::TcpListener::bind(address)
            .await
            .map_err(|e| Error::Bind(format!("{address}: {e}")))?;
        let local_addr = listener
            .local_addr()
            .map_err(|e| Error::Bind(format!("{address}: {e}")))?;
        let incoming = incoming(listener, tls);
        let (shutdown, signal) = oneshot::channel::<()>();
        let server: BoxFuture<'static, Result<(), Error>> = Box::pin(async move {
            builder
                .serve_with_incoming_shutdown(service, incoming, async move {
                    // Completes on a message and when the sender is dropped.
                    let _ = signal.await;
                })
                .await
                .map_err(|e| Error::Serve(describe(&e)))
        });
        Ok(Running {
            local_addr,
            shutdown,
            task: tokio::spawn(supervise(server)),
        })
    }

    /// Stop listening and wait, at most `drain`, for the calls in progress to be answered.
    async fn stop(mut self, drain: Duration) {
        drop(self.shutdown);
        if tokio::time::timeout(drain, &mut self.task).await.is_err() {
            self.task.abort();
        }
    }
}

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

struct State<T> {
    admission: Mutex<Admission<T>>,
    max_calls: Option<u64>,
    /// How many calls are in progress, for the idle timer.
    in_flight: watch::Sender<usize>,
}

struct Admission<T> {
    /// `None` once no more calls are accepted.
    sender: Option<mpsc::Sender<Result<Request<T>, Error>>>,
    accepted: u64,
    in_flight: usize,
}

impl<T> State<T> {
    fn admission(&self) -> std::sync::MutexGuard<'_, Admission<T>> {
        self.admission
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
    }

    /// Accept a call, unless the server has stopped accepting them.
    fn admit(self: &Arc<Self>, max_in_flight: usize) -> Result<Call<T>, Status> {
        let mut admission = self.admission();
        let sender = admission
            .sender
            .clone()
            .ok_or_else(|| Status::unavailable("the server accepts no more calls"))?;
        if admission.in_flight >= max_in_flight {
            return Err(Status::resource_exhausted("too many calls in progress"));
        }
        admission.accepted += 1;
        admission.in_flight += 1;
        if self.max_calls.is_some_and(|max| admission.accepted >= max) {
            admission.sender = None;
        }
        self.in_flight.send_replace(admission.in_flight);
        drop(admission);
        Ok(Call {
            sender,
            state: self.clone(),
        })
    }

    /// Accept no more calls.
    fn close(&self) -> Option<mpsc::Sender<Result<Request<T>, Error>>> {
        self.admission().sender.take()
    }

    /// Accept no more calls if none is in progress.
    fn close_if_idle(&self) -> bool {
        let mut admission = self.admission();
        if admission.in_flight == 0 {
            admission.sender = None;
        }
        admission.in_flight == 0
    }
}

async fn close_when_idle<T>(state: &State<T>, idle: Duration) {
    let mut in_flight = state.in_flight.subscribe();
    loop {
        if *in_flight.borrow_and_update() == 0 {
            if tokio::time::timeout(idle, in_flight.changed())
                .await
                .is_err()
                && state.close_if_idle()
            {
                return;
            }
        } else if in_flight.changed().await.is_err() {
            return;
        }
    }
}

/// A call in progress.
struct Call<T> {
    sender: mpsc::Sender<Result<Request<T>, Error>>,
    state: Arc<State<T>>,
}

impl<T> Drop for Call<T> {
    fn drop(&mut self) {
        let mut admission = self.state.admission();
        admission.in_flight -= 1;
        self.state.in_flight.send_replace(admission.in_flight);
    }
}

#[derive(Clone, Copy)]
struct Limits {
    reply: Reply,
    max_message_bytes: usize,
    max_in_flight: usize,
    deadline: Duration,
}

struct InputService<T> {
    path: Arc<str>,
    state: Arc<State<T>>,
    limits: Limits,
}

impl<T> Clone for InputService<T> {
    fn clone(&self) -> Self {
        InputService {
            path: self.path.clone(),
            state: self.state.clone(),
            limits: self.limits,
        }
    }
}

impl<T> Service<http::Request<Body>> for InputService<T>
where
    T: DeserializeOwned + Message + Send + 'static,
{
    type Response = http::Response<Body>;
    type Error = Infallible;
    type Future = BoxFuture<'static, Result<Self::Response, Infallible>>;

    fn poll_ready(&mut self, _: &mut Context<'_>) -> Poll<Result<(), Infallible>> {
        Poll::Ready(Ok(()))
    }

    fn call(&mut self, request: http::Request<Body>) -> Self::Future {
        if request.uri().path() != &*self.path {
            return unimplemented();
        }
        let limits = self.limits;
        let handler = Receive {
            state: self.state.clone(),
            limits,
        };
        Box::pin(async move {
            Ok(Grpc::new(RawCodec)
                .max_decoding_message_size(limits.max_message_bytes)
                .client_streaming(handler, request)
                .await)
        })
    }
}

fn unimplemented() -> BoxFuture<'static, Result<http::Response<Body>, Infallible>> {
    Box::pin(futures::future::ready(Ok(Status::unimplemented(
        "no such method",
    )
    .into_http())))
}

/// Handles one call of the input method.
struct Receive<T> {
    state: Arc<State<T>>,
    limits: Limits,
}

impl<T> Service<tonic::Request<Streaming<Bytes>>> for Receive<T>
where
    T: DeserializeOwned + Message + Send + 'static,
{
    type Response = Response<Bytes>;
    type Error = Status;
    type Future = BoxFuture<'static, Result<Response<Bytes>, Status>>;

    fn poll_ready(&mut self, _: &mut Context<'_>) -> Poll<Result<(), Status>> {
        Poll::Ready(Ok(()))
    }

    fn call(&mut self, request: tonic::Request<Streaming<Bytes>>) -> Self::Future {
        let state = self.state.clone();
        let limits = self.limits;
        Box::pin(async move {
            let call = state.admit(limits.max_in_flight)?;
            let answered = async {
                let messages = request.into_inner();
                match limits.reply {
                    Reply::Acknowledge => acknowledge(&call, messages).await,
                    Reply::FromPipeline => answer(&call, messages).await,
                }
            };
            tokio::time::timeout(limits.deadline, answered)
                .await
                .unwrap_or_else(|_| {
                    Err(Status::deadline_exceeded(
                        "the call took too long to finish",
                    ))
                })
                .map(Response::new)
        })
    }
}

async fn next_message<T: DeserializeOwned + Message>(
    messages: &mut Streaming<Bytes>,
) -> Result<Option<T>, Status> {
    let bytes = messages.message().await.map_err(|status| {
        // tonic reports a message over the size limit as `OUT_OF_RANGE`.
        if status.code() == Code::OutOfRange {
            Status::resource_exhausted(status.message().to_string())
        } else {
            status
        }
    })?;
    bytes
        .map(|bytes| {
            crate::protobuf::from_slice(&bytes).map_err(|e| {
                Status::invalid_argument(format!("could not decode a request message: {e}"))
            })
        })
        .transpose()
}

impl<T> Call<T> {
    async fn queue(&self, message: T, reply: ReplyHandle) -> Result<(), Status> {
        self.sender
            .send(Ok(Request { message, reply }))
            .await
            .map_err(|_| Status::unavailable("the pipeline stopped reading"))
    }
}

async fn acknowledge<T: DeserializeOwned + Message>(
    call: &Call<T>,
    mut messages: Streaming<Bytes>,
) -> Result<Bytes, Status> {
    while let Some(message) = next_message(&mut messages).await? {
        call.queue(message, ReplyHandle::CLOSED).await?;
    }
    Ok(Bytes::new())
}

async fn answer<T: DeserializeOwned + Message>(
    call: &Call<T>,
    mut messages: Streaming<Bytes>,
) -> Result<Bytes, Status> {
    let not_unary = || Status::invalid_argument("this method takes exactly one message");
    let message = next_message(&mut messages).await?.ok_or_else(not_unary)?;
    if next_message::<T>(&mut messages).await?.is_some() {
        return Err(not_unary());
    }
    let mut pending = Pending::new();
    call.queue(message, pending.handle).await?;
    (&mut pending.answer)
        .await
        .map_err(|_| Status::aborted("the pipeline stopped before answering"))?
}
