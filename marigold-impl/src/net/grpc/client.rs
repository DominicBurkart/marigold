//! gRPC calls as Marigold sources and sinks.
//!
//! A target is `http://host:port/package.Service/Method`, or `https://` for TLS. A server's
//! certificate is always verified, against the platform's certificates and any given with
//! [`ClientOptions::ca_certificate`].
//!
//! # Source: [`call`]
//!
//! Calls a unary or server-streaming method with one request message and yields each reply
//! as an item. A call that fails, including one that cannot connect, yields an `Err` item
//! and ends the stream. A reply that does not decode is an `Err` item, and the replies
//! after it still follow. Replies are read as the pipeline takes them.
//!
//! # Sink: [`send`]
//!
//! Sends the pipeline's items as the request messages of one client-streaming call, and
//! ignores the reply. The connection is made before the first item is taken. The server
//! sees the request stream end only if every item was sent; otherwise the call is
//! cancelled.
//!
//! # Limits
//!
//! Each message may be at most [`ClientOptions::max_message_bytes`] (64 KiB), and a call,
//! from connecting to its last message, must finish within [`ClientOptions::deadline`]
//! (30 s). Calls are not retried.

use std::path::PathBuf;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::task::{Context, Poll};
use std::time::Duration;

use futures::future::BoxFuture;
use futures::stream::{Stream, StreamExt};
use hyper_util::rt::TokioIo;
use serde::de::DeserializeOwned;
use serde::Serialize;
use tokio::io::{AsyncRead, AsyncWrite};
use tokio::sync::mpsc;
use tokio::time::Instant;
use tokio_rustls::TlsConnector;
use tonic::client::Grpc;
use tonic::codegen::http::uri::PathAndQuery;
use tonic::codegen::http::Uri;
use tonic::codegen::{Bytes, Service};
use tonic::transport::{Channel, Endpoint};
use tonic::{Status, Streaming};

use super::codec::{AbortableCodec, RawCodec};
use super::{describe, Error};
use crate::net::tls::pki_types::ServerName;
use crate::protobuf::{Field, Message};

const DEFAULT_MAX_MESSAGE_BYTES: usize = 64 * 1024;
const DEFAULT_DEADLINE: Duration = Duration::from_secs(30);
const DEFAULT_BUFFER: usize = 64;

/// The request of a `std.net.grpc.call` that names none: a message without fields.
pub struct Empty {}

impl Message for Empty {
    const FIELDS: &'static [Field] = &[];
}

impl Serialize for Empty {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serde::ser::SerializeStruct::end(serializer.serialize_struct("Empty", 0)?)
    }
}

/// Options for [`call`] and [`send`].
#[derive(Debug, Clone, Default)]
pub struct ClientOptions {
    ca_certificate: Option<PathBuf>,
    max_message_bytes: Option<usize>,
    deadline: Option<Duration>,
    buffer: Option<usize>,
}

impl ClientOptions {
    /// Also trust the certificates in this PEM file.
    pub fn ca_certificate(mut self, path: impl Into<PathBuf>) -> Self {
        self.ca_certificate = Some(path.into());
        self
    }

    /// The largest message sent or received (default 64 KiB).
    pub fn max_message_bytes(mut self, bytes: usize) -> Self {
        self.max_message_bytes = Some(bytes);
        self
    }

    /// How long a call may take in all (default 30 seconds).
    pub fn deadline(mut self, deadline: Duration) -> Self {
        self.deadline = Some(deadline);
        self
    }

    /// How many items [`send`] may encode ahead of the network (default 64).
    pub fn buffer(mut self, messages: usize) -> Self {
        self.buffer = Some(messages);
        self
    }

    fn message_limit(&self) -> usize {
        self.max_message_bytes.unwrap_or(DEFAULT_MAX_MESSAGE_BYTES)
    }

    fn time_limit(&self) -> Duration {
        self.deadline.unwrap_or(DEFAULT_DEADLINE)
    }
}

struct Target {
    tls: bool,
    authority: String,
    host: String,
    path: PathAndQuery,
}

fn parse(target: &str) -> Result<Target, Error> {
    let invalid = || {
        Error::Address(format!(
            "`{target}` is not of the form `http://host:port/package.Service/Method` \
             (or `https://`)"
        ))
    };
    let uri: Uri = target.parse().map_err(|_| invalid())?;
    let tls = match uri.scheme_str() {
        Some("http") => false,
        Some("https") => true,
        _ => return Err(invalid()),
    };
    let authority = uri.authority().ok_or_else(invalid)?;
    let host = authority
        .host()
        .trim_start_matches('[')
        .trim_end_matches(']');
    let mut segments = uri.path().split('/').skip(1);
    let valid_path = matches!(
        (segments.next(), segments.next(), segments.next()),
        (Some(service), Some(method), None) if !service.is_empty() && !method.is_empty()
    );
    if host.is_empty() || authority.port_u16().is_none() || !valid_path || uri.query().is_some() {
        return Err(invalid());
    }
    Ok(Target {
        tls,
        authority: authority.to_string(),
        host: host.to_string(),
        path: uri.path().parse().map_err(|_| invalid())?,
    })
}

trait Duplex: AsyncRead + AsyncWrite + Send + Unpin {}
impl<T: AsyncRead + AsyncWrite + Send + Unpin> Duplex for T {}

/// Opens the connection of a channel, with TLS from [`crate::net::tls`].
struct Connector {
    address: String,
    tls: Option<(TlsConnector, ServerName<'static>)>,
}

impl Service<Uri> for Connector {
    type Response = TokioIo<Box<dyn Duplex>>;
    type Error = std::io::Error;
    type Future = BoxFuture<'static, Result<Self::Response, Self::Error>>;

    fn poll_ready(&mut self, _: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
        Poll::Ready(Ok(()))
    }

    fn call(&mut self, _: Uri) -> Self::Future {
        let address = self.address.clone();
        let tls = self.tls.clone();
        Box::pin(async move {
            let socket = tokio::net::TcpStream::connect(address).await?;
            socket.set_nodelay(true)?;
            let connection: Box<dyn Duplex> = match tls {
                None => Box::new(socket),
                Some((tls, name)) => Box::new(tls.connect(name, socket).await?),
            };
            Ok(TokioIo::new(connection))
        })
    }
}

async fn connect(
    target: &Target,
    options: &ClientOptions,
    deadline: Instant,
) -> Result<Grpc<Channel>, Error> {
    let tls = if target.tls {
        let config = crate::net::tls::client_config(options.ca_certificate.as_deref(), &[b"h2"])
            .map_err(Error::Tls)?;
        let name = ServerName::try_from(target.host.clone())
            .map_err(|e| Error::Address(format!("{}: {e}", target.host)))?;
        Some((TlsConnector::from(Arc::new(config)), name))
    } else {
        None
    };
    let scheme = if target.tls { "https" } else { "http" };
    let origin: Uri = format!("{scheme}://{}", target.authority)
        .parse()
        .map_err(|_| Error::Address(target.authority.clone()))?;
    // TLS is the connector's business, so tonic is told to use plain HTTP and only the
    // requests carry the real scheme.
    let endpoint = Endpoint::from_shared(format!("http://{}", target.authority))
        .map_err(|e| Error::Address(e.to_string()))?
        .origin(origin);
    let connector = Connector {
        address: target.authority.clone(),
        tls,
    };
    let channel = tokio::time::timeout_at(deadline, endpoint.connect_with_connector(connector))
        .await
        .map_err(|_| Error::Connect(format!("{}: timed out", target.authority)))?
        .map_err(|e| Error::Connect(format!("{}: {}", target.authority, describe(&e))))?;
    let limit = options.message_limit();
    Ok(Grpc::new(channel)
        .max_decoding_message_size(limit)
        .max_encoding_message_size(limit))
}

fn failed(status: Status) -> Error {
    Error::Status {
        code: status.code(),
        message: status.message().to_string(),
    }
}

fn late() -> Error {
    failed(Status::deadline_exceeded(
        "the call took too long to finish",
    ))
}

/// A status seen once the deadline has passed means the deadline, whichever part of the
/// stack noticed it first: tonic reports its own timer as `CANCELLED`.
fn ended(status: Status, deadline: Instant) -> Error {
    if Instant::now() >= deadline {
        late()
    } else {
        failed(status)
    }
}

async fn ready(client: &mut Grpc<Channel>) -> Result<(), Error> {
    client
        .ready()
        .await
        .map_err(|e| Error::Connect(describe(&e)))
}

fn encode<M: Message + Serialize + ?Sized>(message: &M, limit: usize) -> Result<Bytes, Error> {
    let bytes = crate::protobuf::to_vec(message).map_err(|e| Error::Encode(e.to_string()))?;
    if bytes.len() > limit {
        return Err(Error::Encode(format!(
            "a message of {} bytes is over the limit of {limit}",
            bytes.len()
        )));
    }
    Ok(bytes.into())
}

/// The replies of a gRPC source.
pub type Replies<T> = Pin<Box<dyn Stream<Item = Result<T, Error>> + Send>>;

/// Call a unary or server-streaming method. Nothing is sent until the stream is polled.
pub fn call<T, R>(target: &'static str, request: R, options: ClientOptions) -> Replies<T>
where
    T: DeserializeOwned + Message + Send + 'static,
    R: Message + Serialize,
{
    let message = encode(&request, options.message_limit());
    Box::pin(
        futures::stream::once(async move {
            match open(target, message, options).await {
                Ok((replies, deadline)) => decode_replies(replies, deadline),
                Err(error) => Box::pin(futures::stream::iter([Err(error)])) as Replies<T>,
            }
        })
        .flatten(),
    )
}

async fn open(
    target: &str,
    message: Result<Bytes, Error>,
    options: ClientOptions,
) -> Result<(Streaming<Bytes>, Instant), Error> {
    let target = parse(target)?;
    let message = message?;
    let deadline = Instant::now() + options.time_limit();
    let mut client = connect(&target, &options, deadline).await?;
    let response = async {
        ready(&mut client).await?;
        let mut request = tonic::Request::new(message);
        request.set_timeout(options.time_limit());
        client
            .server_streaming(request, target.path.clone(), RawCodec)
            .await
            .map_err(|status| ended(status, deadline))
    };
    let response = tokio::time::timeout_at(deadline, response)
        .await
        .map_err(|_| late())??;
    Ok((response.into_inner(), deadline))
}

fn decode_replies<T>(replies: Streaming<Bytes>, deadline: Instant) -> Replies<T>
where
    T: DeserializeOwned + Message + Send + 'static,
{
    Box::pin(futures::stream::unfold(
        Some(replies),
        move |replies| async move {
            let mut replies = replies?;
            match tokio::time::timeout_at(deadline, replies.message()).await {
                Err(_) => Some((Err(late()), None)),
                Ok(Err(status)) => Some((Err(ended(status, deadline)), None)),
                Ok(Ok(None)) => None,
                Ok(Ok(Some(bytes))) => {
                    let item = crate::protobuf::from_slice(&bytes)
                        .map_err(|e| Error::Decode(e.to_string()));
                    Some((item, Some(replies)))
                }
            }
        },
    ))
}

/// The request messages of [`send`]. The stream ends only if `complete` is set when the
/// queue closes. Otherwise it yields `None`, which [`AbortableCodec`] turns into a reset of
/// the call, so that a call which is given up is never seen as finished.
fn requests(
    queue: mpsc::Receiver<Bytes>,
    complete: Arc<AtomicBool>,
) -> impl Stream<Item = Option<Bytes>> + Send + 'static {
    futures::stream::unfold(Some(queue), move |queue| {
        let complete = complete.clone();
        async move {
            let mut queue = queue?;
            match queue.recv().await {
                Some(message) => Some((Some(message), Some(queue))),
                None if complete.load(Ordering::SeqCst) => None,
                None => Some((None, None)),
            }
        }
    })
}

/// Send `items` as the messages of one client-streaming call.
pub async fn send<S>(target: &str, options: ClientOptions, items: S) -> Result<(), Error>
where
    S: Stream,
    S::Item: Message + Serialize,
{
    let target = parse(target)?;
    let deadline = Instant::now() + options.time_limit();
    let mut client = connect(&target, &options, deadline).await?;
    let limit = options.message_limit();
    let (sender, queue) = mpsc::channel(options.buffer.unwrap_or(DEFAULT_BUFFER).max(1));
    let complete = Arc::new(AtomicBool::new(false));

    let mut request = tonic::Request::new(requests(queue, complete.clone()));
    request.set_timeout(options.time_limit());
    let exchange = async {
        ready(&mut client).await?;
        let response = client.client_streaming(request, target.path.clone(), AbortableCodec);
        let mut response = std::pin::pin!(response);
        let mut feed = std::pin::pin!(feed(items, sender, &complete, limit));
        tokio::select! {
            answered = &mut response => {
                answered.map_err(|status| ended(status, deadline))?;
                Err(Error::Incomplete)
            }
            fed = &mut feed => match fed {
                Ok(()) => response.await.map_err(|status| ended(status, deadline)).map(drop),
                // The call is over, and its status says why.
                Err(Fed::Refused) => {
                    response.await.map_err(|status| ended(status, deadline))?;
                    Err(Error::Incomplete)
                }
                Err(Fed::Failed(error)) => Err(error),
            },
        }
    };
    tokio::time::timeout_at(deadline, exchange)
        .await
        .map_err(|_| late())?
}

/// Why [`feed`] stopped before the last item.
enum Fed {
    /// The call no longer takes messages.
    Refused,
    /// An item could not be sent.
    Failed(Error),
}

async fn feed<S>(
    items: S,
    queue: mpsc::Sender<Bytes>,
    complete: &AtomicBool,
    limit: usize,
) -> Result<(), Fed>
where
    S: Stream,
    S::Item: Message + Serialize,
{
    let mut items = std::pin::pin!(items);
    while let Some(item) = items.next().await {
        let message = encode(&item, limit).map_err(Fed::Failed)?;
        queue.send(message).await.map_err(|_| Fed::Refused)?;
    }
    // Set before the queue closes, which happens when `queue` is dropped on return.
    complete.store(true, Ordering::SeqCst);
    Ok(())
}

/// [`send`] as the `std.net.grpc.send` sink does it. The returned stream yields nothing
/// and ends when the call has. A failure is reported on standard error.
pub fn sink<S, Out>(
    items: S,
    target: &'static str,
    options: ClientOptions,
) -> Pin<Box<dyn Stream<Item = Out> + Send>>
where
    S: Stream + Send + 'static,
    S::Item: Message + Serialize + Send,
    Out: Send + 'static,
{
    Box::pin(
        futures::stream::once(async move {
            if let Err(error) = send(target, options, items).await {
                eprintln!("marigold: std.net.grpc.send(\"{target}\"): {error}");
            }
        })
        .filter_map(|()| futures::future::ready(None::<Out>)),
    )
}

#[cfg(test)]
mod tests {
    use super::parse;

    #[test]
    fn targets() {
        let target = parse("https://[::1]:443/a.B/C").unwrap();
        assert!(target.tls);
        assert_eq!(target.host, "::1");
        assert_eq!(target.authority, "[::1]:443");
        assert_eq!(target.path.as_str(), "/a.B/C");
        for bad in [
            "h:1/S/M",
            "ftp://h:1/S/M",
            "http://h/S/M",
            "http://h:1/S",
            "http://h:1/S/M/x",
            "http://h:1/S/M?q",
        ] {
            assert!(parse(bad).is_err(), "{bad}");
        }
    }
}
