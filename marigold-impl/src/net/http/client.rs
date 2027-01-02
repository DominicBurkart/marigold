//! Marigold as an HTTP client: `std.net.http.get` and `std.net.http.post`.
//!
//! # Reading
//!
//! [`Request::get_raw`] yields the whole response body as one item,
//! [`Request::get_csv`] one item per record, and [`Request::get_json`] one per element of a
//! top-level array, or the single value. CSV and JSON are decoded as they arrive, and
//! [`Request::max_bytes`] (64 KiB) bounds a raw body, a CSV record and a JSON element.
//! Nothing is requested until the stream is polled.
//!
//! # Writing
//!
//! [`Request::post_raw`], [`Request::post_csv`] and [`Request::post_json`] send a whole
//! stream as the body of one `POST`, as it is produced.
//!
//! # Failures
//!
//! A connection failure, a status other than 2xx, a body which is cut off or does not
//! decode: each is an [`Error`], never a panic. A read yields it as an item; a write
//! returns it, and the sinks behind the language print it to standard error.
//!
//! TLS certificates are always verified, against the platform's roots and the file given to
//! [`Request::ca`]. A read follows up to 10 redirects, but none from `https` to `http`; a
//! write follows none. HTTP/3 follows none and does not use a proxy. Proxies are otherwise
//! taken from the environment.
//!
//! These functions need a Tokio runtime.

use std::path::{Path, PathBuf};
use std::pin::Pin;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::Duration;

use bytes::Bytes;
use futures::io::AsyncRead;
use futures::stream::{self, Stream, StreamExt, TryStreamExt};
use reqwest::{Method, Url};
use serde::de::DeserializeOwned;
use serde::Serialize;
use tokio::sync::oneshot;
use tokio_util::compat::FuturesAsyncReadCompatExt;

use super::{codec, Error, ItemStream, Version};
use crate::json::{Elements, Framing};
use crate::net::tls;

#[cfg(feature = "net-http3")]
mod quic;

const DEFAULT_MAX_BYTES: usize = 64 * 1024;
const DEFAULT_TIMEOUT: Duration = Duration::from_secs(30);
const ITEMS_PER_CHUNK: usize = 128;
const MAX_REDIRECTS: usize = 10;
/// What the CSV reader may hold beyond the record it is on.
const READ_AHEAD: usize = 64 * 1024;

type Chunks = Pin<Box<dyn Stream<Item = Result<Bytes, String>> + Send>>;

struct Response {
    status: u16,
    body: Chunks,
}

/// What to request, and how.
#[derive(Debug, Clone)]
pub struct Request {
    url: String,
    version: Version,
    ca: Option<PathBuf>,
    timeout: Duration,
    max_bytes: usize,
}

impl Request {
    /// A request for an `http` or `https` URL.
    pub fn new(url: impl Into<String>) -> Self {
        Request {
            url: url.into(),
            version: Version::Auto,
            ca: None,
            timeout: DEFAULT_TIMEOUT,
            max_bytes: DEFAULT_MAX_BYTES,
        }
    }

    /// Require a specific HTTP version. [`Version::Auto`] negotiates HTTP/1.1 or HTTP/2.
    pub fn version(mut self, version: Version) -> Self {
        self.version = version;
        self
    }

    /// Also trust the certificates of this PEM file.
    pub fn ca(mut self, ca: impl Into<PathBuf>) -> Self {
        self.ca = Some(ca.into());
        self
    }

    /// How long connecting, and then each wait for the server, may take (30 s).
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = timeout;
        self
    }

    /// The largest raw body, CSV record or JSON element accepted (64 KiB).
    pub fn max_bytes(mut self, bytes: usize) -> Self {
        self.max_bytes = bytes;
        self
    }

    /// The response body, as one item.
    pub fn get_raw(self) -> ItemStream<Vec<u8>> {
        let limit = self.max_bytes;
        self.get(move |mut body, url| {
            stream::once(async move {
                let mut whole = Vec::new();
                while let Some(chunk) = body.next().await {
                    let chunk = chunk.map_err(|e| cut_off(&url, e))?;
                    if chunk.len() > limit.saturating_sub(whole.len()) {
                        return Err(Error::Decode(format!(
                            "the body of {url} is larger than {limit} bytes"
                        )));
                    }
                    whole.extend_from_slice(&chunk);
                }
                Ok(whole)
            })
        })
    }

    /// The records of a CSV response with a header row.
    pub fn get_csv<T>(self) -> ItemStream<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        let limit = self.max_bytes;
        self.get(move |body, url| {
            // Bytes received since the last record, which bounds the size of a record.
            let pending = Arc::new(AtomicUsize::new(0));
            let received = pending.clone();
            let body = body.map(move |chunk| {
                let chunk = chunk.map_err(std::io::Error::other)?;
                let held = received.fetch_add(chunk.len(), Ordering::Relaxed);
                if held > limit.saturating_add(READ_AHEAD) {
                    return Err(std::io::Error::other(format!(
                        "a record is larger than {limit} bytes"
                    )));
                }
                Ok(chunk)
            });
            csv_async::AsyncDeserializer::from_reader(body.into_async_read())
                .into_deserialize::<T>()
                .map(move |record| {
                    pending.store(0, Ordering::Relaxed);
                    record.map_err(|e| Error::Decode(format!("invalid CSV from {url}: {e}")))
                })
        })
    }

    /// The elements of a JSON array response, or its single value.
    pub fn get_json<T>(self) -> ItemStream<T>
    where
        T: DeserializeOwned + Send + 'static,
    {
        let limit = self.max_bytes;
        self.get(move |body, url| {
            let reader = reader(body).compat();
            Elements::new(reader, Framing::array_at::<String>([]))
                .max_element_bytes(limit)
                .allow_non_array()
                .records::<T>()
                .map_err(move |e| Error::Decode(format!("invalid JSON from {url}: {e}")))
        })
    }

    fn get<T, S>(self, decode: impl FnOnce(Chunks, String) -> S + Send + 'static) -> ItemStream<T>
    where
        T: Send + 'static,
        S: Stream<Item = Result<T, Error>> + Send + 'static,
    {
        let response = async move {
            let url = redacted(&self.url);
            let response = self.send(Method::GET, None, None).await?;
            let body = successful(response, &url)?;
            Ok::<_, Error>(decode(body, url))
        };
        Box::pin(stream::once(response).try_flatten())
    }

    /// Send the bytes of the items, unchanged and with nothing between them.
    pub async fn post_raw<S>(self, items: S) -> Result<(), Error>
    where
        S: Stream + Send + 'static,
        S::Item: AsRef<[u8]> + Send,
    {
        let chunks = codec::encode_raw(items.ready_chunks(ITEMS_PER_CHUNK));
        self.post("application/octet-stream", chunks).await
    }

    /// Send the items as CSV with a header row.
    pub async fn post_csv<S>(self, items: S) -> Result<(), Error>
    where
        S: Stream + Send + 'static,
        S::Item: Serialize + Send,
    {
        let chunks = codec::encode_csv(items.ready_chunks(ITEMS_PER_CHUNK));
        self.post("text/csv", chunks).await
    }

    /// Send the items as one JSON array, even if there is only one item or none.
    pub async fn post_json<S>(self, items: S) -> Result<(), Error>
    where
        S: Stream + Send + 'static,
        S::Item: Serialize + Send,
    {
        let chunks = codec::encode_json(items.ready_chunks(ITEMS_PER_CHUNK));
        self.post("application/json", chunks).await
    }

    async fn post<S>(self, content_type: &'static str, chunks: S) -> Result<(), Error>
    where
        S: Stream<Item = Result<Vec<u8>, String>> + Send + 'static,
    {
        let url = redacted(&self.url);
        let chunks: Chunks = Box::pin(
            chunks
                .filter(|chunk| {
                    futures::future::ready(!matches!(chunk, Ok(chunk) if chunk.is_empty()))
                })
                .map_ok(Bytes::from),
        );
        // The failure to produce the body, which the transport would only report as its own.
        let (failed, mut failure) = oneshot::channel::<String>();
        let mut failed = Some(failed);
        let chunks: Chunks = Box::pin(chunks.inspect_err(move |message| {
            if let Some(failed) = failed.take() {
                let _ = failed.send(message.clone());
            }
        }));
        let response = self
            .send(Method::POST, Some(content_type), Some(chunks))
            .await;
        if let Ok(message) = failure.try_recv() {
            return Err(Error::Encode(message));
        }
        successful(response?, &url).map(drop)
    }

    async fn send(
        &self,
        method: Method,
        content_type: Option<&'static str>,
        body: Option<Chunks>,
    ) -> Result<Response, Error> {
        let url = Url::parse(&self.url)
            .map_err(|e| Error::Config(format!("invalid URL {}: {e}", redacted(&self.url))))?;
        if !matches!(url.scheme(), "http" | "https") {
            return Err(Error::Config(format!(
                "{}: not an http or https URL",
                redacted(&self.url)
            )));
        }
        let alpn: &[&[u8]] = match self.version {
            #[cfg(feature = "net-http2")]
            Version::Auto => &[b"h2", b"http/1.1"],
            #[cfg(not(feature = "net-http2"))]
            Version::Auto => &[b"http/1.1"],
            Version::Http1 => &[b"http/1.1"],
            #[cfg(feature = "net-http2")]
            Version::Http2 => &[b"h2"],
            #[cfg(feature = "net-http3")]
            Version::Http3 => &[b"h3"],
        };
        let tls = tls::client_config(self.ca.as_deref().map(Path::new), alpn)
            .map_err(|e| Error::Config(e.to_string()))?;
        #[cfg(feature = "net-http3")]
        if self.version == Version::Http3 {
            return quic::send(url, tls, self.timeout, method, content_type, body).await;
        }
        self.send_over_tcp(url, tls, method, content_type, body)
            .await
    }

    async fn send_over_tcp(
        &self,
        url: Url,
        tls: tls::rustls::ClientConfig,
        method: Method,
        content_type: Option<&'static str>,
        body: Option<Chunks>,
    ) -> Result<Response, Error> {
        let reads = method == Method::GET;
        let redirects = if reads {
            reqwest::redirect::Policy::custom(|attempt| {
                let secure = |url: &Url| url.scheme() == "https";
                if attempt.previous().len() > MAX_REDIRECTS {
                    attempt.error("too many redirects")
                } else if attempt.previous().last().is_some_and(secure) && !secure(attempt.url()) {
                    attempt.error("refusing a redirect from https to http")
                } else {
                    attempt.follow()
                }
            })
        } else {
            reqwest::redirect::Policy::none()
        };
        let mut client = reqwest::Client::builder()
            .tls_backend_preconfigured(tls)
            .redirect(redirects)
            .connect_timeout(self.timeout)
            .user_agent("marigold");
        // While uploading, the wait is for the pipeline, not for the server.
        if reads {
            client = client.read_timeout(self.timeout);
        }
        client = match self.version {
            Version::Auto => client,
            Version::Http1 => client.http1_only(),
            #[cfg(feature = "net-http2")]
            Version::Http2 => client.http2_prior_knowledge(),
            #[cfg(feature = "net-http3")]
            Version::Http3 => unreachable!("sent over QUIC"),
        };
        let shown = redacted(url.as_str());
        let failure = |e: reqwest::Error| {
            let e = e.without_url();
            let cause = std::error::Error::source(&e)
                .map(|cause| format!(": {cause}"))
                .unwrap_or_default();
            Error::Transport(format!("{method} {shown}: {e}{cause}"))
        };
        let client = client.build().map_err(failure)?;
        let mut request = client.request(method.clone(), url);
        if let Some(content_type) = content_type {
            request = request.header(reqwest::header::CONTENT_TYPE, content_type);
        }
        let (uploaded, upload) = oneshot::channel::<()>();
        if let Some(body) = body {
            let mut uploaded = Some(uploaded);
            let end = stream::poll_fn(move |_| {
                uploaded.take().map(|uploaded| uploaded.send(()));
                std::task::Poll::Ready(None)
            });
            request = request.body(reqwest::Body::wrap_stream(body.chain(end)));
        }
        let response = if reads {
            request.send().await.map_err(failure)?
        } else {
            // The deadline for the response starts when the whole body has been sent.
            let deadline = async {
                match upload.await {
                    Ok(()) => tokio::time::sleep(self.timeout).await,
                    Err(_) => std::future::pending().await,
                }
            };
            tokio::select! {
                response = request.send() => response.map_err(failure)?,
                () = deadline => {
                    return Err(Error::Transport(format!("{method} {shown}: no response in time")));
                }
            }
        };
        Ok(Response {
            status: response.status().as_u16(),
            body: Box::pin(
                response
                    .bytes_stream()
                    .map_err(|e| e.without_url().to_string()),
            ),
        })
    }
}

fn reader(body: Chunks) -> impl AsyncRead + Unpin + Send {
    body.map_err(std::io::Error::other).into_async_read()
}

fn cut_off(url: &str, error: String) -> Error {
    Error::Transport(format!("reading {url}: {error}"))
}

fn successful(response: Response, url: &str) -> Result<Chunks, Error> {
    if (200..300).contains(&response.status) {
        Ok(response.body)
    } else {
        Err(Error::Status {
            status: response.status,
            url: url.to_string(),
        })
    }
}

/// A URL without the parts which commonly carry secrets.
fn redacted(url: &str) -> String {
    let Ok(mut url) = Url::parse(url) else {
        return "(unparseable URL)".to_string();
    };
    let _ = url.set_username("");
    let _ = url.set_password(None);
    url.set_query(None);
    url.set_fragment(None);
    url.to_string()
}

fn sink(
    write: impl std::future::Future<Output = Result<(), Error>>,
) -> impl Stream<Item = ()> + Unpin {
    Box::pin(stream::once(write).filter_map(|result| {
        if let Err(error) = result {
            tracing::error!("{error}");
            eprintln!("marigold: {error}");
        }
        futures::future::ready(None)
    }))
}

/// [`Request::post_raw`] as an output of a Marigold program.
pub fn post_raw<S>(items: S, request: Request) -> impl Stream<Item = ()> + Unpin
where
    S: Stream + Send + 'static,
    S::Item: AsRef<[u8]> + Send,
{
    sink(request.post_raw(items))
}

/// [`Request::post_csv`] as an output of a Marigold program.
pub fn post_csv<S>(items: S, request: Request) -> impl Stream<Item = ()> + Unpin
where
    S: Stream + Send + 'static,
    S::Item: Serialize + Send,
{
    sink(request.post_csv(items))
}

/// [`Request::post_json`] as an output of a Marigold program.
pub fn post_json<S>(items: S, request: Request) -> impl Stream<Item = ()> + Unpin
where
    S: Stream + Send + 'static,
    S::Item: Serialize + Send,
{
    sink(request.post_json(items))
}
