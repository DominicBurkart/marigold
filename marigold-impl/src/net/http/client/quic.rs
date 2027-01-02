//! HTTP/3 requests, over QUIC.

use std::net::SocketAddr;
use std::sync::Arc;
use std::time::Duration;

use bytes::{Buf, Bytes};
use futures::stream::{self, StreamExt};
use h3::error::Code;
use quinn::crypto::rustls::QuicClientConfig;
use reqwest::{Method, Url};
use tokio::time::timeout;

use super::{redacted, Chunks, Response};
use crate::net::http::Error;
use crate::net::tls::rustls;

async fn connect(
    url: &Url,
    config: &quinn::ClientConfig,
    limit: Duration,
) -> Result<(quinn::Endpoint, quinn::Connection), String> {
    let host = url.host_str().ok_or("the URL has no host")?;
    // IPv6 addresses are bracketed in URLs.
    let host = host.trim_start_matches('[').trim_end_matches(']');
    let port = url.port_or_known_default().unwrap_or(443);
    let addresses = tokio::net::lookup_host((host, port))
        .await
        .map_err(|e| format!("could not resolve {host}: {e}"))?;
    let mut failure = format!("{host} has no address");
    for address in addresses {
        let local: SocketAddr = if address.is_ipv4() {
            (std::net::Ipv4Addr::UNSPECIFIED, 0).into()
        } else {
            (std::net::Ipv6Addr::UNSPECIFIED, 0).into()
        };
        let mut endpoint = quinn::Endpoint::client(local).map_err(|e| e.to_string())?;
        endpoint.set_default_client_config(config.clone());
        let connecting = endpoint.connect(address, host).map_err(|e| e.to_string())?;
        match timeout(limit, connecting).await {
            Ok(Ok(connection)) => return Ok((endpoint, connection)),
            Ok(Err(error)) => failure = error.to_string(),
            Err(_) => failure = "timed out connecting".to_string(),
        }
    }
    Err(failure)
}

pub(super) async fn send(
    url: Url,
    tls: rustls::ClientConfig,
    limit: Duration,
    method: Method,
    content_type: Option<&'static str>,
    body: Option<Chunks>,
) -> Result<Response, Error> {
    let shown = redacted(url.as_str());
    let failure = |message: &dyn std::fmt::Display| {
        Error::Transport(format!("{method} {shown} over HTTP/3: {message}"))
    };
    if url.scheme() != "https" {
        return Err(Error::Config(format!("{shown}: HTTP/3 needs https")));
    }
    let tls = QuicClientConfig::try_from(tls).map_err(|e| Error::Config(e.to_string()))?;
    let config = quinn::ClientConfig::new(Arc::new(tls));
    let (endpoint, connection) = connect(&url, &config, limit)
        .await
        .map_err(|e| failure(&e))?;
    let (mut driver, mut sender) = timeout(
        limit,
        h3::client::new(h3_quinn::Connection::new(connection)),
    )
    .await
    .map_err(|_| failure(&"timed out"))?
    .map_err(|e| failure(&e))?;
    tokio::spawn(async move {
        let _ = std::future::poll_fn(|cx| driver.poll_close(cx)).await;
    });

    // Credentials in a URL are not sent.
    let mut target = url.clone();
    let _ = target.set_username("");
    let _ = target.set_password(None);
    target.set_fragment(None);
    let mut request = http::Request::builder()
        .method(method.clone())
        .uri(target.as_str())
        .header(http::header::USER_AGENT, "marigold");
    if let Some(content_type) = content_type {
        request = request.header(http::header::CONTENT_TYPE, content_type);
    }
    let request = request.body(()).map_err(|e| failure(&e))?;
    let mut stream = timeout(limit, sender.send_request(request))
        .await
        .map_err(|_| failure(&"timed out"))?
        .map_err(|e| failure(&e))?;

    if let Some(mut body) = body {
        while let Some(chunk) = body.next().await {
            let chunk = match chunk {
                Ok(chunk) => chunk,
                Err(message) => {
                    stream.stop_stream(Code::H3_REQUEST_CANCELLED);
                    return Err(Error::Encode(message));
                }
            };
            // The server may answer, and stop reading, before the body is out.
            if !matches!(timeout(limit, stream.send_data(chunk)).await, Ok(Ok(()))) {
                break;
            }
        }
    }
    let _ = timeout(limit, stream.finish()).await;
    let response = timeout(limit, stream.recv_response())
        .await
        .map_err(|_| failure(&"no response in time"))?
        .map_err(|e| failure(&e))?;
    // The connection lasts as long as the endpoint and a sender do.
    let body = stream::unfold(Some((stream, sender, endpoint)), move |state| async move {
        let (mut stream, sender, endpoint) = state?;
        match timeout(limit, stream.recv_data()).await {
            Ok(Ok(Some(mut data))) => {
                let data: Bytes = data.copy_to_bytes(data.remaining());
                Some((Ok(data), Some((stream, sender, endpoint))))
            }
            Ok(Ok(None)) => None,
            Ok(Err(error)) => Some((Err(error.to_string()), None)),
            Err(_) => Some((Err("no data in time".to_string()), None)),
        }
    });
    Ok(Response {
        status: response.status().as_u16(),
        body: Box::pin(body),
    })
}
