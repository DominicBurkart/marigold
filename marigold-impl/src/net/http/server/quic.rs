//! HTTP/3: the same [`Handler`]s as over TCP, on a QUIC endpoint.

use std::path::Path;
use std::sync::Arc;
use std::time::Duration;

use bytes::{Buf, Bytes};
use futures::stream;
use h3::error::Code;
use h3::server::RequestResolver;
use http_body_util::BodyExt;
use quinn::crypto::rustls::QuicServerConfig;
use tokio::sync::{watch, Semaphore};
use tokio::task::JoinSet;
use tokio::time::{timeout, Instant};

use super::{stopping, Call, Handler, HANDSHAKE_TIMEOUT, STALL_TIMEOUT};
use crate::net::http::Error;
use crate::net::tls;

const MAX_HEADER_BYTES: u64 = 64 * 1024;
/// How long a connection must have sent nothing, with every response finished, before a
/// stopping server closes it.
const QUIET: Duration = Duration::from_secs(1);

pub(super) async fn bind(
    address: &str,
    certificate: &Path,
    key: &Path,
) -> Result<quinn::Endpoint, Error> {
    let config = |e: &dyn std::fmt::Display| Error::Config(e.to_string());
    let tls = tls::server_config(certificate, key, &[b"h3"]).map_err(|e| config(&e))?;
    let tls = QuicServerConfig::try_from(tls).map_err(|e| config(&e))?;
    let address = tokio::net::lookup_host(address)
        .await
        .ok()
        .and_then(|mut addresses| addresses.next())
        .ok_or_else(|| Error::Transport(format!("could not resolve {address}")))?;
    quinn::Endpoint::server(quinn::ServerConfig::with_crypto(Arc::new(tls)), address)
        .map_err(|e| Error::Transport(format!("could not bind {address}: {e}")))
}

/// The counterpart of `accept_tcp`.
pub(super) async fn accept<H: Handler>(
    endpoint: quinn::Endpoint,
    handler: Arc<H>,
    mut stop: watch::Receiver<bool>,
    max_connections: usize,
    drain: Duration,
) {
    let slots = Arc::new(Semaphore::new(max_connections));
    let mut connections = JoinSet::new();
    let signal = stop.clone();
    loop {
        let accept = async {
            let slot = slots.clone().acquire_owned().await;
            (slot, endpoint.accept().await)
        };
        tokio::select! {
            _ = stopping(&mut stop) => break,
            (slot, incoming) = accept => {
                let Some(incoming) = incoming else { break };
                let connection = serve_connection(incoming, handler.clone(), signal.clone());
                connections.spawn(async move {
                    connection.await;
                    drop(slot);
                });
            }
            Some(_) = connections.join_next() => {}
        }
    }
    endpoint.set_server_config(None);
    let _ = timeout(drain, async {
        while connections.join_next().await.is_some() {}
    })
    .await;
    drop(connections);
    endpoint.close(0_u32.into(), b"");
    let _ = timeout(QUIET, endpoint.wait_idle()).await;
}

async fn serve_connection<H: Handler>(
    incoming: quinn::Incoming,
    handler: Arc<H>,
    mut stop: watch::Receiver<bool>,
) {
    let Ok(Ok(quic)) = timeout(HANDSHAKE_TIMEOUT, incoming).await else {
        return;
    };
    let mut builder = h3::server::builder();
    builder.max_field_section_size(MAX_HEADER_BYTES);
    let setup = builder.build::<_, Bytes>(h3_quinn::Connection::new(quic.clone()));
    let Ok(Ok(mut connection)) = timeout(HANDSHAKE_TIMEOUT, setup).await else {
        return;
    };
    let mut requests = JoinSet::new();
    let mut requested = false;
    let first_request = tokio::time::sleep(HANDSHAKE_TIMEOUT);
    let mut first_request = std::pin::pin!(first_request);
    loop {
        tokio::select! {
            accepted = connection.accept() => match accepted {
                Ok(Some(request)) => {
                    requested = true;
                    requests.spawn(serve_request(request, handler.clone()));
                }
                _ => break,
            },
            _ = stopping(&mut stop) => break,
            // A peer which asks for nothing must not hold a connection slot.
            _ = first_request.as_mut(), if !first_request.is_elapsed() => {
                if !requested {
                    return;
                }
            }
            Some(_) = requests.join_next() => {}
        }
    }

    // Refuse further requests while the ones in progress finish.
    if connection.shutdown(0).await.is_ok() {
        loop {
            tokio::select! {
                accepted = connection.accept() => if !matches!(accepted, Ok(Some(_))) { break },
                finished = requests.join_next() => if finished.is_none() { break },
            }
        }
    }
    while requests.join_next().await.is_some() {}

    // Closing a QUIC connection discards what has not arrived, and h3 does not say when a
    // stream has been delivered: wait for the peer to close, or for the line to go quiet.
    let mut sent = quic.stats().udp_tx.bytes;
    let mut quiet_since = Instant::now();
    while quiet_since.elapsed() < QUIET {
        if timeout(Duration::from_millis(50), quic.closed())
            .await
            .is_ok()
        {
            break;
        }
        let now = quic.stats().udp_tx.bytes;
        if now != sent {
            sent = now;
            quiet_since = Instant::now();
        }
    }
}

async fn serve_request<H: Handler>(
    request: RequestResolver<h3_quinn::Connection, Bytes>,
    handler: Arc<H>,
) {
    let Ok(Ok((request, stream))) = timeout(HANDSHAKE_TIMEOUT, request.resolve_request()).await
    else {
        return;
    };
    let (mut send, receive) = stream.split();
    let (parts, ()) = request.into_parts();
    let body = stream::unfold(Some(receive), |receive| async {
        let mut receive = receive?;
        match receive.recv_data().await {
            Ok(Some(mut data)) => {
                let data = data.copy_to_bytes(data.remaining());
                Some((Ok(data), Some(receive)))
            }
            Ok(None) => None,
            Err(error) => Some((Err(error.to_string()), None)),
        }
    });
    let reply = handler
        .handle(Call {
            method: parts.method,
            path: parts.uri.path().to_string(),
            content_length: parts
                .headers
                .get(hyper::header::CONTENT_LENGTH)
                .and_then(|value| value.to_str().ok()?.parse().ok()),
            body: Box::pin(body),
        })
        .await;

    let mut response = hyper::Response::new(());
    *response.status_mut() = reply.status;
    response.headers_mut().insert(
        hyper::header::CONTENT_TYPE,
        hyper::header::HeaderValue::from_static(reply.content_type),
    );
    if !matches!(
        timeout(STALL_TIMEOUT, send.send_response(response)).await,
        Ok(Ok(()))
    ) {
        return;
    }
    let mut body = reply.body;
    while let Some(frame) = body.frame().await {
        let Ok(frame) = frame else {
            // The response must not look complete.
            send.stop_stream(Code::H3_INTERNAL_ERROR);
            return;
        };
        if let Ok(data) = frame.into_data() {
            if !matches!(
                timeout(STALL_TIMEOUT, send.send_data(data)).await,
                Ok(Ok(()))
            ) {
                send.stop_stream(Code::H3_INTERNAL_ERROR);
                return;
            }
        }
    }
    let _ = timeout(STALL_TIMEOUT, send.finish()).await;
}
