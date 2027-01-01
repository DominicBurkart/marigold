//! Accepted connections, with the TLS handshake done where the server has a certificate.

use std::io;
use std::pin::Pin;
use std::task::{Context, Poll};
use std::time::Duration;

use futures::stream::{FuturesUnordered, Stream, StreamExt};
use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};
use tokio::net::TcpListener;
use tokio_rustls::TlsAcceptor;
use tonic::transport::server::Connected;

const HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(10);
const MAX_HANDSHAKES: usize = 256;

trait Duplex: AsyncRead + AsyncWrite + Send + Unpin {}
impl<T: AsyncRead + AsyncWrite + Send + Unpin> Duplex for T {}

/// A plain or TLS connection.
pub(super) struct Connection(Box<dyn Duplex>);

impl Connected for Connection {
    type ConnectInfo = ();

    fn connect_info(&self) {}
}

impl AsyncRead for Connection {
    fn poll_read(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<io::Result<()>> {
        Pin::new(&mut self.0).poll_read(cx, buf)
    }
}

impl AsyncWrite for Connection {
    fn poll_write(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<io::Result<usize>> {
        Pin::new(&mut self.0).poll_write(cx, buf)
    }

    fn poll_flush(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        Pin::new(&mut self.0).poll_flush(cx)
    }

    fn poll_shutdown(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        Pin::new(&mut self.0).poll_shutdown(cx)
    }
}

/// The connections of `listener`. Handshakes run concurrently, so that a slow client does
/// not hold up the others, and a failed one drops only its own connection. Dropping the
/// stream closes the listener.
pub(super) fn incoming(
    listener: TcpListener,
    tls: Option<TlsAcceptor>,
) -> impl Stream<Item = io::Result<Connection>> + Send {
    futures::stream::unfold(
        (listener, FuturesUnordered::new(), tls),
        |(listener, mut handshakes, tls)| async move {
            let next = loop {
                tokio::select! {
                    accepted = listener.accept(), if handshakes.len() < MAX_HANDSHAKES => {
                        let socket = match accepted {
                            Ok((socket, _)) => socket,
                            Err(error) => break Err(error),
                        };
                        // Only affects latency, so a failure is not worth the connection.
                        let _ = socket.set_nodelay(true);
                        match &tls {
                            None => break Ok(Connection(Box::new(socket))),
                            Some(tls) => handshakes.push(tokio::time::timeout(
                                HANDSHAKE_TIMEOUT,
                                tls.accept(socket),
                            )),
                        }
                    }
                    Some(done) = handshakes.next() => {
                        if let Ok(Ok(socket)) = done {
                            break Ok(Connection(Box::new(socket)));
                        }
                    }
                }
            };
            Some((next, (listener, handshakes, tls)))
        },
    )
}
