# `std.net`: TCP, TLS, QUIC and UDP

Status: design. Proposed syntax; none of it parses today.

This level is for the few users who build their own protocols. `std.net.http`
and `std.net.grpc` are written on it, so anything they can do, a user can do.

## Common shape

Every transport stream is a duplex value (gap 24) with two interfaces
(gap 8):

```marigold
interface Reader { fn read(max: usize) -> Result<Option<bytes[16384]>, NetError> }
interface Writer {
    fn write(data: bytes[16384]) -> Result<(), NetError>
    fn close() -> Result<(), NetError>
}
interface Duplex: Reader, Writer {}
```

As a Marigold stream, a connection's read half yields `bytes` chunks and its
write half is a sink. Backpressure is the protocol's own: a stage that is not
polled stops reading.

Handles cannot be copied and are closed when the stream that owns them ends or
is cancelled (gap 31).

## TCP

```marigold
use std.net.tcp

tcp.listen(":7000", max_connections=1024)
  .each(conn ->
      conn.lines(max=1kb)
        .map(handle)
        .write_to(conn))
```

```marigold
conn = tcp.connect("db.example.com:5432", timeout=5s)
```

Options: `nodelay`, `keepalive`, `backlog`, `reuse_port`.

## TLS

TLS wraps any `Duplex` and returns a `Duplex`, so it composes with TCP and
with an in-memory transport in tests.

```marigold
use std.net.tls

secured = tls.server(conn, tls.cert_files("cert.pem", "key.pem"), alpn=["h2"])
client  = tls.client(conn, server_name="db.example.com")
```

- rustls provides the protocol. No cryptography is written in Marigold.
- TLS 1.2 and 1.3; platform or bundled roots; client certificates (mTLS).
- The negotiated ALPN protocol and SNI name are readable from the connection.
- There is no unverified client without a named `danger_` argument.

## QUIC

```marigold
use std.net.quic

quic.listen(":4433", tls.cert_files("cert.pem", "key.pem"), alpn=["echo"])
  .each(conn ->
      conn.streams()
        .each(stream -> stream.write_to(stream)))
```

A connection yields bidirectional and unidirectional streams, each a `Duplex`
or half of one, and datagrams as a separate stream and sink. quinn provides
the protocol. Client: `quic.connect(addr, server_name=..., alpn=[...])`.

## UDP

`udp.bind(addr)` yields `(socket_addr, bytes[N])` datagrams and accepts them
as a sink. QUIC needs it internally; exposing it is cheap.

## Intrinsics

The whole set implemented in Rust, in `marigold-impl`:

| Module | Intrinsics | Capabilities |
| --- | --- | --- |
| tcp | listen, accept, connect, read, write, shutdown, set_option | `net.tcp.*` |
| udp | bind, send_to, recv_from | `net.udp` |
| dns | resolve | `net.dns` |
| tls | server_config, client_config, wrap_server, wrap_client | `net.tls` |
| quic | endpoint, connect, accept, streams, datagrams | `net.quic` |
| time | now, sleep, deadline | `clock` |
| rand | fill | `entropy` |

Everything else (framing, line splitting, HTTP) is Marigold.

## Testing

`std.net.memory` gives a connected pair of `Duplex` values and a virtual
clock, so protocol tests need no sockets and no real time (gap 38).

## Open questions

1. Is the `each(x -> pipeline)` form acceptable for per-connection pipelines?
   It is the only new control-flow shape here.
2. Should UDP be public in the first release?
