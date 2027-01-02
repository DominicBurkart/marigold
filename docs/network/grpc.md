# `std.net.grpc`

Status: design. Proposed syntax; none of it parses today.

gRPC mirrors [`std.net.http`](http-json.md): a listener is an unbounded
source, a method is a route, and `respond` answers. Streaming calls are
Marigold streams.

## Declaring a service

Either import a `.proto` file or declare the service in Marigold.

```marigold
use std.net.grpc

proto "greeter.proto"            // declares Greeter, HelloRequest, HelloReply
```

```marigold
struct HelloRequest { name: string[64] = 1 }
struct HelloReply   { message: string[128] = 1 }

service Greeter {
    rpc say_hello(HelloRequest) -> HelloReply
    rpc chat(stream HelloRequest) -> stream HelloReply
}
```

`= 1` is the protobuf field number. It is required on every field of a
message that is sent over gRPC, so that reordering a struct's fields cannot
change the wire format. A missing number is a compile error.

### Bounds for imported messages

Protobuf `string`, `bytes` and `repeated` have no maximum, and Marigold types
need one. The bound comes from, in order: a Marigold option in the `.proto`
file (`[(marigold.max) = 64]`), an override at the import
(`proto "greeter.proto" { HelloRequest.name: 64 }`), or the default of 4 KiB
per field, which `marigold check` reports as a warning.

## Server

```marigold
server = grpc.serve(":50051", Greeter)

server.say_hello.map(greet).respond()
server.chat.each(call -> call.map(greet)).respond()
```

| Shape | Items the handler sees | Must produce |
| --- | --- | --- |
| unary | one request | one reply |
| server streaming | one request | a bounded or deadline-limited stream |
| client streaming | a stream per call | one reply, for example by `fold` |
| bidirectional | a stream per call | a stream |

`each` runs one sub-pipeline per call (gap 23). Inside it the stream is finite
per call, so `fold` is allowed for client streaming.

A method with no handler answers `UNIMPLEMENTED`, and `marigold check` warns.

## Status codes

| Condition | Status |
| --- | --- |
| message does not decode | `INVALID_ARGUMENT` |
| message larger than its bound | `RESOURCE_EXHAUSTED` |
| deadline passed (`grpc-timeout` or server limit) | `DEADLINE_EXCEEDED` |
| handler returns `Err(Status)` | that status |
| other handler error | `INTERNAL`, detail logged and not sent |

## Client

```marigold
greeter = grpc.connect("https://greeter.example.com", Greeter)

read_file("names.csv", csv, struct=HelloRequest)
  .ok()
  .fetch(greeter.say_hello, concurrency=16, timeout=2s)
  .ok()
  .write_file("replies.csv", csv)
```

Server-streaming calls flatten into the outer stream. Client-streaming and
bidirectional calls consume the stream they are applied to:
`names.call(greeter.chat)`.

## Implementation

M7. HTTP/2 from the transport layer, protobuf encoding generated from the
message types. `protoc` is not required: `.proto` files are parsed at compile
time by a Rust parser, so `wasm` and CI builds need no external tool.

## Not in scope

gRPC-Web, reflection, and load-balancing policies.

## Open questions

1. Is `.proto` import required for the first release, or are Marigold service
   declarations enough? Proposed: both; interoperability is why people choose
   gRPC.

Decided on 2027-01-02: field numbers are explicit, never assigned by
declaration order.
