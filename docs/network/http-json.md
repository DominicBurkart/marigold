# `std.net.http` and `std.json`

Status: design. Proposed syntax; none of it parses today.

This is the interface almost every server user will touch. The aim is that the
short program is also the safe one: every limit has a default, every failure
has a response, and no user writes framing, correlation or serialization code.

## Server

```marigold
use std.net.http

struct Greeting { name: string[64] }
struct Reply    { message: string[128] }

fn greet(g: Greeting) -> Reply {
    Reply { message: format("hello {}", g.name) }
}

http.serve(":8080")
  .post("/greet", json<Greeting>)
  .map(greet)
  .respond(json)
```

### Routes

A route is a stage on the listener: `.get`, `.post`, `.put`, `.patch`,
`.delete`, and `.route(method, ...)` for the rest. Several routes share one
listener through a named stream:

```marigold
api = http.serve(":8080")

api.get("/users/{id: u64}").map(find_user).respond(json)
api.post("/users", json<NewUser>, max=16kb).map(create_user).respond(json, status=201)
```

- Path and query parameters are typed in the pattern:
  `"/users/{id: u64}?{limit: uint[1, 100] = 20}"`.
- Overlapping routes are a compile error, not a run-time precedence rule.
- A path with no route answers 404; a known path with another method, 405.

### Items

A route yields one item per request. Its type is built from what the route
declares: the body type, or a struct of path, query and body when more than
one is present. The request context (see
[stream-model.md](stream-model.md)) travels with it unseen.

Headers are read on request: `header("authorization")` adds a bounded field.

### Responses

`respond(json)`, `respond(text)`, `respond(bytes)`, each with an optional
`status` and `headers`. A handler that chooses the status returns an enum:

```marigold
enum Found {
    Ok(User) = 200,
    Missing = 404,
}
```

### Default failures

| Condition | Response |
| --- | --- |
| body does not decode, or a parameter is out of bounds | 400 |
| body larger than `max` (default 64 KiB) | 413 |
| wrong `content-type` | 415 |
| deadline passed | 408 while reading, 504 while handling |
| `max_in_flight` reached | connection not accepted |
| handler returns `Err` | 500, detail logged and not sent |

`.on_error(handler)` on a route replaces the response.

### Filters and middleware

A filter on a request stream names its response:
`.filter(is_admin, else=http.forbidden)`. Middleware is a function from stream
to stream, so authentication is ordinary composition:

```marigold
api.with(require_token).get("/admin").map(report).respond(json)
```

### TLS

```marigold
http.serve(":8443", tls=tls.cert_files("cert.pem", "key.pem"))
```

The server speaks HTTP/1.1 in M4 and HTTP/2 from M7, negotiated by ALPN with
no change to the program.

## Client

A single request is a source:

```marigold
http.get("https://api.example.com/users/7", json<User>).return
```

One request per item is a stage:

```marigold
read_file("ids.csv", csv, struct=Id)
  .ok()
  .fetch(http.get("https://api.example.com/users/{id}", json<User>),
         concurrency=16, timeout=2s, retries=2)
  .ok()
  .write_file("users.csv", csv)
```

- `fetch` yields `Result<T, HttpError>`, so failures are visible in the types.
- `{id}` is filled from the item's field and percent-encoded; a missing field
  is a compile error.
- `retries` applies to idempotent methods only, unless `retry_post=true`.
- TLS verifies certificates. Turning verification off needs a named argument
  that `marigold check` warns about.
- Connections are pooled per program.
- `ordered=true` keeps input order; the default yields as responses arrive.

`HttpError` is an enum: `Connect`, `Tls`, `Timeout`, `Status(u16)`,
`TooLarge`, `Decode`.

## JSON

`json<T>` is a codec derived from the type. It is the same codec `read_file`
and `write_file` use for `.json` and `.jsonl` (#180, #179).

| Marigold type | JSON |
| --- | --- |
| `i32`, `u64`, `int[a, b]` | number; out of range is an error |
| `f64` | number; NaN and infinity cannot be encoded |
| `string[N]` | string of at most N bytes |
| `bytes[N]` | base64 string |
| `list<T>[N]` | array of at most N elements |
| struct | object; unknown fields ignored, missing fields an error |
| `Option<T>` | value or `null`; the field may be absent |
| enum | string, or object with one key for a variant with a payload |

Because every type is bounded, the maximum encoded size is known, and `max`
can default to it when that is below 64 KiB. Nesting depth is bounded by the
type, so a hostile document cannot overflow the stack.

## Implementation split

M4 ships this interface with the codec as a Rust intrinsic (`hyper`,
`serde_json`). M6 rewrites HTTP/1.1 and JSON in Marigold behind the same
interface; one conformance suite covers both.

## Open questions

1. `.post(path, type)` per method, or only `.route(method, path, body=...)`?
   Proposed: both, with the method forms preferred.
2. Should `respond` default to `json`, allowing `.respond()`?
3. Streaming request and response bodies (server-sent events, uploads larger
   than `max`): proposed `json_lines<T>` as a streaming codec in M7.
4. Are 64 KiB and 30 s the right defaults?
