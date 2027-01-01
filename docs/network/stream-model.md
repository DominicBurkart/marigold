# Stream model for servers

Status: design. Proposed syntax; none of it parses today.

## Problem

Issue #499 states six invariants that every extension keeps. A server breaks
two of them:

- **I3, total**: every source is finite. A listener never ends.
- **I5, fixed-size values**: every item is `Copy` with a size known at
  compile time. A request body has a variable length.

The decision taken is to keep both guarantees per request, not to drop them.

## Amended invariants

These apply to programs with an unbounded source. Programs without one keep
I1 to I6 as they are, and `marigold analyze` prints the same lines for them.

- **I3′, total per request.** A source is finite or declared unbounded. Only
  listeners are unbounded. Every stage between an unbounded source and its
  sink does bounded work per item, and every item is answered or dropped
  within a declared deadline.
- **I5′, bounded values.** Every item has a maximum size known at compile
  time. Items need not be `Copy` (gap 12). Input larger than the bound is
  rejected before it becomes an item.
- **I7, bounded concurrency.** An unbounded source has a declared limit on
  items in flight. Program space is that limit times the space per request.

## Unbounded sources (gap 21)

A source is unbounded only if its declaration says so. `http.serve`,
`grpc.serve`, `tcp.listen` and `quic.listen` are. Stages that collect their
input (`fold`, `keep_first_n`, `permutations`, `combinations`) are a compile
error directly on an unbounded stream:

```text
error: `fold` collects its input, and `http.serve` never ends
  = help: fold within a request, or use `scan`
```

## Request context (gap 22)

An item that comes from a request-response source carries a context the user
does not see: the request's identity, its deadline and its cancellation
state. Stages pass it along. The `respond` sink uses it to answer the right
request.

Rules:

- `map`, `filter_map` and `scan` keep the context.
- `filter`, or `filter_map` returning nothing, would leave a request
  unanswered. On a request stream it is a compile error unless the stage
  names the response: `filter(is_allowed, else=http.forbidden)`.
- Stages that produce several items from one (`flatten`) are allowed only
  when the sink accepts a streamed response.
- Every request stream must end in a sink that answers. A request stream
  that ends in `return` or `write_file` is a compile error.

## Limits, timeouts and backpressure (gaps 27 and 28)

The source declares them; defaults exist so the short form is safe.

```marigold
http.serve(":8080", max_in_flight=1024, timeout=30s)
```

- `max_in_flight`: requests being processed at once. When reached, the
  listener stops accepting; it does not queue without bound.
- `timeout`: the deadline for one request. When it passes, stages for that
  request are cancelled and the sink answers with the protocol's timeout
  response.
- A stage that performs I/O takes its own limits:
  `.fetch(call, concurrency=16, timeout=2s)`.

## Shutdown (gap 29)

On SIGTERM or SIGINT the listener stops accepting, requests in flight run to
their deadline, and then the program exits. `shutdown_grace=10s` on the source
shortens the wait. The exit status is 0 if every request in flight finished.

## Analysis (gaps 34 and 35)

For a program with an unbounded source, `marigold analyze` reports per
request:

```json
{
  "streams": [
    {
      "description": "http.serve(...).map(greet).respond(json)",
      "cardinality": "unbounded",
      "request_time": "O(1)",
      "request_space_bytes": 4288,
      "max_in_flight": 1024,
      "program_space_bytes": 4390912
    }
  ]
}
```

`request_space_bytes` is the sum of the maximum sizes of the items alive at
once for one request. This needs the size accounting asked for in #501.

New keys are added; no existing key changes meaning. Whether a new
`Cardinality` variant is a breaking change depends on the decision in #552.

## Dependencies on open design issues

- #502 S1 `scan`, S3 `chunks`, S5 `flatten`: framing is written with them.
- #499: this document amends its invariants; #499 itself is not edited.
- #500 and #501: the analyzer changes this builds on.

## Open questions

1. Is the compile error for `filter` on a request stream right, or should a
   dropped request get a default response (for HTTP, 404)?
2. Are the defaults right: `max_in_flight=1024`, `timeout=30s`,
   `shutdown_grace=30s`?
3. Should a program be allowed more than one unbounded source (two
   listeners)? Proposed: yes; each has its own limits.
