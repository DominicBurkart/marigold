# Load and soak tests

Status: design (V3). Proposed syntax; none of it parses today.

```marigold
load "greet holds p99" against app {
  arrive(poisson(2000/s), for=60s).map(make_request)
    .expect_latency(p99 < 50ms).expect_errors(== 0)
}

soak "greet does not grow" against app {
  arrive(constant(200/s), for=6h).map(make_request)
    .expect_space(<= analyzed).expect_no_growth(handles)
}
```

`arrive` is a finite source: rate times duration. So the countability and
totality invariants of
[#499](https://github.com/DominicBurkart/marigold/issues/499) still hold and
`marigold analyze` can report a load test's size.

## Two modes from one source

| Mode | Time | When it runs |
| --- | --- | --- |
| `sim` | virtual | every pull request, required |
| real sockets | wall clock | nightly, never required |

The `sim` mode tests shedding, backpressure, timeouts and shutdown, and gives
the same result every time. The real mode measures performance. It is not a
required check because wall-clock assertions have flaked here before
([#396](https://github.com/DominicBurkart/marigold/issues/396),
[#510](https://github.com/DominicBurkart/marigold/issues/510),
[#543](https://github.com/DominicBurkart/marigold/issues/543)).

Latency is measured from each request's intended start time, so a stalled
server cannot slow the load generator and hide the stall.

## The static bound is a tested claim

The stream model has `marigold analyze` report `program_space_bytes`. A soak
test compares it with measured memory, as `tests/src/oracle.rs` compares
predicted and actual item counts. A program that exceeds its reported bound is
a bug in the analyzer or the runtime.
