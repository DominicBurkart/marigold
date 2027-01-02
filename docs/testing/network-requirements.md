# Requirements on the network design

Status: proposed to the network design
([#560](https://github.com/DominicBurkart/marigold/issues/560)). Nothing here
changes milestone M1 as it is being built.

## Transport ([#559](https://github.com/DominicBurkart/marigold/issues/559))

- **R1.** All effects go through the `Runtime` trait
  ([simulation.md](simulation.md)). No direct spawn, clock, entropy or CPU
  count in generated code or the library.
- **R2.** Every `std.net` intrinsic has a `sim` implementation, and
  `std.net.memory` is the first. R1 and R2 do not block merging the open
  runtime pull requests; both are required before the first release that ships
  `std.net` (owner decision, 2027-01-02, [#566][decision]).
- **R3.** TLS runs for real over the memory duplex, with seeded entropy and
  the virtual clock. QUIC is wired through quinn's runtime and UDP socket
  traits so that it runs under `sim` too.

## Stream model ([#556](https://github.com/DominicBurkart/marigold/issues/556))

- **R4.** Admission and the request lifecycle are the state machines in
  `marigold-proto`. The runtime reports lifecycle events through
  `instrument.rs`.
- **R5.** `max_in_flight`, `timeout` and `shutdown_grace` can be read by the
  analyzer and the test runner.
- **R6.** Shutdown is an event that a signal raises, so `sim` can raise it.
- **R7.** `filter` on a request stream is a compile error. A default 404 hides
  bugs (owner decision, 2027-01-02, [#556][filter]).

## Language gaps ([#555](https://github.com/DominicBurkart/marigold/issues/555))

- **R8.** Add gaps 41 to 48 below, and make gap 38 a gate on M3.
- **R9.** Gap 4 is total and checked by design. A Rust trait is enough for R1
  at M3; the Marigold `interface` form (gap 8) can stay in M5.

| Gap | Feature | Step |
| --- | --- | --- |
| 41 | `test` blocks and `marigold test` | V1 |
| 42 | assertion sinks | V1 |
| 43 | `any(T)` generators | V1 |
| 44 | model-based properties | V2 |
| 45 | `under sim(...)` | V2 |
| 46 | `load` and `soak` | V3 |
| 47 | `requires`, `ensures`, `invariant` | V5 |
| 48 | `emit --lean` | V5 |

## Capabilities ([#554](https://github.com/DominicBurkart/marigold/issues/554))

- **R10.** A capability is an interface; the target or the test supplies the
  provider.
- **R11.** Inference is a pure function with a ledger entry for soundness.

## HTTP and JSON ([#557](https://github.com/DominicBurkart/marigold/issues/557))

- **R12.** Dropped for the first release: keep `hyper` (owner decision,
  2027-01-02, [#566][decision]). Marigold's own codec is M6, as a sans-IO
  state machine in `marigold-proto`, written in the subset Aeneas accepts.
- **R13.** The conformance suite is a differential oracle, reused unchanged
  for the Marigold codec in M6.
- **R14.** Size limits are typed bounds, enforced before buffering.

## gRPC ([#558](https://github.com/DominicBurkart/marigold/issues/558))

- **R15.** HTTP/2 flow-control windows and stream states are pure state
  machines. Using the `h2` crate or not is decided in M7.

## Exit gates ([#560](https://github.com/DominicBurkart/marigold/issues/560))

From M3, each milestone also needs a `sim` test, ledger entries at a stated
level, and from M4 a load baseline.

[decision]: https://github.com/DominicBurkart/marigold/issues/566
[filter]: https://github.com/DominicBurkart/marigold/issues/556
