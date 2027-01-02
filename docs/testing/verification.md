# Formal verification

Status: plan. `marigold-proto` holds the first network cores, with Kani
harnesses. The first Lean proof, for `falling_factorial_u64`, is in
[`tests/proofs/lean`](../../tests/proofs/lean/README.md). Nothing about the
network cores is proven in Lean yet, and no CI job builds the Lean project.

## Tools

<!-- markdownlint-disable MD013 -->

| Tool | Gives | Limits |
| --- | --- | --- |
| Kani | every input up to a bound, on the compiled Rust: panics, overflow, assertions | bounded; no threads or async executors in practice |
| Aeneas and Lean | every input, any size | safe, sequential Rust only; translation is trusted |
| shuttle, loom | thread interleavings | tests, not proof |
| `sim` | schedules and faults across the whole program | tests, not proof |

<!-- markdownlint-enable MD013 -->

Kani comes first on every core: a harness is cheap, needs no translation and
accepts any sequential Rust. A Lean proof is added where the claim must hold
at every size. A Kani harness stays after the Lean proof, because it checks
the code rustc compiles and Lean checks a translation of it.

## Shape of the code

Nothing is proven about tokio tasks. Each target is a pure, synchronous,
"sans-IO" core: bytes and events in, decisions out. The async shell around it
is tested under `sim`. Cores live in `marigold-proto`, which has no runtime
dependency and forbids unsafe code.

## Running the model checks

```sh
cargo install --locked kani-verifier --version 0.68.0
cargo kani setup
cargo kani -p marigold-proto
```

These do not run in CI yet. The session that wrote them may not create
workflow files, so a maintainer needs to add this as
`.github/workflows/verify.yaml`:

```yaml
name:                verify

on:                  [push]

env:
  CARGO_TERM_COLOR:  always

jobs:
  kani:
    name:            Kani
    runs-on:         ubuntu-latest
    timeout-minutes: 20
    steps:
    - uses:          actions/checkout@v4
    - uses:          dtolnay/rust-toolchain@stable
    - run:           cargo install --locked kani-verifier --version 0.68.0
    - run:           cargo kani setup
    - run:           cargo kani -p marigold-proto
```

## Targets

<!-- markdownlint-disable MD013 -->

| Target | Property | Tool | Step |
| --- | --- | --- | --- |
| Cardinality arithmetic ([#467](https://github.com/DominicBurkart/marigold/issues/467)) | exact, no truncation | Kani, Lean | V1 |
| Admission counter | in flight never exceeds the maximum; each admit has one release | Kani, Lean | V2 |
| Request lifecycle | one terminal outcome; nothing after it | Kani, Lean | V2 |
| `bytes[N]`, `list<T>[N]` | length at most `N`; no panic | Kani, Lean | V2 |
| Deadline arithmetic | no overflow; monotone | Kani | V2 |
| Framing | decode after encode is identity; total; oversize rejected before buffering; result independent of read boundaries | Kani, Lean | V3 |
| Marigold's own HTTP/1.1 parser | the framing properties; ambiguous framing rejected | Kani, Lean, cargo-fuzz, differential test with httparse | V5 |
| Bounded channels, cancellation, shutdown | no deadlock on acyclic graphs; shutdown ends within grace plus timeout | Lean, on a Rust reference model that is also `sim`'s trace oracle | V2 to V4 |
| Varints, base64, UTF-8, HPACK integers, HTTP/2 windows | round trip; total; no overflow | Kani, Lean | V5, V6 |
| Capability inference | includes every reachable intrinsic's capabilities | property tests, later Lean | V1, V6 |
| Checker | a checked program answers every request | Lean model of a core calculus | V6 |

<!-- markdownlint-enable MD013 -->

## Trusted, not verified

tokio, rustls, quinn, the operating system, rustc, Kani and CBMC, Charon and
Aeneas, and the bodies of `extern fn` functions (marked by the `foreign`
capability).

## Proof search

Statements are written and reviewed by a person. Proofs may come from any
source: a person, the `marigold-lean-prover` card, or a prover service.
Acceptance is `lake build` plus a check that no `sorry` or extra axiom is used,
as `.nanna/inchworm/gate.py` already does.

AlphaProof: as of 2027-01-01 I found no public tool or API for it, only a
[trusted tester programme][ap] and published results. Nothing here depends on
it. A better prover lowers the cost of a proof, not what has to be trusted.

## Toward proofs about Marigold itself

Marigold programs are total, bounded and free of aliasing, which is easier to
reason about than Rust. So the native expression language (gap 4 of
[#555](https://github.com/DominicBurkart/marigold/issues/555)) should have
bounded loops, no unbounded recursion, checked arithmetic and no panics. Then
the native standard library can be translated straight to Lean
(`marigold emit --lean`), and Aeneas is needed only for the Rust cores.

## Proposed ledger entries

<!-- markdownlint-disable MD013 -->

| id | statement |
| --- | --- |
| `net-admission-bounded` | requests in flight never exceed `max_in_flight`, and every admission is released exactly once |
| `net-request-one-outcome` | a request reaches exactly one of responded, timed out, cancelled or failed, and no later event changes it |
| `net-frame-roundtrip` | decoding an encoded frame returns it, however the bytes are split |
| `net-frame-bounded` | input over the declared maximum is rejected before it is buffered |

<!-- markdownlint-enable MD013 -->

<!-- markdownlint-disable MD013 -->

[ap]: https://leanprover-community.github.io/archive/stream/219941-Machine-Learning-for-Theorem-Proving/topic/AlphaProof.20trusted.20tester.20programme.20(discussion).html

<!-- markdownlint-enable MD013 -->
