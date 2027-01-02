# Marigold testing and verification

Status: design, except where a document says something is implemented.

Marigold is becoming a server language ([#560][560]). This directory says how
programs and the compiler are tested, and which properties are proven.

## Goals

1. Property, simulation, load and soak tests are part of the language.
2. The core invariants of the network stack are checked by a model checker or
   a proof assistant, and each claim states which.

## Documents

- [test-semantics.md](test-semantics.md): `test` blocks, assertion sinks,
  generators, contracts.
- [simulation.md](simulation.md): the effect boundary, deterministic
  simulation, monitors and faults.
- [load-soak.md](load-soak.md): load and soak tests.
- [verification.md](verification.md): what Kani, Aeneas and Lean each prove.
- [network-requirements.md](network-requirements.md): what the network design
  has to change.

## Levels of assurance

Every entry in `tests/invariants.toml` should be read with its level. Nothing
is called verified without one.

| Level | Meaning |
| --- | --- |
| tested | example tests |
| property | generated inputs |
| simulated | explored schedules and faults under `sim` |
| bounded | Kani: every input up to a stated bound |
| proven | Lean: every input |

## Track

The V steps run alongside the network milestones M0 to M8.

<!-- markdownlint-disable MD013 -->

| Step | With | Content |
| --- | --- | --- |
| V0 | M0 | these documents and the requirements on the network design |
| V1 | M1, M2 | `test`, `expect_*`, `any(T)`, `marigold test`; Kani in CI; the first Lean proof ([#467][467]) |
| V2 | before `std.net` ships | `Runtime` trait, `sim`, memory transport, monitors; lifecycle and admission proofs |
| V3 | M4 | codec proofs and fuzzing; `load` and `soak`; space-bound oracle |
| V4 | M5 | TLS and QUIC faults under `sim` |
| V5 | M6 | contracts; `emit --lean`; codec proofs on Marigold source |
| V6 | M7, M8 | HTTP/2 cores, checker soundness, assurance report |

<!-- markdownlint-enable MD013 -->

[467]: https://github.com/DominicBurkart/marigold/issues/467
[560]: https://github.com/DominicBurkart/marigold/issues/560
