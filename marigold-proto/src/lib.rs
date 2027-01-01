//! Protocol cores for Marigold's network stack.
//!
//! Everything here is synchronous and does no I/O: events go in, decisions
//! come out. The async runtime around these types is tested; the types
//! themselves are model checked with Kani (`cargo kani -p marigold-proto`).
//! See `docs/testing/verification.md`.

#![no_std]

pub mod admission;
pub mod request;
