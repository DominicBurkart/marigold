//! Bounded admission: the `max_in_flight` limit of an unbounded source.

use core::num::NonZeroU32;

/// The limit is reached; the listener must stop accepting.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Full;

/// Counts requests in flight against a fixed maximum.
///
/// Slots are taken and returned only by [`Request`](crate::request::Request),
/// which returns its slot exactly once.
#[derive(Debug)]
pub struct Admission {
    // A plain integer, so the Lean translation has no opaque `NonZeroU32`.
    max: u32,
    in_flight: u32,
}

impl Admission {
    pub const fn new(max: NonZeroU32) -> Self {
        Self {
            max: max.get(),
            in_flight: 0,
        }
    }

    pub const fn in_flight(&self) -> u32 {
        self.in_flight
    }

    pub const fn max(&self) -> u32 {
        self.max
    }

    pub(crate) fn acquire(&mut self) -> Result<(), Full> {
        if self.in_flight >= self.max {
            return Err(Full);
        }
        self.in_flight = self.in_flight.saturating_add(1);
        Ok(())
    }

    pub(crate) fn release(&mut self) {
        self.in_flight = self.in_flight.saturating_sub(1);
    }
}
