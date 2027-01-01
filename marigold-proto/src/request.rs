//! The life of one request: admitted, then ended exactly once.
//!
//! Time is a `u64` tick count supplied by the caller, so that a virtual clock
//! and a real one drive the same code.

use crate::admission::{Admission, Full};

/// How a request ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    Responded,
    TimedOut,
    Cancelled,
    Failed,
}

/// Something that happened to a running request.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Event {
    /// The pipeline produced a response at `now`.
    Respond { now: u64 },
    /// The pipeline failed at `now`.
    Fail { now: u64 },
    /// The peer went away or the server is shutting down.
    Cancel,
    /// The clock reached `now`.
    Tick { now: u64 },
}

/// A request holding one admission slot until it ends.
///
/// Every event must be handled with the [`Admission`] that admitted the
/// request; use one `Admission` per listener.
#[derive(Debug)]
pub struct Request {
    deadline: u64,
    outcome: Option<Outcome>,
}

impl Request {
    /// Takes a slot, or returns [`Full`] and changes nothing.
    pub fn admit(admission: &mut Admission, now: u64, timeout: u64) -> Result<Self, Full> {
        admission.acquire()?;
        Ok(Self {
            deadline: now.saturating_add(timeout),
            outcome: None,
        })
    }

    pub const fn deadline(&self) -> u64 {
        self.deadline
    }

    /// `None` while the request is running.
    pub const fn outcome(&self) -> Option<Outcome> {
        self.outcome
    }

    /// Applies one event. Returns the outcome only for the event that ends the
    /// request; that call also returns the slot. Later events do nothing.
    ///
    /// A response or failure at or after the deadline is a time-out.
    pub fn handle(&mut self, admission: &mut Admission, event: Event) -> Option<Outcome> {
        if self.outcome.is_some() {
            return None;
        }
        let outcome = match event {
            Event::Respond { now } => self.unless_late(now, Outcome::Responded),
            Event::Fail { now } => self.unless_late(now, Outcome::Failed),
            Event::Cancel => Outcome::Cancelled,
            Event::Tick { now } if now >= self.deadline => Outcome::TimedOut,
            Event::Tick { .. } => return None,
        };
        self.outcome = Some(outcome);
        admission.release();
        Some(outcome)
    }

    fn unless_late(&self, now: u64, on_time: Outcome) -> Outcome {
        if now >= self.deadline {
            Outcome::TimedOut
        } else {
            on_time
        }
    }
}

#[cfg(kani)]
mod proofs {
    use super::*;
    use core::num::NonZeroU32;

    fn any_event() -> Event {
        match kani::any::<u8>() {
            0 => Event::Respond { now: kani::any() },
            1 => Event::Fail { now: kani::any() },
            2 => Event::Cancel,
            _ => Event::Tick { now: kani::any() },
        }
    }

    /// For every limit, and every sequence of six admissions or events over
    /// three requests: the count in flight equals the number of running
    /// requests, never exceeds the limit, and admission fails only when full.
    #[kani::proof]
    #[kani::unwind(7)]
    fn in_flight_counts_running_requests_and_is_bounded() {
        let max: NonZeroU32 = kani::any();
        let mut admission = Admission::new(max);
        let mut requests: [Option<Request>; 3] = [None, None, None];
        for _ in 0..6 {
            let index: usize = kani::any();
            kani::assume(index < requests.len());
            let running = count_running(&requests);
            if let Some(slot) = requests.get_mut(index) {
                match slot {
                    // An ended request may still receive events.
                    Some(request) if request.outcome().is_none() || kani::any() => {
                        request.handle(&mut admission, any_event());
                    }
                    _ => match Request::admit(&mut admission, kani::any(), kani::any()) {
                        Ok(request) => *slot = Some(request),
                        Err(Full) => assert!(running == max.get()),
                    },
                }
            }
            assert!(admission.in_flight() == count_running(&requests));
            assert!(admission.in_flight() <= max.get());
        }
    }

    // No iterator adapters: CBMC unwinds their inner loops on every step.
    fn count_running(requests: &[Option<Request>; 3]) -> u32 {
        let [a, b, c] = requests;
        let running = |slot: &Option<Request>| {
            u32::from(slot.as_ref().is_some_and(|r| r.outcome().is_none()))
        };
        running(a)
            .saturating_add(running(b))
            .saturating_add(running(c))
    }

    /// Any two events: at most one ends the request, and the outcome and the
    /// slot count do not change after it ends.
    #[kani::proof]
    fn a_request_ends_at_most_once() {
        let mut admission = Admission::new(NonZeroU32::MIN);
        let Ok(mut request) = Request::admit(&mut admission, kani::any(), kani::any()) else {
            unreachable!()
        };
        let first = request.handle(&mut admission, any_event());
        let settled = request.outcome();
        let second = request.handle(&mut admission, any_event());
        assert!(first.is_none() || second.is_none());
        assert!(first == settled);
        assert!(settled.is_none() || request.outcome() == settled);
        assert!((admission.in_flight() == 0) == request.outcome().is_some());
    }

    /// No response is delivered at or after the deadline.
    #[kani::proof]
    fn no_response_after_the_deadline() {
        let mut admission = Admission::new(NonZeroU32::MIN);
        let Ok(mut request) = Request::admit(&mut admission, kani::any(), kani::any()) else {
            unreachable!()
        };
        let now: u64 = kani::any();
        let outcome = request.handle(&mut admission, Event::Respond { now });
        assert!((outcome == Some(Outcome::Responded)) == (now < request.deadline()));
    }
}
