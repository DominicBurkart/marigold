// Tests may panic.
#![allow(
    clippy::unwrap_used,
    clippy::indexing_slicing,
    clippy::arithmetic_side_effects
)]

use core::num::NonZeroU32;
use marigold_proto::admission::{Admission, Full};
use marigold_proto::request::{Event, Outcome, Request};
use proptest::prelude::*;

fn limit(n: u32) -> NonZeroU32 {
    NonZeroU32::new(n).unwrap_or(NonZeroU32::MIN)
}

#[test]
fn admission_stops_at_the_limit_and_resumes_after_an_end() {
    let mut admission = Admission::new(limit(2));
    let mut first = Request::admit(&mut admission, 0, 10).unwrap();
    let _second = Request::admit(&mut admission, 0, 10).unwrap();
    assert_eq!(Request::admit(&mut admission, 0, 10).unwrap_err(), Full);
    assert_eq!(admission.in_flight(), 2);

    assert_eq!(
        first.handle(&mut admission, Event::Respond { now: 1 }),
        Some(Outcome::Responded)
    );
    assert!(Request::admit(&mut admission, 1, 10).is_ok());
}

#[test]
fn the_deadline_turns_a_late_response_into_a_time_out() {
    let mut admission = Admission::new(limit(1));
    let mut request = Request::admit(&mut admission, 5, 10).unwrap();
    assert_eq!(
        request.handle(&mut admission, Event::Tick { now: 14 }),
        None
    );
    assert_eq!(
        request.handle(&mut admission, Event::Respond { now: 15 }),
        Some(Outcome::TimedOut)
    );
    assert_eq!(request.handle(&mut admission, Event::Cancel), None);
    assert_eq!(request.outcome(), Some(Outcome::TimedOut));
    assert_eq!(admission.in_flight(), 0);
}

#[test]
fn a_huge_timeout_saturates() {
    let mut admission = Admission::new(limit(1));
    let request = Request::admit(&mut admission, u64::MAX, u64::MAX).unwrap();
    assert_eq!(request.deadline(), u64::MAX);
}

fn event() -> impl Strategy<Value = Event> {
    prop_oneof![
        (0..100u64).prop_map(|now| Event::Respond { now }),
        (0..100u64).prop_map(|now| Event::Fail { now }),
        Just(Event::Cancel),
        (0..100u64).prop_map(|now| Event::Tick { now }),
    ]
}

proptest! {
    /// The Kani harness covers six steps; this covers long runs.
    #[test]
    fn in_flight_matches_running_requests(
        max in 1..8u32,
        steps in prop::collection::vec((any::<prop::sample::Index>(), event()), 0..200),
    ) {
        let mut admission = Admission::new(limit(max));
        let mut running: Vec<Request> = Vec::new();
        for (index, event) in steps {
            match Request::admit(&mut admission, 0, 50) {
                Ok(request) => running.push(request),
                Err(Full) => prop_assert_eq!(running.len(), max as usize),
            }
            let at = index.index(running.len());
            if running[at].handle(&mut admission, event).is_some() {
                running.remove(at);
            }
            prop_assert_eq!(admission.in_flight() as usize, running.len());
            prop_assert!(admission.in_flight() <= max);
        }
    }
}
