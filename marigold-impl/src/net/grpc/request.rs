//! Request items and the handles that answer them.

use std::collections::HashMap;
use std::fmt;
use std::ops::Deref;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{LazyLock, Mutex, MutexGuard, PoisonError};

use serde::{Serialize, Serializer};

use crate::protobuf::{Field, Message};
use tokio::sync::oneshot;
use tonic::codegen::Bytes;
use tonic::{Code, Status};

type Answer = Result<Bytes, Status>;

/// The calls waiting for an answer. A handle is a number into this table so that request
/// items stay `Copy`, which stages such as `filter` require.
static PENDING: LazyLock<Mutex<HashMap<u64, oneshot::Sender<Answer>>>> =
    LazyLock::new(Default::default);
static NEXT: AtomicU64 = AtomicU64::new(1);

fn pending() -> MutexGuard<'static, HashMap<u64, oneshot::Sender<Answer>>> {
    PENDING.lock().unwrap_or_else(PoisonError::into_inner)
}

/// A request message together with the handle that answers its call.
///
/// It dereferences to the message, and serializes as the message, so sinks such as
/// `write_file` write the message alone.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Request<T> {
    pub message: T,
    pub reply: ReplyHandle,
}

impl<T> Deref for Request<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.message
    }
}

impl<T: Serialize> Serialize for Request<T> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.message.serialize(serializer)
    }
}

/// It is sent on as the message, with the same field numbers.
impl<T: Message> Message for Request<T> {
    const FIELDS: &'static [Field] = T::FIELDS;
}

/// Answers one call, once. Copies refer to the same call.
///
/// A server that acknowledges requests by itself has no call left to answer, and its
/// handles report [`ReplyError::Closed`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ReplyHandle(u64);

/// Why a reply was not delivered.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum ReplyError {
    /// The call has been answered, has timed out or was cancelled by its caller.
    Closed,
    /// The reply is not a protobuf message.
    Encode(crate::protobuf::Error),
}

impl fmt::Display for ReplyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ReplyError::Closed => f.write_str("the call is no longer waiting for a reply"),
            ReplyError::Encode(e) => write!(f, "could not encode the reply: {e}"),
        }
    }
}

impl std::error::Error for ReplyError {}

impl ReplyHandle {
    /// A handle for a call that has already been answered.
    pub(super) const CLOSED: ReplyHandle = ReplyHandle(0);

    /// Answer the call with `message` and status `OK`. If the message cannot be encoded,
    /// the call fails with `INTERNAL`.
    pub fn send<R: Message + Serialize + ?Sized>(self, message: &R) -> Result<(), ReplyError> {
        match crate::protobuf::to_vec(message) {
            Ok(bytes) => self.answer(Ok(bytes.into())),
            Err(error) => {
                // The detail stays on this side; the caller learns only that it failed.
                let _ = self.answer(Err(Status::internal("could not encode the reply")));
                Err(ReplyError::Encode(error))
            }
        }
    }

    /// Fail the call with a status.
    pub fn fail(self, code: Code, message: impl Into<String>) -> Result<(), ReplyError> {
        self.answer(Err(Status::new(code, message)))
    }

    fn answer(self, answer: Answer) -> Result<(), ReplyError> {
        let sender = pending().remove(&self.0).ok_or(ReplyError::Closed)?;
        sender.send(answer).map_err(|_| ReplyError::Closed)
    }
}

/// The server's side of a pending call. Dropping it forgets the call.
pub(super) struct Pending {
    pub handle: ReplyHandle,
    pub answer: oneshot::Receiver<Answer>,
}

impl Pending {
    pub(super) fn new() -> Pending {
        let (sender, answer) = oneshot::channel();
        let id = NEXT.fetch_add(1, Ordering::Relaxed);
        pending().insert(id, sender);
        Pending {
            handle: ReplyHandle(id),
            answer,
        }
    }
}

impl Drop for Pending {
    fn drop(&mut self) {
        pending().remove(&self.handle.0);
    }
}
