//! Messages with what Kafka knows about them.

use std::fmt;
use std::sync::Arc;

use serde::Serialize;

use super::Error;

/// A message header.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Header {
    /// The name.
    pub key: String,
    /// The value, which may be null.
    pub value: Option<Vec<u8>>,
}

/// Stores the offsets of a consumer. Holding one keeps the consumer in its group.
pub(super) trait Store: Send + Sync {
    fn store(&self, topic: &str, partition: i32, offset: i64) -> Result<(), Error>;
}

/// A consumed item with the message it came from.
#[derive(Clone)]
pub struct Record<V> {
    /// The decoded payload.
    pub value: V,
    /// The message's key.
    pub key: Option<Vec<u8>>,
    /// The message's headers, in order.
    pub headers: Vec<Header>,
    /// The topic.
    pub topic: String,
    /// The partition.
    pub partition: i32,
    /// The offset within the partition.
    pub offset: i64,
    /// Milliseconds since the Unix epoch, if the message has a timestamp.
    pub timestamp: Option<i64>,
    /// Whether the payload was null.
    pub tombstone: bool,
    pub(super) store: Option<Arc<dyn Store>>,
}

impl<V> Record<V> {
    /// Mark this message, and every earlier one of its partition, as processed, so that the
    /// group does not get them again. The offset is committed shortly afterwards, and when
    /// the consumer closes. Only for a consumer with [`Commit::Manual`](super::Commit).
    pub fn commit(&self) -> Result<(), Error> {
        match &self.store {
            Some(store) => store.store(&self.topic, self.partition, self.offset),
            None => Err(Error::Commit(
                "only a consumer with manual commits lets records be committed".to_string(),
            )),
        }
    }
}

impl<V: fmt::Debug> fmt::Debug for Record<V> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Record")
            .field("topic", &self.topic)
            .field("partition", &self.partition)
            .field("offset", &self.offset)
            .field("timestamp", &self.timestamp)
            .field("key", &self.key)
            .field("headers", &self.headers)
            .field("tombstone", &self.tombstone)
            .field("value", &self.value)
            .finish()
    }
}

impl<V: PartialEq> PartialEq for Record<V> {
    fn eq(&self, other: &Self) -> bool {
        self.value == other.value
            && self.key == other.key
            && self.headers == other.headers
            && self.topic == other.topic
            && self.partition == other.partition
            && self.offset == other.offset
            && self.timestamp == other.timestamp
            && self.tombstone == other.tombstone
    }
}

/// A message to produce.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Outgoing<V> {
    /// What is encoded as the payload.
    pub value: V,
    /// The key, which also chooses the partition.
    pub key: Option<Vec<u8>>,
    /// The headers.
    pub headers: Vec<Header>,
    /// The partition, if the key should not choose it.
    pub partition: Option<i32>,
    /// Send a null payload instead of `value`.
    pub tombstone: bool,
}

impl<V> Outgoing<V> {
    /// A message holding `value`, without a key or headers.
    pub fn new(value: V) -> Self {
        Outgoing {
            value,
            key: None,
            headers: Vec::new(),
            partition: None,
            tombstone: false,
        }
    }

    /// Set the key.
    pub fn key(mut self, key: impl Into<Vec<u8>>) -> Self {
        self.key = Some(key.into());
        self
    }

    /// Add a header.
    pub fn header(mut self, key: impl Into<String>, value: impl Into<Vec<u8>>) -> Self {
        self.headers.push(Header {
            key: key.into(),
            value: Some(value.into()),
        });
        self
    }
}

/// What a sink accepts: a value, an [`Outgoing`] message, or a consumed [`Record`], whose
/// key and headers are kept.
pub trait IntoOutgoing {
    /// What the codec encodes.
    type Value;

    /// The message to send.
    fn into_outgoing(self) -> Outgoing<Self::Value>;
}

impl<T: Serialize> IntoOutgoing for T {
    type Value = T;

    fn into_outgoing(self) -> Outgoing<T> {
        Outgoing::new(self)
    }
}

impl<V> IntoOutgoing for Outgoing<V> {
    type Value = V;

    fn into_outgoing(self) -> Outgoing<V> {
        self
    }
}

impl<V> IntoOutgoing for Record<V> {
    type Value = V;

    fn into_outgoing(self) -> Outgoing<V> {
        Outgoing {
            value: self.value,
            key: self.key,
            headers: self.headers,
            partition: None,
            tombstone: self.tombstone,
        }
    }
}
