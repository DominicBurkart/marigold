//! How payload bytes become items, and items payload bytes. Codecs know nothing about
//! Kafka.

/// Turns the payload of one message into items. A payload may hold any number of items.
pub trait Decode: Send + Sync + 'static {
    /// What is decoded.
    type Item: Send + 'static;

    /// The items of a payload. `None` is a null payload, which Kafka uses as a tombstone.
    fn decode(&self, payload: Option<&[u8]>) -> Vec<Result<Self::Item, String>>;
}

/// Turns items into the payload of one message.
pub trait Encode<T>: Send {
    /// The payload which holds `items`. The sink passes one item at a time.
    fn encode(&self, items: &[&T]) -> Result<Vec<u8>, String>;
}

/// The payload as it is: arbitrary bytes. A null payload decodes to no bytes; see
/// [`Record::tombstone`](super::Record::tombstone).
#[derive(Debug, Clone, Copy, Default)]
pub struct Bytes;

impl Decode for Bytes {
    type Item = Vec<u8>;

    fn decode(&self, payload: Option<&[u8]>) -> Vec<Result<Vec<u8>, String>> {
        vec![Ok(payload.unwrap_or_default().to_vec())]
    }
}

impl<T: AsRef<[u8]>> Encode<T> for Bytes {
    fn encode(&self, items: &[&T]) -> Result<Vec<u8>, String> {
        match items {
            [item] => Ok((*item).as_ref().to_vec()),
            _ => Err("a message of bytes holds exactly one item".to_string()),
        }
    }
}
