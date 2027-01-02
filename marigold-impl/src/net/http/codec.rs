//! The payload formats: raw bytes, CSV with a header row, and JSON.

use futures::stream::{self, Stream, StreamExt};
use serde::de::DeserializeOwned;
use serde::Serialize;

use crate::json::{encode_line, Element, Elements, Framing};

/// Every record of a CSV document, or the first failure.
pub(super) async fn decode_csv<T>(body: &[u8]) -> Result<Vec<T>, String>
where
    T: DeserializeOwned + Send + 'static,
{
    let mut records = csv_async::AsyncDeserializer::from_reader(body).into_deserialize::<T>();
    let mut items = Vec::new();
    while let Some(record) = records.next().await {
        items.push(record.map_err(|e| format!("invalid CSV: {e}"))?);
    }
    Ok(items)
}

/// One JSON value.
pub(super) fn decode_json<T: DeserializeOwned>(body: &[u8]) -> Result<T, String> {
    let element = Element {
        position: 1,
        bytes: body,
    };
    element.decode().map_err(|e| e.to_string())
}

/// The elements of a top-level JSON array, or else the single value. `limit` bounds each
/// element.
pub(super) async fn decode_json_records<T: DeserializeOwned>(
    body: &[u8],
    limit: usize,
) -> Result<Vec<T>, String> {
    if body.iter().find(|byte| !byte.is_ascii_whitespace()) != Some(&b'[') {
        return decode_json(body).map(|item| vec![item]);
    }
    let mut elements =
        Elements::new(body, Framing::array_at::<String>([])).max_element_bytes(limit);
    let mut items = Vec::new();
    while let Some(element) = elements.next().await {
        let item = element.and_then(|element| element.decode());
        items.push(item.map_err(|e| e.to_string())?);
    }
    Ok(items)
}

/// Append one value as JSON.
pub(super) fn encode_value<T: Serialize>(item: &T, out: &mut Vec<u8>) -> Result<(), String> {
    encode_line(item, out).map_err(|e| format!("could not write JSON: {e}"))?;
    out.pop();
    Ok(())
}

/// The bytes of every item of a batch, unchanged and with nothing between them.
pub(super) fn encode_raw<S, T>(batches: S) -> impl Stream<Item = Result<Vec<u8>, String>>
where
    S: Stream<Item = Vec<T>>,
    T: AsRef<[u8]>,
{
    batches.map(|batch| {
        let mut chunk = Vec::new();
        for item in &batch {
            chunk.extend_from_slice(item.as_ref());
        }
        Ok(chunk)
    })
}

/// One chunk of CSV per batch of items. The header row precedes the first record.
pub(super) fn encode_csv<S, T>(batches: S) -> impl Stream<Item = Result<Vec<u8>, String>>
where
    S: Stream<Item = Vec<T>>,
    T: Serialize,
{
    let mut header_written = false;
    batches.then(move |batch| {
        let write_header = !header_written && !batch.is_empty();
        header_written |= !batch.is_empty();
        async move {
            let error = |e: &dyn std::fmt::Display| format!("could not write CSV: {e}");
            let mut serializer = csv_async::AsyncWriterBuilder::new()
                .has_headers(write_header)
                .create_serializer(Vec::new());
            for item in batch {
                serializer.serialize(item).await.map_err(|e| error(&e))?;
            }
            serializer.into_inner().await.map_err(|e| error(&e))
        }
    })
}

/// The chunks of one JSON array holding every item of every batch.
pub(super) fn encode_json<S, T>(batches: S) -> impl Stream<Item = Result<Vec<u8>, String>>
where
    S: Stream<Item = Vec<T>>,
    T: Serialize,
{
    // `None` marks the end of the items, so that the array can be closed.
    batches
        .map(Some)
        .chain(stream::iter([None]))
        .scan(false, |opened, batch| {
            let chunk = match batch {
                Some(batch) => batch.iter().try_fold(Vec::new(), |mut chunk, item| {
                    chunk.push(if *opened { b',' } else { b'[' });
                    *opened = true;
                    encode_value(item, &mut chunk).map(|()| chunk)
                }),
                None if *opened => Ok(b"]".to_vec()),
                None => Ok(b"[]".to_vec()),
            };
            futures::future::ready(Some(chunk))
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Debug, PartialEq, serde::Deserialize, Serialize)]
    struct Row {
        a: u32,
        b: String,
    }

    fn row(a: u32, b: &str) -> Row {
        Row { a, b: b.into() }
    }

    async fn joined<S>(chunks: S) -> String
    where
        S: Stream<Item = Result<Vec<u8>, String>>,
    {
        let chunks: Vec<_> = chunks.map(Result::unwrap).collect().await;
        String::from_utf8(chunks.concat()).unwrap()
    }

    #[tokio::test]
    async fn json_arrays_and_single_values() {
        assert_eq!(
            decode_json_records::<Row>(br#" [{"a":1,"b":"x"},{"a":2,"b":"y"}] "#, 64).await,
            Ok(vec![row(1, "x"), row(2, "y")])
        );
        assert_eq!(
            decode_json_records::<Row>(br#"{"a":1,"b":"x"}"#, 64).await,
            Ok(vec![row(1, "x")])
        );
        assert_eq!(decode_json_records::<u32>(b"[]", 64).await, Ok(vec![]));
        for bad in ["", "[1,", "[1,\"x\"]", "[1] 2", "nope"] {
            let decoded = decode_json_records::<u32>(bad.as_bytes(), 64).await;
            assert!(decoded.is_err(), "{bad:?}");
        }
    }

    #[tokio::test]
    async fn csv_records() {
        assert_eq!(
            decode_csv::<Row>(b"a,b\n1,x\n2,y\n").await,
            Ok(vec![row(1, "x"), row(2, "y")])
        );
        assert_eq!(decode_csv::<Row>(b"").await, Ok(vec![]));
        assert!(decode_csv::<Row>(b"a,b\n1,x\nno,y\n").await.is_err());
    }

    #[tokio::test]
    async fn json_encoding_produces_one_array() {
        for (batches, expected) in [
            (vec![], "[]"),
            (vec![vec![1]], "[1]"),
            (vec![vec![1, 2], vec![3]], "[1,2,3]"),
        ] {
            assert_eq!(joined(encode_json(stream::iter(batches))).await, expected);
        }
    }

    #[tokio::test]
    async fn csv_encoding_writes_one_header() {
        let batches = stream::iter([vec![row(1, "x")], vec![row(2, "y")]]);
        assert_eq!(joined(encode_csv(batches)).await, "a,b\n1,x\n2,y\n");
    }
}
