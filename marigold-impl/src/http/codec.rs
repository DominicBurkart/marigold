//! The payload formats: raw bytes, CSV with a header row, and JSON.

use futures::stream::{self, Stream, StreamExt};
use serde::de::DeserializeOwned;
use serde::Serialize;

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

/// The elements of a top-level JSON array, or else the single top-level value.
pub(super) fn decode_json<T: DeserializeOwned>(body: &[u8]) -> Result<Vec<T>, String> {
    let is_array = body.iter().find(|byte| !byte.is_ascii_whitespace()) == Some(&b'[');
    if is_array {
        serde_json::from_slice(body)
    } else {
        serde_json::from_slice(body).map(|item| vec![item])
    }
    .map_err(|e| format!("invalid JSON: {e}"))
}

/// The bytes of every item of a batch, unchanged and with nothing between them.
pub(super) fn encode_raw<S, T>(batches: S) -> impl Stream<Item = Vec<u8>>
where
    S: Stream<Item = Vec<T>>,
    T: AsRef<[u8]>,
{
    batches.map(|batch| {
        let mut chunk = Vec::new();
        for item in &batch {
            chunk.extend_from_slice(item.as_ref());
        }
        chunk
    })
}

/// One chunk of CSV per batch of items. The header row precedes the first record.
pub(super) fn encode_csv<S, T>(batches: S) -> impl Stream<Item = Vec<u8>>
where
    S: Stream<Item = Vec<T>>,
    T: Serialize,
{
    let mut header_written = false;
    batches.then(move |batch| {
        let write_header = !header_written && !batch.is_empty();
        header_written |= !batch.is_empty();
        async move {
            let mut serializer = csv_async::AsyncWriterBuilder::new()
                .has_headers(write_header)
                .create_serializer(Vec::new());
            for item in batch {
                serializer
                    .serialize(item)
                    .await
                    .expect("could not write record to CSV");
            }
            serializer
                .into_inner()
                .await
                .expect("could not flush CSV writer")
        }
    })
}

/// The chunks of one JSON array holding every item of every batch.
pub(super) fn encode_json<S, T>(batches: S) -> impl Stream<Item = Vec<u8>>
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
                Some(batch) => {
                    let mut chunk = Vec::new();
                    for item in batch {
                        chunk.push(if *opened { b',' } else { b'[' });
                        *opened = true;
                        serde_json::to_writer(&mut chunk, &item)
                            .expect("could not write item to JSON");
                    }
                    chunk
                }
                None if *opened => b"]".to_vec(),
                None => b"[]".to_vec(),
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

    #[test]
    fn json_arrays_and_single_values() {
        assert_eq!(
            decode_json::<Row>(br#" [{"a":1,"b":"x"},{"a":2,"b":"y"}] "#),
            Ok(vec![row(1, "x"), row(2, "y")])
        );
        assert_eq!(
            decode_json::<Row>(br#"{"a":1,"b":"x"}"#),
            Ok(vec![row(1, "x")])
        );
        assert_eq!(decode_json::<u32>(b"[]"), Ok(vec![]));
        for bad in ["", "[1,", "[1,\"x\"]", "[1] 2", "nope"] {
            assert!(decode_json::<u32>(bad.as_bytes()).is_err(), "{bad:?}");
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
            let chunks: Vec<Vec<u8>> = encode_json(stream::iter(batches)).collect().await;
            assert_eq!(String::from_utf8(chunks.concat()).unwrap(), expected);
        }
    }

    #[tokio::test]
    async fn csv_encoding_writes_one_header() {
        let batches = stream::iter([vec![row(1, "x")], vec![row(2, "y")]]);
        let chunks: Vec<Vec<u8>> = encode_csv(batches).collect().await;
        assert_eq!(chunks.concat(), b"a,b\n1,x\n2,y\n");
    }
}
