//! How payload bytes become items, and items payload bytes. Codecs know nothing about
//! Kafka. The formats here are thin adapters over Marigold's codecs: the JSON splitter,
//! the JSON:API reader and writer, and the protobuf, Parquet and Vortex modules.
//!
//! A payload is at most as large as `max_bytes`, which also bounds every element in it.
//! Parquet and Vortex payloads are compressed, so their rows can take much more memory
//! than the payload.

use std::future::{ready, Future};
use std::marker::PhantomData;

use futures::stream::StreamExt;
use serde::de::DeserializeOwned;
use serde::Serialize;

use crate::json::{encode_line, Element, Elements, Framing};
use crate::jsonapi::{DocumentReader, DocumentWriter};
#[cfg(feature = "protobuf")]
use crate::protobuf::Message;

/// Turns the payload of one message into items. A payload may hold any number of items.
pub trait Decode: Send + Sync + 'static {
    /// What is decoded.
    type Item: Send + 'static;

    /// The items of a payload. `None` is a null payload, which Kafka uses as a tombstone.
    /// Every format but [`Bytes`] makes an `Err` item of it.
    fn decode(
        &self,
        payload: Option<Vec<u8>>,
    ) -> impl Future<Output = Vec<Result<Self::Item, String>>> + Send;
}

/// Turns items into the payload of one message.
pub trait Encode<T>: Send {
    /// Whether one message can hold several items.
    const BATCHES: bool;

    /// The payload which holds `items`.
    fn encode<'a>(
        &'a self,
        items: &'a [&'a T],
    ) -> impl Future<Output = Result<Vec<u8>, String>> + Send + 'a;
}

/// The payload as it is: arbitrary bytes. A null payload decodes to no bytes; see
/// [`Record::tombstone`](super::Record::tombstone).
#[derive(Debug, Clone, Copy, Default)]
pub struct Bytes;

impl Decode for Bytes {
    type Item = Vec<u8>;

    fn decode(
        &self,
        payload: Option<Vec<u8>>,
    ) -> impl Future<Output = Vec<Result<Vec<u8>, String>>> + Send {
        ready(vec![Ok(payload.unwrap_or_default())])
    }
}

impl<T: AsRef<[u8]>> Encode<T> for Bytes {
    const BATCHES: bool = false;

    fn encode<'a>(
        &'a self,
        items: &'a [&'a T],
    ) -> impl Future<Output = Result<Vec<u8>, String>> + Send + 'a {
        ready(single("bytes", items).map(|item| item.as_ref().to_vec()))
    }
}

fn single<'a, T>(format: &str, items: &[&'a T]) -> Result<&'a T, String> {
    match items {
        [item] => Ok(item),
        _ => Err(format!("a {format} message holds exactly one item")),
    }
}

/// The payload of a message which has to have one.
fn present(payload: Option<Vec<u8>>) -> Result<Vec<u8>, String> {
    payload.ok_or_else(|| "the payload is null (a tombstone)".to_string())
}

macro_rules! format_types {
    ($($(#[$doc:meta])* $name:ident),+ $(,)?) => {$(
        $(#[$doc])*
        ///
        /// `T` is the type decoded. To encode, use the default, `()`: any serializable
        /// item is accepted.
        #[derive(Debug)]
        pub struct $name<T = ()>(PhantomData<fn() -> T>);

        impl<T> $name<T> {
            /// The format.
            pub fn new() -> Self {
                $name(PhantomData)
            }
        }

        impl<T> Default for $name<T> {
            fn default() -> Self {
                Self::new()
            }
        }
    )+};
}

format_types!(
    /// JSON. A payload is one value, or an array whose elements are the items. A batch is
    /// encoded as an array, a single item as a bare value.
    Json,
    /// [JSON Lines](https://jsonlines.org/): one item per line of the payload.
    Jsonl,
    /// CSV with a header row in every payload.
    Csv,
);

#[cfg(feature = "protobuf")]
format_types!(
    /// Protocol Buffers, as laid out by [`crate::protobuf`]. A message holds one item,
    /// which has to be a [`crate::protobuf::Message`]: its field numbers are explicit.
    Protobuf,
);

#[cfg(feature = "parquet")]
format_types!(
    /// A payload is a whole Parquet file, its pages compressed with Snappy.
    Parquet,
);

#[cfg(feature = "vortex")]
format_types!(
    /// A payload is a whole Vortex file.
    Vortex,
);

/// The elements of `payload`, split by the shared JSON splitter.
async fn elements<T: DeserializeOwned>(
    payload: Vec<u8>,
    framing: Framing,
) -> Vec<Result<T, String>> {
    let limit = payload.len().saturating_add(1);
    let mut elements = Elements::new(payload.as_slice(), framing).max_element_bytes(limit);
    let mut items = Vec::new();
    while let Some(element) = elements.next().await {
        let item = element.and_then(|element| element.decode());
        items.push(item.map_err(|e| e.to_string()));
    }
    items
}

impl<T: DeserializeOwned + Send + 'static> Decode for Json<T> {
    type Item = T;

    async fn decode(&self, payload: Option<Vec<u8>>) -> Vec<Result<T, String>> {
        let payload = match present(payload) {
            Ok(payload) => payload,
            Err(e) => return vec![Err(e)],
        };
        if payload.iter().find(|byte| !byte.is_ascii_whitespace()) == Some(&b'[') {
            return elements(payload, Framing::array_at::<String>([])).await;
        }
        let element = Element {
            position: 1,
            bytes: &payload,
        };
        vec![element.decode().map_err(|e| e.to_string())]
    }
}

impl<T: Serialize + Sync> Encode<T> for Json {
    const BATCHES: bool = true;

    fn encode<'a>(
        &'a self,
        items: &'a [&'a T],
    ) -> impl Future<Output = Result<Vec<u8>, String>> + Send + 'a {
        let payload = match items {
            [item] => serde_json::to_vec(item),
            _ => serde_json::to_vec(items),
        };
        ready(payload.map_err(|e| format!("could not write JSON: {e}")))
    }
}

impl<T: DeserializeOwned + Send + 'static> Decode for Jsonl<T> {
    type Item = T;

    async fn decode(&self, payload: Option<Vec<u8>>) -> Vec<Result<T, String>> {
        match present(payload) {
            Ok(payload) => elements(payload, Framing::Lines).await,
            Err(e) => vec![Err(e)],
        }
    }
}

impl<T: Serialize + Sync> Encode<T> for Jsonl {
    const BATCHES: bool = true;

    fn encode<'a>(
        &'a self,
        items: &'a [&'a T],
    ) -> impl Future<Output = Result<Vec<u8>, String>> + Send + 'a {
        let mut payload = Vec::new();
        let written = items
            .iter()
            .try_for_each(|item| encode_line(item, &mut payload));
        ready(
            written
                .map(|()| payload)
                .map_err(|e| format!("could not write JSON: {e}")),
        )
    }
}

impl<T: DeserializeOwned + Send + 'static> Decode for Csv<T> {
    type Item = T;

    async fn decode(&self, payload: Option<Vec<u8>>) -> Vec<Result<T, String>> {
        let payload = match present(payload) {
            Ok(payload) => payload,
            Err(e) => return vec![Err(e)],
        };
        csv_async::AsyncDeserializer::from_reader(payload.as_slice())
            .into_deserialize::<T>()
            .map(|record| record.map_err(|e| format!("invalid CSV: {e}")))
            .collect()
            .await
    }
}

impl<T: Serialize + Sync> Encode<T> for Csv {
    const BATCHES: bool = true;

    async fn encode<'a>(&'a self, items: &'a [&'a T]) -> Result<Vec<u8>, String> {
        let error = |e: &dyn std::fmt::Display| format!("could not write CSV: {e}");
        let mut serializer = csv_async::AsyncSerializer::from_writer(Vec::new());
        for item in items {
            serializer.serialize(item).await.map_err(|e| error(&e))?;
        }
        serializer.into_inner().await.map_err(|e| error(&e))
    }
}

/// A [JSON:API](https://jsonapi.org/) document. The items are the resources in `data`.
#[derive(Debug)]
pub struct JsonApi<T = ()> {
    resource_type: Option<String>,
    item: PhantomData<fn() -> T>,
}

impl<T> JsonApi<T> {
    /// The format.
    pub fn new() -> Self {
        JsonApi {
            resource_type: None,
            item: PhantomData,
        }
    }

    /// The `type` of the resources written for items without a `type` field. Without this
    /// it is the name of their struct.
    pub fn resource_type(mut self, resource_type: &str) -> Self {
        self.resource_type = Some(resource_type.to_string());
        self
    }
}

impl<T> Default for JsonApi<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: DeserializeOwned + Send + 'static> Decode for JsonApi<T> {
    type Item = T;

    async fn decode(&self, payload: Option<Vec<u8>>) -> Vec<Result<T, String>> {
        let payload = match present(payload) {
            Ok(payload) => payload,
            Err(e) => return vec![Err(e)],
        };
        let limit = payload.len().saturating_add(1);
        let mut reader = DocumentReader::<_, T>::new(payload.as_slice()).max_element_bytes(limit);
        let mut items = Vec::new();
        while let Some(item) = reader.next().await {
            items.push(item.map_err(|e| e.to_string()));
        }
        items
    }
}

impl<T: Serialize + Sync> Encode<T> for JsonApi {
    const BATCHES: bool = true;

    async fn encode<'a>(&'a self, items: &'a [&'a T]) -> Result<Vec<u8>, String> {
        let mut writer = DocumentWriter::new(Vec::new(), self.resource_type.as_deref());
        for item in items {
            // `*item` rather than `item`, so that the resource is named after the struct.
            writer.write(*item).await.map_err(|e| e.to_string())?;
        }
        writer.finish().await.map_err(|e| e.to_string())
    }
}

#[cfg(feature = "protobuf")]
impl<T: Message + DeserializeOwned + Send + 'static> Decode for Protobuf<T> {
    type Item = T;

    fn decode(
        &self,
        payload: Option<Vec<u8>>,
    ) -> impl Future<Output = Vec<Result<T, String>>> + Send {
        ready(vec![present(payload).and_then(|payload| {
            crate::protobuf::from_slice(&payload).map_err(|e| format!("invalid protobuf: {e}"))
        })])
    }
}

#[cfg(feature = "protobuf")]
impl<T: Message + Serialize + Sync> Encode<T> for Protobuf {
    const BATCHES: bool = false;

    fn encode<'a>(
        &'a self,
        items: &'a [&'a T],
    ) -> impl Future<Output = Result<Vec<u8>, String>> + Send + 'a {
        ready(single("protobuf", items).and_then(|item| {
            crate::protobuf::to_vec(item).map_err(|e| format!("could not write protobuf: {e}"))
        }))
    }
}

#[cfg(feature = "parquet")]
impl<T: DeserializeOwned + Send + 'static> Decode for Parquet<T> {
    type Item = T;

    async fn decode(&self, payload: Option<Vec<u8>>) -> Vec<Result<T, String>> {
        match present(payload) {
            Ok(payload) => {
                crate::parquet_format::from_bytes::<T>(payload)
                    .await
                    .map(|row| row.map_err(|e| e.to_string()))
                    .collect()
                    .await
            }
            Err(e) => vec![Err(e)],
        }
    }
}

#[cfg(feature = "parquet")]
impl<T: Serialize + DeserializeOwned + Sync> Encode<T> for Parquet {
    const BATCHES: bool = true;

    async fn encode<'a>(&'a self, items: &'a [&'a T]) -> Result<Vec<u8>, String> {
        crate::parquet_format::to_bytes(items, Default::default()).await
    }
}

#[cfg(feature = "vortex")]
impl<T: DeserializeOwned + Send + 'static> Decode for Vortex<T> {
    type Item = T;

    async fn decode(&self, payload: Option<Vec<u8>>) -> Vec<Result<T, String>> {
        let payload = match present(payload) {
            Ok(payload) => payload,
            Err(e) => return vec![Err(e)],
        };
        match crate::vortex_io::from_bytes::<T>(payload) {
            Ok(rows) => {
                rows.map(|row| row.map_err(|e| e.to_string()))
                    .collect()
                    .await
            }
            Err(e) => vec![Err(e.to_string())],
        }
    }
}

#[cfg(feature = "vortex")]
impl<T: Serialize + DeserializeOwned + Sync> Encode<T> for Vortex {
    const BATCHES: bool = true;

    async fn encode<'a>(&'a self, items: &'a [&'a T]) -> Result<Vec<u8>, String> {
        crate::vortex_io::to_bytes(items)
            .await
            .map_err(|e| e.to_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde::Deserialize;

    #[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
    struct Row {
        id: u32,
        name: String,
    }

    #[cfg(feature = "protobuf")]
    impl Message for Row {
        const FIELDS: &'static [crate::protobuf::Field] = &[
            crate::protobuf::Field::new(1),
            crate::protobuf::Field::new(2),
        ];
    }

    fn rows() -> Vec<Row> {
        vec![
            Row {
                id: 1,
                name: "a,\nb".to_string(),
            },
            Row {
                id: 2,
                name: "é".to_string(),
            },
        ]
    }

    async fn round_trip<E, D>(encoder: E, decoder: D, count: usize)
    where
        E: Encode<Row>,
        D: Decode<Item = Row>,
    {
        let rows = &rows()[..count];
        let refs: Vec<&Row> = rows.iter().collect();
        let payload = encoder.encode(&refs).await.unwrap();
        let decoded: Result<Vec<Row>, _> =
            decoder.decode(Some(payload)).await.into_iter().collect();
        assert_eq!(decoded.unwrap(), rows);
    }

    async fn rejects<D: Decode>(decoder: D) {
        for payload in [None, Some(b"not a payload \x00\xff\"".to_vec())] {
            let items = decoder.decode(payload.clone()).await;
            assert!(items.iter().any(Result::is_err), "{payload:?}");
        }
    }

    #[tokio::test]
    async fn json_formats() {
        for count in [1, 2] {
            round_trip(Json::<()>::new(), Json::<Row>::new(), count).await;
            round_trip(Jsonl::<()>::new(), Jsonl::<Row>::new(), count).await;
            round_trip(Csv::<()>::new(), Csv::<Row>::new(), count).await;
            round_trip(JsonApi::<()>::new(), JsonApi::<Row>::new(), count).await;
        }
        rejects(Json::<Row>::new()).await;
        rejects(Jsonl::<Row>::new()).await;
        rejects(JsonApi::<Row>::new()).await;
        assert!(Csv::<Row>::new().decode(None).await[0].is_err());
        assert!(Csv::<Row>::new()
            .decode(Some(b"id,name\nx,y\n".to_vec()))
            .await[0]
            .is_err());
    }

    #[tokio::test]
    async fn one_bad_line_does_not_lose_the_others() {
        let payload = b"{\"id\":1,\"name\":\"a\"}\nnope\n{\"id\":2,\"name\":\"b\"}\n";
        let items = Jsonl::<Row>::new().decode(Some(payload.to_vec())).await;
        let good: Vec<bool> = items.iter().map(Result::is_ok).collect();
        assert_eq!(good, [true, false, true]);
    }

    #[tokio::test]
    async fn json_api_resources_are_named() {
        let row = &rows()[0];
        let document = |format: JsonApi| async move {
            String::from_utf8(format.encode(&[row]).await.unwrap()).unwrap()
        };
        assert!(document(JsonApi::new()).await.contains(r#""type":"Row""#));
        let named = document(JsonApi::new().resource_type("rows")).await;
        assert!(named.contains(r#""type":"rows""#), "{named}");
    }

    #[cfg(feature = "protobuf")]
    #[tokio::test]
    async fn protobuf() {
        round_trip(Protobuf::<()>::new(), Protobuf::<Row>::new(), 1).await;
        rejects(Protobuf::<Row>::new()).await;
        let rows = rows();
        let two: Vec<&Row> = rows.iter().collect();
        assert!(Protobuf::<()>::new().encode(&two).await.is_err());
    }

    #[cfg(feature = "parquet")]
    #[tokio::test]
    async fn parquet() {
        round_trip(Parquet::<()>::new(), Parquet::<Row>::new(), 2).await;
        rejects(Parquet::<Row>::new()).await;
    }

    #[cfg(feature = "vortex")]
    #[tokio::test]
    async fn vortex() {
        round_trip(Vortex::<()>::new(), Vortex::<Row>::new(), 2).await;
        rejects(Vortex::<Row>::new()).await;
    }
}
