use super::{is_member_name, Members};
#[cfg(target_family = "wasm")]
use crate::blocking_fs as fs;
use crate::writer::Writer;
use async_compression::tokio::write::GzipEncoder;
use futures::{Stream, StreamExt};
use serde::ser::{Impossible, Serialize, Serializer};
use std::path::Path;
#[cfg(not(target_family = "wasm"))]
use tokio::fs;
use tokio::io::{AsyncWrite, AsyncWriteExt};

const HEADER: &str = r#"{"jsonapi":{"version":"1.1"},"data":["#;

/// Why a document could not be written.
#[derive(Debug)]
pub enum WriteError {
    Io(std::io::Error),
    /// The item cannot be a JSON:API resource object.
    Resource(String),
}

impl std::fmt::Display for WriteError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            WriteError::Io(e) => write!(f, "could not write JSON:API document: {e}"),
            WriteError::Resource(e) => write!(f, "item is not a JSON:API resource: {e}"),
        }
    }
}

impl std::error::Error for WriteError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            WriteError::Io(e) => Some(e),
            WriteError::Resource(_) => None,
        }
    }
}

impl From<std::io::Error> for WriteError {
    fn from(e: std::io::Error) -> Self {
        WriteError::Io(e)
    }
}

fn resource_error(message: impl Into<String>) -> WriteError {
    WriteError::Resource(message.into())
}

/// Writes one document whose `data` is an array of the items given to [`DocumentWriter::write`].
///
/// The document is complete only after [`DocumentWriter::finish`]. Resources are not checked
/// for repeated `type` and `id` pairs.
pub struct DocumentWriter<W> {
    output: W,
    default_type: Option<String>,
    started: bool,
}

impl<W: AsyncWrite + Unpin> DocumentWriter<W> {
    pub fn new(output: W, default_type: Option<&str>) -> Self {
        DocumentWriter {
            output,
            default_type: default_type.map(str::to_string),
            started: false,
        }
    }

    /// Append one resource. Nothing is written if the item is rejected.
    pub async fn write<T: Serialize>(&mut self, item: &T) -> Result<(), WriteError> {
        let resource = resource(item, self.default_type.as_deref())?;
        let separator = if self.started { ",\n" } else { HEADER };
        self.output
            .write_all(format!("{separator}{resource}").as_bytes())
            .await?;
        self.started = true;
        Ok(())
    }

    /// Close the document, flush, and return the output. The output is not shut down.
    pub async fn finish(mut self) -> Result<W, WriteError> {
        if !self.started {
            self.output.write_all(HEADER.as_bytes()).await?;
        }
        self.output.write_all(b"]}\n").await?;
        self.output.flush().await?;
        Ok(self.output)
    }
}

fn json_string(s: &str) -> String {
    serde_json::Value::from(s).to_string()
}

/// The resource object for `item`.
fn resource<T: Serialize>(item: &T, default_type: Option<&str>) -> Result<String, WriteError> {
    let text = serde_json::to_string(item).map_err(|e| resource_error(e.to_string()))?;
    let Members(members) = serde_json::from_str(&text)
        .map_err(|e| resource_error(format!("expected a struct or map: {e}")))?;

    let (mut kind, mut id) = (None, None);
    let mut attributes = Vec::new();
    for (name, value) in members {
        let value = value.get();
        match name.as_str() {
            "type" if value != "null" => {
                kind = Some(
                    serde_json::from_str::<String>(value)
                        .map_err(|_| resource_error("the `type` field must be a string"))?,
                );
            }
            "id" if value != "null" => {
                let integer = value
                    .strip_prefix('-')
                    .unwrap_or(value)
                    .bytes()
                    .all(|b| b.is_ascii_digit());
                id = Some(if value.starts_with('"') {
                    value.to_string()
                } else if integer {
                    json_string(value)
                } else {
                    return Err(resource_error(
                        "the `id` field must be a string or an integer",
                    ));
                });
            }
            "type" | "id" => {}
            _ => {
                if !is_member_name(&name) && !name.starts_with('@') {
                    return Err(resource_error(format!(
                        "`{name}` is not a valid attribute name"
                    )));
                }
                attributes.push(format!("{}:{value}", json_string(&name)));
            }
        }
    }

    let id = id.ok_or_else(|| resource_error("every resource needs an `id` field"))?;
    let kind = match kind.or_else(|| default_type.map(str::to_string)) {
        Some(kind) => kind,
        None => struct_name(item)
            .ok_or_else(|| resource_error("no `type` field and no default type"))?
            .to_string(),
    };
    if !is_member_name(&kind) {
        return Err(resource_error(format!("`{kind}` is not a valid `type`")));
    }

    let mut resource = format!(r#"{{"type":{},"id":{id}"#, json_string(&kind));
    if !attributes.is_empty() {
        resource.push_str(r#","attributes":{"#);
        resource.push_str(&attributes.join(","));
        resource.push('}');
    }
    resource.push('}');
    Ok(resource)
}

/// The name serde gives `item`'s struct, if it serializes as one.
fn struct_name<T: Serialize>(item: &T) -> Option<&'static str> {
    item.serialize(NameProbe).err().and_then(|found| found.0)
}

/// A serializer that stops at the first thing it is given and reports the struct name in its
/// error.
struct NameProbe;

#[derive(Debug)]
struct Found(Option<&'static str>);

impl std::fmt::Display for Found {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.0)
    }
}

impl std::error::Error for Found {}

impl serde::ser::Error for Found {
    fn custom<T: std::fmt::Display>(_: T) -> Self {
        Found(None)
    }
}

macro_rules! unnamed {
    ($($method:ident($($arg:ty),*) -> $ok:ty;)*) => {$(
        fn $method(self, $(_: $arg),*) -> Result<$ok, Found> {
            Err(Found(None))
        }
    )*};
}

impl Serializer for NameProbe {
    type Ok = ();
    type Error = Found;
    type SerializeSeq = Impossible<(), Found>;
    type SerializeTuple = Impossible<(), Found>;
    type SerializeTupleStruct = Impossible<(), Found>;
    type SerializeTupleVariant = Impossible<(), Found>;
    type SerializeMap = Impossible<(), Found>;
    type SerializeStruct = Impossible<(), Found>;
    type SerializeStructVariant = Impossible<(), Found>;

    unnamed! {
        serialize_bool(bool) -> ();
        serialize_i8(i8) -> ();
        serialize_i16(i16) -> ();
        serialize_i32(i32) -> ();
        serialize_i64(i64) -> ();
        serialize_u8(u8) -> ();
        serialize_u16(u16) -> ();
        serialize_u32(u32) -> ();
        serialize_u64(u64) -> ();
        serialize_f32(f32) -> ();
        serialize_f64(f64) -> ();
        serialize_char(char) -> ();
        serialize_str(&str) -> ();
        serialize_bytes(&[u8]) -> ();
        serialize_none() -> ();
        serialize_unit() -> ();
        serialize_unit_struct(&'static str) -> ();
        serialize_unit_variant(&'static str, u32, &'static str) -> ();
        serialize_seq(Option<usize>) -> Self::SerializeSeq;
        serialize_tuple(usize) -> Self::SerializeTuple;
        serialize_tuple_struct(&'static str, usize) -> Self::SerializeTupleStruct;
        serialize_tuple_variant(&'static str, u32, &'static str, usize) -> Self::SerializeTupleVariant;
        serialize_map(Option<usize>) -> Self::SerializeMap;
        serialize_struct_variant(&'static str, u32, &'static str, usize) -> Self::SerializeStructVariant;
    }

    fn serialize_struct(
        self,
        name: &'static str,
        _len: usize,
    ) -> Result<Self::SerializeStruct, Found> {
        Err(Found(Some(name)))
    }

    fn serialize_some<T: Serialize + ?Sized>(self, value: &T) -> Result<(), Found> {
        value.serialize(self)
    }

    fn serialize_newtype_struct<T: Serialize + ?Sized>(
        self,
        _name: &'static str,
        value: &T,
    ) -> Result<(), Found> {
        value.serialize(self)
    }

    fn serialize_newtype_variant<T: Serialize + ?Sized>(
        self,
        _name: &'static str,
        _index: u32,
        _variant: &'static str,
        value: &T,
    ) -> Result<(), Found> {
        value.serialize(self)
    }
}

async fn write_all<S, W>(items: S, output: W, default_type: Option<&str>)
where
    S: Stream,
    S::Item: Serialize,
    W: AsyncWrite + Unpin,
{
    let mut writer = DocumentWriter::new(output, default_type);
    let mut items = std::pin::pin!(items);
    while let Some(item) = items.next().await {
        writer
            .write(&item)
            .await
            .expect("could not write record to JSON:API document");
    }
    writer
        .finish()
        .await
        .expect("could not finish JSON:API document")
        .shutdown()
        .await
        .expect("Could not shut down underlying writer");
}

/// Write `items` to `path` as one document, creating parent directories. The returned stream
/// yields nothing; the file is written as it is polled.
///
/// # Panics
///
/// Panics if the file cannot be written or an item cannot be a resource, like `write_file`
/// with `csv`.
pub fn write_file<S>(
    items: S,
    path: &'static str,
    gzip: bool,
    default_type: Option<&'static str>,
) -> impl Stream<Item = ()>
where
    S: Stream,
    S::Item: Serialize,
{
    futures::stream::once(async move {
        if let Some(parent) = Path::new(path).parent() {
            fs::create_dir_all(parent)
                .await
                .expect("could not create parent directory for output file");
        }
        let file = fs::File::create(path)
            .await
            .expect("Could not write to file");
        let output = tokio::io::BufWriter::new(Writer::file(file));
        if gzip {
            write_all(items, GzipEncoder::new(output), default_type).await;
        } else {
            write_all(items, output, default_type).await;
        }
    })
    .filter_map(|()| futures::future::ready(None))
}
