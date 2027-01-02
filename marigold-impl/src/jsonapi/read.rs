use super::{is_member_name, Members};
use crate::json::{self, Elements, Framing};
use futures::Stream;
use serde::de::{DeserializeOwned, IntoDeserializer, Visitor};
use serde_json::value::RawValue;
use std::marker::PhantomData;
use tokio::io::AsyncRead;

/// A member of a document's `errors` array.
#[derive(Clone, Debug, Default, PartialEq, serde::Deserialize)]
pub struct ErrorObject {
    pub id: Option<String>,
    pub status: Option<String>,
    pub code: Option<String>,
    pub title: Option<String>,
    pub detail: Option<String>,
    pub source: Option<serde_json::Value>,
    pub links: Option<serde_json::Value>,
    pub meta: Option<serde_json::Value>,
}

/// Why an item could not be read.
///
/// [`ReadError::Resource`] and [`json::Error::TooLarge`] affect one resource and reading
/// continues after them. Every other variant is the last item of the stream.
#[derive(Debug)]
pub enum ReadError {
    /// The input could not be read or split: it is unreadable, malformed, truncated, or a
    /// resource is over the size bound.
    Json(json::Error),
    /// The input is not a JSON:API document.
    Document(String),
    /// The resource at this position in `data` (from 0) is invalid, or does not fit the struct.
    Resource { index: usize, message: String },
    /// The document is an errors document.
    Errors(Vec<ErrorObject>),
}

impl std::fmt::Display for ReadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ReadError::Json(e) => write!(f, "could not read JSON:API document: {e}"),
            ReadError::Document(e) => write!(f, "invalid JSON:API document: {e}"),
            ReadError::Resource { index, message } => {
                write!(f, "invalid resource object at data[{index}]: {message}")
            }
            ReadError::Errors(errors) => write!(f, "JSON:API errors document: {errors:?}"),
        }
    }
}

impl std::error::Error for ReadError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            ReadError::Json(e) => Some(e),
            _ => None,
        }
    }
}

impl From<json::Error> for ReadError {
    fn from(e: json::Error) -> Self {
        ReadError::Json(e)
    }
}

fn document(message: impl Into<String>) -> ReadError {
    ReadError::Document(message.into())
}

/// Reads the resources of one document, holding one resource in memory at a time.
///
/// Because `data` is streamed, faults elsewhere in the document (such as a top-level
/// `errors` member, or truncation) are reported after the resources that precede them.
pub struct DocumentReader<R, T> {
    elements: Elements<R>,
    done: bool,
    item: PhantomData<fn() -> T>,
}

impl<R: AsyncRead + Unpin, T: DeserializeOwned> DocumentReader<R, T> {
    /// Resources, and together the other top-level members, are bounded by
    /// [`json::DEFAULT_MAX_ELEMENT_BYTES`].
    pub fn new(input: R) -> Self {
        DocumentReader {
            elements: Elements::new(input, Framing::array_at(["data"]))
                .allow_non_array()
                .keep_envelope(),
            done: false,
            item: PhantomData,
        }
    }

    /// Change the size bound.
    pub fn max_element_bytes(mut self, bytes: usize) -> Self {
        self.elements = self.elements.max_element_bytes(bytes);
        self
    }

    /// The next item, or `None` at the end of the document.
    pub async fn next(&mut self) -> Option<Result<T, ReadError>> {
        if self.done {
            return None;
        }
        match self.elements.next().await {
            Some(Ok(element)) => {
                let index = element.position as usize - 1;
                Some(
                    std::str::from_utf8(element.bytes)
                        .map_err(|e| e.to_string())
                        .and_then(parse_resource)
                        .map_err(|message| ReadError::Resource { index, message }),
                )
            }
            Some(Err(e)) => {
                self.done = e.is_fatal();
                Some(Err(e.into()))
            }
            None => {
                self.done = true;
                self.check_envelope().err().map(Err)
            }
        }
    }

    pub fn into_stream(self) -> impl Stream<Item = Result<T, ReadError>> {
        futures::stream::unfold(self, |mut reader| async move {
            reader.next().await.map(|item| (item, reader))
        })
    }

    /// Checks on the top-level members other than `data`.
    fn check_envelope(&self) -> Result<(), ReadError> {
        let envelope = self.elements.envelope().unwrap_or_default();
        let has_data = self.elements.target_found();
        let Members(members) = serde_json::from_slice(&envelope)
            .map_err(|e| document(format!("invalid top-level members: {e}")))?;
        let (mut error_objects, mut meta, mut extension, mut included) =
            (None, false, false, false);
        for (key, value) in members {
            let value = value.get();
            match key.as_str() {
                "data" => return Err(document("duplicate `data` member")),
                "errors" => error_objects = Some(errors(value)?),
                "included" => {
                    included = true;
                    let resources: Vec<Members> = serde_json::from_str(value)
                        .map_err(|_| document("`included` must be an array of resource objects"))?;
                    drop(resources);
                }
                "meta" | "links" | "jsonapi" => {
                    meta |= key == "meta";
                    if !value.starts_with('{') {
                        return Err(document(format!("`{key}` must be an object")));
                    }
                }
                _ => extension |= key.contains(':') && !key.starts_with('@'),
            }
        }
        if included && !has_data {
            return Err(document("`included` requires `data`"));
        }
        match error_objects {
            Some(_) if has_data => Err(document("`data` and `errors` must not coexist")),
            Some(errors) => Err(ReadError::Errors(errors)),
            None if has_data || meta || extension => Ok(()),
            None => Err(document(
                "a document must contain `data`, `errors` or `meta`",
            )),
        }
    }
}

fn errors(text: &str) -> Result<Vec<ErrorObject>, ReadError> {
    const MEMBERS: [&str; 8] = [
        "id", "links", "status", "code", "title", "detail", "source", "meta",
    ];
    let invalid = |e: serde_json::Error| document(format!("invalid `errors` member: {e}"));
    let objects: Vec<serde_json::Map<String, serde_json::Value>> =
        serde_json::from_str(text).map_err(invalid)?;
    objects
        .into_iter()
        .map(|object| {
            if !MEMBERS.iter().any(|m| object.contains_key(*m)) {
                return Err(document("an error object must have at least one member"));
            }
            serde_json::from_value(object.into()).map_err(invalid)
        })
        .collect()
}

fn parse_resource<T: DeserializeOwned>(text: &str) -> Result<T, String> {
    let Members(members) = serde_json::from_str(text).map_err(|e| e.to_string())?;
    let (mut kind, mut id, mut attributes, mut relationships) = (None, None, None, None);
    for (key, value) in members {
        let string = || {
            serde_json::from_str::<String>(value.get())
                .map_err(|_| format!("`{key}` must be a string"))
        };
        let object = || {
            serde_json::from_str::<Members>(value.get())
                .map_err(|e| format!("`{key}` must be an object: {e}"))
        };
        match key.as_str() {
            "type" => kind = Some(string()?),
            "id" => id = Some(string()?),
            "lid" => drop(string()?),
            "attributes" => attributes = Some(object()?.0),
            "relationships" => relationships = Some(object()?.0),
            "links" | "meta" => drop(object()?),
            _ => {}
        }
    }
    let kind = kind.ok_or("missing `type`")?;
    if !is_member_name(&kind) {
        return Err(format!("`{kind}` is not a valid `type`"));
    }

    let mut attributes = attributes.unwrap_or_default();
    // @-members are ignored wherever they appear.
    attributes.retain(|(name, _)| !name.starts_with('@'));
    let relationships = relationships.unwrap_or_default();
    for (name, _) in &attributes {
        if !is_member_name(name) {
            return Err(format!("`{name}` is not a valid attribute name"));
        }
        if relationships.iter().any(|(other, _)| other == name) {
            return Err(format!("`{name}` is both an attribute and a relationship"));
        }
    }
    let field_names = attributes
        .iter()
        .chain(&relationships)
        .map(|(name, _)| name);
    for name in field_names {
        if name == "id" || name == "type" {
            return Err(format!("a field must not be named `{name}`"));
        }
    }

    T::deserialize(Resource {
        kind,
        id,
        attributes,
    })
    .map_err(|e| e.to_string())
}

/// A resource object, deserialized as a flat map of `type`, `id` and the attributes.
struct Resource {
    kind: String,
    id: Option<String>,
    attributes: Vec<(String, Box<RawValue>)>,
}

enum Field {
    Identifier(String),
    Attribute(Box<RawValue>),
}

struct Fields {
    rest: std::vec::IntoIter<(String, Field)>,
    value: Option<Field>,
}

impl Resource {
    fn fields(self, wanted: Option<&[&str]>) -> Fields {
        let wanted = |name: &str| wanted.is_none_or(|names| names.contains(&name));
        let mut fields = Vec::with_capacity(self.attributes.len() + 2);
        if wanted("type") {
            fields.push(("type".to_string(), Field::Identifier(self.kind)));
        }
        if let Some(id) = self.id {
            if wanted("id") {
                fields.push(("id".to_string(), Field::Identifier(id)));
            }
        }
        fields.extend(
            self.attributes
                .into_iter()
                .map(|(name, value)| (name, Field::Attribute(value))),
        );
        Fields {
            rest: fields.into_iter(),
            value: None,
        }
    }
}

impl<'de> serde::Deserializer<'de> for Resource {
    type Error = serde_json::Error;

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {
        visitor.visit_map(self.fields(None))
    }

    fn deserialize_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error> {
        // Leave out `type` and `id` if the struct lacks them, for `deny_unknown_fields`.
        visitor.visit_map(self.fields(Some(fields)))
    }

    fn deserialize_newtype_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, Self::Error> {
        visitor.visit_newtype_struct(self)
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string bytes byte_buf
        option unit unit_struct seq tuple tuple_struct map enum identifier ignored_any
    }
}

impl<'de> serde::de::MapAccess<'de> for Fields {
    type Error = serde_json::Error;

    fn next_key_seed<K: serde::de::DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, Self::Error> {
        let Some((name, value)) = self.rest.next() else {
            return Ok(None);
        };
        self.value = Some(value);
        seed.deserialize(name.into_deserializer()).map(Some)
    }

    fn next_value_seed<S: serde::de::DeserializeSeed<'de>>(
        &mut self,
        seed: S,
    ) -> Result<S::Value, Self::Error> {
        use serde::de::Error;
        match self.value.take() {
            Some(Field::Identifier(s)) => seed.deserialize(Identifier(s)),
            Some(Field::Attribute(raw)) => {
                // The seed expects `'de` data and `raw` is local, so go through a reader,
                // which makes the deserializer copy what it keeps.
                let mut json = serde_json::Deserializer::from_reader(raw.get().as_bytes());
                seed.deserialize(&mut json)
            }
            None => Err(serde_json::Error::custom("value requested before key")),
        }
    }
}

/// `type` or `id`: a string in the document that a struct may declare as an integer.
struct Identifier(String);

macro_rules! parse_integer {
    ($($method:ident $visit:ident)*) => {$(
        fn $method<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {
            use serde::de::Error;
            match self.0.parse() {
                Ok(n) => visitor.$visit(n),
                Err(e) => Err(serde_json::Error::custom(format!(
                    "`{}` is not an integer of the field's type: {e}",
                    self.0
                ))),
            }
        }
    )*};
}

impl<'de> serde::Deserializer<'de> for Identifier {
    type Error = serde_json::Error;

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {
        visitor.visit_string(self.0)
    }

    parse_integer!(
        deserialize_i8 visit_i8 deserialize_i16 visit_i16 deserialize_i32 visit_i32
        deserialize_i64 visit_i64 deserialize_i128 visit_i128 deserialize_u8 visit_u8
        deserialize_u16 visit_u16 deserialize_u32 visit_u32 deserialize_u64 visit_u64
        deserialize_u128 visit_u128
    );

    fn deserialize_option<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {
        visitor.visit_some(self)
    }

    fn deserialize_newtype_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, Self::Error> {
        visitor.visit_newtype_struct(self)
    }

    fn deserialize_enum<V: Visitor<'de>>(
        self,
        _name: &'static str,
        _variants: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error> {
        visitor.visit_enum(self.0.into_deserializer())
    }

    serde::forward_to_deserialize_any! {
        bool f32 f64 char str string bytes byte_buf unit unit_struct seq tuple tuple_struct
        map struct identifier ignored_any
    }
}

/// Open `path` and stream its resources, optionally decompressing gzip. Resources are
/// bounded by [`json::FILE_MAX_ELEMENT_BYTES`].
///
/// # Panics
///
/// Panics if the file cannot be opened, like `read_file` with `csv`.
#[cfg(feature = "io")]
pub async fn read_file<T: DeserializeOwned + Send + 'static>(
    path: impl AsRef<std::path::Path>,
    gzip: bool,
) -> std::pin::Pin<Box<dyn Stream<Item = Result<T, ReadError>> + Send>> {
    use crate::tokio::{fs, io::BufReader};
    let file = fs::File::open(path)
        .await
        .expect("Marigold could not open file");
    if gzip {
        let decoder = async_compression::tokio::bufread::GzipDecoder::new(BufReader::new(file));
        Box::pin(
            DocumentReader::new(decoder)
                .max_element_bytes(json::FILE_MAX_ELEMENT_BYTES)
                .into_stream(),
        )
    } else {
        Box::pin(
            DocumentReader::new(file)
                .max_element_bytes(json::FILE_MAX_ELEMENT_BYTES)
                .into_stream(),
        )
    }
}
