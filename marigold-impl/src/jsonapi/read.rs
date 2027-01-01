use super::{is_member_name, Members};
#[cfg(target_family = "wasm")]
use crate::blocking_fs as fs;
use async_compression::tokio::bufread::GzipDecoder;
use futures::Stream;
use serde::de::{DeserializeOwned, IntoDeserializer, Visitor};
use serde_json::value::RawValue;
use std::marker::PhantomData;
use std::path::Path;
use std::pin::Pin;
#[cfg(not(target_family = "wasm"))]
use tokio::fs;
use tokio::io::{AsyncBufRead, AsyncBufReadExt, AsyncRead, BufReader};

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
/// [`ReadError::Resource`] affects one resource and reading continues after it. Every other
/// variant is the last item of the stream.
#[derive(Debug)]
pub enum ReadError {
    Io(std::io::Error),
    /// The input is not JSON.
    Syntax(String),
    /// The input is JSON but not a JSON:API document.
    Document(String),
    /// The resource at this position in `data` (from 0) is invalid, or does not fit the struct.
    Resource {
        index: usize,
        message: String,
    },
    /// The document is an errors document.
    Errors(Vec<ErrorObject>),
}

impl std::fmt::Display for ReadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ReadError::Io(e) => write!(f, "could not read JSON:API document: {e}"),
            ReadError::Syntax(e) => write!(f, "invalid JSON: {e}"),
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
            ReadError::Io(e) => Some(e),
            _ => None,
        }
    }
}

impl From<std::io::Error> for ReadError {
    fn from(e: std::io::Error) -> Self {
        ReadError::Io(e)
    }
}

fn syntax(message: impl Into<String>) -> ReadError {
    ReadError::Syntax(message.into())
}

fn document(message: impl Into<String>) -> ReadError {
    ReadError::Document(message.into())
}

/// Reads JSON text one value at a time.
struct Scanner<R> {
    input: R,
}

impl<R: AsyncBufRead + Unpin> Scanner<R> {
    /// The next byte that is not whitespace, without consuming it.
    async fn peek(&mut self) -> Result<Option<u8>, ReadError> {
        loop {
            let buf = self.input.fill_buf().await?;
            if buf.is_empty() {
                return Ok(None);
            }
            let blank = buf
                .iter()
                .take_while(|b| matches!(b, b' ' | b'\t' | b'\r' | b'\n'))
                .count();
            let next = buf.get(blank).copied();
            self.input.consume(blank);
            if next.is_some() {
                return Ok(next);
            }
        }
    }

    /// Consume `byte` if it is next.
    async fn eat(&mut self, byte: u8) -> Result<bool, ReadError> {
        let found = self.peek().await? == Some(byte);
        if found {
            self.input.consume(1);
        }
        Ok(found)
    }

    async fn expect(&mut self, byte: u8) -> Result<(), ReadError> {
        if self.eat(byte).await? {
            Ok(())
        } else {
            Err(syntax(format!("expected `{}`", byte as char)))
        }
    }

    async fn skip_byte_order_mark(&mut self) -> Result<(), ReadError> {
        if self.input.fill_buf().await?.first() == Some(&0xEF) {
            for expected in [0xEF, 0xBB, 0xBF] {
                if self.input.fill_buf().await?.first() != Some(&expected) {
                    return Err(syntax("invalid byte order mark"));
                }
                self.input.consume(1);
            }
        }
        Ok(())
    }

    /// The text of the next value. This only finds where the value ends; the caller validates
    /// the text by parsing it.
    async fn value(&mut self) -> Result<String, ReadError> {
        let first = self
            .peek()
            .await?
            .ok_or_else(|| syntax("unexpected end of input"))?;
        let scalar = !matches!(first, b'{' | b'[' | b'"');
        let mut bytes = Vec::new();
        let (mut depth, mut in_string, mut escaped) = (0usize, false, false);
        'fill: loop {
            let buf = self.input.fill_buf().await?;
            if buf.is_empty() {
                if scalar && !bytes.is_empty() {
                    break;
                }
                return Err(syntax("unexpected end of input"));
            }
            for (i, &b) in buf.iter().enumerate() {
                let mut end = None;
                if scalar {
                    if matches!(b, b',' | b'}' | b']' | b' ' | b'\t' | b'\r' | b'\n') {
                        end = Some(i);
                    }
                } else if in_string {
                    if escaped {
                        escaped = false;
                    } else if b == b'\\' {
                        escaped = true;
                    } else if b == b'"' {
                        in_string = false;
                        if depth == 0 {
                            end = Some(i + 1);
                        }
                    }
                } else {
                    match b {
                        b'"' => in_string = true,
                        b'{' | b'[' => depth += 1,
                        b'}' | b']' => {
                            depth = depth.saturating_sub(1);
                            if depth == 0 {
                                end = Some(i + 1);
                            }
                        }
                        _ => {}
                    }
                }
                if let Some(end) = end {
                    bytes.extend_from_slice(&buf[..end]);
                    self.input.consume(end);
                    break 'fill;
                }
            }
            let len = buf.len();
            bytes.extend_from_slice(buf);
            self.input.consume(len);
        }
        String::from_utf8(bytes).map_err(|_| syntax("input is not UTF-8"))
    }

    /// The next value, checked to be JSON.
    async fn valid_value(&mut self) -> Result<String, ReadError> {
        let text = self.value().await?;
        serde_json::from_str::<serde::de::IgnoredAny>(&text).map_err(|e| syntax(e.to_string()))?;
        Ok(text)
    }

    /// Move to the next element of an array or object that has been opened. Returns `false`
    /// after consuming `close`.
    async fn next_element(&mut self, close: u8, first: &mut bool) -> Result<bool, ReadError> {
        if self.eat(close).await? {
            return Ok(false);
        }
        if !std::mem::take(first) {
            self.expect(b',').await?;
            if self.peek().await? == Some(close) {
                return Err(syntax("trailing comma"));
            }
        }
        Ok(true)
    }
}

#[derive(Default)]
struct Seen {
    data: bool,
    meta: bool,
    extension: bool,
    included: bool,
    errors: Option<Vec<ErrorObject>>,
}

enum State {
    Start,
    Members { first: bool },
    Data { first: bool },
    Done,
}

/// Reads the resources of one document, holding one resource in memory at a time.
///
/// Because `data` is streamed, faults that follow it in the document (such as a top-level
/// `errors` member, or truncation) are reported after its resources.
pub struct DocumentReader<R, T> {
    scanner: Scanner<BufReader<R>>,
    state: State,
    seen: Seen,
    index: usize,
    item: PhantomData<fn() -> T>,
}

impl<R: AsyncRead + Unpin, T: DeserializeOwned> DocumentReader<R, T> {
    pub fn new(input: R) -> Self {
        DocumentReader {
            scanner: Scanner {
                input: BufReader::new(input),
            },
            state: State::Start,
            seen: Seen::default(),
            index: 0,
            item: PhantomData,
        }
    }

    /// The next item, or `None` at the end of the document.
    pub async fn next(&mut self) -> Option<Result<T, ReadError>> {
        match self.advance().await {
            Ok(item) => item,
            Err(e) => {
                self.state = State::Done;
                Some(Err(e))
            }
        }
    }

    pub fn into_stream(self) -> impl Stream<Item = Result<T, ReadError>> {
        futures::stream::unfold(self, |mut reader| async move {
            reader.next().await.map(|item| (item, reader))
        })
    }

    /// `Ok` items belong to one resource; an `Err` ends the document.
    async fn advance(&mut self) -> Result<Option<Result<T, ReadError>>, ReadError> {
        loop {
            match self.state {
                State::Done => return Ok(None),
                State::Start => {
                    self.scanner.skip_byte_order_mark().await?;
                    if self.scanner.peek().await? != Some(b'{') {
                        return Err(document("the top level must be an object"));
                    }
                    self.scanner.expect(b'{').await?;
                    self.state = State::Members { first: true };
                }
                State::Data { mut first } => {
                    if !self.scanner.next_element(b']', &mut first).await? {
                        self.state = State::Members { first: false };
                        continue;
                    }
                    self.state = State::Data { first };
                    let text = self.scanner.value().await?;
                    return self.resource(&text).map(Some);
                }
                State::Members { mut first } => {
                    if !self.scanner.next_element(b'}', &mut first).await? {
                        return self.finish().await.map(|()| None);
                    }
                    self.state = State::Members { first: false };
                    if self.scanner.peek().await? != Some(b'"') {
                        return Err(syntax("expected a member name"));
                    }
                    let key = self.scanner.value().await?;
                    let key: String =
                        serde_json::from_str(&key).map_err(|e| syntax(e.to_string()))?;
                    self.scanner.expect(b':').await?;
                    if let Some(item) = self.member(&key).await? {
                        return Ok(Some(item));
                    }
                }
            }
        }
    }

    /// Read the value of the top-level member `key`.
    async fn member(&mut self, key: &str) -> Result<Option<Result<T, ReadError>>, ReadError> {
        match key {
            "data" => {
                if self.seen.errors.is_some() {
                    return Err(document("`data` and `errors` must not coexist"));
                }
                if std::mem::replace(&mut self.seen.data, true) {
                    return Err(document("duplicate `data` member"));
                }
                match self.scanner.peek().await? {
                    Some(b'[') => {
                        self.scanner.expect(b'[').await?;
                        self.state = State::Data { first: true };
                    }
                    Some(b'{') => {
                        let text = self.scanner.value().await?;
                        return self.resource(&text).map(Some);
                    }
                    _ => {
                        if self.scanner.valid_value().await? != "null" {
                            return Err(document("`data` must be an object, an array or null"));
                        }
                    }
                }
            }
            "errors" => {
                if self.seen.data {
                    return Err(document("`data` and `errors` must not coexist"));
                }
                let text = self.scanner.valid_value().await?;
                if self.seen.errors.replace(errors(&text)?).is_some() {
                    return Err(document("duplicate `errors` member"));
                }
            }
            "included" => {
                self.seen.included = true;
                if !self.scanner.eat(b'[').await? {
                    return Err(document("`included` must be an array"));
                }
                let mut first = true;
                while self.scanner.next_element(b']', &mut first).await? {
                    if !self.scanner.valid_value().await?.starts_with('{') {
                        return Err(document("`included` must contain resource objects"));
                    }
                }
            }
            "meta" | "links" | "jsonapi" => {
                self.seen.meta |= key == "meta";
                if !self.scanner.valid_value().await?.starts_with('{') {
                    return Err(document(format!("`{key}` must be an object")));
                }
            }
            _ => {
                self.seen.extension |= key.contains(':') && !key.starts_with('@');
                self.scanner.valid_value().await?;
            }
        }
        Ok(None)
    }

    /// Checks that need the whole document.
    async fn finish(&mut self) -> Result<(), ReadError> {
        if self.scanner.peek().await?.is_some() {
            return Err(syntax("unexpected content after the document"));
        }
        if let Some(errors) = self.seen.errors.take() {
            if self.seen.included {
                return Err(document("`included` requires `data`"));
            }
            return Err(ReadError::Errors(errors));
        }
        if !(self.seen.data || self.seen.meta || self.seen.extension) {
            return Err(document(
                "a document must contain `data`, `errors` or `meta`",
            ));
        }
        if self.seen.included && !self.seen.data {
            return Err(document("`included` requires `data`"));
        }
        self.state = State::Done;
        Ok(())
    }

    /// The outer `Err` means the text is not JSON, so the rest of the document cannot be
    /// trusted. The inner one concerns only this resource.
    fn resource(&mut self, text: &str) -> Result<Result<T, ReadError>, ReadError> {
        serde_json::from_str::<serde::de::IgnoredAny>(text).map_err(|e| syntax(e.to_string()))?;
        let index = self.index;
        self.index += 1;
        Ok(parse_resource(text).map_err(|message| ReadError::Resource { index, message }))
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

/// Open `path` and stream its resources, optionally decompressing gzip.
///
/// # Panics
///
/// Panics if the file cannot be opened, like `read_file` with `csv`.
pub async fn read_file<T: DeserializeOwned + Send + 'static>(
    path: impl AsRef<Path>,
    gzip: bool,
) -> Pin<Box<dyn Stream<Item = Result<T, ReadError>> + Send>> {
    let file = fs::File::open(path)
        .await
        .expect("Marigold could not open file");
    if gzip {
        let decoder = GzipDecoder::new(BufReader::new(file));
        Box::pin(DocumentReader::new(decoder).into_stream())
    } else {
        Box::pin(DocumentReader::new(file).into_stream())
    }
}
