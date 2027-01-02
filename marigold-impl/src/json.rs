//! The JSON codec shared by every transport that carries JSON: it splits a byte stream into
//! elements and decodes them, holding one element in memory at a time.
//!
//! It knows nothing about files or networks. Give [`Elements`] any [`AsyncRead`] and a
//! [`Framing`]:
//!
//! ```
//! use marigold_impl::futures::StreamExt;
//! use marigold_impl::json::{Elements, Framing};
//!
//! # marigold_impl::futures::executor::block_on(async {
//! let body: &[u8] = br#"{"meta": {"n": 2}, "data": [1, 2]}"#;
//! let numbers: Vec<u32> = Elements::new(body, Framing::array_at(["data"]))
//!     .records::<u32>()
//!     .map(Result::unwrap)
//!     .collect()
//!     .await;
//! assert_eq!(numbers, [1, 2]);
//! # });
//! ```

use futures::Stream;
use serde::{de::DeserializeOwned, Serialize};
use tokio::io::{AsyncBufReadExt, AsyncRead, BufReader};

/// The default bound on the size of one element: 64 KiB, suited to data from a network.
pub const DEFAULT_MAX_ELEMENT_BYTES: usize = 64 * 1024;

/// The bound on the size of one element read from a local file: 16 MiB.
pub const FILE_MAX_ELEMENT_BYTES: usize = 16 * 1024 * 1024;

/// How deeply a value that is skipped or split may nest. Decoding has its own, lower,
/// recursion limit.
const MAX_DEPTH: usize = 1024;

const BOM: &[u8] = b"\xef\xbb\xbf";

/// Where the elements are in the input.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Framing {
    /// [JSON Lines](https://jsonlines.org/): one value per line. Blank lines are skipped.
    Lines,
    /// The input is one JSON document, and the elements are those of an array in it. The
    /// array is found by following these object keys from the top level; with no keys,
    /// the document itself is the array.
    Array(Vec<String>),
}

impl Framing {
    /// [`Framing::Array`] of the array at `path`, for example `["data"]`.
    pub fn array_at<S: Into<String>>(path: impl IntoIterator<Item = S>) -> Self {
        Framing::Array(path.into_iter().map(Into::into).collect())
    }
}

/// Why an element could not be read.
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// The input could not be read. Nothing follows this error.
    Io(std::io::Error),
    /// The document around the elements is malformed, truncated or lacks the array.
    /// Nothing follows this error. [`Framing::Lines`] never produces it.
    Document {
        /// What is wrong.
        message: &'static str,
        /// Number of bytes read when it was found.
        offset: u64,
    },
    /// An element is longer than the bound. It is skipped and reading continues.
    TooLarge {
        /// 1-based line number ([`Framing::Lines`]) or position in the array.
        position: u64,
        /// The bound in bytes.
        limit: usize,
    },
    /// An element is not a JSON value of the requested type. Reading continues.
    Invalid {
        /// 1-based line number ([`Framing::Lines`]) or position in the array.
        position: u64,
        source: serde_json::Error,
    },
}

impl Error {
    /// Whether the input is abandoned after this error.
    pub fn is_fatal(&self) -> bool {
        matches!(self, Error::Io(_) | Error::Document { .. })
    }
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::Io(e) => write!(f, "could not read JSON input: {e}"),
            Error::Document { message, offset } => {
                write!(f, "invalid JSON document at byte {offset}: {message}")
            }
            Error::TooLarge { position, limit } => {
                write!(f, "JSON element {position} is longer than {limit} bytes")
            }
            Error::Invalid { position, source } => {
                write!(f, "invalid JSON element {position}: {source}")
            }
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Error::Io(e) => Some(e),
            Error::Invalid { source, .. } => Some(source),
            Error::Document { .. } | Error::TooLarge { .. } => None,
        }
    }
}

impl From<std::io::Error> for Error {
    fn from(e: std::io::Error) -> Self {
        Error::Io(e)
    }
}

/// One element as it appears in the input, not yet decoded.
#[derive(Debug, PartialEq, Eq)]
pub struct Element<'a> {
    /// 1-based line number ([`Framing::Lines`]) or position in the array.
    pub position: u64,
    /// The text of the element. The splitter does not validate it.
    pub bytes: &'a [u8],
}

impl Element<'_> {
    /// Parse the element as a `T`.
    pub fn decode<T: DeserializeOwned>(&self) -> Result<T, Error> {
        serde_json::from_slice(self.bytes).map_err(|source| Error::Invalid {
            position: self.position,
            source,
        })
    }
}

/// Append `item` to `out` as one line of JSON. Non-finite floats become `null`, as JSON has
/// no representation for them. On error `out` is left as it was.
pub fn encode_line<T: Serialize>(item: &T, out: &mut Vec<u8>) -> serde_json::Result<()> {
    let start = out.len();
    if let Err(e) = serde_json::to_writer(&mut *out, item) {
        out.truncate(start);
        return Err(e);
    }
    out.push(b'\n');
    Ok(())
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum State {
    Start,
    /// Between the elements of the array; `true` before the first one.
    InArray(bool),
    /// After a value that was the only element; see [`Elements::allow_non_array`].
    AfterValue,
    Done,
}

/// What is at the path to the array.
enum Target {
    Array,
    /// Anything else, including nothing. The document is still to be read past it.
    NotArray,
    Missing,
}

/// Splits the input into elements. See the [module documentation](self).
pub struct Elements<R> {
    input: Input<R>,
    framing: Framing,
    state: State,
    limit: usize,
    position: u64,
    buffer: Vec<u8>,
    envelope: Option<Vec<u8>>,
    non_array: bool,
    found: bool,
}

impl<R: AsyncRead + Unpin> Elements<R> {
    /// Split `reader` according to `framing`, with elements bounded by
    /// [`DEFAULT_MAX_ELEMENT_BYTES`].
    pub fn new(reader: R, framing: Framing) -> Self {
        Elements {
            input: Input {
                reader: BufReader::new(reader),
                offset: 0,
            },
            framing,
            state: State::Start,
            limit: DEFAULT_MAX_ELEMENT_BYTES,
            position: 0,
            buffer: Vec::new(),
            envelope: None,
            non_array: false,
            found: false,
        }
    }

    /// Bound each element to `bytes` bytes instead.
    pub fn max_element_bytes(mut self, bytes: usize) -> Self {
        self.limit = bytes;
        self
    }

    /// Keep the top-level members that are not on the path to the array, for
    /// [`Self::envelope`]. Their total size is bounded like an element; exceeding it is an
    /// [`Error::Document`].
    pub fn keep_envelope(mut self) -> Self {
        self.envelope = Some(Vec::new());
        self
    }

    /// With [`Framing::Array`], accept more than an array at the path: `null` has no
    /// elements, any other value is the only element, and a document without the member
    /// has no elements ([`Self::target_found`] tells these apart). Without this, all three
    /// are an [`Error::Document`].
    pub fn allow_non_array(mut self) -> Self {
        self.non_array = true;
        self
    }

    /// Whether the member on the path to the array has been seen.
    pub fn target_found(&self) -> bool {
        self.found
    }

    /// With [`Self::keep_envelope`], the top-level object without the member on the path to
    /// the array, as JSON text such as `{"links":{..}}`. It is complete once
    /// [`Self::next`] has returned `None`, or a [`Error::Document`] because the array is
    /// missing.
    pub fn envelope(&self) -> Option<Vec<u8>> {
        self.envelope.as_ref().map(|members| {
            let mut object = Vec::with_capacity(members.len() + 2);
            object.push(b'{');
            object.extend_from_slice(members);
            object.push(b'}');
            object
        })
    }

    /// The next element, or `None` after the last one or after a fatal error.
    ///
    /// Not cancel safe: dropping the returned future loses the place in the input.
    // Not `Iterator::next`: this is asynchronous and lends the element.
    #[allow(clippy::should_implement_trait)]
    pub async fn next(&mut self) -> Option<Result<Element<'_>, Error>> {
        let found = match (&self.framing, self.state) {
            (_, State::Done) => return None,
            (Framing::Lines, _) => self.next_line().await,
            (Framing::Array(_), _) => self.next_in_array().await,
        };
        match found {
            Ok(Some(())) => Some(Ok(Element {
                position: self.position,
                bytes: trim(&self.buffer),
            })),
            Ok(None) => {
                self.state = State::Done;
                None
            }
            Err(e) => {
                if e.is_fatal() {
                    self.state = State::Done;
                }
                Some(Err(e))
            }
        }
    }

    /// Decode every element as a `T`.
    pub fn records<T: DeserializeOwned + 'static>(
        self,
    ) -> impl Stream<Item = Result<T, Error>> + Unpin
    where
        R: 'static,
    {
        Box::pin(futures::stream::unfold(self, |mut elements| async move {
            let record = match elements.next().await? {
                Ok(element) => element.decode::<T>(),
                Err(e) => Err(e),
            };
            Some((record, elements))
        }))
    }

    /// Put the next non-blank line in `buffer`.
    async fn next_line(&mut self) -> Result<Option<()>, Error> {
        loop {
            self.buffer.clear();
            let first = self.position == 0;
            // Room for the line ending and, on the first line, a byte order mark.
            let room = self
                .limit
                .saturating_add(2 + if first { BOM.len() } else { 0 });
            let mut overflow = false;
            let mut read = 0;
            loop {
                let chunk = self.input.reader.fill_buf().await?;
                if chunk.is_empty() {
                    break;
                }
                let newline = chunk.iter().position(|&b| b == b'\n');
                let used = newline.map_or(chunk.len(), |i| i + 1);
                overflow |= used > room - self.buffer.len();
                if !overflow {
                    self.buffer.extend_from_slice(&chunk[..used]);
                }
                read += used;
                self.input.consume(used);
                if newline.is_some() {
                    break;
                }
            }
            if read == 0 {
                return Ok(None);
            }
            self.position += 1;
            if first && self.buffer.starts_with(BOM) {
                self.buffer.drain(..BOM.len());
            }
            while matches!(self.buffer.last(), Some(b'\n' | b'\r')) {
                self.buffer.pop();
            }
            if overflow || self.buffer.len() > self.limit {
                return Err(Error::TooLarge {
                    position: self.position,
                    limit: self.limit,
                });
            }
            if !trim(&self.buffer).is_empty() {
                return Ok(Some(()));
            }
        }
    }

    /// Put the next element of the array in `buffer`.
    async fn next_in_array(&mut self) -> Result<Option<()>, Error> {
        let first = match self.state {
            State::InArray(first) => first,
            State::AfterValue => {
                self.leave_array().await?;
                return Ok(None);
            }
            _ => match self.enter_array().await? {
                Target::Array => true,
                Target::NotArray => return self.only_value().await,
                Target::Missing => return Ok(None),
            },
        };
        self.state = State::InArray(false);

        match self.input.peek_token().await? {
            Some(b']') => {
                self.input.consume(1);
                self.leave_array().await?;
                return Ok(None);
            }
            Some(b',') if !first => {
                self.input.consume(1);
                if self.input.peek_token().await? == Some(b']') {
                    return Err(self.input.error("trailing comma in array"));
                }
            }
            Some(_) if first => {}
            Some(_) => return Err(self.input.error("expected `,` or `]`")),
            None => return Err(self.input.error("input ends inside the array")),
        }

        self.position += 1;
        self.buffer.clear();
        if self.input.value(Some(&mut self.buffer), self.limit).await? {
            Ok(Some(()))
        } else {
            Err(Error::TooLarge {
                position: self.position,
                limit: self.limit,
            })
        }
    }

    /// Put the value that stands where the array would be in `buffer`, unless it is `null`.
    async fn only_value(&mut self) -> Result<Option<()>, Error> {
        self.state = State::AfterValue;
        self.position = 1;
        self.buffer.clear();
        if !self.input.value(Some(&mut self.buffer), self.limit).await? {
            return Err(Error::TooLarge {
                position: 1,
                limit: self.limit,
            });
        }
        if trim(&self.buffer) == b"null" {
            self.leave_array().await?;
            return Ok(None);
        }
        Ok(Some(()))
    }

    /// Read up to the target of the path, consuming the `[` if it is an array.
    async fn enter_array(&mut self) -> Result<Target, Error> {
        let Framing::Array(path) = &self.framing else {
            return Ok(Target::Array);
        };
        if self.input.peek_token().await? == Some(BOM[0]) && self.input.offset == 0 {
            for &expected in BOM {
                if self.input.peek().await? != Some(expected) {
                    return Err(self.input.error("expected a JSON value"));
                }
                self.input.consume(1);
            }
        }
        for (depth, wanted) in path.iter().enumerate() {
            self.input.expect(b'{', "expected an object").await?;
            let mut first = true;
            loop {
                let next = self.input.peek_token().await?;
                if next == Some(b'}') {
                    if self.non_array {
                        self.input.consume(1);
                        self.leave(depth).await?;
                        return Ok(Target::Missing);
                    }
                    return Err(self.input.error("the array is missing from the document"));
                }
                if !first {
                    self.input.expect(b',', "expected `,` or `}`").await?;
                }
                first = false;
                let (raw, key) = self.input.key(self.limit).await?;
                if key == *wanted {
                    break;
                }
                let envelope = self.envelope.as_mut().filter(|_| depth == 0);
                self.input.member(&raw, envelope, self.limit).await?;
            }
        }
        self.found = true;
        if self.non_array && self.input.peek_token().await? != Some(b'[') {
            return Ok(Target::NotArray);
        }
        self.input.expect(b'[', "expected an array").await?;
        Ok(Target::Array)
    }

    /// Read the rest of the document after the array, to notice truncation.
    async fn leave_array(&mut self) -> Result<(), Error> {
        let Framing::Array(path) = &self.framing else {
            return Ok(());
        };
        let levels = path.len();
        self.leave(levels).await
    }

    /// Read the rest of the `levels` outermost objects, then the end of the input.
    async fn leave(&mut self, levels: usize) -> Result<(), Error> {
        for depth in (0..levels).rev() {
            loop {
                match self.input.peek_token().await? {
                    Some(b'}') => {
                        self.input.consume(1);
                        break;
                    }
                    Some(b',') => self.input.consume(1),
                    _ => return Err(self.input.error("expected `,` or `}`")),
                }
                let (raw, _) = self.input.key(self.limit).await?;
                let envelope = self.envelope.as_mut().filter(|_| depth == 0);
                self.input.member(&raw, envelope, self.limit).await?;
            }
        }
        match self.input.peek_token().await? {
            None => Ok(()),
            Some(_) => Err(self.input.error("data after the end of the document")),
        }
    }
}

fn trim(mut bytes: &[u8]) -> &[u8] {
    while let [b' ' | b'\t' | b'\r' | b'\n', rest @ ..] = bytes {
        bytes = rest;
    }
    while let [rest @ .., b' ' | b'\t' | b'\r' | b'\n'] = bytes {
        bytes = rest;
    }
    bytes
}

/// Finds where a value ends, without validating it.
#[derive(Default)]
struct Scan {
    /// The closing brackets still expected.
    open: Vec<u8>,
    in_string: bool,
    escaped: bool,
    started: bool,
}

enum Step {
    More,
    /// The value ends with this byte.
    Last,
    /// The value ended before this byte.
    Before,
    Bad(&'static str),
}

impl Scan {
    fn step(&mut self, byte: u8) -> Step {
        let started = std::mem::replace(&mut self.started, true);
        if self.in_string {
            if self.escaped {
                self.escaped = false;
            } else if byte == b'\\' {
                self.escaped = true;
            } else if byte == b'"' {
                self.in_string = false;
                if self.open.is_empty() {
                    return Step::Last;
                }
            }
            return Step::More;
        }
        match byte {
            b'"' if self.open.is_empty() && started => Step::Before,
            b'"' => {
                self.in_string = true;
                Step::More
            }
            b'{' | b'[' if self.open.is_empty() && started => Step::Before,
            b'{' | b'[' => {
                if self.open.len() == MAX_DEPTH {
                    return Step::Bad("value is nested too deeply");
                }
                self.open.push(if byte == b'{' { b'}' } else { b']' });
                Step::More
            }
            b'}' | b']' => match self.open.pop() {
                Some(expected) if expected == byte && self.open.is_empty() => Step::Last,
                Some(expected) if expected == byte => Step::More,
                None if started => Step::Before,
                _ => Step::Bad("mismatched bracket"),
            },
            b',' | b':' | b' ' | b'\t' | b'\r' | b'\n' if self.open.is_empty() => {
                if started {
                    Step::Before
                } else {
                    Step::Bad("expected a value")
                }
            }
            _ => Step::More,
        }
    }

    /// Whether the value is complete if the input ends here.
    fn complete_at_end(&self) -> bool {
        self.started && !self.in_string && self.open.is_empty()
    }
}

struct Input<R> {
    reader: BufReader<R>,
    offset: u64,
}

impl<R: AsyncRead + Unpin> Input<R> {
    fn error(&self, message: &'static str) -> Error {
        Error::Document {
            message,
            offset: self.offset,
        }
    }

    fn consume(&mut self, n: usize) {
        self.offset += n as u64;
        self.reader.consume(n);
    }

    async fn peek(&mut self) -> Result<Option<u8>, Error> {
        Ok(self.reader.fill_buf().await?.first().copied())
    }

    /// Skip whitespace and return the next byte without consuming it.
    async fn peek_token(&mut self) -> Result<Option<u8>, Error> {
        loop {
            match self.peek().await? {
                Some(b' ' | b'\t' | b'\r' | b'\n') => self.consume(1),
                other => return Ok(other),
            }
        }
    }

    async fn expect(&mut self, byte: u8, message: &'static str) -> Result<(), Error> {
        if self.peek_token().await? != Some(byte) {
            return Err(self.error(message));
        }
        self.consume(1);
        Ok(())
    }

    /// Consume one value, appending it to `out`. Returns `false` if it is longer than
    /// `limit`, in which case it is consumed all the same and `out` holds part of it.
    async fn value(&mut self, mut out: Option<&mut Vec<u8>>, limit: usize) -> Result<bool, Error> {
        self.peek_token().await?;
        let mut scan = Scan::default();
        let mut fits = true;
        let mut length = 0usize;
        loop {
            let chunk = self.reader.fill_buf().await?;
            if chunk.is_empty() {
                if scan.complete_at_end() {
                    return Ok(fits);
                }
                return Err(self.error("input ends inside a value"));
            }
            let mut used = chunk.len();
            let mut end = None;
            for (i, &byte) in chunk.iter().enumerate() {
                match scan.step(byte) {
                    Step::More => continue,
                    Step::Last => used = i + 1,
                    Step::Before => used = i,
                    Step::Bad(message) => {
                        end = Some(Err(message));
                        break;
                    }
                }
                end = Some(Ok(()));
                break;
            }
            if let Some(Err(message)) = end {
                return Err(self.error(message));
            }
            length = length.saturating_add(used);
            fits &= length <= limit;
            if let Some(out) = out.as_deref_mut().filter(|_| fits) {
                out.extend_from_slice(&chunk[..used]);
            }
            self.consume(used);
            if end.is_some() {
                return Ok(fits);
            }
        }
    }

    /// An object key and the `:` after it: the text of the key, and the key itself.
    async fn key(&mut self, limit: usize) -> Result<(Vec<u8>, String), Error> {
        if self.peek_token().await? != Some(b'"') {
            return Err(self.error("expected an object key"));
        }
        let mut raw = Vec::new();
        if !self.value(Some(&mut raw), limit).await? {
            return Err(self.error("object key is too long"));
        }
        let key = serde_json::from_slice(&raw).map_err(|_| self.error("invalid object key"))?;
        self.expect(b':', "expected `:`").await?;
        Ok((raw, key))
    }

    /// Consume the value of the member whose key is `raw`, adding both to `envelope`.
    async fn member(
        &mut self,
        raw: &[u8],
        envelope: Option<&mut Vec<u8>>,
        limit: usize,
    ) -> Result<(), Error> {
        let Some(envelope) = envelope else {
            self.value(None, usize::MAX).await?;
            return Ok(());
        };
        if !envelope.is_empty() {
            envelope.push(b',');
        }
        envelope.extend_from_slice(raw);
        envelope.push(b':');
        let room = limit.checked_sub(envelope.len());
        let fits = match room {
            Some(room) => self.value(Some(envelope), room).await?,
            None => false,
        };
        if fits {
            Ok(())
        } else {
            Err(self.error("the members around the array are too long"))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use futures::StreamExt;

    /// Hands out at most `step` bytes per read, to split tokens across reads.
    struct Trickle {
        bytes: Vec<u8>,
        at: usize,
        step: usize,
    }

    impl AsyncRead for Trickle {
        fn poll_read(
            mut self: std::pin::Pin<&mut Self>,
            _: &mut std::task::Context<'_>,
            buf: &mut tokio::io::ReadBuf<'_>,
        ) -> std::task::Poll<std::io::Result<()>> {
            let n = self
                .step
                .min(buf.remaining())
                .min(self.bytes.len() - self.at);
            let from = self.at;
            buf.put_slice(&self.bytes[from..from + n]);
            self.at += n;
            std::task::Poll::Ready(Ok(()))
        }
    }

    /// The elements as text, errors as short tags, for every read size.
    async fn split(input: &[u8], framing: Framing, limit: usize) -> Vec<String> {
        let mut result: Option<Vec<String>> = None;
        for step in [1, 2, 3, 7, 4096] {
            let reader = Trickle {
                bytes: input.to_vec(),
                at: 0,
                step,
            };
            let mut elements = Elements::new(reader, framing.clone()).max_element_bytes(limit);
            let mut out = Vec::new();
            while let Some(element) = elements.next().await {
                out.push(match element {
                    Ok(e) => String::from_utf8_lossy(e.bytes).into_owned(),
                    Err(Error::TooLarge { position, .. }) => format!("large {position}"),
                    Err(Error::Document { message, .. }) => format!("document: {message}"),
                    Err(e) => panic!("{e}"),
                });
            }
            assert!(elements.next().await.is_none());
            if let Some(previous) = &result {
                assert_eq!(previous, &out, "read size {step}");
            }
            result = Some(out);
        }
        result.unwrap()
    }

    fn top() -> Framing {
        Framing::Array(Vec::new())
    }

    #[tokio::test]
    async fn lines() {
        let input = "\u{feff}1\r\n\r\n  \n {\"a\": 2} \n\n3".as_bytes();
        assert_eq!(
            split(input, Framing::Lines, 100).await,
            ["1", "{\"a\": 2}", "3"]
        );
        assert!(split(b"", Framing::Lines, 100).await.is_empty());
    }

    #[tokio::test]
    async fn long_lines_are_skipped() {
        let input = b"\xef\xbb\xbf1234\r\n12345\r\n123456789012345\n1\n12345";
        assert_eq!(
            split(input, Framing::Lines, 4).await,
            ["1234", "large 2", "large 3", "1", "large 5"]
        );
    }

    #[tokio::test]
    async fn top_level_array() {
        let input = br#" [1, "a,]\"}", {"b": [2, {}]}, [], null,true ] "#;
        assert_eq!(
            split(input, top(), 100).await,
            [
                "1",
                r#""a,]\"}""#,
                r#"{"b": [2, {}]}"#,
                "[]",
                "null",
                "true"
            ]
        );
        assert!(split(b"\xef\xbb\xbf[ ]", top(), 100).await.is_empty());
    }

    #[tokio::test]
    async fn array_at_a_path() {
        let input = br#"{"x": {"data": [0]}, "a": {"y": "[", "data": [1, 2], "z": 3}, "w": []}"#;
        assert_eq!(
            split(input, Framing::array_at(["a", "data"]), 100).await,
            ["1", "2"]
        );
        // Keys are compared decoded.
        assert_eq!(
            split(br#"{"d\u0061ta":[1]}"#, Framing::array_at(["data"]), 100).await,
            ["1"]
        );
    }

    #[tokio::test]
    async fn long_elements_are_skipped() {
        let input = br#"["12", "123", [1,[2,[3]]], 4]"#;
        assert_eq!(
            split(input, top(), 4).await,
            [r#""12""#, "large 2", "large 3", "4"]
        );
    }

    #[tokio::test]
    async fn skipped_members_are_not_bounded() {
        let input = format!(r#"{{"big":"{}","data":[1]}}"#, "x".repeat(10_000));
        assert_eq!(
            split(input.as_bytes(), Framing::array_at(["data"]), 8).await,
            ["1"]
        );
    }

    #[tokio::test]
    async fn broken_documents_end_with_one_error() {
        let data = || Framing::array_at(["data"]);
        for (input, framing, before) in [
            ("", top(), 0),
            ("{}", top(), 0),
            ("[", top(), 0),
            ("[1", top(), 1),
            ("[1,", top(), 1),
            ("[1,]", top(), 1),
            ("[,1]", top(), 0),
            ("[1 2]", top(), 1),
            ("[\"a\"\"b\"]", top(), 1),
            ("[[1}]", top(), 0),
            ("[\"ab", top(), 0),
            ("[1] x", top(), 1),
            ("{}", data(), 0),
            ("{\"data\": 1}", data(), 0),
            ("{\"data\": [1]", data(), 1),
            ("{\"data\": [1] \"a\": 2}", data(), 1),
            ("{\"a\": 1 \"data\": []}", data(), 0),
        ] {
            let out = split(input.as_bytes(), framing, 100).await;
            assert_eq!(out.len(), before + 1, "{input:?}: {out:?}");
            assert!(out[before].starts_with("document: "), "{input:?}: {out:?}");
        }
        let deep = "[".repeat(MAX_DEPTH + 2);
        assert_eq!(
            split(deep.as_bytes(), top(), 1 << 20).await,
            ["document: value is nested too deeply"]
        );
    }

    #[tokio::test]
    async fn envelope_holds_the_other_top_level_members() {
        let input: &[u8] = br#"{"links": {"next": "/p2"}, "data": [1], "meta": 2}"#;
        let mut elements = Elements::new(input, Framing::array_at(["data"])).keep_envelope();
        while elements.next().await.is_some() {}
        assert_eq!(
            elements.envelope().unwrap(),
            br#"{"links":{"next": "/p2"},"meta":2}"#
        );

        let input: &[u8] = br#"{"errors": [{"status": "404"}]}"#;
        let mut elements = Elements::new(input, Framing::array_at(["data"])).keep_envelope();
        assert!(elements.next().await.unwrap().is_err());
        assert_eq!(
            elements.envelope().unwrap(),
            br#"{"errors":[{"status": "404"}]}"#
        );

        let mut elements = Elements::new(input, Framing::array_at(["data"]))
            .keep_envelope()
            .max_element_bytes(12);
        assert!(matches!(
            elements.next().await,
            Some(Err(Error::Document { message, .. }))
                if message == "the members around the array are too long"
        ));
    }

    #[tokio::test]
    async fn records_continue_after_an_invalid_element() {
        let input: &[u8] = br#"[1, "two", nul, 3]"#;
        let records: Vec<Result<u32, u64>> = Elements::new(input, top())
            .records::<u32>()
            .map(|r| {
                r.map_err(|e| match e {
                    Error::Invalid { position, .. } => position,
                    e => panic!("{e}"),
                })
            })
            .collect()
            .await;
        assert_eq!(records, [Ok(1), Err(2), Err(3), Ok(3)]);
    }

    #[tokio::test]
    async fn io_errors_end_the_stream() {
        struct Broken;
        impl AsyncRead for Broken {
            fn poll_read(
                self: std::pin::Pin<&mut Self>,
                _: &mut std::task::Context<'_>,
                _: &mut tokio::io::ReadBuf<'_>,
            ) -> std::task::Poll<std::io::Result<()>> {
                std::task::Poll::Ready(Err(std::io::ErrorKind::BrokenPipe.into()))
            }
        }
        for framing in [Framing::Lines, top()] {
            let records: Vec<Result<u32, Error>> =
                Elements::new(Broken, framing).records().collect().await;
            assert!(matches!(records.as_slice(), [Err(Error::Io(_))]));
        }
    }

    #[test]
    fn encoding_a_line() {
        let mut out = b"x".to_vec();
        encode_line(&[1.5, f64::NAN], &mut out).unwrap();
        assert_eq!(out, b"x[1.5,null]\n");

        let unencodable = std::collections::BTreeMap::from([((1, 2), 3)]);
        assert!(encode_line(&unencodable, &mut out).is_err());
        assert_eq!(out, b"x[1.5,null]\n");
    }

    #[tokio::test]
    async fn floats_and_wide_integers_round_trip_exactly() {
        let floats = [f64::MIN_POSITIVE, f64::MAX, 0.1 + 0.2, 1.0 / 3.0e300];
        let mut out = Vec::new();
        for f in floats {
            encode_line(&f, &mut out).unwrap();
        }
        let read: Vec<f64> = Elements::new(std::io::Cursor::new(out), Framing::Lines)
            .records::<f64>()
            .map(Result::unwrap)
            .collect()
            .await;
        assert_eq!(read, floats);

        let mut out = Vec::new();
        encode_line(&u128::MAX, &mut out).unwrap();
        let read: Vec<u128> = Elements::new(std::io::Cursor::new(out), Framing::Lines)
            .records::<u128>()
            .map(Result::unwrap)
            .collect()
            .await;
        assert_eq!(read, [u128::MAX]);
    }

    #[tokio::test]
    async fn allow_non_array_accepts_one_value_null_or_nothing() {
        for (input, expected, found) in [
            (r#"{"data":[1,2]}"#, &["1", "2"][..], true),
            (r#"{"a":0,"data":{"x":1},"b":2}"#, &[r#"{"x":1}"#][..], true),
            (r#"{"data":null}"#, &[][..], true),
            (r#"{"a":0}"#, &[][..], false),
            ("{}", &[][..], false),
        ] {
            let mut elements = Elements::new(input.as_bytes(), Framing::array_at(["data"]))
                .allow_non_array()
                .keep_envelope();
            let mut seen = Vec::new();
            while let Some(element) = elements.next().await {
                seen.push(String::from_utf8(element.unwrap().bytes.to_vec()).unwrap());
            }
            assert_eq!(seen, expected, "{input}");
            assert_eq!(elements.target_found(), found, "{input}");
        }
        for input in [r#"{"data":null} x"#, r#"{"data":{}"#, r#"{"a":0} x"#] {
            let mut elements =
                Elements::new(input.as_bytes(), Framing::array_at(["data"])).allow_non_array();
            let mut failed = false;
            while let Some(element) = elements.next().await {
                failed |= element.is_err();
            }
            assert!(failed, "{input}");
        }
    }
}
