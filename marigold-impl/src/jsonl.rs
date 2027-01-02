//! [JSON Lines](https://jsonlines.org/) files: one JSON value per line, optionally gzipped.
//!
//! This is the file transport of the [`crate::json`] codec. Both directions stream. Memory
//! use is bounded by the longest line, not by the size of the file; a line longer than
//! [`FILE_MAX_ELEMENT_BYTES`] is an error.

use crate::json::{encode_line, Elements, Error, Framing, FILE_MAX_ELEMENT_BYTES};
use crate::tokio::fs;
use async_compression::tokio::{bufread::GzipDecoder, write::GzipEncoder};
use futures::{Stream, StreamExt};
use serde::{de::DeserializeOwned, Serialize};
use std::path::Path;
use std::pin::Pin;
use tokio::io::{AsyncRead, AsyncWrite, AsyncWriteExt, BufReader, BufWriter};

/// Stream the records of the JSON Lines file at `path`, decompressing it if `gzip`.
///
/// Blank lines and a leading byte order mark are skipped. A gzip file may consist of
/// several members, as produced by appending one gzip file to another. A line that is not
/// a `T` is an error, after which the stream continues with the next line; after an error
/// reading the file, the stream ends.
///
/// Returns an error if the file cannot be opened.
pub async fn read<T: DeserializeOwned + 'static>(
    path: impl AsRef<Path>,
    gzip: bool,
) -> std::io::Result<impl Stream<Item = Result<T, Error>> + Unpin> {
    let file = fs::File::open(path).await?;
    let reader: Box<dyn AsyncRead + Unpin + Send> = if gzip {
        let mut decoder = GzipDecoder::new(BufReader::new(file));
        decoder.multiple_members(true);
        Box::new(decoder)
    } else {
        Box::new(file)
    };
    Ok(Elements::new(reader, Framing::Lines)
        .max_element_bytes(FILE_MAX_ELEMENT_BYTES)
        .records())
}

/// An open JSON Lines output file.
pub struct Writer {
    sink: Pin<Box<dyn AsyncWrite + Send>>,
}

impl Writer {
    /// Create (or truncate) the file at `path`, creating its parent directories. The
    /// output is compressed if `gzip`.
    pub async fn create(path: impl AsRef<Path>, gzip: bool) -> std::io::Result<Self> {
        let path = path.as_ref();
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).await?;
        }
        let file = BufWriter::new(fs::File::create(path).await?);
        let sink: Pin<Box<dyn AsyncWrite + Send>> = if gzip {
            Box::pin(GzipEncoder::new(file))
        } else {
            Box::pin(file)
        };
        Ok(Writer { sink })
    }

    /// Write every item of `items` as one line, then flush and close the file.
    ///
    /// The returned stream yields nothing; it must be polled to completion for the file
    /// to be written. Non-finite floats are written as `null`, as JSON has no
    /// representation for them.
    ///
    /// # Panics
    ///
    /// The returned stream panics if an item cannot be serialized or the file cannot be
    /// written.
    pub fn write_all<S>(self, items: S) -> impl Stream<Item = ()>
    where
        S: Stream,
        S::Item: Serialize,
    {
        let mut sink = self.sink;
        futures::stream::once(async move {
            let mut items = Box::pin(items);
            let mut line = Vec::new();
            while let Some(item) = items.next().await {
                line.clear();
                // The item is consumed here so that it is not held across the write,
                // which would require it to be `Send`.
                serialize_line(item, &mut line);
                sink.write_all(&line)
                    .await
                    .expect("could not write record to JSON Lines file");
            }
            sink.shutdown()
                .await
                .expect("could not finish writing JSON Lines file");
        })
        .filter_map(|()| futures::future::ready(None))
    }
}

fn serialize_line<T: Serialize>(item: T, line: &mut Vec<u8>) {
    encode_line(&item, line).expect("could not serialize record as JSON");
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    #[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
    struct Row {
        id: u32,
        name: String,
        score: Option<f64>,
    }

    fn row(id: u32, score: Option<f64>) -> Row {
        Row {
            id,
            name: format!("row \"{id}\"\nü"),
            score,
        }
    }

    fn scratch(name: &str) -> PathBuf {
        crate::test_scratch_dir().join(format!("marigold-jsonl-{}-{name}", std::process::id()))
    }

    async fn write<T: Serialize>(path: &Path, gzip: bool, items: Vec<T>) {
        let written: Vec<()> = Writer::create(path, gzip)
            .await
            .unwrap()
            .write_all(futures::stream::iter(items))
            .collect()
            .await;
        assert!(written.is_empty());
    }

    async fn read_all<T: DeserializeOwned + 'static>(
        path: &Path,
        gzip: bool,
    ) -> Vec<Result<T, Error>> {
        read(path, gzip).await.unwrap().collect().await
    }

    async fn read_ok<T: DeserializeOwned + 'static>(path: &Path, gzip: bool) -> Vec<T> {
        read_all(path, gzip)
            .await
            .into_iter()
            .map(Result::unwrap)
            .collect()
    }

    #[tokio::test]
    async fn round_trip_plain_and_gzip() {
        // Enough rows to fill the write buffer several times.
        let expected = || (0..2_000).map(|i| row(i, (i % 2 == 0).then_some(0.1 + f64::from(i))));
        for gzip in [false, true] {
            let path = scratch(if gzip { "rt.jsonl.gz" } else { "rt.jsonl" });
            write(&path, gzip, expected().collect()).await;
            assert_eq!(
                read_ok::<Row>(&path, gzip).await,
                expected().collect::<Vec<_>>()
            );
            let bytes = std::fs::read(&path).unwrap();
            assert_eq!(bytes.starts_with(&[0x1f, 0x8b]), gzip);
            std::fs::remove_file(path).unwrap();
        }
    }

    #[tokio::test]
    async fn writes_one_value_per_line_and_creates_parents() {
        let dir = scratch("nested");
        let path = dir.join("a/b/out.jsonl");
        write(&path, false, vec![[1, 2], [3, 4]]).await;
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "[1,2]\n[3,4]\n");
        std::fs::remove_dir_all(dir).unwrap();
    }

    #[tokio::test]
    async fn empty_stream_truncates_the_file() {
        for gzip in [false, true] {
            let path = scratch(if gzip { "empty.gz" } else { "empty" });
            std::fs::write(&path, "stale").unwrap();
            write(&path, gzip, Vec::<Row>::new()).await;
            assert!(read_ok::<Row>(&path, gzip).await.is_empty());
            std::fs::remove_file(path).unwrap();
        }
    }

    #[tokio::test]
    async fn a_bad_line_is_an_error_and_long_lines_are_allowed() {
        let path = scratch("bad.jsonl");
        // Far longer than the codec's default bound, which is meant for networks.
        let long = "x".repeat(1 << 20);
        std::fs::write(&path, format!("\"a\"\nnot json\n\"{long}\"\n")).unwrap();
        let records: Vec<Result<String, Error>> = read_all(&path, false).await;
        assert!(matches!(
            records.as_slice(),
            [Ok(a), Err(Error::Invalid { position: 2, .. }), Ok(b)] if a == "a" && *b == long
        ));
        std::fs::remove_file(path).unwrap();
    }

    #[tokio::test]
    async fn a_corrupt_gzip_file_yields_one_error_and_ends() {
        let path = scratch("corrupt.gz");
        std::fs::write(&path, "not gzip at all").unwrap();
        let records: Vec<Result<u32, Error>> = read_all(&path, true).await;
        assert!(matches!(records.as_slice(), [Err(Error::Io(_))]));
        std::fs::remove_file(path).unwrap();
    }

    #[tokio::test]
    async fn reads_every_member_of_a_gzip_file() {
        let (first, second) = (scratch("one.gz"), scratch("two.gz"));
        write(&first, true, vec![1, 2]).await;
        write(&second, true, vec![3]).await;
        let mut joined = std::fs::read(&first).unwrap();
        joined.extend(std::fs::read(&second).unwrap());
        std::fs::write(&first, joined).unwrap();
        assert_eq!(read_ok::<u32>(&first, true).await, [1, 2, 3]);
        std::fs::remove_file(first).unwrap();
        std::fs::remove_file(second).unwrap();
    }

    #[tokio::test]
    async fn a_missing_file_fails_to_open() {
        let error = read::<u32>(scratch("missing.jsonl"), false)
            .await
            .err()
            .unwrap();
        assert_eq!(error.kind(), std::io::ErrorKind::NotFound);
    }
}
