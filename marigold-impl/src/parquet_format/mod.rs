//! Apache Parquet input and output.
//!
//! Rows are mapped to Arrow columns through their serde implementations. A struct (or
//! tuple or array) item has one column per field; any other item (an integer, a string,
//! an enum) is stored in a single column named `value`.
//!
//! [`read_parquet`] holds one decoded batch of [`READ_BATCH_ROWS`] rows at a time, next to
//! the compressed column chunks of the row group being read. [`write_parquet`] converts
//! rows in batches of [`WRITE_BATCH_ROWS`] and closes a row group after
//! [`MAX_ROW_GROUP_ROWS`] rows or about [`MAX_ROW_GROUP_BYTES`] encoded bytes. The file
//! footer is written when the input stream ends, so a file whose writer was stopped
//! earlier cannot be read.

mod untagged;

use std::fmt;
use std::path::Path;
use std::pin::Pin;
use std::sync::Arc;

use arrow_array::RecordBatch;
use arrow_schema::{DataType, FieldRef, Schema};
use futures::{Stream, StreamExt};
use parquet::arrow::{AsyncArrowWriter, ParquetRecordBatchStreamBuilder};
use parquet::basic::Compression;
use parquet::errors::ParquetError;
use parquet::file::properties::WriterProperties;
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_arrow::schema::{SchemaLike, TracingOptions};

use untagged::Untagged;

/// Rows decoded at a time by [`read_parquet`].
pub const READ_BATCH_ROWS: usize = 1024;
/// Rows buffered by [`write_parquet`] before they are encoded.
pub const WRITE_BATCH_ROWS: usize = 8 * 1024;
/// Most rows in one row group of a written file.
pub const MAX_ROW_GROUP_ROWS: usize = 128 * 1024;
/// Approximate size at which [`write_parquet`] closes a row group.
pub const MAX_ROW_GROUP_BYTES: usize = 64 * 1024 * 1024;

/// The compression of the column pages of a written file.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum ParquetCompression {
    #[default]
    Snappy,
    Gzip,
    Uncompressed,
}

impl From<ParquetCompression> for Compression {
    fn from(compression: ParquetCompression) -> Self {
        match compression {
            ParquetCompression::Snappy => Compression::SNAPPY,
            ParquetCompression::Gzip => Compression::GZIP(Default::default()),
            ParquetCompression::Uncompressed => Compression::UNCOMPRESSED,
        }
    }
}

/// Why an item of [`read_parquet`] could not be produced.
#[derive(Debug)]
pub enum ParquetReadError {
    /// The file is not Parquet, or a part of it could not be read. No further items
    /// follow.
    File(ParquetError),
    /// A row does not fit the requested type. `row` counts from 0.
    Row {
        row: usize,
        source: serde_arrow::Error,
    },
}

impl fmt::Display for ParquetReadError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ParquetReadError::File(e) => write!(f, "could not read Parquet file: {e}"),
            ParquetReadError::Row { row, source } => {
                write!(f, "could not deserialize Parquet row {row}: {source}")
            }
        }
    }
}

impl std::error::Error for ParquetReadError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            ParquetReadError::File(e) => Some(e),
            ParquetReadError::Row { source, .. } => Some(source),
        }
    }
}

type Rows<T> = Pin<Box<dyn Stream<Item = Result<T, ParquetReadError>> + Send>>;

/// The rows of the Parquet file at `path`. Columns are matched to fields by name, columns
/// without a field are ignored and an `Option` field without a column is `None`.
///
/// # Panics
///
/// If the file cannot be opened.
pub async fn read_parquet<T>(path: impl AsRef<Path>) -> Rows<T>
where
    T: DeserializeOwned + Send + 'static,
{
    let file = crate::tokio::fs::File::open(path)
        .await
        .expect("Marigold could not open file");
    rows(file).await
}

/// [`read_parquet`] for a Parquet file held in memory.
pub async fn from_bytes<T>(file: Vec<u8>) -> Rows<T>
where
    T: DeserializeOwned + Send + 'static,
{
    rows(std::io::Cursor::new(file)).await
}

async fn rows<T, R>(file: R) -> Rows<T>
where
    T: DeserializeOwned + Send + 'static,
    R: crate::tokio::io::AsyncRead + crate::tokio::io::AsyncSeek + Send + Unpin + 'static,
{
    let batches = match ParquetRecordBatchStreamBuilder::new(file).await {
        Ok(builder) => builder.with_batch_size(READ_BATCH_ROWS).build(),
        Err(e) => Err(e),
    };
    let batches = match batches {
        Ok(batches) => batches,
        Err(e) => {
            return Box::pin(futures::stream::iter([Err(ParquetReadError::File(e))]));
        }
    };

    // The underlying stream ends by itself after it has returned an error.
    let mut first_row = 0;
    Box::pin(batches.flat_map(move |batch| {
        let rows = match batch {
            Ok(batch) => {
                let rows = deserialize_batch(&batch, first_row);
                first_row += batch.num_rows();
                rows
            }
            Err(e) => vec![Err(ParquetReadError::File(e))],
        };
        futures::stream::iter(rows)
    }))
}

fn deserialize_batch<T: DeserializeOwned>(
    batch: &RecordBatch,
    first_row: usize,
) -> Vec<Result<T, ParquetReadError>> {
    match serde_arrow::Deserializer::from_record_batch(batch) {
        Ok(rows) => (0..rows.len())
            .filter_map(|index| Some((index, rows.get(index)?)))
            .map(|(index, row)| {
                T::deserialize(row).map_err(|source| ParquetReadError::Row {
                    row: first_row + index,
                    source,
                })
            })
            .collect(),
        Err(source) => vec![Err(ParquetReadError::Row {
            row: first_row,
            source,
        })],
    }
}

#[derive(Debug, Deserialize, Serialize)]
struct Value<T> {
    value: T,
}

/// The columns of a file of `T`, found from the type alone so that a stream without items
/// still produces a readable file with its columns.
struct Layout {
    fields: Vec<FieldRef>,
    /// Items are stored in a single `value` column, not spread over their own fields.
    wrapped: bool,
}

fn layout<T: DeserializeOwned>() -> Result<Layout, serde_arrow::Error> {
    let options = TracingOptions::default()
        .enums_without_data_as_strings(true)
        .strings_as_large_utf8(false)
        .sequence_as_large_list(false);
    let fields = Vec::<FieldRef>::from_type::<Value<T>>(options)?;
    Ok(match fields.as_slice() {
        [value] if !value.is_nullable() => match value.data_type() {
            DataType::Struct(children) => Layout {
                fields: children.iter().cloned().collect(),
                wrapped: false,
            },
            _ => Layout {
                fields,
                wrapped: true,
            },
        },
        _ => Layout {
            fields,
            wrapped: true,
        },
    })
}

impl Layout {
    fn batch<T: Serialize>(&self, items: &[T]) -> Result<RecordBatch, serde_arrow::Error> {
        if self.wrapped {
            let rows: Vec<_> = items
                .iter()
                .map(|value| Value {
                    value: Untagged(value),
                })
                .collect();
            serde_arrow::to_record_batch(&self.fields, &rows)
        } else {
            let rows: Vec<_> = items.iter().map(Untagged).collect();
            serde_arrow::to_record_batch(&self.fields, &rows)
        }
    }
}

/// Write every item of `stream` to a Parquet file at `path`, creating missing parent
/// directories and replacing an existing file.
///
/// The returned stream does the writing when it is polled and yields no items; `O` is
/// whatever item type the caller needs it to have.
///
/// # Panics
///
/// When polled, if `T` has no Parquet representation (for example `u128`, `i128` or an
/// enum with data in its variants, other than a Marigold `default` variant) or the file
/// cannot be written.
pub fn write_parquet<S, T, O>(
    stream: S,
    path: impl AsRef<Path>,
    compression: ParquetCompression,
) -> Pin<Box<dyn Stream<Item = O>>>
where
    S: Stream<Item = T> + 'static,
    T: Serialize + DeserializeOwned + 'static,
    O: 'static,
{
    let path = path.as_ref().to_owned();
    Box::pin(
        futures::stream::once(async move {
            write_all(stream, &path, compression).await;
            None
        })
        .filter_map(futures::future::ready),
    )
}

fn properties(compression: ParquetCompression) -> WriterProperties {
    WriterProperties::builder()
        .set_compression(compression.into())
        .set_max_row_group_row_count(Some(MAX_ROW_GROUP_ROWS))
        .set_max_row_group_bytes(Some(MAX_ROW_GROUP_BYTES))
        .build()
}

/// A Parquet file of `rows` in memory. It has the same columns as one written by
/// [`write_parquet`]. The rows are converted as one batch, so keep them few.
pub async fn to_bytes<T>(rows: &[&T], compression: ParquetCompression) -> Result<Vec<u8>, String>
where
    T: Serialize + DeserializeOwned + Sync,
{
    let error = |e: &dyn fmt::Display| format!("could not write Parquet: {e}");
    let layout = layout::<T>().map_err(|e| error(&e))?;
    let batch = layout.batch(rows).map_err(|e| error(&e))?;
    let schema = Arc::new(Schema::new(layout.fields));
    let mut file = Vec::new();
    let mut writer = AsyncArrowWriter::try_new(&mut file, schema, Some(properties(compression)))
        .map_err(|e| error(&e))?;
    writer.write(&batch).await.map_err(|e| error(&e))?;
    writer.close().await.map_err(|e| error(&e))?;
    Ok(file)
}

async fn write_all<S, T>(stream: S, path: &Path, compression: ParquetCompression)
where
    S: Stream<Item = T>,
    T: Serialize + DeserializeOwned,
{
    let layout = layout::<T>().expect("could not derive a Parquet schema for the items");

    if let Some(parent) = path.parent() {
        crate::tokio::fs::create_dir_all(parent)
            .await
            .expect("could not create parent directory for output file");
    }
    let file = crate::tokio::fs::File::create(path)
        .await
        .expect("Could not write to file");

    let properties = properties(compression);
    let schema = Arc::new(Schema::new(layout.fields.clone()));
    let mut writer = AsyncArrowWriter::try_new(file, schema, Some(properties))
        .expect("could not start Parquet file");

    let mut stream = std::pin::pin!(stream);
    let mut rows = Vec::new();
    loop {
        let item = stream.next().await;
        let done = item.is_none();
        rows.extend(item);
        if rows.len() >= WRITE_BATCH_ROWS || (done && !rows.is_empty()) {
            let batch = layout
                .batch(&rows)
                .expect("could not convert records to Parquet columns");
            writer
                .write(&batch)
                .await
                .expect("could not write records to Parquet");
            rows.clear();
        }
        if done {
            break;
        }
    }
    writer.close().await.expect("could not finish Parquet file");
}

#[cfg(test)]
mod tests;
