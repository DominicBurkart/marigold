//! Reading and writing [Vortex](https://vortex.dev) columnar files, behind the `vortex`
//! feature.
//!
//! Rows are converted to and from serde types with `serde_arrow`, so a file is a table with
//! one column per struct field. Both directions work in batches of at most [`BATCH_ROWS`]
//! rows.
//!
//! Like the rest of Marigold's file IO, these functions must run on a Tokio runtime.
//!
//! This module does not exist on wasm targets, so a program that uses Vortex files does not
//! compile there.

use std::fmt;
use std::path::Path;
use std::pin::Pin;

use arrow_array::{Array, RecordBatch, StructArray};
use arrow_schema::{FieldRef, Schema};
use futures::stream::{self, Stream, StreamExt};
use serde::de::DeserializeOwned;
use serde::Serialize;
use serde_arrow::schema::{SchemaLike, TracingOptions};
use vortex::array::dtype::DType;
use vortex::array::{ArrayRef, VortexSessionExecute};
use vortex::arrow::{ArrowSessionExt, ExecuteArrowExt};
use vortex::file::VortexFile;
use vortex::file::{OpenOptionsSessionExt, WriteOptionsSessionExt};
use vortex::io::session::RuntimeSessionExt;
use vortex::layout::scan::split_by::SplitBy;
use vortex::session::VortexSession;
use vortex::VortexSessionDefault;

/// The largest number of rows converted at once, when reading and when writing.
pub const BATCH_ROWS: usize = 8192;

/// Why a Vortex file could not be read or written.
#[derive(Debug)]
#[non_exhaustive]
pub enum Error {
    /// The file system refused an operation.
    Io(std::io::Error),
    /// Vortex could not read or write the file, for example because it is not a Vortex file.
    Vortex(vortex::error::VortexError),
    /// A row could not be converted to or from the Rust type.
    Conversion(serde_arrow::Error),
    /// The file holds something other than a table of non-null rows.
    NotATable(String),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Io(e) => write!(f, "IO error: {e}"),
            Error::Vortex(e) => write!(f, "Vortex error: {e}"),
            Error::Conversion(e) => write!(f, "could not convert a row: {e}"),
            Error::NotATable(dtype) => write!(
                f,
                "expected a Vortex file of non-null structs, found {dtype}"
            ),
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Error::Io(e) => Some(e),
            Error::Vortex(e) => Some(e),
            Error::Conversion(e) => Some(e),
            Error::NotATable(_) => None,
        }
    }
}

impl From<std::io::Error> for Error {
    fn from(e: std::io::Error) -> Self {
        Error::Io(e)
    }
}

impl From<vortex::error::VortexError> for Error {
    fn from(e: vortex::error::VortexError) -> Self {
        Error::Vortex(e)
    }
}

impl From<serde_arrow::Error> for Error {
    fn from(e: serde_arrow::Error) -> Self {
        Error::Conversion(e)
    }
}

fn session() -> VortexSession {
    VortexSession::default().with_tokio()
}

/// The rows of a Vortex file, as returned by [`read`].
pub type Rows<T> = Pin<Box<dyn Stream<Item = Result<T, Error>> + Send>>;

/// Opens the Vortex file at `path` and streams its rows as `T`.
///
/// Columns are matched to the fields of `T` by name, and columns that `T` does not have are
/// ignored. A row that cannot be converted to `T` is an `Err` item and the stream goes on.
/// A part of the file that cannot be decoded is an `Err` item that ends the stream.
///
/// # Errors
///
/// Fails if the file cannot be opened, is not a Vortex file, or does not hold a table.
pub async fn read<T>(path: impl AsRef<Path>) -> Result<Rows<T>, Error>
where
    T: DeserializeOwned + Send + 'static,
{
    let session = session();
    // `open_path` reports a missing file as a Vortex error; check first to keep the IO error.
    crate::tokio::fs::metadata(path.as_ref()).await?;
    let file = session.open_options().open_path(path).await?;
    rows(session, file)
}

/// [`read`] for a Vortex file held in memory. Must be called in a Tokio runtime.
pub fn from_bytes<T>(file: Vec<u8>) -> Result<Rows<T>, Error>
where
    T: DeserializeOwned + Send + 'static,
{
    let session = session();
    let file = session.open_options().open_buffer(file)?;
    rows(session, file)
}

fn rows<T>(session: VortexSession, file: VortexFile) -> Result<Rows<T>, Error>
where
    T: DeserializeOwned + Send + 'static,
{
    match file.dtype() {
        DType::Struct(..) if !file.dtype().is_nullable() => {}
        other => return Err(Error::NotATable(other.to_string())),
    }
    let chunks = file
        .scan()?
        .with_split_by(SplitBy::LayoutSubSplitting {
            max_rows: BATCH_ROWS as u64,
        })
        .into_array_stream()?;

    let batches = stream::unfold(Some(Box::pin(chunks)), move |chunks| {
        let session = session.clone();
        async move {
            let mut chunks = chunks?;
            let chunk = chunks.next().await?;
            Some(match decode::<T>(&session, chunk) {
                Ok(rows) => (rows, Some(chunks)),
                Err(e) => (vec![Err(e)], None),
            })
        }
    });
    Ok(Box::pin(batches.flat_map(stream::iter)))
}

fn decode<T: DeserializeOwned>(
    session: &VortexSession,
    chunk: vortex::error::VortexResult<ArrayRef>,
) -> Result<Vec<Result<T, Error>>, Error> {
    let chunk = chunk?;
    let array = chunk.execute_arrow(None, &mut session.create_execution_ctx())?;
    let table = array
        .as_any()
        .downcast_ref::<StructArray>()
        .filter(|table| table.null_count() == 0)
        .ok_or_else(|| Error::NotATable(array.data_type().to_string()))?;
    let batch = RecordBatch::from(table.clone());
    let deserializer = serde_arrow::Deserializer::from_record_batch(&batch)?;
    Ok(deserializer
        .iter()
        .map(|row| T::deserialize(row).map_err(Error::from))
        .collect())
}

/// The columns of a file of `T`.
fn columns<T: Serialize + DeserializeOwned>() -> Result<Vec<FieldRef>, Error> {
    Ok(Vec::<FieldRef>::from_type::<T>(
        TracingOptions::default()
            .enums_without_data_as_strings(true)
            .from_type_budget(10_000),
    )?)
}

/// A Vortex file of `rows` in memory, with the columns [`Writer`] would give it. Must be
/// called in a Tokio runtime. The rows are converted as one batch, so keep them few.
pub async fn to_bytes<T>(rows: &[&T]) -> Result<Vec<u8>, Error>
where
    T: Serialize + DeserializeOwned + Sync,
{
    let fields = columns::<T>()?;
    let schema = Schema::new(fields.clone());
    let session = session();
    let dtype = session.arrow().from_arrow_schema(&schema)?;
    let batch = serde_arrow::to_record_batch(&fields, &rows)?;
    let array = session.arrow().from_arrow_record_batch(batch, &schema)?;
    let mut file = Vec::new();
    let mut writer = session.write_options().writer(&mut file, dtype);
    writer.push(array).await?;
    writer.finish().await?;
    Ok(file)
}

/// Writes rows of type `T` to a Vortex file.
///
/// The columns come from the type `T`, not from the rows, so a file with no rows still has
/// them and an `Option` field is nullable even if every row is `Some`. That is why `T` must be
/// [`Deserialize`](serde::Deserialize) as well as [`Serialize`]. `T` must be a struct. Some
/// types cannot be stored, among them `u128`, `i128` and enum variants that hold data.
///
/// The file is complete only after [`Writer::finish`].
pub struct Writer<T> {
    session: VortexSession,
    fields: Vec<FieldRef>,
    schema: Schema,
    file: vortex::file::Writer<'static>,
    rows: Vec<T>,
}

impl<T: Serialize + DeserializeOwned> Writer<T> {
    /// Creates the file at `path`, replacing any file there, and its parent directories.
    ///
    /// # Errors
    ///
    /// Fails if `T` cannot be stored as a table, in which case no file is touched, or if the
    /// file cannot be created.
    pub async fn create(path: impl AsRef<Path>) -> Result<Self, Error> {
        let fields = columns::<T>()?;
        let schema = Schema::new(fields.clone());
        let session = session();
        let dtype = session.arrow().from_arrow_schema(&schema)?;

        let path = path.as_ref();
        if let Some(parent) = path.parent().filter(|p| !p.as_os_str().is_empty()) {
            crate::tokio::fs::create_dir_all(parent).await?;
        }
        let file = crate::tokio::fs::File::create(path).await?;
        let file = session.write_options().writer(file, dtype);
        Ok(Self {
            session,
            fields,
            schema,
            file,
            rows: Vec::new(),
        })
    }

    /// Adds a row. Rows are buffered and written in batches of [`BATCH_ROWS`].
    ///
    /// # Errors
    ///
    /// Fails if a full batch cannot be converted or written.
    pub async fn push(&mut self, row: T) -> Result<(), Error> {
        self.rows.push(row);
        if self.rows.len() >= BATCH_ROWS {
            self.write_batch().await?;
        }
        Ok(())
    }

    /// Writes the remaining rows and the file footer.
    ///
    /// # Errors
    ///
    /// Fails if the rows cannot be converted or the file cannot be written.
    pub async fn finish(mut self) -> Result<(), Error> {
        if !self.rows.is_empty() {
            self.write_batch().await?;
        }
        self.file.finish().await?;
        Ok(())
    }

    async fn write_batch(&mut self) -> Result<(), Error> {
        let batch = serde_arrow::to_record_batch(&self.fields, &self.rows)?;
        self.rows.clear();
        let array = self
            .session
            .arrow()
            .from_arrow_record_batch(batch, &self.schema)?;
        self.file.push(array).await?;
        Ok(())
    }
}

/// Creates the file at `path` and returns a stream that writes every item of `rows` to it.
///
/// The returned stream has no items. The file is complete once it has ended. This is what
/// `write_file(path, vortex)` compiles to; use [`Writer`] to handle errors.
///
/// # Panics
///
/// Panics if the file cannot be created or written, or if a row cannot be converted.
pub async fn write<T, S>(path: impl AsRef<Path>, rows: S) -> impl Stream<Item = ()>
where
    T: Serialize + DeserializeOwned,
    S: Stream<Item = T>,
{
    let mut writer = Writer::<T>::create(path)
        .await
        .unwrap_or_else(|e| panic!("could not write to Vortex file: {e}"));
    stream::once(async move {
        let mut rows = std::pin::pin!(rows);
        while let Some(row) = rows.next().await {
            writer
                .push(row)
                .await
                .unwrap_or_else(|e| panic!("could not write record to Vortex file: {e}"));
        }
        writer
            .finish()
            .await
            .unwrap_or_else(|e| panic!("could not finish Vortex file: {e}"));
    })
    .filter_map(|()| futures::future::ready(None))
}
