use super::*;
use arrayvec::ArrayString;
use arrow_array::{
    ArrayRef, Float32Array, Int32Array, Int64Array, StringArray, StringViewArray, UInt8Array,
};
use parquet::arrow::ArrowWriter;

#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq)]
enum Color {
    #[serde(rename = "red")]
    Red,
    Green,
}

/// The shape Marigold generates for `enum Tag { A, default Other(string_8) }`.
#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq)]
#[serde(try_from = "String")]
enum Tag {
    A,
    #[serde(skip_deserializing)]
    Other(ArrayString<8>),
}

impl TryFrom<String> for Tag {
    type Error = arrayvec::CapacityError<()>;

    fn try_from(s: String) -> Result<Self, Self::Error> {
        Ok(match s.as_str() {
            "A" => Tag::A,
            other => {
                Tag::Other(ArrayString::from(other).map_err(|_| arrayvec::CapacityError::new(()))?)
            }
        })
    }
}

#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq)]
struct Row {
    id: u32,
    name: ArrayString<8>,
    score: f64,
    letter: char,
    color: Color,
    maybe_color: Option<Color>,
    maybe: Option<i64>,
    tag: Tag,
    maybe_tag: Option<Tag>,
}

fn row(id: u32) -> Row {
    Row {
        id,
        name: ArrayString::from("n\u{e9}").unwrap(),
        score: f64::from(id) / 2.0,
        letter: '\u{1f600}',
        color: if id.is_multiple_of(2) {
            Color::Red
        } else {
            Color::Green
        },
        maybe_color: (id.is_multiple_of(3)).then_some(Color::Red),
        maybe: (id.is_multiple_of(2)).then_some(-i64::from(id)),
        tag: Tag::Other(ArrayString::from("zz").unwrap()),
        maybe_tag: (id.is_multiple_of(2)).then_some(Tag::A),
    }
}

struct Scratch(std::path::PathBuf);

impl Scratch {
    fn new(name: &str) -> Self {
        Scratch(std::env::temp_dir().join(format!(
            "marigold-impl-parquet-{}-{name}.parquet",
            std::process::id()
        )))
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

async fn write<T>(path: &Path, items: Vec<T>, compression: ParquetCompression)
where
    T: Serialize + DeserializeOwned + 'static,
{
    let written: Vec<()> =
        write_parquet::<_, _, ()>(futures::stream::iter(items), path, compression)
            .collect()
            .await;
    assert!(written.is_empty());
}

async fn read<T>(path: &Path) -> Vec<Result<T, ParquetReadError>>
where
    T: DeserializeOwned + Send + 'static,
{
    read_parquet(path).await.collect().await
}

async fn read_ok<T>(path: &Path) -> Vec<T>
where
    T: DeserializeOwned + Send + 'static,
{
    read(path).await.into_iter().map(Result::unwrap).collect()
}

async fn columns(path: &Path) -> Vec<(String, DataType)> {
    let file = tokio::fs::File::open(path).await.unwrap();
    let builder = ParquetRecordBatchStreamBuilder::new(file).await.unwrap();
    builder
        .schema()
        .fields()
        .iter()
        .map(|f| (f.name().clone(), f.data_type().clone()))
        .collect()
}

#[tokio::test]
async fn structs_round_trip_with_every_compression() {
    for (name, compression) in [
        ("snappy", ParquetCompression::Snappy),
        ("gzip", ParquetCompression::Gzip),
        ("none", ParquetCompression::Uncompressed),
    ] {
        let path = Scratch::new(name);
        let rows: Vec<Row> = (0..10).map(row).collect();
        write(&path.0, rows.clone(), compression).await;
        assert_eq!(read_ok::<Row>(&path.0).await, rows);

        let file = tokio::fs::File::open(&path.0).await.unwrap();
        let builder = ParquetRecordBatchStreamBuilder::new(file).await.unwrap();
        let used = builder.metadata().row_group(0).column(0).compression();
        assert_eq!(
            std::mem::discriminant(&used),
            std::mem::discriminant(&Compression::from(compression))
        );
    }
}

#[tokio::test]
async fn more_rows_than_a_batch_and_a_row_group() {
    let path = Scratch::new("large");
    let count = MAX_ROW_GROUP_ROWS as u32 + WRITE_BATCH_ROWS as u32 + 3;
    write(
        &path.0,
        (0..count).collect::<Vec<u32>>(),
        ParquetCompression::Snappy,
    )
    .await;
    let file = tokio::fs::File::open(&path.0).await.unwrap();
    let builder = ParquetRecordBatchStreamBuilder::new(file).await.unwrap();
    assert_eq!(builder.metadata().num_row_groups(), 2);
    let read: Vec<Value<u32>> = read_ok(&path.0).await;
    assert!(read.iter().map(|v| v.value).eq(0..count));
}

#[tokio::test]
async fn an_empty_stream_writes_a_readable_file_with_its_columns() {
    let path = Scratch::new("empty");
    write(&path.0, Vec::<Row>::new(), ParquetCompression::Snappy).await;
    assert!(read::<Row>(&path.0).await.is_empty());
    let names: Vec<_> = columns(&path.0).await.into_iter().map(|c| c.0).collect();
    assert_eq!(
        names,
        [
            "id",
            "name",
            "score",
            "letter",
            "color",
            "maybe_color",
            "maybe",
            "tag",
            "maybe_tag"
        ]
    );
}

#[tokio::test]
async fn items_that_are_not_structs() {
    let path = Scratch::new("values");
    write(&path.0, vec![Color::Green], ParquetCompression::Snappy).await;
    assert_eq!(columns(&path.0).await[0].0, "value");
    assert_eq!(
        read_ok::<Value<Color>>(&path.0).await[0].value,
        Color::Green
    );

    write(&path.0, vec![Some(1_i32), None], ParquetCompression::Snappy).await;
    let read: Vec<Value<Option<i32>>> = read_ok(&path.0).await;
    assert_eq!([read[0].value, read[1].value], [Some(1), None]);

    write(&path.0, vec![[1_u8, 2], [3, 4]], ParquetCompression::Snappy).await;
    let names: Vec<_> = columns(&path.0).await.into_iter().map(|c| c.0).collect();
    assert_eq!(names, ["0", "1"]);
    assert_eq!(read_ok::<(u8, u8)>(&path.0).await, [(1, 2), (3, 4)]);
}

#[tokio::test]
async fn nested_values_round_trip() {
    #[derive(Serialize, Deserialize, Debug, PartialEq, Clone)]
    struct Nested {
        inner: Row,
        list: Vec<Tag>,
    }
    let path = Scratch::new("nested");
    let rows = vec![Nested {
        inner: row(1),
        list: vec![Tag::A, Tag::Other(ArrayString::from("q").unwrap())],
    }];
    write(&path.0, rows.clone(), ParquetCompression::Snappy).await;
    assert_eq!(read_ok::<Nested>(&path.0).await, rows);
}

fn write_columns(path: &Path, columns: Vec<(&str, ArrayRef)>) {
    let batch = RecordBatch::try_from_iter(columns).unwrap();
    let file = std::fs::File::create(path).unwrap();
    let mut writer = ArrowWriter::try_new(file, batch.schema(), None).unwrap();
    writer.write(&batch).unwrap();
    writer.close().unwrap();
}

#[derive(Serialize, Deserialize, Debug, PartialEq)]
struct Narrow {
    id: u8,
    color: Color,
    name: ArrayString<4>,
    ratio: f64,
    absent: Option<u8>,
}

/// Column types other writers use, extra columns, another column order and rows that do
/// not fit the struct.
#[tokio::test]
async fn reading_a_file_from_another_writer() {
    let path = Scratch::new("foreign");
    write_columns(
        &path.0,
        vec![
            (
                "name",
                Arc::new(StringViewArray::from(vec![
                    Some("ab"),
                    Some("abcde"),
                    Some("c"),
                    None,
                    Some("d"),
                ])) as ArrayRef,
            ),
            ("extra", Arc::new(UInt8Array::from(vec![0; 5]))),
            ("id", Arc::new(Int64Array::from(vec![1_i64, 2, 300, 4, 5]))),
            (
                "color",
                Arc::new(StringArray::from(vec![
                    "red", "Green", "red", "red", "blue",
                ])),
            ),
            ("ratio", Arc::new(Float32Array::from(vec![0.5; 5]))),
        ],
    );
    let rows = read::<Narrow>(&path.0).await;
    assert_eq!(rows.len(), 5);
    assert_eq!(
        *rows[0].as_ref().unwrap(),
        Narrow {
            id: 1,
            color: Color::Red,
            name: ArrayString::from("ab").unwrap(),
            ratio: 0.5,
            absent: None,
        }
    );
    // A string that is too long, an integer out of range, a null and an unknown variant.
    for (index, result) in rows.iter().enumerate().skip(1) {
        match result {
            Err(ParquetReadError::Row { row, .. }) => assert_eq!(*row, index),
            other => panic!("row {index}: {other:?}"),
        }
    }
}

#[tokio::test]
async fn row_numbers_continue_across_batches() {
    let path = Scratch::new("row-numbers");
    let mut values = vec![1_i32; READ_BATCH_ROWS + 2];
    values[READ_BATCH_ROWS + 1] = -1;
    write_columns(
        &path.0,
        vec![("value", Arc::new(Int32Array::from(values)) as ArrayRef)],
    );
    let rows = read::<Value<u32>>(&path.0).await;
    match rows.last() {
        Some(Err(ParquetReadError::Row { row, .. })) => assert_eq!(*row, READ_BATCH_ROWS + 1),
        other => panic!("{other:?}"),
    }
}

#[tokio::test]
async fn a_file_that_is_not_parquet_is_one_error() {
    let path = Scratch::new("garbage");
    std::fs::write(&path.0, "id,name\n1,a\n").unwrap();
    let rows = read::<Row>(&path.0).await;
    assert_eq!(rows.len(), 1);
    assert!(matches!(rows[0], Err(ParquetReadError::File(_))));
}

#[tokio::test]
#[should_panic(expected = "Marigold could not open file")]
async fn a_missing_file_panics() {
    read::<Row>(&Scratch::new("missing").0).await;
}

#[tokio::test]
async fn missing_parent_directories_are_created() {
    let dir = std::env::temp_dir().join(format!("marigold-parquet-dirs-{}", std::process::id()));
    let path = dir.join("a/b.parquet");
    write(&path, vec![1_u8], ParquetCompression::Snappy).await;
    assert!(path.is_file());
    std::fs::remove_dir_all(dir).unwrap();
}

#[tokio::test]
#[should_panic(expected = "could not derive a Parquet schema")]
async fn types_without_a_parquet_representation_panic() {
    let path = Scratch::new("u128");
    write(&path.0, vec![1_u128], ParquetCompression::Snappy).await;
}
