#![cfg(all(feature = "vortex", not(target_family = "wasm")))]

use std::path::PathBuf;

use futures::stream::{self, StreamExt};
use marigold_impl::vortex_io::{read, write, Error, Writer, BATCH_ROWS};
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq)]
enum Color {
    #[serde(rename = "crimson")]
    Red,
    Green,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq)]
struct Inner {
    label: String,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq)]
struct Row {
    id: i64,
    maybe: Option<u32>,
    never: Option<f64>,
    color: Color,
    inner: Inner,
    list: Vec<i16>,
    flag: bool,
    letter: char,
    short: marigold_impl::arrayvec::ArrayString<8>,
}

fn row(i: i64) -> Row {
    Row {
        id: i,
        // `None` for the whole first batch, so the column type cannot come from its values.
        maybe: (i >= BATCH_ROWS as i64 && i % 3 == 0).then_some(i as u32),
        never: None,
        color: if i % 2 == 0 { Color::Red } else { Color::Green },
        inner: Inner {
            label: format!("row {i}"),
        },
        list: vec![i as i16; (i % 3) as usize],
        flag: i % 5 == 0,
        letter: 'é',
        short: marigold_impl::arrayvec::ArrayString::from("abc").unwrap(),
    }
}

fn scratch(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("marigold-vortex-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    dir.join(name)
}

async fn write_rows<T>(path: &std::path::Path, rows: Vec<T>)
where
    T: Serialize + serde::de::DeserializeOwned,
{
    let out: Vec<()> = write(path, stream::iter(rows)).await.collect().await;
    assert!(out.is_empty());
}

async fn read_rows<T>(path: &std::path::Path) -> Vec<Result<T, Error>>
where
    T: serde::de::DeserializeOwned + Send + 'static,
{
    read::<T>(path).await.unwrap().collect().await
}

#[tokio::test]
async fn round_trips_more_than_one_batch() {
    let path = scratch("batches.vortex");
    let rows: Vec<Row> = (0..(2 * BATCH_ROWS as i64 + 7)).map(row).collect();
    write_rows(&path, rows.clone()).await;
    let read: Vec<Row> = read_rows(&path)
        .await
        .into_iter()
        .map(Result::unwrap)
        .collect();
    assert_eq!(read.len(), rows.len());
    assert!(read == rows);
}

#[tokio::test(flavor = "multi_thread")]
async fn round_trips_on_a_multi_thread_runtime() {
    let path = scratch("multi.vortex");
    let rows: Vec<Row> = (0..10).map(row).collect();
    write_rows(&path, rows.clone()).await;
    let read: Vec<Row> = read_rows(&path)
        .await
        .into_iter()
        .map(Result::unwrap)
        .collect();
    assert_eq!(read, rows);
}

#[tokio::test]
async fn empty_stream_writes_a_readable_file() {
    let path = scratch("empty.vortex");
    write_rows::<Row>(&path, vec![]).await;
    assert!(read_rows::<Row>(&path).await.is_empty());
}

#[tokio::test]
async fn creates_parent_directories() {
    let path = scratch("nested/deeper/out.vortex");
    write_rows(&path, vec![row(1)]).await;
    assert_eq!(read_rows::<Row>(&path).await.len(), 1);
}

#[tokio::test]
async fn widens_narrows_and_ignores_columns() {
    #[derive(Serialize, Deserialize, Debug)]
    struct Written {
        a: u8,
        b: i64,
        extra: String,
    }
    #[derive(Deserialize, Debug, PartialEq)]
    struct Read {
        b: u8,
        a: i32,
    }
    let path = scratch("lenient.vortex");
    let written = |a, b| Written {
        a,
        b,
        extra: "x".to_string(),
    };
    write_rows(&path, vec![written(1, 2), written(3, 1000), written(5, 6)]).await;

    let rows = read_rows::<Read>(&path).await;
    assert_eq!(rows.len(), 3);
    assert_eq!(rows[0].as_ref().unwrap(), &Read { a: 1, b: 2 });
    // 1000 does not fit in a u8: that row alone fails.
    assert!(matches!(rows[1], Err(Error::Conversion(_))));
    assert_eq!(rows[2].as_ref().unwrap(), &Read { a: 5, b: 6 });
}

#[tokio::test]
async fn missing_column_is_an_error_for_each_row() {
    #[derive(Serialize, Deserialize)]
    struct Written {
        a: i32,
    }
    #[derive(Deserialize, Debug)]
    #[allow(dead_code)]
    struct Read {
        b: i32,
    }
    let path = scratch("missing-column.vortex");
    write_rows(&path, vec![Written { a: 1 }, Written { a: 2 }]).await;
    let rows = read_rows::<Read>(&path).await;
    assert_eq!(rows.len(), 2);
    assert!(rows.iter().all(Result::is_err));
}

#[tokio::test]
async fn unreadable_files_are_errors() {
    let missing = read::<Row>(scratch("does-not-exist.vortex")).await;
    assert!(matches!(missing.err(), Some(Error::Io(_))));

    let path = scratch("garbage.vortex");
    std::fs::write(&path, b"id,maybe\n1,2\n").unwrap();
    assert!(matches!(
        read::<Row>(&path).await.err(),
        Some(Error::Vortex(_))
    ));
}

#[tokio::test]
async fn a_file_that_is_not_a_table_is_an_error() {
    use vortex::array::IntoArray;
    use vortex::file::WriteOptionsSessionExt;
    use vortex::io::session::RuntimeSessionExt;
    use vortex::VortexSessionDefault;

    let path = scratch("array.vortex");
    let array = vortex::array::arrays::PrimitiveArray::from_iter([1u64, 2, 3]);
    vortex::session::VortexSession::default()
        .with_tokio()
        .write_options()
        .write(
            tokio::fs::File::create(&path).await.unwrap(),
            array.into_array().to_array_stream(),
        )
        .await
        .unwrap();
    assert!(matches!(
        read::<Row>(&path).await.err(),
        Some(Error::NotATable(_))
    ));
}

#[tokio::test]
async fn unstorable_types_do_not_touch_the_file() {
    #[derive(Serialize, Deserialize)]
    struct Wide {
        a: u128,
    }
    let path = scratch("keep.vortex");
    std::fs::write(&path, b"precious").unwrap();
    assert!(matches!(
        Writer::<Wide>::create(&path).await.err(),
        Some(Error::Conversion(_))
    ));
    assert!(matches!(
        Writer::<i32>::create(&path).await.err(),
        Some(Error::Conversion(_))
    ));
    assert_eq!(std::fs::read(&path).unwrap(), b"precious");
}

#[tokio::test]
async fn enum_variant_with_data_cannot_be_written() {
    #[derive(Serialize, Deserialize, Debug)]
    enum Sound {
        Meow,
        Other(String),
    }
    #[derive(Serialize, Deserialize, Debug)]
    struct Cat {
        sound: Sound,
    }
    let path = scratch("variant.vortex");
    let mut writer = match Writer::<Cat>::create(&path).await {
        Ok(writer) => writer,
        // Rejecting the type outright is fine too.
        Err(_) => return,
    };
    writer.push(Cat { sound: Sound::Meow }).await.unwrap();
    writer
        .push(Cat {
            sound: Sound::Other("purr".to_string()),
        })
        .await
        .unwrap();
    assert!(writer.finish().await.is_err());
}
