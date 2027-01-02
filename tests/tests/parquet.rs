#![cfg(all(feature = "parquet", not(target_family = "wasm")))]

use marigold::m;
use marigold::marigold_impl::arrayvec::ArrayString;
use marigold::marigold_impl::futures::stream;
use marigold::marigold_impl::parquet_format::{read_parquet, write_parquet, ParquetCompression};
use marigold::marigold_impl::StreamExt;
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize)]
struct StoredReading {
    sensor: ArrayString<8>,
    value: i32,
}

#[tokio::test]
async fn read_file_reads_parquet_rows() {
    let path = "/tmp/marigold-read.parquet";
    let rows = (0..3).map(|i| StoredReading {
        sensor: ArrayString::from("a").unwrap(),
        value: i * 10,
    });
    let _: Vec<()> =
        write_parquet::<_, _, ()>(stream::iter(rows), path, ParquetCompression::Snappy)
            .collect()
            .await;

    let values = m!(
        struct Reading { sensor: string_8, value: i32, }
        fn value(r: Reading) -> i32 { r.value }
        read_file("/tmp/marigold-read.parquet", parquet, struct=Reading)
            .ok_or_panic()
            .map(value)
            .return
    )
    .await
    .collect::<Vec<i32>>()
    .await;
    assert_eq!(values, [0, 10, 20]);

    // A stream variable, and a field type the column cannot be read into: `ok()` drops
    // every row.
    let unreadable = m!(
        struct Reading { sensor: u8, value: i32, }
        fn value(r: Reading) -> i32 { r.value }
        readings = read_file("/tmp/marigold-read.parquet", parquet, struct=Reading).ok()
        readings.map(value).return
    )
    .await
    .collect::<Vec<i32>>()
    .await;
    assert!(unreadable.is_empty());

    std::fs::remove_file(path).unwrap();
}

#[tokio::test]
async fn write_file_round_trips_through_parquet() {
    let written = m!(
        enum Unit { Celsius = "c", Kelvin = "k", }
        enum Site { Lab = "lab", default Other(string_8), }
        struct Reading {
            id: uint[0, 100],
            unit: Unit,
            site: Site,
            delta: Option<i64>,
            label: string_8,
        }
        fn reading(i: i32) -> Reading {
            Reading {
                id: i as u8,
                unit: if i == 0 { Unit::Kelvin } else { Unit::Celsius },
                site: if i == 1 {
                    Site::Other(::marigold::marigold_impl::arrayvec::ArrayString::from("roof").unwrap())
                } else {
                    Site::Lab
                },
                delta: if i == 2 { Some(-4) } else { None },
                label: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,b").unwrap(),
            }
        }
        range(0, 3).map(reading).write_file("/tmp/marigold-roundtrip.parquet", parquet)
    )
    .await;
    let _: () = written;

    let summary = m!(
        enum Unit { Celsius = "c", Kelvin = "k", }
        enum Site { Lab = "lab", default Other(string_8), }
        struct Reading {
            id: uint[0, 100],
            unit: Unit,
            site: Site,
            delta: Option<i64>,
            label: string_8,
        }
        fn summary(r: Reading) -> String { format!("{r:?}") }
        read_file("/tmp/marigold-roundtrip.parquet", parquet, struct=Reading)
            .ok_or_panic()
            .map(summary)
            .return
    )
    .await
    .collect::<Vec<String>>()
    .await;
    std::fs::remove_file("/tmp/marigold-roundtrip.parquet").unwrap();

    assert_eq!(
        summary,
        [
            r#"Reading { id: 0, unit: Kelvin, site: Lab, delta: None, label: "a,b" }"#,
            r#"Reading { id: 1, unit: Celsius, site: Other("roof"), delta: None, label: "a,b" }"#,
            r#"Reading { id: 2, unit: Celsius, site: Lab, delta: Some(-4), label: "a,b" }"#,
        ]
    );
}

#[derive(Deserialize, Debug, PartialEq)]
struct Value {
    value: i32,
}

async fn values(path: &str) -> Vec<i32> {
    let rows = read_parquet::<Value>(path).await;
    let mut values: Vec<i32> = rows.map(|row| row.unwrap().value).collect().await;
    values.sort_unstable();
    std::fs::remove_file(path).unwrap();
    values
}

#[tokio::test]
async fn write_file_parquet_from_stream_variables_and_empty_streams() {
    let returned = m!(
        fn odd(i: i32) -> bool { i % 2 == 1 }
        fn none(_i: i32) -> bool { false }
        fn same(i: i32) -> i32 { i }
        numbers = range(0, 6)
        numbers.filter(odd).write_file("/tmp/marigold-odd.parquet", parquet, compression=gz)
        numbers.filter(none).write_file("/tmp/marigold-empty.parquet", parquet)
        select_all(range(0, 2), range(2, 4))
            .write_file("/tmp/marigold-select.parquet", parquet, compression=none)
        numbers.map(same).return
    )
    .await
    .collect::<Vec<i32>>()
    .await;

    assert_eq!(returned.len(), 6);
    assert_eq!(values("/tmp/marigold-odd.parquet").await, [1, 3, 5]);
    assert_eq!(values("/tmp/marigold-empty.parquet").await, [0; 0]);
    assert_eq!(values("/tmp/marigold-select.parquet").await, [0, 1, 2, 3]);
}
