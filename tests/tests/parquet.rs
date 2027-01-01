#![cfg(all(feature = "parquet", not(target_family = "wasm")))]

use marigold::m;
use marigold::marigold_impl::arrayvec::ArrayString;
use marigold::marigold_impl::futures::stream;
use marigold::marigold_impl::parquet_format::{write_parquet, ParquetCompression};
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
