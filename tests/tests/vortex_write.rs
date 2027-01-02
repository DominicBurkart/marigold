#![cfg(all(feature = "vortex", not(target_family = "wasm")))]

use marigold::m;
use marigold::marigold_impl::StreamExt;
use serde::Serialize;

#[tokio::test]
async fn round_trips_through_vortex_files() {
    let first = "/tmp/marigold-vortex-write/first.vortex";
    let second = "/tmp/marigold-vortex-write/second.vortex";
    let _ = std::fs::remove_dir_all("/tmp/marigold-vortex-write");

    // More rows than one batch, with a column that is `None` for all of the first batch.
    m!(
        struct Row {
            id: i32,
            late: Option<i32>,
            parity: Parity,
            kind: Kind
        }

        enum Parity {
            Even = "even",
            Odd = "odd",
        }

        enum Kind {
            Big = "big",
            default Small = "small",
        }

        fn to_row(id: i32) -> Row {
            Row {
                id,
                late: if id >= 9000 { Some(id) } else { None },
                parity: if id % 2 == 0 { Parity::Even } else { Parity::Odd },
                kind: if id >= 100 { Kind::Big } else { Kind::Small },
            }
        }

        range(0, 10000)
            .map(to_row)
            .write_file("/tmp/marigold-vortex-write/first.vortex", vortex)
    )
    .await;

    // A variable feeding a write.
    m!(
        struct Row {
            id: i32,
            late: Option<i32>,
            parity: string_8,
            kind: string_8
        }

        rows = read_file("/tmp/marigold-vortex-write/first.vortex", vortex, struct=Row)
            .ok_or_panic()
        rows.write_file("/tmp/marigold-vortex-write/second.vortex", vortex)
    )
    .await;

    let mut rows = m!(
        struct Row {
            id: i32,
            late: Option<i32>,
            parity: string_8,
            kind: string_8
        }

        read_file("/tmp/marigold-vortex-write/second.vortex", vortex, struct=Row)
            .ok_or_panic()
            .return
    )
    .await
    .map(|row| {
        (
            row.id,
            row.late,
            row.parity.to_string(),
            row.kind.to_string(),
        )
    })
    .collect::<Vec<_>>()
    .await;

    rows.sort();
    let expected: Vec<_> = (0..10000)
        .map(|id| {
            (
                id,
                (id >= 9000).then_some(id),
                if id % 2 == 0 { "even" } else { "odd" }.to_string(),
                if id >= 100 { "big" } else { "small" }.to_string(),
            )
        })
        .collect();
    assert!(rows == expected);
    assert!(std::path::Path::new(first).exists() && std::path::Path::new(second).exists());
}

#[derive(Serialize, serde::Deserialize)]
struct External {
    a: i32,
}

#[tokio::test]
async fn an_empty_stream_writes_a_file_with_no_rows() {
    fn never(_: i32) -> Option<External> {
        None
    }

    m!(range(0, 3)
        .filter_map(never)
        .write_file("/tmp/marigold-vortex-empty.vortex", vortex))
    .await;

    let rows =
        marigold::marigold_impl::vortex_io::read::<External>("/tmp/marigold-vortex-empty.vortex")
            .await
            .unwrap()
            .collect::<Vec<_>>()
            .await;
    assert!(rows.is_empty());
}
