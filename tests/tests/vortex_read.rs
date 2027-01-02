#![cfg(all(feature = "vortex", not(target_family = "wasm")))]

use marigold::m;
use marigold::marigold_impl::vortex_io::Writer;
use marigold::marigold_impl::StreamExt;
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize)]
struct Written {
    name: String,
    score: i32,
}

async fn write_scores(path: &str) {
    let mut writer = Writer::<Written>::create(path).await.unwrap();
    for (name, score) in [("ada", 3), ("grace", 5), ("edsger", 4)] {
        let name = name.to_string();
        writer.push(Written { name, score }).await.unwrap();
    }
    writer.finish().await.unwrap();
}

#[tokio::test]
async fn read_file_reads_vortex() {
    let path = "/tmp/marigold-vortex-read.vortex";
    write_scores(path).await;

    let mut rows = m!(
        struct Row {
            name: string_8,
            score: i32
        }

        read_file("/tmp/marigold-vortex-read.vortex", vortex, struct=Row).ok_or_panic().return
    )
    .await
    .map(|row| (row.name.to_string(), row.score))
    .collect::<Vec<_>>()
    .await;

    rows.sort();
    assert_eq!(
        rows,
        [
            ("ada".to_string(), 3),
            ("edsger".to_string(), 4),
            ("grace".to_string(), 5)
        ]
    );
}
