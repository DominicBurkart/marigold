#![cfg(feature = "io")]

use marigold::m;
use marigold::marigold_impl::StreamExt;

fn scratch(name: &str) -> std::path::PathBuf {
    let dir = if cfg!(target_family = "wasm") {
        "/tmp".into()
    } else {
        std::env::temp_dir()
    };
    dir.join(name)
}

#[tokio::test]
async fn read_file_jsonl_yields_a_result_per_record() {
    // `m!` takes a literal path, so the files live at fixed places under /tmp.
    let path = "/tmp/marigold-jsonl-read.jsonl";
    std::fs::write(
        path,
        "{\"name\":\"a\",\"hull\":\"round\",\"size\":1}\n\
         \n\
         not json\n\
         {\"name\":\"b\",\"hull\":\"split\",\"note\":\"ignored\"}\n\
         {\"name\":\"too long a name\",\"hull\":\"round\"}\n\
         {\"name\":\"c\",\"hull\":\"cube\",\"size\":null}\n",
    )
    .unwrap();

    let ships = m!(
        enum Hull {
            Round = "round",
            Split = "split",
            default Other(string_8),
        }

        struct Ship {
            name: string_8,
            hull: Hull,
            size: Option<u32>,
        }

        fn describe(ship: Ship) -> String {
            format!("{} {:?} {:?}", ship.name, ship.hull, ship.size)
        }

        read_file("/tmp/marigold-jsonl-read.jsonl", jsonl, struct=Ship)
            .ok()
            .map(describe)
            .return
    )
    .await
    .collect::<Vec<_>>()
    .await;

    assert_eq!(
        ships,
        ["a Round Some(1)", "b Split None", "c Other(\"cube\") None"]
    );
}
