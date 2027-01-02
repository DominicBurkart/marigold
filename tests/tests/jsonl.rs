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

#[tokio::test]
async fn write_file_jsonl_round_trips_through_plain_and_gzip() {
    let input = "/tmp/marigold-jsonl-rt-in.jsonl";
    let plain = "/tmp/marigold-jsonl-rt/out.jsonl";
    let gzipped = "/tmp/marigold-jsonl-rt/out.jsonl.gz";
    let forced = "/tmp/marigold-jsonl-rt/forced";
    let records = "{\"name\":\"a\",\"hull\":\"round\",\"size\":1}\n\
                   {\"name\":\"b \\\"ü\\\"\",\"hull\":\"??\",\"size\":null}\n";
    std::fs::write(input, records).unwrap();
    let _ = std::fs::remove_dir_all("/tmp/marigold-jsonl-rt");

    m!(
        enum Hull {
            Round = "round",
            default Unknown = "??",
        }

        struct Ship {
            name: string_8,
            hull: Hull,
            size: Option<u32>,
        }

        read_file("/tmp/marigold-jsonl-rt-in.jsonl", jsonl, struct=Ship)
            .ok_or_panic()
            .write_file("/tmp/marigold-jsonl-rt/out.jsonl.gz", jsonl)
    )
    .await;
    assert!(std::fs::read(gzipped).unwrap().starts_with(&[0x1f, 0x8b]));

    m!(
        enum Hull {
            Round = "round",
            default Unknown = "??",
        }

        struct Ship {
            name: string_8,
            hull: Hull,
            size: Option<u32>,
        }

        read_file("/tmp/marigold-jsonl-rt/out.jsonl.gz", jsonl, struct=Ship)
            .ok_or_panic()
            .write_file("/tmp/marigold-jsonl-rt/out.jsonl", jsonl)
    )
    .await;
    let parse = |text: &str| {
        text.lines()
            .map(|line| serde_json::from_str::<serde_json::Value>(line).unwrap())
            .collect::<Vec<_>>()
    };
    assert_eq!(
        parse(&std::fs::read_to_string(plain).unwrap()),
        parse(records)
    );

    m!(range(0, 3).permutations(2).write_file(
        "/tmp/marigold-jsonl-rt/forced",
        jsonl,
        compression = gz
    ))
    .await;
    assert!(std::fs::read(forced).unwrap().starts_with(&[0x1f, 0x8b]));
}

#[tokio::test]
async fn write_file_jsonl_from_named_streams_can_be_built_twice() {
    for _ in 0..2 {
        m!(
            numbers = range(0, 3)
            numbers.write_file("/tmp/marigold-jsonl-named-a.jsonl", jsonl)
            numbers.write_file("/tmp/marigold-jsonl-named-b.jsonl", jsonl)
            range(0, 0).write_file("/tmp/marigold-jsonl-named-empty.jsonl", jsonl)
        )
        .await;
        for path in [
            "/tmp/marigold-jsonl-named-a.jsonl",
            "/tmp/marigold-jsonl-named-b.jsonl",
        ] {
            assert_eq!(std::fs::read_to_string(path).unwrap(), "0\n1\n2\n");
        }
        assert_eq!(
            std::fs::read_to_string("/tmp/marigold-jsonl-named-empty.jsonl").unwrap(),
            ""
        );
    }
}
