#![cfg(feature = "io")]

use marigold::m;
use marigold::marigold_impl::StreamExt;

fn scratch(path: &str, contents: &str) {
    std::fs::write(path, contents).unwrap();
}

#[tokio::test]
async fn read_file_maps_resources_onto_a_struct() {
    scratch(
        "/tmp/marigold-jsonapi-read.json",
        r#"{"data":[
            {"type":"ships","id":"1","attributes":{"hull":"split","mass":7}},
            {"type":"ships","id":"2","attributes":{"hull":"spherical","mass":9}},
            {"type":"ships","id":"bad","attributes":{"hull":"split","mass":1}}
        ]}"#,
    );

    let ships = m!(
        enum Hull {
            Spherical = "spherical",
            Split = "split",
        }

        struct Ship {
            id: u32,
            hull: Hull,
            mass: int[0, 100],
        }

        read_file("/tmp/marigold-jsonapi-read.json", jsonapi, struct=Ship).ok().return
    )
    .await
    .collect::<Vec<_>>()
    .await;

    let found: Vec<(u32, u8)> = ships.iter().map(|s| (s.id, s.mass as u8)).collect();
    assert_eq!(found, vec![(1, 7), (2, 9)]);
}

#[tokio::test]
async fn write_file_round_trips_through_read_file() {
    m!(
        struct Reading {
            id: u64,
            label: string_8,
            value: Option<i32>,
        }

        fn to_reading(i: i32) -> Reading {
            Reading {
                id: i as u64,
                label: ::marigold::marigold_impl::arrayvec::ArrayString::from("r").unwrap(),
                value: if i == 0 { None } else { Some(i) },
            }
        }

        range(0, 3)
            .map(to_reading)
            .write_file("/tmp/marigold-jsonapi-out/readings.json.gz", jsonapi, type="readings")
    )
    .await;

    // Read it with a stream variable and write it again.
    m!(
        struct Reading {
            id: u64,
            label: string_8,
            value: Option<i32>,
        }

        readings = read_file("/tmp/marigold-jsonapi-out/readings.json.gz", jsonapi, struct=Reading)
            .ok_or_panic()

        readings.write_file("/tmp/marigold-jsonapi-out/copy.json", jsonapi)
    )
    .await;

    let copy = std::fs::read_to_string("/tmp/marigold-jsonapi-out/copy.json").unwrap();
    let copy: serde_json::Value = serde_json::from_str(&copy).unwrap();
    let reading = |id: &str, value: Option<i32>| {
        serde_json::json!({
            // No `type` field or argument: the struct's name.
            "type": "Reading",
            "id": id,
            "attributes": {"label": "r", "value": value},
        })
    };
    assert_eq!(
        copy["data"],
        serde_json::json!([
            reading("0", None),
            reading("1", Some(1)),
            reading("2", Some(2))
        ])
    );
}

#[tokio::test]
async fn read_file_surfaces_an_errors_document_as_an_err() {
    scratch(
        "/tmp/marigold-jsonapi-errors.json",
        r#"{"errors":[{"status":"500"}]}"#,
    );

    let results = m!(
        struct Row {
            id: u32,
        }

        read_file("/tmp/marigold-jsonapi-errors.json", jsonapi, struct=Row).return
    )
    .await
    .collect::<Vec<_>>()
    .await;

    assert_eq!(results.len(), 1);
    assert!(results[0].is_err());
}
