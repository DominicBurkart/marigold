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
