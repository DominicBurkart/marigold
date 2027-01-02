//! `std.net.grpc.serve` in Marigold programs, against a tonic client generated from
//! `proto/interop.proto`.
#![cfg(feature = "net-grpc")]

use marigold::m;
use marigold::marigold_impl::StreamExt;
use std::time::Duration;

mod pb {
    tonic::include_proto!("interop");
}

use pb::collector_client::CollectorClient;

async fn client(port: u16) -> CollectorClient<tonic::transport::Channel> {
    for _ in 0..200 {
        if let Ok(client) = CollectorClient::connect(format!("http://127.0.0.1:{port}")).await {
            return client;
        }
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
    panic!("the server did not start");
}

/// The programs take their addresses as literals, so each test has a fixed port. They are
/// chosen below the range the system hands out to clients.
const SOURCE_PORT: u16 = 27151;
const SINK_PORT: u16 = 27152;
const PIPE_IN_PORT: u16 = 27153;
const PIPE_OUT_PORT: u16 = 27154;

fn reading(sensor: u32) -> pb::Reading {
    pb::Reading {
        sensor,
        value: 10,
        label: "north".into(),
        ..Default::default()
    }
}

#[tokio::test]
async fn a_program_reads_requests() {
    let program = async {
        m! {
            struct Reading {
                sensor: u32 = 1,
                value: i64 = 2,
                label: string_16 = 3
            }

            std.net.grpc.serve(
                "127.0.0.1:27151/interop.Collector/Push",
                struct = Reading,
                max_calls = 2
            )
            .ok_or_panic()
            .return
        }
        .await
        .collect::<Vec<_>>()
        .await
    };
    let calls = async {
        let mut client = client(SOURCE_PORT).await;
        client.push(reading(1)).await.unwrap();
        client.push(reading(2)).await.unwrap();
    };
    let (items, ()) = tokio::join!(program, calls);
    let seen: Vec<_> = items
        .iter()
        .map(|item| (item.sensor, item.value, item.label.as_str()))
        .collect();
    assert_eq!(seen, [(1, 10, "north"), (2, 10, "north")]);
}

#[tokio::test]
async fn a_program_serves_its_items() {
    let program = async {
        m! {
            struct Reading {
                sensor: u32 = 1
            }

            fn reading(i: i32) -> Reading {
                Reading { sensor: i as u32 }
            }

            range(1, 5)
                .map(reading)
                .std.net.grpc.serve("127.0.0.1:27152/interop.Collector/Watch")
        }
        .await;
    };
    let call = async {
        let mut stream = client(SINK_PORT)
            .await
            .watch(pb::Empty {})
            .await
            .unwrap()
            .into_inner();
        let mut sensors = Vec::new();
        while let Some(message) = stream.message().await.unwrap() {
            sensors.push(message.sensor);
        }
        sensors
    };
    let ((), sensors) = tokio::join!(program, call);
    assert_eq!(sensors, [1, 2, 3, 4]);
}

#[tokio::test]
async fn requests_flow_through_a_pipeline_to_subscribers() {
    let program = async {
        m! {
            // Declared in another order than in the `.proto` file: the numbers decide.
            struct Reading {
                value: i64 = 2,
                sensor: u32 = 1
            }

            fn high(r: ::marigold::marigold_impl::net::grpc::Request<Reading>) -> bool {
                r.sensor > 1
            }

            std.net.grpc.serve(
                "127.0.0.1:27153/interop.Collector/PushAll",
                struct = Reading,
                max_calls = 1
            )
            .ok_or_panic()
            .filter(high)
            .std.net.grpc.serve("127.0.0.1:27154/interop.Collector/Watch")
        }
        .await;
    };
    let clients = async {
        let mut watch = client(PIPE_OUT_PORT)
            .await
            .watch(pb::Empty {})
            .await
            .unwrap()
            .into_inner();
        client(PIPE_IN_PORT)
            .await
            .push_all(futures::stream::iter((0..4).map(reading)))
            .await
            .unwrap();
        let mut sensors = Vec::new();
        while let Some(message) = watch.message().await.unwrap() {
            sensors.push(message.sensor);
        }
        sensors
    };
    let ((), mut sensors) = tokio::join!(program, clients);
    sensors.sort_unstable();
    assert_eq!(sensors, [2, 3]);
}

#[tokio::test]
async fn a_sink_can_sit_beside_a_returning_stream() {
    let program = async {
        m! {
            struct Reading {
                sensor: u32 = 1
            }

            fn reading(i: i32) -> Reading {
                Reading { sensor: i as u32 }
            }

            range(0, 3)
                .map(reading)
                .std.net.grpc.serve("127.0.0.1:27155/interop.Collector/Watch")

            range(7, 9).return
        }
        .await
        .collect::<Vec<_>>()
        .await
    };
    let call = async {
        let mut stream = client(27155)
            .await
            .watch(pb::Empty {})
            .await
            .unwrap()
            .into_inner();
        let mut sensors = Vec::new();
        while let Some(message) = stream.message().await.unwrap() {
            sensors.push(message.sensor);
        }
        sensors
    };
    let (returned, sensors) = tokio::join!(program, call);
    assert_eq!(returned, [7, 8]);
    assert_eq!(sensors, [0, 1, 2]);
}
