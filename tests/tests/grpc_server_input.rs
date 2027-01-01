//! The gRPC server input against a tonic client generated from `proto/interop.proto`.
#![cfg(feature = "grpc")]

use futures::StreamExt;
use marigold::marigold_impl::grpc::server::{listen, Input, InputOptions};
use marigold::marigold_impl::grpc::Error;
use std::net::SocketAddr;
use std::time::Duration;
use tonic::transport::{Certificate, Channel, ClientTlsConfig, Endpoint};

mod pb {
    tonic::include_proto!("interop");
}

use pb::collector_client::CollectorClient;

#[derive(serde::Serialize, serde::Deserialize, Debug, Clone, PartialEq)]
struct Tag {
    id: u32,
}

#[derive(serde::Serialize, serde::Deserialize, Debug, Clone, Copy, PartialEq)]
enum Color {
    Red,
    Green,
    Blue,
}

#[derive(serde::Serialize, serde::Deserialize, Debug, Clone, PartialEq)]
struct Reading {
    sensor: u32,
    value: i64,
    label: String,
    color: Color,
    note: Option<i32>,
    tag: Tag,
}

fn message(sensor: u32) -> pb::Reading {
    pb::Reading {
        sensor,
        value: -5,
        label: "north".into(),
        color: pb::Color::Blue.into(),
        note: Some(0),
        tag: Some(pb::Tag { id: 9 }),
    }
}

fn reading(sensor: u32) -> Reading {
    Reading {
        sensor,
        value: -5,
        label: "north".into(),
        color: Color::Blue,
        note: Some(0),
        tag: Tag { id: 9 },
    }
}

async fn serve(method: &str, options: InputOptions) -> (Input<Reading>, SocketAddr) {
    let input = listen(&format!("127.0.0.1:0/interop.Collector/{method}"), options)
        .await
        .unwrap();
    let address = input.local_addr();
    (input, address)
}

async fn client(address: SocketAddr) -> CollectorClient<Channel> {
    CollectorClient::connect(format!("http://{address}"))
        .await
        .unwrap()
}

async fn finish(input: Input<Reading>) -> Vec<Reading> {
    tokio::time::timeout(
        Duration::from_secs(20),
        input.map(Result::unwrap).collect::<Vec<_>>(),
    )
    .await
    .expect("the stream did not end")
}

#[tokio::test]
async fn unary_calls_become_items_and_max_calls_ends_the_stream() {
    let (input, address) = serve("Push", InputOptions::default().max_calls(3)).await;
    let items = tokio::spawn(finish(input));
    let mut client = client(address).await;
    for sensor in 1..=3 {
        client.push(message(sensor)).await.unwrap();
    }
    assert_eq!(
        items.await.unwrap(),
        vec![reading(1), reading(2), reading(3)]
    );
    assert!(client.push(message(4)).await.is_err());
}

#[tokio::test]
async fn a_client_stream_is_delivered_in_order_through_a_full_queue() {
    let options = InputOptions::default().max_calls(1).buffer(2);
    let (input, address) = serve("PushAll", options).await;
    let mut client = client(address).await;
    let call = tokio::spawn(async move {
        client
            .push_all(futures::stream::iter((0..5000).map(message)))
            .await
    });
    tokio::time::sleep(Duration::from_millis(200)).await;
    assert!(!call.is_finished(), "nothing is read, so the caller waits");
    let items = finish(input).await;
    assert_eq!(items.len(), 5000);
    assert!(items.iter().map(|r| r.sensor).eq(0..5000));
    call.await.unwrap().unwrap();
}

#[tokio::test]
async fn concurrent_callers_are_all_served() {
    let (input, address) = serve("PushAll", InputOptions::default().max_calls(4)).await;
    let calls: Vec<_> = (0..4)
        .map(|caller| {
            tokio::spawn(async move {
                let messages = (0..100).map(move |i| message(caller * 1000 + i));
                client(address)
                    .await
                    .push_all(futures::stream::iter(messages))
                    .await
            })
        })
        .collect();
    let items = finish(input).await;
    for caller in 0..4 {
        let own = items.iter().filter(|r| r.sensor / 1000 == caller);
        assert!(own.map(|r| r.sensor % 1000).eq(0..100));
    }
    for call in calls {
        call.await.unwrap().unwrap();
    }
}

#[tokio::test]
async fn a_bad_message_is_refused_and_does_not_reach_the_pipeline() {
    let (input, address) = serve("PushGarbage", InputOptions::default().max_calls(1)).await;
    let items = tokio::spawn(finish(input));
    let status = client(address)
        .await
        .push_garbage(pb::Garbage { sensor: "x".into() })
        .await
        .unwrap_err();
    assert_eq!(status.code(), tonic::Code::InvalidArgument);
    assert!(items.await.unwrap().is_empty());
}

#[tokio::test]
async fn other_methods_are_unimplemented_and_idleness_ends_the_stream() {
    let options = InputOptions::default().idle_timeout(Duration::from_millis(500));
    let (input, address) = serve("Push", options).await;
    let items = tokio::spawn(finish(input));
    let mut client = client(address).await;
    let status = client
        .push_all(futures::stream::iter([message(1)]))
        .await
        .unwrap_err();
    assert_eq!(status.code(), tonic::Code::Unimplemented);
    client.push(message(2)).await.unwrap();
    assert_eq!(items.await.unwrap(), vec![reading(2)]);
}

#[tokio::test]
async fn a_call_in_progress_keeps_the_server_from_being_idle() {
    let options = InputOptions::default().idle_timeout(Duration::from_millis(200));
    let (input, address) = serve("PushAll", options).await;
    let items = tokio::spawn(finish(input));
    let slow = futures::stream::iter(0..4).then(|i| async move {
        tokio::time::sleep(Duration::from_millis(150)).await;
        message(i)
    });
    client(address).await.push_all(slow).await.unwrap();
    assert_eq!(items.await.unwrap().len(), 4);
}

#[tokio::test]
async fn dropping_the_stream_stops_the_server() {
    let (input, address) = serve("Push", InputOptions::default()).await;
    let mut client = client(address).await;
    drop(input);
    assert!(client.push(message(1)).await.is_err());
}

#[tokio::test]
async fn setup_failures_are_errors() {
    let (_input, address) = serve("Push", InputOptions::default()).await;
    let taken = listen::<Reading>(
        &format!("{address}/interop.Collector/Push"),
        InputOptions::default(),
    )
    .await;
    assert!(matches!(taken, Err(Error::Bind(_))));
    let target = listen::<Reading>("127.0.0.1:0", InputOptions::default()).await;
    assert!(matches!(target, Err(Error::Address(_))));
    let tls = InputOptions::default().tls("/nonexistent.pem", "/nonexistent.key");
    let missing = listen::<Reading>("127.0.0.1:0/interop.Collector/Push", tls).await;
    assert!(matches!(missing, Err(Error::Tls(_))));
}

#[tokio::test]
async fn serves_tls() {
    let generated = rcgen::generate_simple_self_signed(vec!["localhost".to_string()]).unwrap();
    let directory = std::env::temp_dir().join(format!("marigold-grpc-tls-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let certificate = directory.join("cert.pem");
    let key = directory.join("key.pem");
    std::fs::write(&certificate, generated.cert.pem()).unwrap();
    std::fs::write(&key, generated.signing_key.serialize_pem()).unwrap();

    let options = InputOptions::default().max_calls(1).tls(&certificate, &key);
    let (input, address) = serve("Push", options).await;
    let items = tokio::spawn(finish(input));
    let tls = ClientTlsConfig::new()
        .ca_certificate(Certificate::from_pem(generated.cert.pem()))
        .domain_name("localhost");
    let channel = Endpoint::from_shared(format!("https://{address}"))
        .unwrap()
        .tls_config(tls)
        .unwrap()
        .connect()
        .await
        .unwrap();
    CollectorClient::new(channel)
        .push(message(1))
        .await
        .unwrap();
    assert_eq!(items.await.unwrap(), vec![reading(1)]);
    std::fs::remove_dir_all(directory).unwrap();
}
