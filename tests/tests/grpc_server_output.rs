//! The gRPC server output against a tonic client generated from `proto/interop.proto`.
#![cfg(feature = "net-grpc")]

use futures::StreamExt;
use marigold::marigold_impl::net::grpc::server::{publish, sink, Output, OutputOptions};
use marigold::marigold_impl::net::grpc::Error;
use marigold::marigold_impl::protobuf::{Field, Message};
use std::net::SocketAddr;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::Duration;
use tonic::Streaming;

mod pb {
    tonic::include_proto!("interop");
}

use pb::collector_client::CollectorClient;

#[derive(serde::Serialize)]
struct Reading {
    sensor: u32,
    value: i64,
    label: String,
}

impl Message for Reading {
    const FIELDS: &'static [Field] = &[Field::new(1), Field::new(2), Field::new(3)];
}

fn reading(sensor: u32) -> Reading {
    Reading {
        sensor,
        value: -1,
        label: "north".into(),
    }
}

async fn serve(options: OutputOptions) -> (Output, SocketAddr) {
    let output = publish("127.0.0.1:0/interop.Collector/Watch", options)
        .await
        .unwrap();
    let address = output.local_addr();
    (output, address)
}

async fn watch(address: SocketAddr) -> Streaming<pb::Reading> {
    CollectorClient::connect(format!("http://{address}"))
        .await
        .unwrap()
        .watch(pb::Empty {})
        .await
        .unwrap()
        .into_inner()
}

/// The sensors received and the status that ended the call, if it was not `OK`.
async fn drain(mut call: Streaming<pb::Reading>) -> (Vec<u32>, Option<tonic::Code>) {
    let mut sensors = Vec::new();
    loop {
        match call.message().await {
            Ok(Some(message)) => sensors.push(message.sensor),
            Ok(None) => return (sensors, None),
            Err(status) => return (sensors, Some(status.code())),
        }
    }
}

async fn within<T>(future: impl std::future::Future<Output = T>) -> T {
    tokio::time::timeout(Duration::from_secs(20), future)
        .await
        .expect("timed out")
}

#[tokio::test]
async fn nothing_is_taken_without_a_caller_and_the_call_ends_with_the_pipeline() {
    let (output, address) = serve(OutputOptions::default()).await;
    let taken = Arc::new(AtomicUsize::new(0));
    let counter = taken.clone();
    let items = futures::stream::iter(0..1000).map(move |i| {
        counter.fetch_add(1, Ordering::SeqCst);
        reading(i)
    });
    let running = tokio::spawn(output.forward(items));
    tokio::time::sleep(Duration::from_millis(200)).await;
    assert_eq!(taken.load(Ordering::SeqCst), 0);

    let (sensors, status) = within(drain(watch(address).await)).await;
    assert_eq!(status, None);
    assert!(sensors.into_iter().eq(0..1000));
    within(running).await.unwrap().unwrap();
    assert!(
        CollectorClient::connect(format!("http://{address}"))
            .await
            .is_err(),
        "the server has stopped"
    );
}

#[tokio::test]
async fn every_caller_receives_every_item() {
    let (output, address) = serve(OutputOptions::default().subscribers(3)).await;
    let items = futures::stream::iter((0..500).map(reading));
    let running = tokio::spawn(output.forward(items));
    let mut callers = Vec::new();
    for _ in 0..3 {
        callers.push(tokio::spawn(drain(watch(address).await)));
    }
    for caller in callers {
        let (sensors, status) = within(caller).await.unwrap();
        assert_eq!(status, None);
        assert!(sensors.into_iter().eq(0..500));
    }
    within(running).await.unwrap().unwrap();
}

#[tokio::test]
async fn the_pipeline_pauses_when_its_caller_leaves() {
    let (output, address) = serve(OutputOptions::default().buffer(1)).await;
    let items = futures::stream::iter((0..2000).map(reading));
    let running = tokio::spawn(output.forward(items));
    let mut first = watch(address).await;
    assert_eq!(within(first.message()).await.unwrap().unwrap().sensor, 0);
    drop(first);
    tokio::time::sleep(Duration::from_millis(300)).await;
    assert!(!running.is_finished());

    let (sensors, status) = within(drain(watch(address).await)).await;
    assert_eq!(status, None);
    assert_eq!(sensors.last(), Some(&1999));
    assert!(sensors.windows(2).all(|pair| pair[1] == pair[0] + 1));
    within(running).await.unwrap().unwrap();
}

#[tokio::test]
async fn a_caller_that_stops_reading_is_disconnected() {
    let options = OutputOptions::default()
        .subscribers(2)
        .buffer(1)
        .send_timeout(Duration::from_millis(500));
    let (output, address) = serve(options).await;
    // Large enough to fill the HTTP/2 window of a caller that does not read.
    let items = futures::stream::iter((0..200).map(|sensor| Reading {
        label: "x".repeat(60_000),
        ..reading(sensor)
    }));
    let running = tokio::spawn(output.forward(items));
    let stalled = watch(address).await;
    let reader = tokio::spawn(drain(watch(address).await));
    let (sensors, status) = within(reader).await.unwrap();
    assert_eq!(status, None);
    assert!(sensors.into_iter().eq(0..200));
    let (sensors, status) = within(drain(stalled)).await;
    assert_eq!(status, Some(tonic::Code::ResourceExhausted));
    assert!(sensors.len() < 200);
    within(running).await.unwrap().unwrap();
}

#[tokio::test]
async fn an_abandoned_pipeline_aborts_its_callers() {
    let (output, address) = serve(OutputOptions::default()).await;
    let items = futures::stream::iter([reading(1)]).chain(futures::stream::pending());
    let running = tokio::spawn(output.forward(items));
    let mut call = watch(address).await;
    assert_eq!(within(call.message()).await.unwrap().unwrap().sensor, 1);
    running.abort();
    let (_, status) = within(drain(call)).await;
    assert_eq!(status, Some(tonic::Code::Aborted));
}

#[tokio::test]
async fn waiting_for_a_caller_can_time_out() {
    let options = OutputOptions::default().idle_timeout(Duration::from_millis(200));
    let (output, _) = serve(options).await;
    let items = futures::stream::iter([reading(1)]);
    let running = tokio::spawn(output.forward(items));
    let failure = within(running).await.unwrap();
    assert_eq!(failure, Err(Error::NoCaller(Duration::from_millis(200))));
}

#[tokio::test]
async fn an_item_over_the_size_limit_is_an_error_and_aborts_callers() {
    let (output, address) = serve(OutputOptions::default().max_message_bytes(100)).await;
    let large = Reading {
        label: "x".repeat(200),
        ..reading(2)
    };
    let items = futures::stream::iter([reading(1), large]);
    let running = tokio::spawn(output.forward(items));
    let (sensors, status) = within(drain(watch(address).await)).await;
    assert_eq!(sensors, [1]);
    assert_eq!(status, Some(tonic::Code::Aborted));
    assert!(matches!(
        within(running).await.unwrap(),
        Err(Error::Encode(_))
    ));
}

#[tokio::test]
async fn a_call_ends_at_its_deadline_and_the_number_of_callers_is_limited() {
    let options = OutputOptions::default()
        .deadline(Duration::from_millis(500))
        .max_in_flight(1);
    let (output, address) = serve(options).await;
    let items = futures::stream::iter([reading(1)]).chain(futures::stream::pending());
    let running = tokio::spawn(output.forward(items));
    let first = watch(address).await;
    let second = CollectorClient::connect(format!("http://{address}"))
        .await
        .unwrap()
        .watch(pb::Empty {})
        .await;
    let refused = match second {
        Err(status) => status.code(),
        Ok(call) => drain(call.into_inner()).await.1.unwrap(),
    };
    assert_eq!(refused, tonic::Code::ResourceExhausted);
    let (sensors, status) = within(drain(first)).await;
    assert_eq!(sensors, [1]);
    assert_eq!(status, Some(tonic::Code::DeadlineExceeded));
    running.abort();
}

#[tokio::test]
async fn a_sink_that_cannot_listen_ends_without_panicking() {
    let items = futures::stream::iter([reading(1)]);
    let sunk = sink::<_, ()>(items, "no-port", OutputOptions::default());
    let yielded: Vec<()> = within(sunk.collect()).await;
    assert!(yielded.is_empty());
}

#[tokio::test]
async fn other_methods_are_unimplemented() {
    let (_output, address) = serve(OutputOptions::default()).await;
    let status = CollectorClient::connect(format!("http://{address}"))
        .await
        .unwrap()
        .push(pb::Reading::default())
        .await
        .unwrap_err();
    assert_eq!(status.code(), tonic::Code::Unimplemented);
}

#[tokio::test]
async fn serves_its_items_over_tls() {
    let generated = rcgen::generate_simple_self_signed(vec!["localhost".to_string()]).unwrap();
    let directory = std::env::temp_dir().join(format!("marigold-grpc-out-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let certificate = directory.join("cert.pem");
    let key = directory.join("key.pem");
    std::fs::write(&certificate, generated.cert.pem()).unwrap();
    std::fs::write(&key, generated.signing_key.serialize_pem()).unwrap();

    let (output, address) = serve(OutputOptions::default().tls(&certificate, &key)).await;
    let items = futures::stream::iter([reading(1), reading(2)]);
    let running = tokio::spawn(output.forward(items));
    let tls = tonic::transport::ClientTlsConfig::new()
        .ca_certificate(tonic::transport::Certificate::from_pem(
            generated.cert.pem(),
        ))
        .domain_name("localhost");
    let channel = tonic::transport::Endpoint::from_shared(format!("https://{address}"))
        .unwrap()
        .tls_config(tls)
        .unwrap()
        .connect()
        .await
        .unwrap();
    let call = CollectorClient::new(channel)
        .watch(pb::Empty {})
        .await
        .unwrap()
        .into_inner();
    assert_eq!(within(drain(call)).await, (vec![1, 2], None));
    within(running).await.unwrap().unwrap();
    std::fs::remove_dir_all(directory).unwrap();
}
