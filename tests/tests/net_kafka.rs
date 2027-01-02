//! `std.net.kafka` through `m!`. Brokers are part of the program text, so the tests which
//! need one use `localhost:19092` and run when `MARIGOLD_KAFKA_BROKERS` names it.
#![cfg(all(feature = "net-kafka", not(target_family = "wasm")))]

use futures::StreamExt;
use marigold::m;
use marigold::marigold_impl::net::kafka::{Error, Record};

fn broker() -> bool {
    let set = std::env::var("MARIGOLD_KAFKA_BROKERS").is_ok_and(|b| b == "localhost:19092");
    if !set {
        eprintln!("skipped: MARIGOLD_KAFKA_BROKERS is not localhost:19092");
    }
    set
}

/// Make the topics empty, as `m!` needs their names literally.
fn reset_topics(topics: &[&str]) {
    use marigold::marigold_impl::futures::executor::block_on;
    use rdkafka::admin::{AdminClient, AdminOptions, NewTopic, TopicReplication};
    use rdkafka::client::DefaultClientContext;
    let admin: AdminClient<DefaultClientContext> = rdkafka::ClientConfig::new()
        .set("bootstrap.servers", "localhost:19092")
        .create()
        .unwrap();
    let options = AdminOptions::new();
    let _ = block_on(admin.delete_topics(topics, &options)).unwrap();
    std::thread::sleep(std::time::Duration::from_millis(1000));
    let new: Vec<_> = topics
        .iter()
        .map(|t| NewTopic::new(t, 1, TopicReplication::Fixed(1)))
        .collect();
    for result in block_on(admin.create_topics(&new, &options)).unwrap() {
        result.unwrap();
    }
    std::thread::sleep(std::time::Duration::from_millis(500));
}

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn an_unreachable_broker_is_an_error_item() {
    let items: Vec<Result<Vec<u8>, Error>> = m!(
        std.net.kafka.consume("127.0.0.1:1", "t", bytes, timeout=1s).return
    )
    .await
    .collect()
    .await;
    assert!(matches!(items[..], [Err(Error::Connect(_))]), "{items:?}");

    // A sink which cannot connect reports it and finishes.
    m!(
        fn bytes_of(i: i32) -> Vec<u8> {
            i.to_be_bytes().to_vec()
        }
        range(0, 3)
            .map(bytes_of)
            .std
            .net
            .kafka
            .produce("127.0.0.1:1", "t", bytes, timeout = 1s)
    )
    .await;
}

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn bytes_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-in", "marigold-m-out"]);
    m!(
        fn bytes_of(i: i32) -> Vec<u8> {
            vec![0, 255, i as u8]
        }
        fn key_of(v: &Vec<u8>) -> Vec<u8> {
            v[2..].to_vec()
        }
        range(0, 20).map(bytes_of).std.net.kafka.produce(
            "localhost:19092",
            "marigold-m-in",
            bytes,
            key = key_of,
            compression = lz4
        )
    )
    .await;

    // Consume, transform and produce.
    m!(
        fn double(v: Vec<u8>) -> Vec<u8> {
            v.repeat(2)
        }
        std.net
            .kafka
            .consume("localhost:19092", "marigold-m-in", bytes, until = end)
            .ok()
            .map(double)
            .std
            .net
            .kafka
            .produce("localhost:19092", "marigold-m-out", bytes)
    )
    .await;

    let values: Vec<Vec<u8>> = m!(
        std.net.kafka.consume("localhost:19092", "marigold-m-out", bytes, until=end)
            .ok_or_panic()
            .return
    )
    .await
    .collect()
    .await;
    let expected: Vec<Vec<u8>> = (0..20u8).map(|i| [0, 255, i].repeat(2)).collect();
    assert_eq!(values, expected);

    // Records keep what Kafka knows, and can be produced again with it.
    let records: Vec<Record<Vec<u8>>> = m!(
        std.net.kafka.consume_records(
            "localhost:19092", "marigold-m-in", bytes, start=offset(18), max_messages=2
        )
        .ok()
        .return
    )
    .await
    .collect()
    .await;
    assert_eq!(records.len(), 2);
    assert_eq!(records[0].offset, 18);
    assert_eq!(records[0].key.as_deref(), Some(&[18u8][..]));

    // A group, without a termination count: idle time ends it, and it does not repeat.
    let first: Vec<Vec<u8>> = m!(
        std.net.kafka.consume(
            "localhost:19092", "marigold-m-in", bytes, group="marigold-m-group", idle_timeout=2s
        )
        .ok()
        .return
    )
    .await
    .collect()
    .await;
    assert_eq!(first.len(), 20);
    let second: Vec<Vec<u8>> = m!(
        std.net.kafka.consume(
            "localhost:19092", "marigold-m-in", bytes, group="marigold-m-group", until=end
        )
        .ok()
        .return
    )
    .await
    .collect()
    .await;
    assert!(second.is_empty());
}
