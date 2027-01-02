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

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn json_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-json"]);
    m!(
        struct Order { id: i32, item: string_8 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-json", json, batch=3)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32, item: string_8 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-json", json<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // Three items to a message, and the rest in the last one.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 3)).collect();
    assert_eq!(records, expected);
}

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn jsonl_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-jsonl"]);
    m!(
        struct Order { id: i32, item: string_8 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-jsonl", jsonl, batch=3)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32, item: string_8 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-jsonl", jsonl<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // Three items to a message.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 3)).collect();
    assert_eq!(records, expected);
}

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn csv_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-csv"]);
    m!(
        struct Order { id: i32, item: string_8 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-csv", csv, batch=3)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32, item: string_8 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-csv", csv<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // Three rows to a message, each with its header.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 3)).collect();
    assert_eq!(records, expected);
}

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn jsonapi_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-jsonapi"]);
    m!(
        struct Order { id: i32, item: string_8 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-jsonapi", jsonapi, batch=3)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32, item: string_8 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-jsonapi", jsonapi<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // Three resources to a document.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 3)).collect();
    assert_eq!(records, expected);
}

#[cfg(feature = "protobuf")]
#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn protobuf_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-protobuf"]);
    m!(
        struct Order { id: i32 = 1, item: string_8 = 2 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-protobuf", protobuf)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32 = 1, item: string_8 = 2 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-protobuf", protobuf<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // One item to a message.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 1)).collect();
    assert_eq!(records, expected);
}

#[cfg(feature = "parquet")]
#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn parquet_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-parquet"]);
    m!(
        struct Order { id: i32, item: string_8 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-parquet", parquet, batch=3)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32, item: string_8 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-parquet", parquet<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // Three rows to a file.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 3)).collect();
    assert_eq!(records, expected);
}

#[cfg(feature = "vortex")]
#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn vortex_structs_go_round() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-vortex"]);
    m!(
        struct Order { id: i32, item: string_8 }
        fn order(id: i32) -> Order {
            Order { id: id, item: ::marigold::marigold_impl::arrayvec::ArrayString::from("a,\"b").unwrap() }
        }
        range(0, 7).map(order)
            .std.net.kafka.produce("localhost:19092", "marigold-m-vortex", vortex, batch=3)
    )
    .await;

    let records: Vec<String> = m!(
        struct Order { id: i32, item: string_8 }
        fn seen(r: ::marigold::marigold_impl::net::kafka::Record<Order>) -> String {
            format!("{} {} {}", r.offset, r.value.id, r.value.item)
        }
        std.net.kafka.consume_records("localhost:19092", "marigold-m-vortex", vortex<Order>, until=end)
            .ok_or_panic()
            .map(seen)
            .return
    )
    .await
    .collect()
    .await;
    // Three rows to a file.
    let expected: Vec<String> = (0..7).map(|i| format!("{} {i} a,\"b", i / 3)).collect();
    assert_eq!(records, expected);
}

#[rustfmt::skip] // rustfmt puts commas between the statements of m!
#[tokio::test(flavor = "multi_thread")]
async fn a_payload_of_another_format_is_an_error_item() {
    if !broker() {
        return;
    }
    reset_topics(&["marigold-m-bad"]);
    m!(
        fn junk(i: i32) -> Vec<u8> {
            if i == 0 { b"nonsense".to_vec() } else { br#"{"id":5}"#.to_vec() }
        }
        range(0, 2).map(junk).std.net.kafka.produce("localhost:19092", "marigold-m-bad", bytes)
    )
    .await;

    let items: Vec<String> = m!(
        struct Id { id: i32 }
        fn show(r: Result<Id, ::marigold::marigold_impl::net::kafka::Error>) -> String {
            match r {
                Ok(id) => id.id.to_string(),
                Err(::marigold::marigold_impl::net::kafka::Error::Decode { offset, .. }) => {
                    format!("bad {offset}")
                }
                Err(e) => e.to_string(),
            }
        }
        std.net.kafka.consume("localhost:19092", "marigold-m-bad", json<Id>, until=end)
            .map(show)
            .return
    )
    .await
    .collect()
    .await;
    assert_eq!(items, ["bad 0", "5"]);
}
