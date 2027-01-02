//! `std.net.kafka` against librdkafka's mock cluster, which needs no broker, and, when
//! `MARIGOLD_KAFKA_BROKERS` is set, against a real one. `MARIGOLD_KAFKA_SECURE` names a
//! directory and listeners for the TLS and SASL tests; see `secure` below.
#![cfg(all(feature = "net-kafka", not(target_family = "wasm")))]

use std::path::PathBuf;
use std::sync::atomic::{AtomicU32, Ordering};
use std::time::Duration;

use futures::stream::{self, StreamExt};
use marigold_impl::net::kafka::{
    consume, consume_records, produce, Bytes, Commit, Compression, ConsumerOptions, Error, Json,
    Mechanism, Outgoing, ProducerOptions, Record, Security, Start,
};
use rdkafka::mocking::MockCluster;
use rdkafka::producer::DefaultProducerContext;

fn no_key(_: &Vec<u8>) -> Option<Vec<u8>> {
    None
}

fn unique(name: &str) -> String {
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis();
    format!(
        "marigold-{name}-{}-{now}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::SeqCst)
    )
}

fn messages(n: u32) -> Vec<Vec<u8>> {
    // Arbitrary bytes, including ones which are no text.
    (0..n)
        .map(|i| {
            let mut m = vec![0, 0xff, b'\n'];
            m.extend(i.to_be_bytes());
            m
        })
        .collect()
}

async fn send(brokers: &str, topic: &str, items: Vec<Vec<u8>>, options: ProducerOptions) {
    let count = items.len() as u64;
    let report = produce(stream::iter(items), brokers, topic, options, Bytes, no_key)
        .await
        .unwrap();
    assert_eq!(report.result(), Ok(()));
    assert_eq!(report.delivered, count);
}

async fn read(brokers: &str, topic: &str, options: ConsumerOptions) -> Vec<Vec<u8>> {
    consume(brokers, topic, options, Bytes)
        .map(|item| item.unwrap())
        .collect()
        .await
}

fn finite() -> ConsumerOptions {
    ConsumerOptions::default().until_end()
}

/// Runs the checks which any broker, the mock included, must pass. `topic` makes a new topic.
async fn behaves(brokers: &str, topic: impl Fn(&str, i32) -> String) {
    // Round trip, order and metadata.
    let name = topic("records", 1);
    let outgoing = vec![
        Outgoing::new(b"a".to_vec())
            .key("k1")
            .header("h", b"v".to_vec()),
        Outgoing::new(b"b".to_vec()),
        Outgoing {
            tombstone: true,
            ..Outgoing::new(Vec::new()).key("k1")
        },
    ];
    let report = produce(
        stream::iter(outgoing),
        brokers,
        &name,
        ProducerOptions::default(),
        Bytes,
        |_: &Vec<u8>| Some(b"default".to_vec()),
    )
    .await
    .unwrap();
    assert_eq!((report.delivered, report.failed), (3, 0));
    let records: Vec<Record<Vec<u8>>> = consume_records(brokers, &*name, finite(), Bytes)
        .map(|r| r.unwrap())
        .collect()
        .await;
    assert_eq!(records.len(), 3);
    assert_eq!(records[0].value, b"a");
    assert_eq!(records[0].key.as_deref(), Some(&b"k1"[..]));
    assert_eq!(records[0].headers[0].key, "h");
    assert_eq!(records[0].headers[0].value.as_deref(), Some(&b"v"[..]));
    assert_eq!((records[0].partition, records[0].offset), (0, 0));
    assert_eq!(records[0].topic, name);
    assert!(records[0].timestamp.is_some());
    assert_eq!(records[1].key.as_deref(), Some(&b"default"[..]));
    assert!(records[2].tombstone && records[2].value.is_empty());
    assert!(records[0].commit().is_err());

    // Items share a message only while their key and headers are the same, and a tombstone
    // is a message of its own.
    let name = topic("batches", 1);
    let numbers = |n: u32| Outgoing::new(n);
    let outgoing = vec![
        numbers(0),
        numbers(1),
        numbers(2),
        numbers(3),
        numbers(4).key("k"),
        numbers(5).key("k").header("h", b"v".to_vec()),
        Outgoing {
            tombstone: true,
            ..numbers(6)
        },
        numbers(7),
    ];
    let report = produce(
        stream::iter(outgoing),
        brokers,
        &name,
        ProducerOptions::default().batch(3),
        Json::<()>::new(),
        |_: &u32| None,
    )
    .await
    .unwrap();
    assert_eq!((report.delivered, report.failed), (6, 0));
    let items: Vec<(i64, Option<u32>)> =
        consume_records(brokers, &*name, finite(), Json::<u32>::new())
            .map(|r| match r {
                Ok(record) => (record.offset, Some(record.value)),
                Err(Error::Decode { offset, .. }) => (offset, None),
                Err(e) => panic!("{e}"),
            })
            .collect()
            .await;
    let expected = [(0, 0), (0, 1), (0, 2), (1, 3), (2, 4), (3, 5), (5, 7)];
    let mut expected: Vec<(i64, Option<u32>)> =
        expected.iter().map(|&(o, n)| (o, Some(n))).collect();
    expected.insert(6, (4, None));
    assert_eq!(items, expected);
    let refused = produce(
        stream::iter([b"a".to_vec()]),
        brokers,
        &name,
        ProducerOptions::default().batch(2),
        Bytes,
        |_: &Vec<u8>| None,
    )
    .await;
    assert!(matches!(refused, Err(Error::Config(_))), "{refused:?}");

    // Every codec, several partitions and topics, and every start position.
    for compression in [
        Compression::Gzip,
        Compression::Snappy,
        Compression::Lz4,
        Compression::Zstd,
    ] {
        let name = topic("compressed", 3);
        send(
            brokers,
            &name,
            messages(50),
            ProducerOptions::default()
                .compression(compression)
                .max_in_flight(4),
        )
        .await;
        let mut got = read(brokers, &name, finite()).await;
        got.sort();
        assert_eq!(got, messages(50), "{compression:?}");
    }
    let (first, second) = (topic("two-a", 2), topic("two-b", 1));
    send(brokers, &first, messages(3), ProducerOptions::default()).await;
    send(brokers, &second, messages(4), ProducerOptions::default()).await;
    let both = format!("{first},{second}");
    assert_eq!(read(brokers, &both, finite()).await.len(), 7);
    assert_eq!(read(brokers, &second, finite()).await, messages(4));
    assert_eq!(
        read(brokers, &second, finite().start(Start::Offset(2))).await,
        messages(4)[2..]
    );
    assert!(read(brokers, &second, finite().start(Start::Offset(9)))
        .await
        .is_empty());
    assert!(read(brokers, &second, finite().start(Start::Latest))
        .await
        .is_empty());

    // An empty topic ends at once.
    let empty = topic("empty", 2);
    assert!(read(brokers, &empty, finite()).await.is_empty());
    let group = ConsumerOptions::default()
        .group(unique("g-empty"))
        .until_end();
    assert!(read(brokers, &empty, group).await.is_empty());

    // The other ways to end.
    assert_eq!(
        read(brokers, &second, ConsumerOptions::default().max_messages(2)).await,
        messages(4)[..2]
    );
    assert_eq!(
        read(
            brokers,
            &second,
            ConsumerOptions::default().idle_timeout(Duration::from_millis(1500))
        )
        .await,
        messages(4)
    );

    // Too large a message is an error item, and the stream goes on.
    let mixed = topic("large", 1);
    send(
        brokers,
        &mixed,
        vec![vec![1; 10], vec![2; 2000], vec![3; 10]],
        ProducerOptions::default(),
    )
    .await;
    let items: Vec<_> = consume(brokers, &*mixed, finite().max_bytes(1000), Bytes)
        .collect()
        .await;
    assert_eq!(
        items,
        [
            Ok(vec![1; 10]),
            Err(Error::TooLarge {
                bytes: 2000,
                limit: 1000
            }),
            Ok(vec![3; 10])
        ]
    );
    let report = produce(
        stream::iter(vec![vec![1u8; 10], vec![2; 2000]]),
        brokers,
        &mixed,
        ProducerOptions::default().max_bytes(1000),
        Bytes,
        no_key,
    )
    .await
    .unwrap();
    assert_eq!((report.delivered, report.failed), (1, 1));
}

/// Commits and rejoining a group. librdkafka's mock cluster does not let a second consumer
/// into a group which the first has left, so these need a real broker.
async fn groups(brokers: &str, topic: &impl Fn(&str, i32) -> String) {
    // A group resumes after what it has taken.
    let name = topic("group", 1);
    send(brokers, &name, messages(6), ProducerOptions::default()).await;
    let options = ConsumerOptions::default().group(unique("g-taken"));
    let head = read(brokers, &name, options.clone().max_messages(4)).await;
    assert_eq!(head, messages(6)[..4]);
    let tail = read(brokers, &name, options.clone().until_end()).await;
    assert_eq!(tail, messages(6)[4..]);
    assert!(read(brokers, &name, options.until_end()).await.is_empty());

    // Never committing reads everything again.
    let options = ConsumerOptions::default()
        .group(unique("g-never"))
        .commit(Commit::Never)
        .until_end();
    assert_eq!(read(brokers, &name, options.clone()).await.len(), 6);
    assert_eq!(read(brokers, &name, options).await.len(), 6);

    // With manual commits only what was committed is not read again.
    let options = ConsumerOptions::default()
        .group(unique("g-manual"))
        .commit(Commit::Manual)
        .until_end();
    let records: Vec<_> = consume_records(brokers, &*name, options.clone(), Bytes)
        .map(|r| r.unwrap())
        .collect()
        .await;
    records[2].commit().unwrap();
    drop(records);
    assert_eq!(read(brokers, &name, options).await, messages(6)[3..]);
}

#[tokio::test(flavor = "multi_thread")]
async fn against_the_mock_cluster() {
    let cluster: MockCluster<'static, DefaultProducerContext> = MockCluster::new(1).unwrap();
    let brokers = cluster.bootstrap_servers();
    behaves(&brokers, |name, partitions| {
        let name = unique(name);
        cluster.create_topic(&name, partitions, 1).unwrap();
        name
    })
    .await;
}

/// Create a topic on a real broker.
fn create(brokers: &str, name: &str, partitions: i32) {
    use rdkafka::admin::{AdminClient, AdminOptions, NewTopic, TopicReplication};
    use rdkafka::client::DefaultClientContext;
    let admin: AdminClient<DefaultClientContext> = rdkafka::ClientConfig::new()
        .set("bootstrap.servers", brokers)
        .create()
        .unwrap();
    let topic = NewTopic::new(name, partitions, TopicReplication::Fixed(1));
    let results =
        futures::executor::block_on(admin.create_topics([&topic], &AdminOptions::new())).unwrap();
    for result in results {
        result.unwrap();
    }
    // Wait until the metadata has reached the broker.
    std::thread::sleep(Duration::from_millis(300));
}

#[tokio::test(flavor = "multi_thread")]
async fn against_a_broker() {
    let Ok(brokers) = std::env::var("MARIGOLD_KAFKA_BROKERS") else {
        eprintln!("skipped: MARIGOLD_KAFKA_BROKERS is not set");
        return;
    };
    let topic = |name: &str, partitions| {
        let name = unique(name);
        create(&brokers, &name, partitions);
        name
    };
    behaves(&brokers, topic).await;
    groups(&brokers, &topic).await;
}

/// TLS, client certificates and SASL, against a broker set up with these listeners on
/// localhost: `SSL` 19094, `SASL_PLAINTEXT` 19095, `SASL_SSL` 19096 and one requiring a
/// client certificate on 19097; `PLAIN` user alice/alice-secret, `SCRAM-SHA-256` user
/// bob/bob-secret and `SCRAM-SHA-512` user carol/carol-secret. `MARIGOLD_KAFKA_SECURE` is
/// the directory with `ca.pem`, `client.pem`, `client.key` and an unrelated `other-ca.pem`.
#[tokio::test(flavor = "multi_thread")]
async fn secure() {
    let (Ok(plain), Ok(certificates)) = (
        std::env::var("MARIGOLD_KAFKA_BROKERS"),
        std::env::var("MARIGOLD_KAFKA_SECURE"),
    ) else {
        eprintln!("skipped: MARIGOLD_KAFKA_SECURE is not set");
        return;
    };
    let file = |name: &str| PathBuf::from(&certificates).join(name);
    let tls = || Security::default().ca_certificate(file("ca.pem"));
    let scram256 = |security: Security| security.sasl(Mechanism::ScramSha256, "bob", "bob-secret");
    let cases = [
        ("localhost:19094", tls()),
        (
            "localhost:19095",
            Security::default().sasl(Mechanism::Plain, "alice", "alice-secret"),
        ),
        ("localhost:19095", scram256(Security::default())),
        (
            "localhost:19096",
            tls().sasl(Mechanism::ScramSha512, "carol", "carol-secret"),
        ),
        ("localhost:19096", scram256(tls())),
        (
            "localhost:19097",
            tls().client_certificate(file("client.pem"), file("client.key")),
        ),
    ];
    for (brokers, security) in cases {
        let topic = unique("secure");
        create(&plain, &topic, 1);
        let producing = ProducerOptions::default().security(security.clone());
        send(brokers, &topic, messages(3), producing).await;
        let consuming = finite()
            .security(security.clone())
            .group(unique("g-secure"));
        assert_eq!(
            read(brokers, &topic, consuming).await,
            messages(3),
            "{security:?}"
        );
    }

    // What must fail does, quickly, with an error and no panic.
    let topic = unique("secure");
    create(&plain, &topic, 1);
    let refused = [
        ("localhost:19094", Security::default()),
        (
            "localhost:19094",
            Security::default().ca_certificate(file("other-ca.pem")),
        ),
        ("localhost:19097", tls()),
        (
            "localhost:19095",
            Security::default().sasl(Mechanism::Plain, "alice", "wrong"),
        ),
        (
            "localhost:19096",
            tls().sasl(Mechanism::ScramSha256, "bob", "wrong"),
        ),
    ];
    for (brokers, security) in refused {
        let timeout = Duration::from_secs(5);
        let options = finite().security(security.clone()).timeout(timeout);
        let items: Vec<_> = consume(brokers, &*topic, options, Bytes).collect().await;
        assert!(
            matches!(items[..], [Err(Error::Connect(_))]),
            "{security:?}: {items:?}"
        );
        println!("{security:?}: {items:?}");
        let options = ProducerOptions::default()
            .security(security.clone())
            .timeout(timeout);
        let result = produce(
            stream::iter(messages(1)),
            brokers,
            &topic,
            options,
            Bytes,
            no_key,
        )
        .await;
        assert!(matches!(result, Err(Error::Connect(_))), "{result:?}");
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn mistakes_and_unreachable_brokers_are_errors() {
    let quick = Duration::from_secs(2);
    // Nothing listens on port 1.
    let options = finite().timeout(quick);
    let items: Vec<_> = consume("127.0.0.1:1", "t", options, Bytes).collect().await;
    assert!(matches!(items[..], [Err(Error::Connect(_))]), "{items:?}");
    let result = produce(
        stream::iter(messages(1)),
        "127.0.0.1:1",
        "t",
        ProducerOptions::default().timeout(quick),
        Bytes,
        no_key,
    )
    .await;
    assert!(matches!(result, Err(Error::Connect(_))), "{result:?}");

    for (brokers, topics, options) in [
        ("", "t", finite()),
        ("localhost:1", " , ", finite()),
        ("localhost:1", "t", finite().commit(Commit::Manual)),
        (
            "localhost:1",
            "t",
            finite().group("g").start(Start::Offset(1)),
        ),
        (
            "localhost:1",
            "t",
            finite().security(Security::default().sasl_password_env(
                Mechanism::Plain,
                "u",
                "MARIGOLD_NO_SUCH_VARIABLE",
            )),
        ),
    ] {
        let items: Vec<_> = consume(brokers, topics, options, Bytes).collect().await;
        assert!(matches!(items[..], [Err(Error::Config(_))]), "{items:?}");
    }
    let options = finite().security(Security::default().ca_certificate("/does/not/exist"));
    let items: Vec<_> = consume("localhost:1", "t", options, Bytes).collect().await;
    assert!(matches!(items[..], [Err(Error::Tls(_))]), "{items:?}");
}

#[test]
fn without_a_runtime_there_is_an_error_and_no_panic() {
    let items: Vec<_> = futures::executor::block_on(
        consume("localhost:1", "t", finite(), Bytes).collect::<Vec<_>>(),
    );
    assert!(matches!(items[..], [Err(Error::Config(_))]), "{items:?}");
}

#[test]
fn passwords_are_not_printed() {
    let security = Security::default().sasl(Mechanism::Plain, "alice", "hunter2");
    assert!(!format!("{security:?}").contains("hunter2"));
    let options = ConsumerOptions::default().security(security);
    assert!(!format!("{options:?}").contains("hunter2"));
}
