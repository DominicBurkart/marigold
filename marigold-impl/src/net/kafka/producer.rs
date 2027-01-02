//! Kafka as a sink.
//!
//! Each item becomes one message, unless [`ProducerOptions::batch`] puts several in one.
//! Messages are sent in the order of the items, and the
//! producer is idempotent, so retries neither reorder nor duplicate them within a
//! partition; a message is delivered once every in-sync replica has it.
//!
//! The brokers are contacted before the first item is taken. At most
//! [`ProducerOptions::max_in_flight`] messages await delivery; the pipeline waits when that
//! many do. The first failed delivery stops the sink: it takes no more items, waits for the
//! messages already sent and reports the failure. An item which cannot be encoded, or is
//! too large, is skipped and counted. Everything is flushed before the sink finishes.

use std::collections::VecDeque;
use std::pin::Pin;
use std::time::Duration;

use futures::stream::{Stream, StreamExt};
use rdkafka::error::{KafkaError, RDKafkaErrorCode};
use rdkafka::message::{Header as KafkaHeader, OwnedHeaders};
use rdkafka::producer::{DeliveryFuture, FutureProducer, FutureRecord, Producer};

use super::codec::Encode;
use super::context::Context;
use super::record::{Header, IntoOutgoing, Outgoing};
use super::{client_config, need_runtime, Error, Security, DEFAULT_MAX_BYTES, DEFAULT_TIMEOUT};

const DEFAULT_MAX_IN_FLIGHT: usize = 1024;

/// How payloads are compressed on the wire and at rest.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Compression {
    /// Not compressed.
    #[default]
    None,
    /// gzip.
    Gzip,
    /// Snappy.
    Snappy,
    /// LZ4.
    Lz4,
    /// Zstandard.
    Zstd,
}

impl Compression {
    fn name(self) -> &'static str {
        match self {
            Compression::None => "none",
            Compression::Gzip => "gzip",
            Compression::Snappy => "snappy",
            Compression::Lz4 => "lz4",
            Compression::Zstd => "zstd",
        }
    }
}

/// Options for [`produce`].
#[derive(Debug, Clone, Default)]
pub struct ProducerOptions {
    compression: Compression,
    max_bytes: Option<usize>,
    max_in_flight: Option<usize>,
    batch: Option<usize>,
    timeout: Option<Duration>,
    security: Security,
}

impl ProducerOptions {
    /// Compress messages (default not).
    pub fn compression(mut self, compression: Compression) -> Self {
        self.compression = compression;
        self
    }

    /// The largest payload sent (default 1 MiB). The brokers have their own limit.
    pub fn max_bytes(mut self, bytes: usize) -> Self {
        self.max_bytes = Some(bytes);
        self
    }

    /// How many messages may await delivery (default 1024).
    pub fn max_in_flight(mut self, messages: usize) -> Self {
        self.max_in_flight = Some(messages);
        self
    }

    /// Put up to this many consecutive items in each message (default 1), for the formats
    /// whose messages can hold several. Items share a message only if they have the same
    /// key, headers and partition. A message is sent once it is full, the next item does
    /// not belong in it, or the stream ends: there is no time limit, so on a slow stream
    /// items wait.
    pub fn batch(mut self, items: usize) -> Self {
        self.batch = Some(items);
        self
    }

    /// How long connecting, and each delivery, may take (default 30 seconds).
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    /// How to connect.
    pub fn security(mut self, security: Security) -> Self {
        self.security = security;
        self
    }
}

/// What became of the items of a sink.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ProduceReport {
    /// Messages which the brokers acknowledged.
    pub delivered: u64,
    /// Items which were not delivered.
    pub failed: u64,
    /// Why the first of them was not.
    pub first_error: Option<Error>,
}

impl ProduceReport {
    fn fail(&mut self, items: u64, error: Error) {
        self.failed += items;
        self.first_error.get_or_insert(error);
    }

    /// `Ok` if every item was delivered, and otherwise the first failure.
    pub fn result(&self) -> Result<(), Error> {
        match &self.first_error {
            Some(error) => Err(error.clone()),
            None => Ok(()),
        }
    }
}

/// A message awaiting delivery, and how many items are in it.
struct Delivery {
    future: DeliveryFuture,
    items: u64,
}

/// Count a delivery. `false` if it failed.
fn count(
    delivered: <DeliveryFuture as std::future::Future>::Output,
    items: u64,
    report: &mut ProduceReport,
) -> bool {
    let error = match delivered {
        Ok(Ok(_)) => {
            report.delivered += 1;
            return true;
        }
        Ok(Err((error, _))) => error.to_string(),
        Err(_) => "the producer was closed".to_string(),
    };
    report.fail(items, Error::Delivery(error));
    false
}

async fn settle(delivery: Delivery, report: &mut ProduceReport) -> bool {
    count(delivery.future.await, delivery.items, report)
}

/// The items of the next message, and what they have in common.
struct Group<V> {
    values: Vec<V>,
    key: Option<Vec<u8>>,
    headers: Vec<Header>,
    partition: Option<i32>,
    tombstone: bool,
}

impl<V> Group<V> {
    fn takes(&self, next: &Group<V>) -> bool {
        !self.tombstone
            && !next.tombstone
            && self.key == next.key
            && self.headers == next.headers
            && self.partition == next.partition
    }
}

struct Sender<'t, E> {
    producer: FutureProducer<Context>,
    topic: &'t str,
    codec: E,
    limit: usize,
    deliveries: VecDeque<Delivery>,
    report: ProduceReport,
}

impl<E> Sender<'_, E> {
    /// Encode a group and hand it to librdkafka. `false` if the sink has to stop.
    async fn send<V>(&mut self, group: Group<V>) -> bool
    where
        E: Encode<V>,
    {
        let items = group.values.len() as u64;
        let payload = if group.tombstone {
            None
        } else {
            let values: Vec<&V> = group.values.iter().collect();
            match self.codec.encode(&values).await {
                Ok(payload) if payload.len() > self.limit => {
                    let error = Error::TooLarge {
                        bytes: payload.len(),
                        limit: self.limit,
                    };
                    self.report.fail(items, error);
                    return true;
                }
                Ok(payload) => Some(payload),
                Err(message) => {
                    self.report.fail(items, Error::Encode(message));
                    return true;
                }
            }
        };
        let mut record: FutureRecord<'_, [u8], [u8]> = FutureRecord::to(self.topic);
        record.payload = payload.as_deref();
        record.key = group.key.as_deref();
        record.partition = group.partition;
        if !group.headers.is_empty() {
            record.headers = Some(group.headers.iter().fold(OwnedHeaders::new(), |owned, h| {
                owned.insert(KafkaHeader {
                    key: &h.key,
                    value: h.value.as_deref(),
                })
            }));
        }
        loop {
            match self.producer.send_result(record) {
                Ok(future) => {
                    self.deliveries.push_back(Delivery { future, items });
                    return true;
                }
                Err((KafkaError::MessageProduction(RDKafkaErrorCode::QueueFull), again)) => {
                    record = again;
                    match self.deliveries.pop_front() {
                        Some(oldest) => {
                            if !settle(oldest, &mut self.report).await {
                                self.report.failed += items;
                                return false;
                            }
                        }
                        None => tokio::time::sleep(Duration::from_millis(10)).await,
                    }
                }
                Err((error, _)) => {
                    self.report.fail(items, Error::Delivery(error.to_string()));
                    return false;
                }
            }
        }
    }
}

fn open(
    brokers: &str,
    topic: &str,
    options: &ProducerOptions,
) -> Result<FutureProducer<Context>, Error> {
    let timeout = options.timeout.unwrap_or(DEFAULT_TIMEOUT);
    let max_bytes = options.max_bytes.unwrap_or(DEFAULT_MAX_BYTES);
    let mut config = client_config(brokers, &options.security)?;
    config
        .set("enable.idempotence", "true")
        .set("compression.type", options.compression.name())
        .set("message.timeout.ms", timeout.as_millis().to_string())
        .set(
            // librdkafka counts the key, headers and framing too.
            "message.max.bytes",
            max_bytes
                .saturating_add(64 * 1024)
                .min(1_000_000_000)
                .to_string(),
        );
    let context = Context::default();
    let causes = context.causes.clone();
    let producer: FutureProducer<Context> = config
        .create_with_context(context)
        .map_err(|e| Error::Config(e.to_string()))?;
    let metadata = producer
        .client()
        .fetch_metadata(Some(topic), timeout)
        .map_err(|e| Error::Connect(causes.describe(e)))?;
    let found = metadata.topics().iter().find(|t| t.name() == topic);
    match found.and_then(|t| t.error()) {
        None => Ok(producer),
        Some(error) => {
            let error = RDKafkaErrorCode::from(error);
            Err(Error::Connect(format!("topic `{topic}`: {error}")))
        }
    }
}

/// Send `items` to `topic`, and wait until every message has been delivered or has failed.
///
/// `key` gives each item without a key of its own one. Fails before taking any item if the
/// brokers cannot be used; after that, failures are in the report.
pub async fn produce<S, E, K>(
    items: S,
    brokers: &str,
    topic: &str,
    options: ProducerOptions,
    codec: E,
    key: K,
) -> Result<ProduceReport, Error>
where
    S: Stream,
    S::Item: IntoOutgoing,
    E: Encode<<S::Item as IntoOutgoing>::Value>,
    K: Fn(&<S::Item as IntoOutgoing>::Value) -> Option<Vec<u8>>,
{
    need_runtime()?;
    if topic.is_empty() {
        return Err(Error::Config("no topic is given".to_string()));
    }
    let batch = options.batch.unwrap_or(1).max(1);
    if batch > 1 && !E::BATCHES {
        return Err(Error::Config(
            "a message of this format holds exactly one item, so it cannot be batched".to_string(),
        ));
    }
    let producer = {
        let (brokers, topic, options) = (brokers.to_string(), topic.to_string(), options.clone());
        tokio::task::spawn_blocking(move || open(&brokers, &topic, &options))
            .await
            .map_err(|e| Error::Connect(e.to_string()))??
    };
    let in_flight = options
        .max_in_flight
        .unwrap_or(DEFAULT_MAX_IN_FLIGHT)
        .max(1);
    let mut sender = Sender {
        producer,
        topic,
        codec,
        limit: options.max_bytes.unwrap_or(DEFAULT_MAX_BYTES),
        deliveries: VecDeque::new(),
        report: ProduceReport::default(),
    };
    let mut group: Option<Group<<S::Item as IntoOutgoing>::Value>> = None;
    let mut items = std::pin::pin!(items);
    'items: loop {
        // Deliveries are reported while the next item is awaited, so that a failure is
        // noticed on a stream with long pauses.
        let item = loop {
            let room = sender.deliveries.len() < in_flight;
            let Some(oldest) = sender.deliveries.front_mut() else {
                break items.next().await;
            };
            tokio::select! {
                biased;
                delivered = &mut oldest.future => {
                    let items = oldest.items;
                    sender.deliveries.pop_front();
                    if !count(delivered, items, &mut sender.report) {
                        break 'items;
                    }
                }
                item = items.next(), if room => break item,
            }
        };
        let Some(item) = item else {
            if let Some(rest) = group.take() {
                sender.send(rest).await;
            }
            break;
        };
        let Outgoing {
            value,
            key: own_key,
            headers,
            partition,
            tombstone,
        } = item.into_outgoing();
        let next = Group {
            key: own_key.or_else(|| key(&value)),
            values: vec![value],
            headers,
            partition,
            tombstone,
        };
        group = match group.take() {
            Some(mut current) if current.takes(&next) => {
                current.values.extend(next.values);
                Some(current)
            }
            Some(current) => {
                if !sender.send(current).await {
                    sender.report.failed += next.values.len() as u64;
                    break;
                }
                Some(next)
            }
            None => Some(next),
        };
        if let Some(full) = group.take_if(|g| g.tombstone || g.values.len() >= batch) {
            if !sender.send(full).await {
                break;
            }
        }
    }
    let Sender {
        producer,
        deliveries,
        mut report,
        ..
    } = sender;
    // Items taken for a message which was never sent because the sink stopped.
    report.failed += group.map_or(0, |unsent| unsent.values.len() as u64);
    for delivery in deliveries {
        settle(delivery, &mut report).await;
    }
    // Every delivery has been reported, so this only waits for librdkafka's bookkeeping.
    let timeout = options.timeout.unwrap_or(DEFAULT_TIMEOUT);
    tokio::task::spawn_blocking(move || producer.flush(timeout))
        .await
        .map_err(|e| Error::Delivery(e.to_string()))?
        .map_err(|e| Error::Delivery(e.to_string()))?;
    Ok(report)
}

/// [`produce`] as a Marigold sink. The returned stream yields nothing and ends when the sink
/// is done. Failures are reported on standard error, since a sink has no items to carry
/// them.
pub fn sink<S, E, K, Out>(
    items: S,
    brokers: &'static str,
    topic: &'static str,
    options: ProducerOptions,
    codec: E,
    key: K,
) -> Pin<Box<dyn Stream<Item = Out> + Send>>
where
    S: Stream + Send + 'static,
    S::Item: IntoOutgoing + Send,
    <S::Item as IntoOutgoing>::Value: Send + Sync,
    E: Encode<<S::Item as IntoOutgoing>::Value> + Send + Sync + 'static,
    K: Fn(&<S::Item as IntoOutgoing>::Value) -> Option<Vec<u8>> + Send + Sync + 'static,
    Out: Send + 'static,
{
    Box::pin(
        futures::stream::once(async move {
            let failure = match produce(items, brokers, topic, options, codec, key).await {
                Ok(report) => report
                    .first_error
                    .map(|error| format!("{} items were not delivered: {error}", report.failed)),
                Err(error) => Some(error.to_string()),
            };
            if let Some(failure) = failure {
                eprintln!("marigold: std.net.kafka.produce(\"{topic}\"): {failure}");
            }
        })
        .filter_map(|()| futures::future::ready(None::<Out>)),
    )
}
