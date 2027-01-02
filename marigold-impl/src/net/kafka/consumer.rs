//! Kafka as a source.
//!
//! [`consume`] yields the decoded items of a topic's messages and [`consume_records`] yields
//! them with their keys, headers, partitions and offsets. Failures are `Err` items: one
//! about a single message (too large, not decodable) leaves the stream running, and one
//! which prevents reading at all ends it.
//!
//! Messages are only read as the pipeline takes items, apart from the client's prefetch of
//! at most 16 MiB.
//!
//! # Groups and commits
//!
//! Without [`ConsumerOptions::group`] every partition is read from [`ConsumerOptions::start`]
//! and nothing is committed. With a group, the brokers share the partitions between the
//! group's members, each partition resumes after its committed offset, and `start` only
//! applies to partitions without one. [`Commit`] says when offsets are committed.
//!
//! # Where the stream ends
//!
//! By default never. [`ConsumerOptions::until_end`], [`ConsumerOptions::max_messages`] and
//! [`ConsumerOptions::idle_timeout`] end it; the first which applies wins.

use std::collections::{HashMap, HashSet, VecDeque};
use std::sync::atomic::Ordering;
use std::sync::Arc;
use std::time::Duration;

use futures::stream::{self, Stream, StreamExt};
use rdkafka::consumer::{
    BaseConsumer, CommitMode, Consumer, ConsumerContext, Rebalance, StreamConsumer,
};
use rdkafka::error::{KafkaError, RDKafkaErrorCode};
use rdkafka::message::{Headers, Message};
use rdkafka::{Offset, TopicPartitionList};
use tokio::time::Instant;

use super::codec::Decode;
use super::context::Context;
use super::record::{Header, Record, Store};
use super::{client_config, need_runtime, Error, Security, DEFAULT_MAX_BYTES, DEFAULT_TIMEOUT};

/// How often the end conditions are checked while no message arrives.
const TICK: Duration = Duration::from_millis(100);

/// Where to start reading.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Start {
    /// The oldest message still kept.
    #[default]
    Earliest,
    /// Only messages produced from now on.
    Latest,
    /// This offset in every partition. Not with a group.
    Offset(i64),
    /// The first message at or after this time, in milliseconds since the Unix epoch. Not
    /// with a group.
    Timestamp(i64),
}

/// When a group's offsets are committed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Commit {
    /// Once the pipeline has taken every item of a message. Stages which work on several
    /// items at once may not have finished them yet, so a crash can lose those: use
    /// `Manual` where that matters.
    #[default]
    Taken,
    /// Only when [`Record::commit`] is called.
    Manual,
    /// Never.
    Never,
}

/// Options for [`consume`] and [`consume_records`].
#[derive(Debug, Clone, Default)]
pub struct ConsumerOptions {
    group: Option<String>,
    start: Start,
    commit: Option<Commit>,
    until_end: bool,
    max_messages: Option<u64>,
    idle_timeout: Option<Duration>,
    timeout: Option<Duration>,
    max_bytes: Option<usize>,
    security: Security,
}

impl ConsumerOptions {
    /// Read as a member of this consumer group.
    pub fn group(mut self, group: impl Into<String>) -> Self {
        self.group = Some(group.into());
        self
    }

    /// Where to start (default [`Start::Earliest`]).
    pub fn start(mut self, start: Start) -> Self {
        self.start = start;
        self
    }

    /// When to commit (default [`Commit::Taken`] with a group).
    pub fn commit(mut self, commit: Commit) -> Self {
        self.commit = Some(commit);
        self
    }

    /// End the stream at the offsets which were the end of the partitions when it started.
    pub fn until_end(mut self) -> Self {
        self.until_end = true;
        self
    }

    /// End the stream after this many messages.
    pub fn max_messages(mut self, messages: u64) -> Self {
        self.max_messages = Some(messages);
        self
    }

    /// End the stream once no message has arrived for this long. The time to join a group
    /// does not count.
    pub fn idle_timeout(mut self, timeout: Duration) -> Self {
        self.idle_timeout = Some(timeout);
        self
    }

    /// How long connecting and joining may take (default 30 seconds).
    pub fn timeout(mut self, timeout: Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    /// The largest payload accepted (default 1 MiB).
    pub fn max_bytes(mut self, bytes: usize) -> Self {
        self.max_bytes = Some(bytes);
        self
    }

    /// How to connect.
    pub fn security(mut self, security: Security) -> Self {
        self.security = security;
        self
    }
}

impl ConsumerContext for Context {
    fn post_rebalance(&self, _: &BaseConsumer<Self>, rebalance: &Rebalance<'_>) {
        if matches!(rebalance, Rebalance::Assign(_)) {
            self.assigned.store(true, Ordering::SeqCst);
        }
    }
}

impl Store for StreamConsumer<Context> {
    fn store(&self, topic: &str, partition: i32, offset: i64) -> Result<(), Error> {
        self.store_offset(topic, partition, offset)
            .map_err(|e| Error::Commit(e.to_string()))
    }
}

/// What the brokers said about one message.
struct Received {
    topic: String,
    partition: i32,
    offset: i64,
    timestamp: Option<i64>,
    key: Option<Vec<u8>>,
    headers: Vec<Header>,
    tombstone: bool,
}

struct Open<V> {
    consumer: Arc<StreamConsumer<Context>>,
    commit: Commit,
    max_bytes: usize,
    /// The end offset of every partition, for `until_end`.
    ends: Option<HashMap<(String, i32), i64>>,
    reached: HashSet<(String, i32)>,
    messages: u64,
    idle_since: Instant,
    started: Instant,
    /// Items of the current message which the pipeline has not taken.
    pending: VecDeque<Result<Record<V>, Error>>,
    /// The message whose offset is to be stored when `pending` is empty.
    taken: Option<(String, i32, i64)>,
}

enum State<V> {
    Start,
    Open(Box<Open<V>>),
    Done,
}

/// A subscribed consumer, the end offset of every partition for `until_end`, and the
/// partitions which have nothing to read before theirs.
struct Opened {
    consumer: StreamConsumer<Context>,
    ends: Option<HashMap<(String, i32), i64>>,
    reached: HashSet<(String, i32)>,
}

/// Every partition of the topics, after checking that the brokers have them.
fn partitions(
    consumer: &StreamConsumer<Context>,
    topics: &[String],
    timeout: Duration,
    handle: &tokio::runtime::Handle,
) -> Result<Vec<(String, i32)>, Error> {
    let mut all = Vec::new();
    for topic in topics {
        let metadata = consumer.fetch_metadata(Some(topic), timeout).map_err(|e| {
            // Errors such as a rejected certificate or password are only reported to
            // whoever polls.
            let polled =
                handle.block_on(async { tokio::time::timeout(TICK * 5, consumer.recv()).await });
            if let Ok(Err(cause)) = polled {
                consumer.context().causes.note(cause.to_string());
            }
            Error::Connect(consumer.context().causes.describe(e))
        })?;
        let found = metadata.topics().iter().find(|t| t.name() == topic);
        match found {
            Some(found) if found.error().is_none() && !found.partitions().is_empty() => {
                all.extend(found.partitions().iter().map(|p| (topic.clone(), p.id())));
            }
            _ => {
                return Err(Error::Consume(format!("there is no topic `{topic}`")));
            }
        }
    }
    Ok(all)
}

/// Create the consumer and subscribe it. Blocks while it talks to the brokers.
fn open(
    brokers: &str,
    topics: &[String],
    options: &ConsumerOptions,
    handle: &tokio::runtime::Handle,
) -> Result<Opened, Error> {
    let timeout = options.timeout.unwrap_or(DEFAULT_TIMEOUT);
    let commit = effective_commit(options)?;
    let mut config = client_config(brokers, &options.security)?;
    let max_bytes = options.max_bytes.unwrap_or(DEFAULT_MAX_BYTES);
    // A consumer without a group still needs an id, under which nothing is committed.
    let group = options
        .group
        .clone()
        .unwrap_or_else(|| format!("marigold-{}", std::process::id()));
    config
        .set("group.id", group)
        .set("enable.auto.commit", (commit != Commit::Never).to_string())
        .set("enable.auto.offset.store", "false")
        .set("enable.partition.eof", options.until_end.to_string())
        .set("queued.max.messages.kbytes", "16384")
        .set(
            "fetch.message.max.bytes",
            max_bytes.clamp(1, 100_000_000).to_string(),
        )
        .set(
            "auto.offset.reset",
            if options.start == Start::Latest {
                "latest"
            } else {
                "earliest"
            },
        );
    if options.until_end {
        config.set("statistics.interval.ms", TICK.as_millis().to_string());
    }
    let consumer: StreamConsumer<Context> = {
        let _runtime = handle.enter();
        config
            .create_with_context(Context::default())
            .map_err(|e| Error::Config(e.to_string()))?
    };
    let all = partitions(&consumer, topics, timeout, handle)?;

    // The partitions with nothing to read before their end.
    let mut reached = HashSet::new();
    let mut ends = None;
    if options.until_end {
        let mut found = HashMap::new();
        for (topic, partition) in &all {
            let (low, high) = consumer
                .fetch_watermarks(topic, *partition, timeout)
                .map_err(|e| Error::Connect(consumer.context().causes.describe(e)))?;
            let nothing = match (options.group.is_some(), options.start) {
                (false, Start::Latest) => true,
                (false, Start::Offset(offset)) => offset >= high,
                _ => low >= high,
            };
            if nothing {
                reached.insert((topic.clone(), *partition));
            }
            found.insert((topic.clone(), *partition), high);
        }
        ends = Some(found);
    }

    if options.group.is_some() {
        let names: Vec<&str> = topics.iter().map(String::as_str).collect();
        consumer
            .subscribe(&names)
            .map_err(|e| Error::Consume(e.to_string()))?;
    } else {
        let mut assignment = TopicPartitionList::new();
        for (topic, partition) in &all {
            let offset = match options.start {
                Start::Earliest => Offset::Beginning,
                Start::Latest => Offset::End,
                Start::Offset(offset) => Offset::Offset(offset),
                Start::Timestamp(time) => Offset::Offset(time),
            };
            assignment
                .add_partition_offset(topic, *partition, offset)
                .map_err(|e| Error::Config(e.to_string()))?;
        }
        if let Start::Timestamp(_) = options.start {
            assignment = consumer
                .offsets_for_times(assignment, timeout)
                .map_err(|e| Error::Connect(consumer.context().causes.describe(e)))?;
            // No message is that new: read from the end.
            let late: Vec<(String, i32)> = assignment
                .elements()
                .iter()
                .filter(|e| !matches!(e.offset(), Offset::Offset(o) if o >= 0))
                .map(|e| (e.topic().to_string(), e.partition()))
                .collect();
            for (topic, partition) in late {
                assignment
                    .set_partition_offset(&topic, partition, Offset::End)
                    .map_err(|e| Error::Config(e.to_string()))?;
                reached.insert((topic, partition));
            }
        }
        consumer
            .assign(&assignment)
            .map_err(|e| Error::Consume(e.to_string()))?;
        consumer.context().assigned.store(true, Ordering::SeqCst);
    }
    Ok(Opened {
        consumer,
        ends,
        reached,
    })
}

fn effective_commit(options: &ConsumerOptions) -> Result<Commit, Error> {
    if options.group.is_some() {
        if matches!(options.start, Start::Offset(_) | Start::Timestamp(_)) {
            return Err(Error::Config(
                "a group resumes from its committed offsets, so it can only start at the \
                 earliest or latest message"
                    .to_string(),
            ));
        }
        Ok(options.commit.unwrap_or_default())
    } else {
        match options.commit {
            None | Some(Commit::Never) => Ok(Commit::Never),
            Some(_) => Err(Error::Config(
                "committing offsets needs a group".to_string(),
            )),
        }
    }
}

/// Errors after which the consumer cannot continue.
fn is_fatal(error: &KafkaError) -> bool {
    matches!(
        error.rdkafka_error_code(),
        Some(
            RDKafkaErrorCode::Fatal
                | RDKafkaErrorCode::Authentication
                | RDKafkaErrorCode::TopicAuthorizationFailed
                | RDKafkaErrorCode::GroupAuthorizationFailed
                | RDKafkaErrorCode::UnknownTopicOrPartition
                | RDKafkaErrorCode::UnknownTopic
        )
    )
}

impl<V: Send + 'static> Open<V> {
    /// Whether every assigned partition has been read up to its end.
    fn at_end(&mut self) -> bool {
        let Some(ends) = &self.ends else {
            return false;
        };
        let context = self.consumer.context();
        if !context.assigned.load(Ordering::SeqCst) {
            return false;
        }
        let Ok(assignment) = self.consumer.assignment() else {
            return false;
        };
        let position = self.consumer.position().ok();
        let eof = context.eof.lock().ok();
        assignment.elements().iter().all(|element| {
            let key = (element.topic().to_string(), element.partition());
            let Some(end) = ends.get(&key) else {
                return true;
            };
            if self.reached.contains(&key) {
                return true;
            }
            let read = position
                .as_ref()
                .and_then(|p| p.find_partition(&key.0, key.1))
                .is_some_and(|p| matches!(p.offset(), Offset::Offset(o) if o >= *end));
            read || eof
                .as_ref()
                .and_then(|eof| eof.get(&key))
                .is_some_and(|offset| offset >= end)
        })
    }

    /// Store the offset of the message the pipeline has just taken.
    fn store_taken(&mut self) {
        if let Some((topic, partition, offset)) = self.taken.take() {
            // This fails if the partition has moved to another member of the group, which
            // then reads the message again.
            let _ = self.consumer.store_offset(&topic, partition, offset);
        }
    }

    /// Commit what has been taken, then leave.
    async fn close(mut self) -> Option<Error> {
        self.store_taken();
        let consumer = self.consumer;
        let commit = self.commit == Commit::Taken;
        tokio::task::spawn_blocking(move || {
            let result = if commit {
                match consumer.commit_consumer_state(CommitMode::Sync) {
                    Ok(()) | Err(KafkaError::ConsumerCommit(RDKafkaErrorCode::NoOffset)) => None,
                    Err(e) => Some(Error::Commit(consumer.context().causes.describe(e))),
                }
            } else {
                None
            };
            drop(consumer);
            result
        })
        .await
        .unwrap_or_else(|e| Some(Error::Commit(e.to_string())))
    }

    /// Turn a message into pending items.
    fn accept(&mut self, received: Received, payload: Result<Vec<Result<V, String>>, usize>) {
        let store =
            (self.commit == Commit::Manual).then(|| Arc::clone(&self.consumer) as Arc<dyn Store>);
        match payload {
            Err(bytes) => self.pending.push_back(Err(Error::TooLarge {
                bytes,
                limit: self.max_bytes,
            })),
            Ok(values) => self.pending.extend(values.into_iter().map(|value| {
                let value = value.map_err(|message| Error::Decode {
                    topic: received.topic.clone(),
                    partition: received.partition,
                    offset: received.offset,
                    message,
                })?;
                Ok(Record {
                    value,
                    key: received.key.clone(),
                    headers: received.headers.clone(),
                    topic: received.topic.clone(),
                    partition: received.partition,
                    offset: received.offset,
                    timestamp: received.timestamp,
                    tombstone: received.tombstone,
                    store: store.clone(),
                })
            })),
        }
        if self.commit == Commit::Taken {
            self.taken = Some((received.topic, received.partition, received.offset));
        }
    }

    /// The next item, or `None` at the end of the stream. An `Err` with `true` ends it.
    async fn next<D: Decode<Item = V>>(
        &mut self,
        options: &ConsumerOptions,
        codec: &D,
    ) -> Option<(Result<Record<V>, Error>, bool)> {
        loop {
            if let Some(item) = self.pending.pop_front() {
                return Some((item, false));
            }
            self.store_taken();
            if options.max_messages.is_some_and(|max| self.messages >= max) || self.at_end() {
                return None;
            }
            let assigned = self.consumer.context().assigned.load(Ordering::SeqCst);
            if !assigned {
                self.idle_since = Instant::now();
                if self.started.elapsed() > options.timeout.unwrap_or(DEFAULT_TIMEOUT) {
                    let message = self
                        .consumer
                        .context()
                        .causes
                        .describe("timed out joining the group");
                    return Some((Err(Error::Connect(message)), true));
                }
            } else if options
                .idle_timeout
                .is_some_and(|idle| self.idle_since.elapsed() >= idle)
            {
                return None;
            }

            let (received, payload) = match tokio::time::timeout(TICK, self.consumer.recv()).await {
                Err(_) => continue,
                Ok(Err(KafkaError::PartitionEOF(_))) => continue,
                Ok(Err(error)) => {
                    let fatal = is_fatal(&error);
                    let error = Error::Consume(self.consumer.context().causes.describe(error));
                    return Some((Err(error), fatal));
                }
                Ok(Ok(message)) => {
                    let received = Received {
                        topic: message.topic().to_string(),
                        partition: message.partition(),
                        offset: message.offset(),
                        timestamp: message.timestamp().to_millis(),
                        key: message.key().map(<[u8]>::to_vec),
                        headers: message.headers().map_or_else(Vec::new, |headers| {
                            headers
                                .iter()
                                .map(|h| Header {
                                    key: h.key.to_string(),
                                    value: h.value.map(<[u8]>::to_vec),
                                })
                                .collect()
                        }),
                        tombstone: message.payload().is_none(),
                    };
                    let size = message.payload().map_or(0, <[u8]>::len);
                    let payload = if size > self.max_bytes {
                        Err(size)
                    } else {
                        Ok(message.payload().map(<[u8]>::to_vec))
                    };
                    (received, payload)
                }
            };
            self.idle_since = Instant::now();
            if let Some(ends) = &self.ends {
                let key = (received.topic.clone(), received.partition);
                if let Some(end) = ends.get(&key) {
                    if received.offset + 1 >= *end {
                        self.reached.insert(key);
                    }
                    if received.offset >= *end {
                        continue;
                    }
                }
            }
            self.messages += 1;
            let payload = match payload {
                Ok(payload) => Ok(codec.decode(payload).await),
                Err(size) => Err(size),
            };
            self.accept(received, payload);
        }
    }
}

/// The messages of the comma-separated `topics` as decoded items with their metadata.
pub fn consume_records<D: Decode>(
    brokers: impl Into<String>,
    topics: impl Into<String>,
    options: ConsumerOptions,
    codec: D,
) -> impl Stream<Item = Result<Record<D::Item>, Error>> + Send + Unpin + 'static {
    let brokers: String = brokers.into();
    let topics: Vec<String> = topics
        .into()
        .split(',')
        .map(|t| t.trim().to_string())
        .filter(|t| !t.is_empty())
        .collect();
    Box::pin(stream::unfold(
        (State::Start, brokers, topics, options, codec),
        |(mut state, brokers, topics, options, codec)| async move {
            loop {
                match state {
                    State::Done => return None,
                    State::Start => {
                        let opened = start(&brokers, &topics, &options).await;
                        match opened {
                            Ok(open) => state = State::Open(Box::new(open)),
                            Err(error) => {
                                let rest = (State::Done, brokers, topics, options, codec);
                                return Some((Err(error), rest));
                            }
                        }
                    }
                    State::Open(mut open) => {
                        let next = open.next(&options, &codec).await;
                        let (item, state) = match next {
                            Some((item, false)) => (item, State::Open(open)),
                            Some((item, true)) => (item, State::Done),
                            None => match open.close().await {
                                Some(error) => (Err(error), State::Done),
                                None => return None,
                            },
                        };
                        return Some((item, (state, brokers, topics, options, codec)));
                    }
                }
            }
        },
    ))
}

async fn start<V>(
    brokers: &str,
    topics: &[String],
    options: &ConsumerOptions,
) -> Result<Open<V>, Error> {
    need_runtime()?;
    if topics.is_empty() {
        return Err(Error::Config("no topics are given".to_string()));
    }
    let commit = effective_commit(options)?;
    let handle = tokio::runtime::Handle::current();
    let Opened {
        consumer,
        ends,
        reached,
    } = {
        let (brokers, topics, options) = (brokers.to_string(), topics.to_vec(), options.clone());
        tokio::task::spawn_blocking(move || open(&brokers, &topics, &options, &handle))
            .await
            .map_err(|e| Error::Consume(e.to_string()))??
    };
    Ok(Open {
        consumer: Arc::new(consumer),
        commit,
        max_bytes: options.max_bytes.unwrap_or(DEFAULT_MAX_BYTES),
        ends,
        reached,
        messages: 0,
        idle_since: Instant::now(),
        started: Instant::now(),
        pending: VecDeque::new(),
        taken: None,
    })
}

/// The messages of the comma-separated `topics` as decoded items.
pub fn consume<D: Decode>(
    brokers: impl Into<String>,
    topics: impl Into<String>,
    options: ConsumerOptions,
    codec: D,
) -> impl Stream<Item = Result<D::Item, Error>> + Send + Unpin + 'static {
    consume_records(brokers, topics, options, codec).map(|r| r.map(|record| record.value))
}
