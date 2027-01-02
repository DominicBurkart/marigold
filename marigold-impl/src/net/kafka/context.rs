//! What librdkafka tells a client outside the results of its calls.

use std::collections::HashMap;
use std::sync::atomic::AtomicBool;
use std::sync::{Arc, Mutex};

use rdkafka::client::ClientContext;
use rdkafka::error::KafkaError;
use rdkafka::Statistics;

/// What librdkafka last reported, which says why a request failed.
#[derive(Default, Clone)]
pub(super) struct Causes(Arc<Mutex<Option<String>>>);

impl Causes {
    pub(super) fn note(&self, cause: String) {
        if let Ok(mut last) = self.0.lock() {
            *last = Some(cause);
        }
    }

    /// An error with what is known about its cause.
    pub(super) fn describe(&self, error: impl std::fmt::Display) -> String {
        match self.0.lock().ok().and_then(|e| e.clone()) {
            Some(cause) => format!("{error} ({cause})"),
            None => error.to_string(),
        }
    }
}

#[derive(Default)]
pub(super) struct Context {
    pub(super) causes: Causes,
    /// The offsets at which the end of a partition has been reported.
    pub(super) eof: Mutex<HashMap<(String, i32), i64>>,
    /// Whether a consumer has been given partitions.
    pub(super) assigned: AtomicBool,
}

impl ClientContext for Context {
    fn error(&self, error: KafkaError, reason: &str) {
        self.causes.note(format!("{error}: {reason}"));
    }

    fn stats(&self, statistics: Statistics) {
        if let Ok(mut eof) = self.eof.lock() {
            for (topic, data) in &statistics.topics {
                for (partition, data) in &data.partitions {
                    if data.eof_offset >= 0 {
                        eof.insert((topic.clone(), *partition), data.eof_offset);
                    }
                }
            }
        }
    }
}
