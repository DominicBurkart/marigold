//! Apache Kafka sources and sinks, `std.net.kafka`.
//!
//! The client is [librdkafka](https://github.com/confluentinc/librdkafka) through the
//! `rdkafka` crate, which is built from source. How payload bytes become items is decided
//! by a codec ([`Decode`] and [`Encode`]), which knows nothing about Kafka; [`Bytes`]
//! leaves them as they are, and [`Json`], [`Jsonl`], [`Csv`], [`JsonApi`] and, with their
//! features, `Protobuf`, `Parquet` and `Vortex` read and write structs.
//!
//! Everything here needs a Tokio runtime, and nothing panics when the network fails:
//! failures are [`Error`] values.
//!
//! # TLS and SASL
//!
//! librdkafka does its own TLS with the system's OpenSSL, so, unlike the other protocols of
//! `std.net`, Kafka connections do not use [`crate::net::tls`]'s rustls provider. PEM files
//! are loaded and checked by that module, so that the same files work and the same mistakes
//! are reported. Brokers' certificates and host names are always verified. A certificate
//! given with [`Security::ca_certificate`] replaces the system's roots.
//!
//! SASL supports `PLAIN`, `SCRAM-SHA-256` and `SCRAM-SHA-512`. Without TLS, `PLAIN` sends
//! the password in clear text.

use std::fmt;
use std::path::PathBuf;
use std::time::Duration;

mod codec;
mod consumer;
mod context;
mod producer;
mod record;

#[cfg(feature = "parquet")]
pub use codec::Parquet;
#[cfg(feature = "protobuf")]
pub use codec::Protobuf;
#[cfg(feature = "vortex")]
pub use codec::Vortex;
pub use codec::{Bytes, Csv, Decode, Encode, Json, JsonApi, Jsonl};
pub use consumer::{consume, consume_records, Commit, ConsumerOptions, Start};
pub use producer::{produce, sink, Compression, ProduceReport, ProducerOptions};
pub use record::{Header, IntoOutgoing, Outgoing, Record};

/// The largest payload, in bytes, unless another limit is configured: 1 MiB.
pub const DEFAULT_MAX_BYTES: usize = 1024 * 1024;
/// How long connecting, metadata requests and deliveries may take by default.
pub const DEFAULT_TIMEOUT: Duration = Duration::from_secs(30);

/// Why a Kafka source or sink failed.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum Error {
    /// The options cannot be used together, or a value is not allowed.
    Config(String),
    /// A certificate or key could not be loaded.
    Tls(crate::net::tls::TlsError),
    /// The brokers could not be reached, or refused the client.
    Connect(String),
    /// Reading from the brokers failed.
    Consume(String),
    /// A message's payload was not what the codec expects.
    Decode {
        /// The topic of the message.
        topic: String,
        /// The partition of the message.
        partition: i32,
        /// The offset of the message.
        offset: i64,
        /// What the codec said.
        message: String,
    },
    /// A message was larger than the limit.
    TooLarge {
        /// The size of the payload.
        bytes: usize,
        /// The configured limit.
        limit: usize,
    },
    /// An item could not be turned into a payload.
    Encode(String),
    /// A message was not delivered.
    Delivery(String),
    /// Offsets could not be committed.
    Commit(String),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Config(m) => write!(f, "invalid Kafka configuration: {m}"),
            Error::Tls(e) => write!(f, "TLS error: {e}"),
            Error::Connect(m) => write!(f, "could not connect to Kafka: {m}"),
            Error::Consume(m) => write!(f, "could not read from Kafka: {m}"),
            Error::Decode {
                topic,
                partition,
                offset,
                message,
            } => write!(
                f,
                "could not decode the message at {topic}[{partition}] offset {offset}: {message}"
            ),
            Error::TooLarge { bytes, limit } => {
                write!(f, "a message of {bytes} bytes is over the limit of {limit}")
            }
            Error::Encode(m) => write!(f, "could not encode an item: {m}"),
            Error::Delivery(m) => write!(f, "a message was not delivered: {m}"),
            Error::Commit(m) => write!(f, "could not commit offsets: {m}"),
        }
    }
}

impl std::error::Error for Error {}

/// A SASL mechanism.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mechanism {
    /// `PLAIN`: the password itself is sent.
    Plain,
    /// `SCRAM-SHA-256`.
    ScramSha256,
    /// `SCRAM-SHA-512`.
    ScramSha512,
}

impl Mechanism {
    fn name(self) -> &'static str {
        match self {
            Mechanism::Plain => "PLAIN",
            Mechanism::ScramSha256 => "SCRAM-SHA-256",
            Mechanism::ScramSha512 => "SCRAM-SHA-512",
        }
    }
}

#[derive(Clone)]
enum Password {
    Value(String),
    Variable(String),
}

#[derive(Clone)]
struct Sasl {
    mechanism: Mechanism,
    username: String,
    password: Password,
}

/// How to connect to the brokers. The default is a plain connection without credentials.
#[derive(Clone, Default)]
pub struct Security {
    tls: bool,
    ca: Option<PathBuf>,
    client: Option<(PathBuf, PathBuf)>,
    sasl: Option<Sasl>,
}

impl fmt::Debug for Security {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Security")
            .field("tls", &self.tls)
            .field("ca", &self.ca)
            .field("client", &self.client)
            .field("sasl", &self.sasl.as_ref().map(|s| (s.mechanism, "..")))
            .finish()
    }
}

impl Security {
    /// Use TLS, trusting the system's certificates.
    pub fn tls(mut self) -> Self {
        self.tls = true;
        self
    }

    /// Use TLS, trusting the certificates in this PEM file.
    pub fn ca_certificate(mut self, path: impl Into<PathBuf>) -> Self {
        self.tls = true;
        self.ca = Some(path.into());
        self
    }

    /// Use TLS and present the certificate chain and key in these PEM files.
    pub fn client_certificate(
        mut self,
        certificate: impl Into<PathBuf>,
        key: impl Into<PathBuf>,
    ) -> Self {
        self.tls = true;
        self.client = Some((certificate.into(), key.into()));
        self
    }

    /// Authenticate with SASL.
    pub fn sasl(
        mut self,
        mechanism: Mechanism,
        username: impl Into<String>,
        password: impl Into<String>,
    ) -> Self {
        self.sasl = Some(Sasl {
            mechanism,
            username: username.into(),
            password: Password::Value(password.into()),
        });
        self
    }

    /// Authenticate with SASL, reading the password from an environment variable when the
    /// source or sink starts.
    pub fn sasl_password_env(
        mut self,
        mechanism: Mechanism,
        username: impl Into<String>,
        variable: impl Into<String>,
    ) -> Self {
        self.sasl = Some(Sasl {
            mechanism,
            username: username.into(),
            password: Password::Variable(variable.into()),
        });
        self
    }
}

/// The client configuration shared by consumers and producers.
fn client_config(brokers: &str, security: &Security) -> Result<rdkafka::ClientConfig, Error> {
    if brokers.trim().is_empty() {
        return Err(Error::Config("no brokers are given".to_string()));
    }
    let mut config = rdkafka::ClientConfig::new();
    config.set("bootstrap.servers", brokers);
    config.set("client.id", "marigold");
    let protocol = match (security.tls, &security.sasl) {
        (false, None) => "plaintext",
        (true, None) => "ssl",
        (false, Some(_)) => "sasl_plaintext",
        (true, Some(_)) => "sasl_ssl",
    };
    config.set("security.protocol", protocol);
    let path = |p: &std::path::Path| {
        p.to_str()
            .map(str::to_string)
            .ok_or_else(|| Error::Config(format!("{} is not a UTF-8 path", p.display())))
    };
    if security.tls {
        config.set("enable.ssl.certificate.verification", "true");
        config.set("ssl.endpoint.identification.algorithm", "https");
    }
    if let Some(ca) = &security.ca {
        crate::net::tls::certificates(ca).map_err(Error::Tls)?;
        config.set("ssl.ca.location", path(ca)?);
    }
    if let Some((certificate, key)) = &security.client {
        // Loads the pair, so that a bad file is reported by name.
        crate::net::tls::server_config(certificate, key, &[]).map_err(Error::Tls)?;
        config.set("ssl.certificate.location", path(certificate)?);
        config.set("ssl.key.location", path(key)?);
    }
    if let Some(sasl) = &security.sasl {
        let password = match &sasl.password {
            Password::Value(password) => password.clone(),
            Password::Variable(variable) => std::env::var(variable).map_err(|_| {
                Error::Config(format!("the environment variable {variable} is not set"))
            })?,
        };
        config.set("sasl.mechanism", sasl.mechanism.name());
        config.set("sasl.username", &sasl.username);
        config.set("sasl.password", password);
    }
    Ok(config)
}

/// Tokio's runtime, without which rdkafka would panic.
fn need_runtime() -> Result<(), Error> {
    tokio::runtime::Handle::try_current()
        .map(|_| ())
        .map_err(|_| Error::Config("std.net.kafka needs a Tokio runtime".to_string()))
}
