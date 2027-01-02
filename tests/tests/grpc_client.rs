//! The gRPC client against a tonic server generated from `proto/interop.proto`.
#![cfg(feature = "net-grpc")]

use std::net::SocketAddr;
use std::pin::Pin;
use std::sync::Arc;
use std::time::Duration;

use futures::{Stream, StreamExt};
use marigold::m;
use marigold::marigold_impl::net::grpc::client::{call, send, sink, ClientOptions};
use marigold::marigold_impl::net::grpc::{Code, Error};
use tokio::sync::mpsc;
use tonic::transport::server::TcpIncoming;
use tonic::transport::{Identity, Server, ServerTlsConfig};
use tonic::{Request, Response, Status, Streaming};

mod pb {
    tonic::include_proto!("interop");
}

use marigold::marigold_impl::protobuf::{Field, Message};
use pb::collector_server::{Collector, CollectorServer};

#[derive(serde::Serialize, serde::Deserialize, Debug, PartialEq)]
struct Reading {
    sensor: u32,
    value: i64,
    label: String,
}

#[derive(serde::Serialize)]
struct Empty {}

impl Message for Reading {
    const FIELDS: &'static [Field] = &[Field::new(1), Field::new(2), Field::new(3)];
}

impl Message for Empty {
    const FIELDS: &'static [Field] = &[];
}

fn reading(sensor: u32) -> Reading {
    Reading {
        sensor,
        value: -1,
        label: "north".into(),
    }
}

fn message(sensor: u32) -> pb::Reading {
    pb::Reading {
        sensor,
        value: -1,
        label: "north".into(),
        ..Default::default()
    }
}

/// What the server saw: each message, and how each request stream ended.
#[derive(Debug, PartialEq)]
enum Seen {
    Message(u32),
    Finished,
    Broken,
}

struct Peer(mpsc::UnboundedSender<Seen>);

#[tonic::async_trait]
impl Collector for Peer {
    type WatchStream = Pin<Box<dyn Stream<Item = Result<pb::Reading, Status>> + Send>>;

    async fn push(&self, request: Request<pb::Reading>) -> Result<Response<pb::Empty>, Status> {
        let sensor = request.into_inner().sensor;
        let _ = self.0.send(Seen::Message(sensor));
        match sensor {
            0 => Err(Status::failed_precondition("no sensor 0")),
            _ => Ok(Response::new(pb::Empty {})),
        }
    }

    async fn push_all(
        &self,
        request: Request<Streaming<pb::Reading>>,
    ) -> Result<Response<pb::Empty>, Status> {
        let mut messages = request.into_inner();
        loop {
            let seen = match messages.message().await {
                Ok(Some(reading)) => Seen::Message(reading.sensor),
                Ok(None) => Seen::Finished,
                Err(_) => Seen::Broken,
            };
            let over = !matches!(seen, Seen::Message(_));
            // A message from sensor 99 is answered at once.
            let early = seen == Seen::Message(99);
            let _ = self.0.send(seen);
            if over || early {
                return Ok(Response::new(pb::Empty {}));
            }
        }
    }

    async fn push_garbage(&self, _: Request<pb::Garbage>) -> Result<Response<pb::Empty>, Status> {
        Err(Status::unimplemented("unused"))
    }

    async fn watch(&self, _: Request<pb::Empty>) -> Result<Response<Self::WatchStream>, Status> {
        let replies = futures::stream::iter([Ok(message(1)), Ok(message(2))])
            .chain(futures::stream::pending().take(0));
        Ok(Response::new(Box::pin(replies)))
    }
}

async fn serve(tls: Option<ServerTlsConfig>) -> (SocketAddr, mpsc::UnboundedReceiver<Seen>) {
    let (seen, received) = mpsc::unbounded_channel();
    let incoming = TcpIncoming::bind("127.0.0.1:0".parse().unwrap()).unwrap();
    let address = incoming.local_addr().unwrap();
    let mut server = Server::builder();
    if let Some(tls) = tls {
        server = server.tls_config(tls).unwrap();
    }
    let router = server.add_service(CollectorServer::new(Peer(seen)));
    tokio::spawn(router.serve_with_incoming(incoming));
    (address, received)
}

fn target(address: SocketAddr, method: &str) -> &'static str {
    Box::leak(format!("http://{address}/interop.Collector/{method}").into_boxed_str())
}

async fn replies<R>(
    target: &'static str,
    request: R,
    options: ClientOptions,
) -> Vec<Result<Reading, Error>>
where
    R: Message + serde::Serialize + Send + 'static,
{
    call::<Reading, R>(target, request, options).collect().await
}

fn code(result: &Result<Reading, Error>) -> Code {
    match result {
        Err(Error::Status { code, .. }) => *code,
        other => panic!("expected a status, got {other:?}"),
    }
}

#[tokio::test]
async fn a_server_stream_becomes_items() {
    let (address, _seen) = serve(None).await;
    let items = replies(target(address, "Watch"), Empty {}, ClientOptions::default()).await;
    assert_eq!(items, [Ok(reading(1)), Ok(reading(2))]);
}

#[tokio::test]
async fn a_unary_call_sends_its_request_and_reports_the_status() {
    let (address, mut seen) = serve(None).await;
    let push = target(address, "Push");
    // The reply is an empty message, which decodes as a reading of default values.
    let items = replies(push, reading(5), ClientOptions::default()).await;
    assert_eq!(items.len(), 1);
    assert_eq!(items[0].as_ref().unwrap().sensor, 0);
    assert_eq!(seen.recv().await, Some(Seen::Message(5)));

    let items = replies(push, reading(0), ClientOptions::default()).await;
    assert_eq!(items.len(), 1);
    assert_eq!(code(&items[0]), Code::FailedPrecondition);
}

#[tokio::test]
async fn a_sink_streams_every_item_and_then_finishes() {
    let (address, mut seen) = serve(None).await;
    let items = futures::stream::iter((1..=200).filter(|i| *i != 99).map(reading));
    let options = ClientOptions::default().buffer(2);
    send(target(address, "PushAll"), options, items)
        .await
        .unwrap();
    for sensor in (1..=200).filter(|i| *i != 99) {
        assert_eq!(seen.recv().await, Some(Seen::Message(sensor)));
    }
    assert_eq!(seen.recv().await, Some(Seen::Finished));
}

#[tokio::test]
async fn a_sink_that_gives_up_does_not_look_finished() {
    let (address, mut seen) = serve(None).await;
    let (items, queue) = mpsc::unbounded_channel();
    let queue = futures::stream::unfold(queue, |mut queue| async move {
        queue.recv().await.map(|item| (item, queue))
    });
    let watch = target(address, "PushAll");
    let options = ClientOptions::default().max_message_bytes(64);
    let running = tokio::spawn(send(watch, options, queue));

    items.send(reading(1)).unwrap();
    assert_eq!(seen.recv().await, Some(Seen::Message(1)));
    items
        .send(Reading {
            label: "x".repeat(100),
            ..reading(2)
        })
        .unwrap();
    let result = running.await.unwrap();
    assert!(matches!(result, Err(Error::Encode(_))), "{result:?}");
    assert_eq!(seen.recv().await, Some(Seen::Broken));
}

#[tokio::test]
async fn an_early_answer_is_an_error() {
    let (address, _seen) = serve(None).await;
    let items = futures::stream::iter([reading(99)]).chain(futures::stream::pending());
    let result = send(target(address, "PushAll"), ClientOptions::default(), items).await;
    assert_eq!(result, Err(Error::Incomplete));
}

#[tokio::test]
async fn deadlines_bad_targets_and_dead_servers_are_errors() {
    let (address, _seen) = serve(None).await;
    let options = ClientOptions::default().deadline(Duration::from_millis(100));
    let never = futures::stream::pending::<Reading>();
    let result = send(target(address, "PushAll"), options, never).await;
    assert!(
        matches!(
            result,
            Err(Error::Status {
                code: Code::DeadlineExceeded,
                ..
            })
        ),
        "{result:?}"
    );

    let items = replies("nonsense", Empty {}, ClientOptions::default()).await;
    assert!(matches!(items[..], [Err(Error::Address(_))]), "{items:?}");

    let closed = std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap();
    let items = replies(target(closed, "Watch"), Empty {}, ClientOptions::default()).await;
    assert!(matches!(items[..], [Err(Error::Connect(_))]), "{items:?}");

    let yielded: Vec<()> = sink::<_, ()>(
        futures::stream::iter([reading(1)]),
        target(closed, "PushAll"),
        ClientOptions::default(),
    )
    .collect()
    .await;
    assert!(yielded.is_empty());
}

#[tokio::test]
async fn tls_verifies_the_server() {
    let generated = rcgen::generate_simple_self_signed(vec!["localhost".to_string()]).unwrap();
    let identity = Identity::from_pem(generated.cert.pem(), generated.signing_key.serialize_pem());
    let (address, _seen) = serve(Some(ServerTlsConfig::new().identity(identity))).await;
    let watch: &'static str = Box::leak(
        format!(
            "https://localhost:{}/interop.Collector/Watch",
            address.port()
        )
        .into_boxed_str(),
    );
    let directory =
        std::env::temp_dir().join(format!("marigold-grpc-client-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let certificate = Arc::new(directory.join("cert.pem"));
    std::fs::write(certificate.as_ref(), generated.cert.pem()).unwrap();

    let trusting = ClientOptions::default().ca_certificate(certificate.as_ref());
    assert_eq!(
        replies(watch, Empty {}, trusting).await,
        [Ok(reading(1)), Ok(reading(2))]
    );
    let items = replies(watch, Empty {}, ClientOptions::default()).await;
    assert!(matches!(items[..], [Err(Error::Connect(_))]), "{items:?}");
    std::fs::remove_dir_all(directory).unwrap();
}

#[tokio::test]
async fn a_marigold_program_calls_and_sends() {
    let (seen_by, mut seen) = mpsc::unbounded_channel();
    let incoming = TcpIncoming::bind("127.0.0.1:27171".parse().unwrap()).unwrap();
    let router = Server::builder().add_service(CollectorServer::new(Peer(seen_by)));
    tokio::spawn(router.serve_with_incoming(incoming));

    let sensors = m! {
        struct Reading {
            sensor: u32 = 1,
            value: i64 = 2,
            label: string_16 = 3
        }

        fn sensor_of(r: Reading) -> u32 {
            r.sensor
        }

        fn five() -> Reading {
            Reading {
                sensor: 5,
                value: 0,
                label: Default::default(),
            }
        }

        std.net.grpc.call("http://127.0.0.1:27171/interop.Collector/Watch", struct=Reading)
            .ok_or_panic()
            .std.net.grpc.send("http://127.0.0.1:27171/interop.Collector/PushAll", timeout_ms=5000)

        std.net.grpc.call(
            "http://127.0.0.1:27171/interop.Collector/Push",
            struct=Reading,
            request=five
        )
        .ok_or_panic()
        .map(sensor_of)
        .return
    }
    .await
    .collect::<Vec<u32>>()
    .await;

    assert_eq!(sensors, [0]);
    let mut all = Vec::new();
    for _ in 0..4 {
        all.push(within(seen.recv()).await.unwrap());
    }
    all.retain(|s| *s != Seen::Message(5));
    assert_eq!(all, [Seen::Message(1), Seen::Message(2), Seen::Finished]);
}

async fn within<T>(future: impl std::future::Future<Output = T>) -> T {
    tokio::time::timeout(Duration::from_secs(10), future)
        .await
        .expect("timed out")
}
