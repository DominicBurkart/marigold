//! `std.net.http.serve` and `std.net.http.publish` through the `m!` macro.

#![cfg(all(feature = "net-http-server", not(target_family = "wasm")))]

use std::io::{Read, Write};
use std::net::TcpStream;
use std::time::{Duration, Instant};

use futures::StreamExt;
use marigold::m;

/// Send one request, retrying until the server listens, and return the whole response.
fn exchange(port: u16, request: String) -> String {
    let deadline = Instant::now() + Duration::from_secs(20);
    let mut socket = loop {
        match TcpStream::connect(("127.0.0.1", port)) {
            Ok(socket) => break socket,
            Err(error) => assert!(Instant::now() < deadline, "no server: {error}"),
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    socket
        .set_read_timeout(Some(Duration::from_secs(20)))
        .unwrap();
    socket.write_all(request.as_bytes()).unwrap();
    let mut response = String::new();
    socket.read_to_string(&mut response).unwrap();
    response
}

fn post(port: u16, path: &str, body: &str) -> String {
    exchange(
        port,
        format!(
            "POST {path} HTTP/1.1\r\nhost: x\r\nconnection: close\r\ncontent-length: {}\r\n\r\n{body}",
            body.len()
        ),
    )
}

fn get(port: u16, path: &str) -> String {
    exchange(
        port,
        format!("GET {path} HTTP/1.1\r\nhost: x\r\nconnection: close\r\n\r\n"),
    )
}

#[tokio::test(flavor = "multi_thread")]
async fn each_caller_gets_its_own_reply() {
    let callers: Vec<_> = (1..=3)
        .map(|n| {
            std::thread::spawn(move || {
                let response = post(38741, "/double", &format!(r#"{{"value":{n}}}"#));
                assert!(response.starts_with("HTTP/1.1 201"), "{response}");
                assert!(
                    response.ends_with(&format!(r#"{{"doubled":{}}}"#, n * 2)),
                    "{response}"
                );
            })
        })
        .collect();
    let () = m! {
        struct Value {
            value: u32,
        }

        struct Doubled {
            doubled: u32,
        }

        fn double(v: Value) -> Doubled {
            Doubled { doubled: v.value * 2 }
        }

        std.net.http.serve("127.0.0.1:38741", max_requests=3)
            .post("/double", json<Value>, max=1kb)
            .map(double)
            .respond(json, status=201)
    }
    .await;
    for caller in callers {
        caller.join().unwrap();
    }
}

#[tokio::test]
async fn acknowledged_records_feed_a_pipeline() {
    let items = m! {
        struct Row {
            value: u32,
        }

        fn double(row: Row) -> u32 {
            row.value * 2
        }

        std.net.http.serve("127.0.0.1:38742", max_requests=2, timeout=20s)
            .post("/", json<Row>)
            .ack()
            .ok_or_panic()
            .map(double)
            .return
    }
    .await;
    let callers = std::thread::spawn(|| {
        for body in [r#"[{"value":1},{"value":2}]"#, r#"{"value":3}"#] {
            assert!(post(38742, "/", body).starts_with("HTTP/1.1 200"));
        }
    });
    let mut items = items.collect::<Vec<_>>().await;
    items.sort_unstable();
    assert_eq!(items, vec![2, 4, 6]);
    callers.join().unwrap();
}

#[tokio::test(flavor = "multi_thread")]
async fn a_stream_is_published_as_csv() {
    let caller = std::thread::spawn(|| get(38743, "/rows"));
    let () = m! {
        struct Row {
            a: u32,
        }

        fn row(a: i32) -> Row {
            Row { a: a as u32 }
        }

        range(0, 3)
            .map(row)
            .std.net.http.publish("127.0.0.1:38743", csv, path="/rows")
    }
    .await;
    let response = caller.join().unwrap();
    assert!(response.starts_with("HTTP/1.1 200"), "{response}");
    assert!(response.contains("content-type: text/csv"), "{response}");
    // The body is chunked, and which items share a chunk depends on timing.
    let body: String = response
        .split_once("\r\n\r\n")
        .unwrap()
        .1
        .split("\r\n")
        .skip(1)
        .step_by(2)
        .collect();
    assert_eq!(body, "a\n0\n1\n2\n");
}

/// Raw bodies are relayed from one server to the other as they arrive.
#[tokio::test(flavor = "multi_thread")]
async fn a_relay() {
    let subscriber = std::thread::spawn(|| get(38745, "/"));
    let publisher = std::thread::spawn(|| {
        for body in ["one,", "two"] {
            assert!(post(38744, "/", body).starts_with("HTTP/1.1 200"));
        }
    });
    let () = m! {
        std.net.http.serve("127.0.0.1:38744", max_requests=2)
            .post("/", bytes)
            .ack()
            .ok_or_panic()
            .std.net.http.publish("127.0.0.1:38745", bytes)
    }
    .await;
    publisher.join().unwrap();
    let response = subscriber.join().unwrap();
    assert!(response.contains("one,"), "{response}");
    assert!(response.contains("two"), "{response}");
}
