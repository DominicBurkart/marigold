//! `std.net.http.get` and `std.net.http.post` through the `m!` macro.

#![cfg(all(
    feature = "net-http",
    feature = "net-http-server",
    not(target_family = "wasm")
))]

use std::time::Duration;

use futures::StreamExt;
use marigold::m;

/// A client cannot tell when the server started by the same test is listening.
async fn listening(port: u16) {
    while tokio::net::TcpStream::connect(("127.0.0.1", port))
        .await
        .is_err()
    {
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_program_reads_what_another_publishes() {
    let publisher = async {
        let () = m! {
            range(0, 100).std.net.http.publish("127.0.0.1:38751", json)
        }
        .await;
    };
    let reader = async {
        listening(38751).await;
        m! {
            std.net.http.get("http://127.0.0.1:38751/", json<i32>, max=1kb, timeout=20s)
                .ok()
                .return
        }
        .await
        .collect::<Vec<_>>()
        .await
    };
    let ((), mut items) = tokio::join!(publisher, reader);
    items.sort_unstable();
    assert_eq!(items, (0..100).collect::<Vec<_>>());
}

#[tokio::test(flavor = "multi_thread")]
async fn a_program_posts_to_another() {
    let server = async {
        m! {
            fn double(x: i32) -> i32 { x * 2 }

            std.net.http.serve("127.0.0.1:38752", max_requests=1)
                .post("/numbers", json<i32>)
                .ack()
                .ok()
                .map(double)
                .return
        }
        .await
        .collect::<Vec<_>>()
        .await
    };
    let writer = async {
        listening(38752).await;
        let () = m! {
            range(0, 5).std.net.http.post("http://127.0.0.1:38752/numbers", json)
        }
        .await;
    };
    let (items, ()) = tokio::join!(server, writer);
    assert_eq!(items, vec![0, 2, 4, 6, 8]);
}
