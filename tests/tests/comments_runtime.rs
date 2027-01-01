use marigold::m;
use marigold::marigold_impl::StreamExt;

#[tokio::test]
async fn comments_outside_fn_bodies_run() {
    let out: Vec<i32> = m!(
        // leading
        /// doc comment
        struct Row {
            /// doc on a field
            a: i32,
        }
        // between
        fn double(x: i32) -> i32 { x * 2 } // trailing
        range(0, 3) // stage
            // own line
            .map(double)
            .return // last
    )
    .await
    .collect()
    .await;
    assert_eq!(out, vec![0, 2, 4]);
}
