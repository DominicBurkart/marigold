use marigold::m;
use marigold::marigold_impl::futures::StreamExt;

#[tokio::test]
async fn fn_comparing_strings_compiles_and_runs() {
    let kept = m!(
        fn label(i: i32) -> String {
            format!("n{i}")
        }

        fn is_n2(s: String) -> bool {
            s == "n2"
        }

        range(0, 5).map(label).filter(is_n2).return
    )
    .await
    .collect::<Vec<_>>()
    .await;
    assert_eq!(kept, vec!["n2".to_string()]);
}
