use super::*;
use crate::json;
use futures::StreamExt;
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
struct Article {
    id: u64,
    title: String,
    rating: Option<u8>,
}

fn article(id: u64, title: &str) -> Article {
    Article {
        id,
        title: title.into(),
        rating: None,
    }
}

async fn read<T: serde::de::DeserializeOwned>(input: &str) -> Vec<Result<T, ReadError>> {
    DocumentReader::new(input.as_bytes())
        .into_stream()
        .collect()
        .await
}

fn oks(items: Vec<Result<Article, ReadError>>) -> Vec<Article> {
    items.into_iter().map(Result::unwrap).collect()
}

async fn write<T: Serialize>(
    items: &[T],
    default_type: Option<&str>,
) -> Result<String, WriteError> {
    let mut writer = DocumentWriter::new(Vec::new(), default_type);
    for item in items {
        writer.write(item).await?;
    }
    Ok(String::from_utf8(writer.finish().await?).unwrap())
}

#[tokio::test]
async fn reads_array_single_null_and_meta_only_documents() {
    let one = r#"{"type":"articles","id":"1","attributes":{"title":"a"}}"#;
    let many = format!(r#"{{"data":[{one},{one}],"meta":{{}}}}"#);
    assert_eq!(oks(read(&many).await), vec![article(1, "a"); 2]);
    let single = format!("\u{feff} {{ \"data\" : {one} }} \n");
    assert_eq!(oks(read(&single).await), vec![article(1, "a")]);
    for empty in [r#"{"data":null}"#, r#"{"data":[]}"#, r#"{"meta":{"n":1}}"#] {
        assert!(read::<Article>(empty).await.is_empty(), "{empty}");
    }
}

#[tokio::test]
async fn ignores_relationships_links_included_and_unknown_members() {
    let doc = r#"{
        "jsonapi": {"version": "1.1"},
        "links": {"self": "/articles"},
        "@context": 1,
        "data": [{
            "type": "articles", "id": "1", "extra": true,
            "attributes": {"title": "br{ack]et \" \\ ,", "@note": 1},
            "relationships": {"author": {"data": {"type": "people", "id": "9"}}},
            "links": {"self": "/articles/1"}, "meta": {}
        }],
        "included": [{"type": "people", "id": "9"}]
    }"#;
    assert_eq!(oks(read(doc).await), vec![article(1, "br{ack]et \" \\ ,")]);
}

#[tokio::test]
async fn errors_document_is_one_err_item() {
    let doc = r#"{"errors":[{"status":"404","title":"Not Found"},{"code":"x"}]}"#;
    let items = read::<Article>(doc).await;
    assert_eq!(items.len(), 1);
    let Err(ReadError::Errors(errors)) = &items[0] else {
        panic!("{items:?}");
    };
    assert_eq!(errors.len(), 2);
    assert_eq!(errors[0].status.as_deref(), Some("404"));
    assert_eq!(errors[1].code.as_deref(), Some("x"));
}

#[tokio::test]
async fn invalid_documents_end_with_an_err() {
    for doc in [
        "",
        "[]",
        "{}",
        r#"{"links":{}}"#,
        r#"{"data":1}"#,
        r#"{"data":nul}"#,
        r#"{"data":[],"data":[]}"#,
        r#"{"data":[],"errors":[]}"#,
        r#"{"errors":[],"data":[]}"#,
        r#"{"errors":[{}]}"#,
        r#"{"errors":{}}"#,
        r#"{"meta":{},"included":[]}"#,
        r#"{"data":[],"included":{}}"#,
        r#"{"data":[],"meta":1}"#,
        r#"{"data":[],}"#,
        r#"{"data":[,]}"#,
        r#"{"data":[]} x"#,
        r#"{"data":[]"#,
        r#"{data:[]}"#,
    ] {
        let items = read::<Article>(doc).await;
        assert!(matches!(items.as_slice(), [Err(_)]), "{doc}: {items:?}");
    }
}

#[tokio::test]
async fn truncated_data_yields_the_complete_resources_then_an_err() {
    let doc = r#"{"data":[{"type":"a","id":"1","attributes":{"title":"t"}},{"type":"a""#;
    let items = read::<Article>(doc).await;
    assert!(matches!(
        items.as_slice(),
        [Ok(_), Err(ReadError::Json(json::Error::Document { .. }))]
    ));
}

#[tokio::test]
async fn an_invalid_resource_does_not_end_the_stream() {
    for bad in [
        "1",
        "null",
        r#"{"id":"1","attributes":{"title":"t"}}"#,
        r#"{"type":"a","id":1,"attributes":{"title":"t"}}"#,
        r#"{"type":"a/b","id":"1","attributes":{"title":"t"}}"#,
        r#"{"type":"a","id":"x","attributes":{"title":"t"}}"#,
        r#"{"type":"a","id":"1","attributes":[]}"#,
        r#"{"type":"a","id":"1","attributes":{"title":"t","id":2}}"#,
        r#"{"type":"a","id":"1","attributes":{"title":"t","a.b":2}}"#,
        r#"{"type":"a","id":"1","attributes":{"title":"t","title":"u"}}"#,
        r#"{"type":"a","id":"1","attributes":{"title":"t"},"relationships":{"title":{}}}"#,
        r#"{"type":"a","id":"1","attributes":{"title":5}}"#,
    ] {
        let good = r#"{"type":"a","id":"2","attributes":{"title":"ok"}}"#;
        let items = read::<Article>(&format!(r#"{{"data":[{bad},{good}]}}"#)).await;
        assert!(
            matches!(
                items.as_slice(),
                [Err(ReadError::Resource { index: 0, .. }), Ok(_)]
            ),
            "{bad}: {items:?}"
        );
    }
}

#[tokio::test]
async fn type_field_strictness_and_big_integers() {
    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Strict {
        big: u128,
    }
    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct Typed {
        id: String,
        r#type: String,
    }
    let big = u128::MAX;
    let doc = format!(r#"{{"data":{{"type":"s","id":"1","attributes":{{"big":{big}}}}}}}"#);
    let items = read::<Strict>(&doc).await;
    assert_eq!(items[0].as_ref().unwrap(), &Strict { big });
    let items = read::<Typed>(&doc).await;
    assert_eq!(items[0].as_ref().unwrap().r#type, "s");
}

#[tokio::test]
async fn writes_a_conforming_document_that_reads_back() {
    let items = [article(1, "a\"b"), article(2, "c")];
    let text = write(&items, Some("articles")).await.unwrap();
    let json: serde_json::Value = serde_json::from_str(&text).unwrap();
    assert_eq!(
        json,
        serde_json::json!({
            "jsonapi": {"version": "1.1"},
            "data": [
                {"type": "articles", "id": "1", "attributes": {"title": "a\"b", "rating": null}},
                {"type": "articles", "id": "2", "attributes": {"title": "c", "rating": null}},
            ],
        })
    );
    assert_eq!(oks(read(&text).await), items);
}

#[tokio::test]
async fn writes_an_empty_array_for_no_items() {
    let text = write::<Article>(&[], None).await.unwrap();
    let json: serde_json::Value = serde_json::from_str(&text).unwrap();
    assert_eq!(json["data"], serde_json::json!([]));
}

#[tokio::test]
async fn the_type_comes_from_the_field_then_the_default_then_the_struct_name() {
    #[derive(Serialize)]
    struct Person {
        id: u8,
        r#type: Option<&'static str>,
    }
    let people = |r#type| [Person { id: 1, r#type }];
    let type_of = |text: String| {
        let json: serde_json::Value = serde_json::from_str(&text).unwrap();
        json["data"][0]["type"].as_str().unwrap().to_string()
    };
    let text = write(&people(Some("field")), Some("default")).await;
    assert_eq!(type_of(text.unwrap()), "field");
    let text = write(&people(None), Some("default")).await;
    assert_eq!(type_of(text.unwrap()), "default");
    let text = write(&people(None), None).await;
    assert_eq!(type_of(text.unwrap()), "Person");
}

#[tokio::test]
async fn rejects_items_that_cannot_be_resources() {
    #[derive(Serialize)]
    struct NoId {
        a: u8,
    }
    #[derive(Serialize)]
    struct FloatId {
        id: f64,
    }
    #[derive(Serialize)]
    struct BadName {
        id: u8,
        _a: u8,
    }
    assert!(write(&[NoId { a: 1 }], None).await.is_err());
    assert!(write(&[FloatId { id: 1.5 }], None).await.is_err());
    assert!(write(&[BadName { id: 1, _a: 1 }], None).await.is_err());
    assert!(write(&[1], None).await.is_err());
    assert!(write(&[article(1, "a")], Some("a/b")).await.is_err());
}

#[tokio::test]
async fn a_resource_over_the_size_bound_does_not_end_the_stream() {
    let big = "x".repeat(100);
    let doc = format!(
        r#"{{"data":[{{"type":"a","id":"1","attributes":{{"title":"{big}"}}}},{{"type":"a","id":"2","attributes":{{"title":"ok"}}}}]}}"#
    );
    let items: Vec<Result<Article, _>> = DocumentReader::new(doc.as_bytes())
        .max_element_bytes(80)
        .into_stream()
        .collect()
        .await;
    assert!(matches!(items.as_slice(), [Err(ReadError::Json(_)), Ok(_)]));
}

#[tokio::test]
async fn files_round_trip_plain_and_gzip() {
    let dir = crate::test_scratch_dir().join(format!("marigold_jsonapi_{}", std::process::id()));
    for (name, gzip) in [("nested/a.json", false), ("nested/a.json.gz", true)] {
        let path: &'static str = Box::leak(dir.join(name).display().to_string().into_boxed_str());
        let items = vec![article(1, "a"), article(2, "b")];
        let written = write_file(futures::stream::iter(items.clone()), path, gzip, None)
            .collect::<Vec<_>>()
            .await;
        assert!(written.is_empty());
        let bytes = std::fs::read(path).unwrap();
        assert_eq!(bytes.starts_with(&[0x1f, 0x8b]), gzip);
        let read_back = read_file::<Article>(path, gzip).await.collect().await;
        assert_eq!(oks(read_back), items);
    }
    let _ = std::fs::remove_dir_all(dir);
}
