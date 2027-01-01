#![cfg(all(feature = "otel", not(target_family = "wasm")))]

use marigold::m;
use marigold::marigold_impl::StreamExt;
use marigold_grammar::instrument::CodegenOptions;
use marigold_grammar::node_join::{NodeJoin, Precision};
use marigold_grammar::source_map::SegmentKind;
use marigold_grammar::{marigold_generate_instrumented, marigold_node_ids};
use opentelemetry_sdk::trace::{InMemorySpanExporter, SdkTracerProvider};

fn double(v: i32) -> i32 {
    v * 2
}

fn is_even(v: i32) -> bool {
    v % 2 == 0
}

const PROGRAM: &str = "otel_source_join";

fn attribute(span: &opentelemetry_sdk::trace::SpanData, key: &str) -> String {
    span.attributes
        .iter()
        .find(|kv| kv.key.as_str() == key)
        .unwrap_or_else(|| panic!("span carries {key}"))
        .value
        .to_string()
}

#[tokio::test]
async fn span_node_ids_resolve_to_marigold_source_and_generated_code() {
    let exporter = InMemorySpanExporter::default();
    let provider = SdkTracerProvider::builder()
        .with_batch_exporter(exporter.clone())
        .build();
    marigold::telemetry::opentelemetry::global::set_tracer_provider(provider.clone());

    let chain_src = "range(0, 10).map(double).filter(is_even).return";
    let chain = m!(range(0, 10).map(double).filter(is_even).return)
        .await
        .collect::<Vec<_>>()
        .await;
    assert_eq!(chain.len(), 10);

    let named_src = "d = range(0, 5)\nd.permutations(2).return";
    let named = m!(
        d = range(0, 5)
        d.permutations(2).return
    )
    .await
    .collect::<Vec<_>>()
    .await;
    assert_eq!(named.len(), 20);

    provider.force_flush().unwrap();
    let spans = exporter.get_finished_spans().unwrap();

    for src in [chain_src, named_src] {
        let options = CodegenOptions::new(PROGRAM);
        let program = marigold_generate_instrumented(src, &options).unwrap();
        let nodes = marigold_node_ids(src, &options.id_namespace());
        let join = NodeJoin::new(&program.map, &nodes);

        let mut resolved: Vec<(SegmentKind, Precision, String)> = Vec::new();
        for node in nodes
            .iter()
            .filter(|n| n.kind != marigold_grammar::node_ids::NodeKind::VariableDeclaration)
        {
            let span = spans
                .iter()
                .find(|s| attribute(s, "marigold.node_id") == node.id.as_str())
                .unwrap_or_else(|| panic!("no span for node {:?} of {src:?}", node));
            assert_eq!(attribute(span, "marigold.program"), PROGRAM);
            let attribute_text = attribute(span, "marigold.node_id");
            assert_eq!(join.node_by_str(&attribute_text), Some(node));
            let entry = join
                .segments_by_str(&attribute_text)
                .expect("every node a span names is in the join");
            assert_eq!(Some(entry), join.segments(&node.id));
            let segment = &program.map.segments()[entry.segments[0]];
            if entry.precision == Precision::Exact {
                let after = &program.rust[segment.generated.end..];
                let named = format!(
                    "::marigold::marigold_impl::telemetry::NodeMeta::new(\"{}\"",
                    node.id
                );
                let first = after
                    .find("::marigold::marigold_impl::telemetry::NodeMeta::new(\"")
                    .unwrap();
                assert!(
                    after[first..].starts_with(&named),
                    "the first adapter after the part of {node:?} is the one the span came from"
                );
            }
            resolved.push((
                segment.kind,
                entry.precision,
                src[segment.source.start..segment.source.end].to_string(),
            ));
        }
        if src == chain_src {
            assert_eq!(
                resolved,
                vec![
                    (
                        SegmentKind::InputRange,
                        Precision::Exact,
                        "range(0, 10)".to_string()
                    ),
                    (
                        SegmentKind::StreamMap,
                        Precision::Exact,
                        "map(double)".to_string()
                    ),
                    (
                        SegmentKind::StreamFilter,
                        Precision::Exact,
                        "filter(is_even)".to_string()
                    ),
                    (
                        SegmentKind::ReturningStream,
                        Precision::Statement,
                        chain_src.to_string()
                    ),
                ]
            );
        } else {
            assert_eq!(
                resolved,
                vec![
                    (
                        SegmentKind::InputRange,
                        Precision::Exact,
                        "range(0, 5)".to_string()
                    ),
                    (
                        SegmentKind::InputVariable,
                        Precision::Exact,
                        "d".to_string()
                    ),
                    (
                        SegmentKind::StreamPermutations,
                        Precision::Exact,
                        "permutations(2)".to_string()
                    ),
                    (
                        SegmentKind::ReturningStream,
                        Precision::Statement,
                        "d.permutations(2).return".to_string()
                    ),
                ]
            );
        }
    }
}
