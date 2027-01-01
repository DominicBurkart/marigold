use marigold::m;
use marigold::marigold_impl::StreamExt;
use marigold_grammar::complexity::Cardinality;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;

const CONSTANT: &str = "range(0, 3).permutations_with_replacement(0).return";
const UNBOUND: &str = "struct D { x: i32 }\nread_file(\"d.csv\", csv, struct=D).ok_or_panic().permutations_with_replacement(0).return";

#[tokio::test]
async fn runtime_yields_one_empty_item_for_zero_length_replacement_permutations() {
    for n in [0usize, 1, 3] {
        let items = match n {
            0 => {
                m!(range(0, 0).permutations_with_replacement(0).return)
                    .await
                    .collect::<Vec<_>>()
                    .await
            }
            1 => {
                m!(range(0, 1).permutations_with_replacement(0).return)
                    .await
                    .collect::<Vec<_>>()
                    .await
            }
            _ => {
                m!(range(0, 3).permutations_with_replacement(0).return)
                    .await
                    .collect::<Vec<_>>()
                    .await
            }
        };
        assert_eq!(items, vec![[0; 0]], "runtime items for n={n}");
    }
}

#[tokio::test]
async fn chained_zero_length_replacement_permutations_yield_one_item() {
    let items = m!(
        range(0, 3)
            .permutations_with_replacement(0)
            .permutations_with_replacement(2)
            .return
    )
    .await
    .collect::<Vec<_>>()
    .await;
    assert_eq!(items.len(), 1);
}

#[test]
fn analyzer_reports_one_item_for_zero_length_replacement_permutations() {
    let program = marigold_analyze(CONSTANT).unwrap();
    assert_eq!(
        program.streams[0].cardinality,
        Cardinality::Exact(BigUint::from(1u32))
    );

    let analysis =
        marigold_analyze_with_sizes(UNBOUND, &InputSizes::new().bind(0, "n").unwrap()).unwrap();
    let last = analysis.streams[0].stages.last().unwrap();
    assert_eq!(last.resolution.kind(), ResolutionKind::Symbolic);
    assert_eq!(last.resolution.lo().to_string(), "$n^0");
    assert_eq!(last.resolution.hi().unwrap().to_string(), "$n^0");
}
