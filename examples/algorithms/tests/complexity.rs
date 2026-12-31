use std::str::FromStr;

use marigold_grammar::complexity::{
    Cardinality, ComplexityClass, ExactComplexity, ProgramComplexity,
};
use marigold_grammar::sizes::InputSizes;

fn analyze_prefix(name: &str, through: Option<&str>) -> ProgramComplexity {
    let path = format!("{}/programs/{name}.marigold", env!("CARGO_MANIFEST_DIR"));
    let source =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("Failed to read {path}: {e}"));
    let (body, stream) = source
        .trim_end()
        .rsplit_once('\n')
        .expect("program has a final stream line");
    let end = match through {
        None => stream.find('.').expect("stream has a stage"),
        Some(stage) => {
            let start = stream
                .find(&format!(".{stage}("))
                .unwrap_or_else(|| panic!("no `{stage}` stage in {path}"));
            start + stream[start..].find(')').expect("stage closes") + 1
        }
    };
    marigold_grammar::marigold_analyze(&format!("{body}\n{}.return\n", &stream[..end]))
        .unwrap_or_else(|e| panic!("Failed to analyze prefix of {path}: {e}"))
}

fn analyze_example(name: &str) -> ProgramComplexity {
    let path = format!("{}/programs/{name}.marigold", env!("CARGO_MANIFEST_DIR"));
    let source =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("Failed to read {path}: {e}"));
    marigold_grammar::marigold_analyze(&source)
        .unwrap_or_else(|e| panic!("Failed to analyze {path}: {e}"))
}

fn analyze_with_named_input(name: &str) -> (ProgramComplexity, Vec<String>) {
    analyze_stages(name, InputSizes::new().bind(0, "n").unwrap())
}

fn analyze_stages(name: &str, sizes: InputSizes) -> (ProgramComplexity, Vec<String>) {
    let path = format!("{}/programs/{name}.marigold", env!("CARGO_MANIFEST_DIR"));
    let source =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("Failed to read {path}: {e}"));
    let analysis = marigold_grammar::marigold_analyze_with_sizes(&source, &sizes)
        .unwrap_or_else(|e| panic!("Failed to analyze {path}: {e}"));
    let stages = analysis.streams[0]
        .stages
        .iter()
        .map(|stage| {
            stage
                .resolution
                .hi()
                .map_or_else(|| "?".to_string(), ToString::to_string)
        })
        .collect();
    (analysis.program, stages)
}

include!(concat!(env!("OUT_DIR"), "/discovered/complexity.rs"));
