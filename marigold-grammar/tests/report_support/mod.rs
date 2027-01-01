#![allow(dead_code)]

use marigold_grammar::diagnostics::ByteRange;
use marigold_grammar::remap::{MappedDiagnostic, Remapper};
use marigold_grammar::rustc_json::{parse_messages, RustcDiagnostic};
use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind, SourceMap};
use serde_json::Value;
use std::path::{Path, PathBuf};

pub fn tests_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests")
}

pub fn kind_of(s: &str) -> SegmentKind {
    match s {
        "struct" => SegmentKind::Struct,
        "enum" => SegmentKind::Enum,
        "function" => SegmentKind::Function,
        "stream_variable" => SegmentKind::StreamVariable,
        "stream_variable_runner" => SegmentKind::StreamVariableRunner,
        "returning_stream" => SegmentKind::ReturningStream,
        "non_returning_stream" => SegmentKind::NonReturningStream,
        "input_range" => SegmentKind::InputRange,
        "input_read_file" => SegmentKind::InputReadFile,
        "input_select_all" => SegmentKind::InputSelectAll,
        "input_variable" => SegmentKind::InputVariable,
        "select_all_branch" => SegmentKind::SelectAllBranch,
        "stream_map" => SegmentKind::StreamMap,
        "stream_filter" => SegmentKind::StreamFilter,
        "stream_filter_map" => SegmentKind::StreamFilterMap,
        "stream_permutations" => SegmentKind::StreamPermutations,
        "stream_permutations_with_replacement" => SegmentKind::StreamPermutationsWithReplacement,
        "stream_combinations" => SegmentKind::StreamCombinations,
        "stream_keep_first_n" => SegmentKind::StreamKeepFirstN,
        "stream_fold" => SegmentKind::StreamFold,
        "stream_ok" => SegmentKind::StreamOk,
        "stream_ok_or_panic" => SegmentKind::StreamOkOrPanic,
        "output_write_file" => SegmentKind::OutputWriteFile,
        "function_signature" => SegmentKind::FunctionSignature,
        "function_body" => SegmentKind::FunctionBody,
        "struct_field" => SegmentKind::StructField,
        "enum_variant" => SegmentKind::EnumVariant,
        other => panic!("unknown segment kind {other}"),
    }
}

pub struct Fx {
    pub name: String,
    pub src: String,
    pub program: GeneratedProgram,
    pub generated_file: String,
    pub prefix: String,
    pub diags: Vec<RustcDiagnostic>,
}

pub fn read(dir: &str, name: &str, file: &str) -> String {
    std::fs::read_to_string(
        tests_root()
            .join("fixtures")
            .join(dir)
            .join(name)
            .join(file),
    )
    .unwrap_or_else(|e| panic!("{dir}/{name}/{file}: {e}"))
}

pub fn load(dir: &str, name: &str) -> Fx {
    let layout: Value = serde_json::from_str(&read(dir, name, "layout.json")).unwrap();
    let map: Value = serde_json::from_str(&read(dir, name, "map.json")).unwrap();
    let range = |v: &Value| ByteRange {
        start: v["start"].as_u64().unwrap() as usize,
        end: v["end"].as_u64().unwrap() as usize,
    };
    let segments = map["segments"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| {
            Segment::new(
                range(&s["generated"]),
                range(&s["source"]),
                kind_of(s["kind"].as_str().unwrap()),
                s["expr_index"].as_u64().unwrap() as usize,
                s["name"].as_str().map(str::to_string),
            )
        })
        .collect();
    let parsed = parse_messages(&read(dir, name, "bare.jsonl"));
    assert!(parsed.errors.is_empty(), "{name}: {:?}", parsed.errors);
    Fx {
        name: name.to_string(),
        src: read(dir, name, "program.marigold"),
        program: GeneratedProgram::new(
            read(dir, name, "generated.rs.txt"),
            SourceMap::new(segments),
        ),
        generated_file: layout["generated_file"].as_str().unwrap().to_string(),
        prefix: layout["prefix"].as_str().unwrap().to_string(),
        diags: parsed.messages.into_iter().map(|m| m.diagnostic).collect(),
    }
}

pub fn remap_all(fx: &Fx) -> Vec<MappedDiagnostic> {
    let is_generated = |f: &str| f == fx.generated_file;
    let remapper = Remapper::new(&fx.program, &fx.src, &is_generated).with_prefix(&fx.prefix);
    fx.diags.iter().map(|d| remapper.remap(d)).collect()
}

pub fn width_of(c: char) -> usize {
    const TABLE: &[(u32, u32, usize)] = &[
        (0x0300, 0x036F, 0),
        (0x0483, 0x0489, 0),
        (0x0591, 0x05BD, 0),
        (0x05BF, 0x05BF, 0),
        (0x05C1, 0x05C2, 0),
        (0x05C4, 0x05C5, 0),
        (0x05C7, 0x05C7, 0),
        (0x0610, 0x061A, 0),
        (0x064B, 0x065F, 0),
        (0x0670, 0x0670, 0),
        (0x06D6, 0x06DC, 0),
        (0x06DF, 0x06E4, 0),
        (0x06E7, 0x06E8, 0),
        (0x06EA, 0x06ED, 0),
        (0x0711, 0x0711, 0),
        (0x0730, 0x074A, 0),
        (0x07A6, 0x07B0, 0),
        (0x07EB, 0x07F3, 0),
        (0x07FD, 0x07FD, 0),
        (0x0816, 0x0819, 0),
        (0x081B, 0x0823, 0),
        (0x0825, 0x0827, 0),
        (0x0829, 0x082D, 0),
        (0x0859, 0x085B, 0),
        (0x0898, 0x089F, 0),
        (0x08CA, 0x08E1, 0),
        (0x08E3, 0x0902, 0),
        (0x093A, 0x093A, 0),
        (0x093C, 0x093C, 0),
        (0x0941, 0x0948, 0),
        (0x094D, 0x094D, 0),
        (0x0951, 0x0957, 0),
        (0x0962, 0x0963, 0),
        (0x0981, 0x0981, 0),
        (0x09BC, 0x09BC, 0),
        (0x09C1, 0x09C4, 0),
        (0x09CD, 0x09CD, 0),
        (0x09E2, 0x09E3, 0),
        (0x09FE, 0x09FE, 0),
        (0x0A01, 0x0A02, 0),
        (0x0A3C, 0x0A3C, 0),
        (0x0A41, 0x0A42, 0),
        (0x0A47, 0x0A48, 0),
        (0x0A4B, 0x0A4D, 0),
        (0x0A51, 0x0A51, 0),
        (0x0A70, 0x0A71, 0),
        (0x0A75, 0x0A75, 0),
        (0x0A81, 0x0A82, 0),
        (0x0ABC, 0x0ABC, 0),
        (0x0AC1, 0x0AC5, 0),
        (0x0AC7, 0x0AC8, 0),
        (0x0ACD, 0x0ACD, 0),
        (0x0AE2, 0x0AE3, 0),
        (0x0AFA, 0x0AFF, 0),
        (0x0B01, 0x0B01, 0),
        (0x0B3C, 0x0B3C, 0),
        (0x0B3F, 0x0B3F, 0),
        (0x0B41, 0x0B44, 0),
        (0x0B4D, 0x0B4D, 0),
        (0x0B55, 0x0B56, 0),
        (0x0B62, 0x0B63, 0),
        (0x0B82, 0x0B82, 0),
        (0x0BC0, 0x0BC0, 0),
        (0x0BCD, 0x0BCD, 0),
        (0x0C00, 0x0C00, 0),
        (0x0C04, 0x0C04, 0),
        (0x0C3C, 0x0C3C, 0),
        (0x0C3E, 0x0C40, 0),
        (0x0C46, 0x0C48, 0),
        (0x0C4A, 0x0C4D, 0),
        (0x0C55, 0x0C56, 0),
        (0x0C62, 0x0C63, 0),
        (0x0C81, 0x0C81, 0),
        (0x0CBC, 0x0CBC, 0),
        (0x0CBF, 0x0CBF, 0),
        (0x0CC6, 0x0CC6, 0),
        (0x0CCC, 0x0CCD, 0),
        (0x0CE2, 0x0CE3, 0),
        (0x0D00, 0x0D01, 0),
        (0x0D3B, 0x0D3C, 0),
        (0x0D41, 0x0D44, 0),
        (0x0D4D, 0x0D4D, 0),
        (0x0D62, 0x0D63, 0),
        (0x0D81, 0x0D81, 0),
        (0x0DCA, 0x0DCA, 0),
        (0x0DD2, 0x0DD4, 0),
        (0x0DD6, 0x0DD6, 0),
        (0x0E31, 0x0E31, 0),
        (0x0E34, 0x0E3A, 0),
        (0x0E47, 0x0E4E, 0),
        (0x0EB1, 0x0EB1, 0),
        (0x0EB4, 0x0EBC, 0),
        (0x0EC8, 0x0ECE, 0),
        (0x0F18, 0x0F19, 0),
        (0x0F35, 0x0F35, 0),
        (0x0F37, 0x0F37, 0),
        (0x0F39, 0x0F39, 0),
        (0x0F71, 0x0F7E, 0),
        (0x0F80, 0x0F84, 0),
        (0x0F86, 0x0F87, 0),
        (0x0F8D, 0x0F97, 0),
        (0x0F99, 0x0FBC, 0),
        (0x0FC6, 0x0FC6, 0),
        (0x102D, 0x1030, 0),
        (0x1032, 0x1037, 0),
        (0x1039, 0x103A, 0),
        (0x103D, 0x103E, 0),
        (0x1058, 0x1059, 0),
        (0x105E, 0x1060, 0),
        (0x1071, 0x1074, 0),
        (0x1082, 0x1082, 0),
        (0x1085, 0x1086, 0),
        (0x108D, 0x108D, 0),
        (0x109D, 0x109D, 0),
        (0x135D, 0x135F, 0),
        (0x1712, 0x1714, 0),
        (0x1732, 0x1733, 0),
        (0x1752, 0x1753, 0),
        (0x1772, 0x1773, 0),
        (0x17B4, 0x17B5, 0),
        (0x17B7, 0x17BD, 0),
        (0x17C6, 0x17C6, 0),
        (0x17C9, 0x17D3, 0),
        (0x17DD, 0x17DD, 0),
        (0x180B, 0x180D, 0),
        (0x180F, 0x180F, 0),
        (0x1885, 0x1886, 0),
        (0x18A9, 0x18A9, 0),
        (0x1920, 0x1922, 0),
        (0x1927, 0x1928, 0),
        (0x1932, 0x1932, 0),
        (0x1939, 0x193B, 0),
        (0x1A17, 0x1A18, 0),
        (0x1A1B, 0x1A1B, 0),
        (0x1A56, 0x1A56, 0),
        (0x1A58, 0x1A5E, 0),
        (0x1A60, 0x1A60, 0),
        (0x1A62, 0x1A62, 0),
        (0x1A65, 0x1A6C, 0),
        (0x1A73, 0x1A7C, 0),
        (0x1A7F, 0x1A7F, 0),
        (0x1AB0, 0x1ACE, 0),
        (0x1B00, 0x1B03, 0),
        (0x1B34, 0x1B34, 0),
        (0x1B36, 0x1B3A, 0),
        (0x1B3C, 0x1B3C, 0),
        (0x1B42, 0x1B42, 0),
        (0x1B6B, 0x1B73, 0),
        (0x1B80, 0x1B81, 0),
        (0x1BA2, 0x1BA5, 0),
        (0x1BA8, 0x1BA9, 0),
        (0x1BAB, 0x1BAD, 0),
        (0x1BE6, 0x1BE6, 0),
        (0x1BE8, 0x1BE9, 0),
        (0x1BED, 0x1BED, 0),
        (0x1BEF, 0x1BF1, 0),
        (0x1C2C, 0x1C33, 0),
        (0x1C36, 0x1C37, 0),
        (0x1CD0, 0x1CD2, 0),
        (0x1CD4, 0x1CE0, 0),
        (0x1CE2, 0x1CE8, 0),
        (0x1CED, 0x1CED, 0),
        (0x1CF4, 0x1CF4, 0),
        (0x1CF8, 0x1CF9, 0),
        (0x1DC0, 0x1DFF, 0),
        (0x20D0, 0x20F0, 0),
        (0x2CEF, 0x2CF1, 0),
        (0x2D7F, 0x2D7F, 0),
        (0x2DE0, 0x2DFF, 0),
        (0x302A, 0x302D, 0),
        (0x3099, 0x309A, 0),
        (0xA66F, 0xA672, 0),
        (0xA674, 0xA67D, 0),
        (0xA69E, 0xA69F, 0),
        (0xA6F0, 0xA6F1, 0),
        (0xA802, 0xA802, 0),
        (0xA806, 0xA806, 0),
        (0xA80B, 0xA80B, 0),
        (0xA825, 0xA826, 0),
        (0xA82C, 0xA82C, 0),
        (0xA8C4, 0xA8C5, 0),
        (0xA8E0, 0xA8F1, 0),
        (0xA8FF, 0xA8FF, 0),
        (0xA926, 0xA92D, 0),
        (0xA947, 0xA951, 0),
        (0xA980, 0xA982, 0),
        (0xA9B3, 0xA9B3, 0),
        (0xA9B6, 0xA9B9, 0),
        (0xA9BC, 0xA9BD, 0),
        (0xA9E5, 0xA9E5, 0),
        (0xAA29, 0xAA2E, 0),
        (0xAA31, 0xAA32, 0),
        (0xAA35, 0xAA36, 0),
        (0xAA43, 0xAA43, 0),
        (0xAA4C, 0xAA4C, 0),
        (0xAA7C, 0xAA7C, 0),
        (0xAAB0, 0xAAB0, 0),
        (0xAAB2, 0xAAB4, 0),
        (0xAAB7, 0xAAB8, 0),
        (0xAABE, 0xAABF, 0),
        (0xAAC1, 0xAAC1, 0),
        (0xAAEC, 0xAAED, 0),
        (0xAAF6, 0xAAF6, 0),
        (0xABE5, 0xABE5, 0),
        (0xABE8, 0xABE8, 0),
        (0xABED, 0xABED, 0),
        (0xFB1E, 0xFB1E, 0),
        (0xFE00, 0xFE0F, 0),
        (0xFE20, 0xFE2F, 0),
        (0x101FD, 0x101FD, 0),
        (0x102E0, 0x102E0, 0),
        (0x10376, 0x1037A, 0),
        (0x10A01, 0x10A03, 0),
        (0x10A05, 0x10A06, 0),
        (0x10A0C, 0x10A0F, 0),
        (0x10A38, 0x10A3A, 0),
        (0x10A3F, 0x10A3F, 0),
        (0x10AE5, 0x10AE6, 0),
        (0x10D24, 0x10D27, 0),
        (0x10EAB, 0x10EAC, 0),
        (0x10EFD, 0x10EFF, 0),
        (0x10F46, 0x10F50, 0),
        (0x10F82, 0x10F85, 0),
        (0x11001, 0x11001, 0),
        (0x11038, 0x11046, 0),
        (0x11070, 0x11070, 0),
        (0x11073, 0x11074, 0),
        (0x1107F, 0x11081, 0),
        (0x110B3, 0x110B6, 0),
        (0x110B9, 0x110BA, 0),
        (0x110C2, 0x110C2, 0),
        (0x11100, 0x11102, 0),
        (0x11127, 0x1112B, 0),
        (0x1112D, 0x11134, 0),
        (0x11173, 0x11173, 0),
        (0x11180, 0x11181, 0),
        (0x111B6, 0x111BE, 0),
        (0x111C9, 0x111CC, 0),
        (0x111CF, 0x111CF, 0),
        (0x1122F, 0x11231, 0),
        (0x11234, 0x11234, 0),
        (0x11236, 0x11237, 0),
        (0x1123E, 0x1123E, 0),
        (0x11241, 0x11241, 0),
        (0x112DF, 0x112DF, 0),
        (0x112E3, 0x112EA, 0),
        (0x11300, 0x11301, 0),
        (0x1133B, 0x1133C, 0),
        (0x11340, 0x11340, 0),
        (0x11366, 0x1136C, 0),
        (0x11370, 0x11374, 0),
        (0x11438, 0x1143F, 0),
        (0x11442, 0x11444, 0),
        (0x11446, 0x11446, 0),
        (0x1145E, 0x1145E, 0),
        (0x114B3, 0x114B8, 0),
        (0x114BA, 0x114BA, 0),
        (0x114BF, 0x114C0, 0),
        (0x114C2, 0x114C3, 0),
        (0x115B2, 0x115B5, 0),
        (0x115BC, 0x115BD, 0),
        (0x115BF, 0x115C0, 0),
        (0x115DC, 0x115DD, 0),
        (0x11633, 0x1163A, 0),
        (0x1163D, 0x1163D, 0),
        (0x1163F, 0x11640, 0),
        (0x116AB, 0x116AB, 0),
        (0x116AD, 0x116AD, 0),
        (0x116B0, 0x116B5, 0),
        (0x116B7, 0x116B7, 0),
        (0x1171D, 0x1171F, 0),
        (0x11722, 0x11725, 0),
        (0x11727, 0x1172B, 0),
        (0x1182F, 0x11837, 0),
        (0x11839, 0x1183A, 0),
        (0x1193B, 0x1193C, 0),
        (0x1193E, 0x1193E, 0),
        (0x11943, 0x11943, 0),
        (0x119D4, 0x119D7, 0),
        (0x119DA, 0x119DB, 0),
        (0x119E0, 0x119E0, 0),
        (0x11A01, 0x11A0A, 0),
        (0x11A33, 0x11A38, 0),
        (0x11A3B, 0x11A3E, 0),
        (0x11A47, 0x11A47, 0),
        (0x11A51, 0x11A56, 0),
        (0x11A59, 0x11A5B, 0),
        (0x11A8A, 0x11A96, 0),
        (0x11A98, 0x11A99, 0),
        (0x11C30, 0x11C36, 0),
        (0x11C38, 0x11C3D, 0),
        (0x11C3F, 0x11C3F, 0),
        (0x11C92, 0x11CA7, 0),
        (0x11CAA, 0x11CB0, 0),
        (0x11CB2, 0x11CB3, 0),
        (0x11CB5, 0x11CB6, 0),
        (0x11D31, 0x11D36, 0),
        (0x11D3A, 0x11D3A, 0),
        (0x11D3C, 0x11D3D, 0),
        (0x11D3F, 0x11D45, 0),
        (0x11D47, 0x11D47, 0),
        (0x11D90, 0x11D91, 0),
        (0x11D95, 0x11D95, 0),
        (0x11D97, 0x11D97, 0),
        (0x11EF3, 0x11EF4, 0),
        (0x11F00, 0x11F01, 0),
        (0x11F36, 0x11F3A, 0),
        (0x11F40, 0x11F40, 0),
        (0x11F42, 0x11F42, 0),
        (0x13440, 0x13440, 0),
        (0x13447, 0x13455, 0),
        (0x16AF0, 0x16AF4, 0),
        (0x16B30, 0x16B36, 0),
        (0x16F4F, 0x16F4F, 0),
        (0x16F8F, 0x16F92, 0),
        (0x16FE4, 0x16FE4, 0),
        (0x1BC9D, 0x1BC9E, 0),
        (0x1CF00, 0x1CF2D, 0),
        (0x1CF30, 0x1CF46, 0),
        (0x1D167, 0x1D169, 0),
        (0x1D17B, 0x1D182, 0),
        (0x1D185, 0x1D18B, 0),
        (0x1D1AA, 0x1D1AD, 0),
        (0x1D242, 0x1D244, 0),
        (0x1DA00, 0x1DA36, 0),
        (0x1DA3B, 0x1DA6C, 0),
        (0x1DA75, 0x1DA75, 0),
        (0x1DA84, 0x1DA84, 0),
        (0x1DA9B, 0x1DA9F, 0),
        (0x1DAA1, 0x1DAAF, 0),
        (0x1E000, 0x1E006, 0),
        (0x1E008, 0x1E018, 0),
        (0x1E01B, 0x1E021, 0),
        (0x1E023, 0x1E024, 0),
        (0x1E026, 0x1E02A, 0),
        (0x1E08F, 0x1E08F, 0),
        (0x1E130, 0x1E136, 0),
        (0x1E2AE, 0x1E2AE, 0),
        (0x1E2EC, 0x1E2EF, 0),
        (0x1E4EC, 0x1E4EF, 0),
        (0x1E8D0, 0x1E8D6, 0),
        (0x1E944, 0x1E94A, 0),
        (0xE0100, 0xE01EF, 0),
        (0x200C, 0x200D, 0),
        (0x1100, 0x115F, 2),
        (0x2E80, 0x303E, 2),
        (0x3041, 0x33FF, 2),
        (0x3400, 0x4DBF, 2),
        (0x4E00, 0x9FFF, 2),
        (0xA000, 0xA4CF, 2),
        (0xAC00, 0xD7A3, 2),
        (0xF900, 0xFAFF, 2),
        (0xFE30, 0xFE6F, 2),
        (0xFF00, 0xFF60, 2),
        (0xFFE0, 0xFFE6, 2),
        (0x1F300, 0x1F64F, 2),
        (0x1F900, 0x1F9FF, 2),
        (0x20000, 0x3FFFD, 2),
        (0x231A, 0x231B, 2),
        (0x2329, 0x232A, 2),
        (0x23E9, 0x23EC, 2),
        (0x23F0, 0x23F0, 2),
        (0x23F3, 0x23F3, 2),
        (0x25FD, 0x25FE, 2),
        (0x2614, 0x2615, 2),
        (0x2648, 0x2653, 2),
        (0x267F, 0x267F, 2),
        (0x2693, 0x2693, 2),
        (0x26A1, 0x26A1, 2),
        (0x26AA, 0x26AB, 2),
        (0x26BD, 0x26BE, 2),
        (0x26C4, 0x26C5, 2),
        (0x26CE, 0x26CE, 2),
        (0x26D4, 0x26D4, 2),
        (0x26EA, 0x26EA, 2),
        (0x26F2, 0x26F3, 2),
        (0x26F5, 0x26F5, 2),
        (0x26FA, 0x26FA, 2),
        (0x26FD, 0x26FD, 2),
        (0x2705, 0x2705, 2),
        (0x270A, 0x270B, 2),
        (0x2728, 0x2728, 2),
        (0x274C, 0x274C, 2),
        (0x274E, 0x274E, 2),
        (0x2753, 0x2755, 2),
        (0x2757, 0x2757, 2),
        (0x2795, 0x2797, 2),
        (0x27B0, 0x27B0, 2),
        (0x27BF, 0x27BF, 2),
        (0x2B1B, 0x2B1C, 2),
        (0x2B50, 0x2B50, 2),
        (0x2B55, 0x2B55, 2),
        (0xA960, 0xA97C, 2),
        (0xFE10, 0xFE19, 2),
        (0x16FE0, 0x16FE4, 2),
        (0x16FF0, 0x16FF1, 2),
        (0x17000, 0x187F7, 2),
        (0x18800, 0x18CD5, 2),
        (0x18D00, 0x18D08, 2),
        (0x1AFF0, 0x1AFFE, 2),
        (0x1B000, 0x1B2FB, 2),
        (0x1F004, 0x1F004, 2),
        (0x1F0CF, 0x1F0CF, 2),
        (0x1F18E, 0x1F18E, 2),
        (0x1F191, 0x1F19A, 2),
        (0x1F200, 0x1F202, 2),
        (0x1F210, 0x1F23B, 2),
        (0x1F240, 0x1F248, 2),
        (0x1F250, 0x1F251, 2),
        (0x1F260, 0x1F265, 2),
        (0x1F680, 0x1F6C5, 2),
        (0x1F6CC, 0x1F6CC, 2),
        (0x1F6D0, 0x1F6D2, 2),
        (0x1F6D5, 0x1F6D7, 2),
        (0x1F6DC, 0x1F6DF, 2),
        (0x1F6EB, 0x1F6EC, 2),
        (0x1F6F4, 0x1F6FC, 2),
        (0x1F7E0, 0x1F7EB, 2),
        (0x1F7F0, 0x1F7F0, 2),
        (0x1FA70, 0x1FA7C, 2),
        (0x1FA80, 0x1FA88, 2),
        (0x1FA90, 0x1FABD, 2),
        (0x1FABF, 0x1FAC5, 2),
        (0x1FACE, 0x1FADB, 2),
        (0x1FAE0, 0x1FAE8, 2),
        (0x1FAF0, 0x1FAF8, 2),
    ];
    let cp = c as u32;
    TABLE
        .iter()
        .find(|(lo, hi, _)| *lo <= cp && cp <= *hi)
        .map_or(1, |t| t.2)
}

pub fn cols(s: &str) -> usize {
    s.chars().map(width_of).sum()
}

pub fn hostile(c: char) -> bool {
    let cp = c as u32;
    cp < 0x20 && c != '\n'
        || cp == 0x7f
        || (0x80..=0x9f).contains(&cp)
        || matches!(
            cp,
            0xad | 0x600..=0x605 | 0x61c | 0x6dd | 0x70f | 0x890..=0x891 | 0x8e2 | 0x180e
                | 0x200b | 0x200e | 0x200f | 0x2028..=0x202e | 0x2060..=0x206f | 0xe000..=0xf8ff
                | 0xfeff | 0xfff9..=0xfffb | 0x110bd | 0x110cd | 0x13430..=0x1343f
                | 0x1bca0..=0x1bca3 | 0x1d173..=0x1d17a | 0xe0001 | 0xe0020..=0xe007f
                | 0xf0000..=0xffffd | 0x100000..=0x10fffd
        )
}

pub fn strip_ansi(s: &str) -> String {
    let mut out = String::new();
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '\x1b' && chars.peek() == Some(&'[') {
            chars.next();
            for d in chars.by_ref() {
                if d == 'm' {
                    break;
                }
            }
        } else {
            out.push(c);
        }
    }
    out
}

pub fn expected_display(line: &str) -> String {
    let mut out = String::new();
    for c in line.trim_end_matches('\r').chars() {
        if c == '\t' {
            out.push_str("    ");
        } else if hostile(c) {
            out.push_str(&format!("\\u{{{:x}}}", c as u32));
        } else {
            out.push(c);
        }
    }
    out
}

pub fn src_lines(src: &str) -> Vec<&str> {
    src.split('\n').collect()
}

pub fn slice_cols(text: &str, from: usize, to: usize) -> String {
    let mut out = String::new();
    let mut at = 0;
    let mut base_kept = from == 0;
    for c in text.chars() {
        let w = width_of(c);
        let keep = if w == 0 {
            base_kept && at <= to
        } else {
            let k = at >= from && at + w <= to;
            base_kept = k;
            k
        };
        if keep {
            out.push(c);
        }
        at += w;
    }
    out
}

fn is_sgr_ok(code: &str) -> bool {
    matches!(code, "0" | "1;31" | "1;33" | "1;34" | "1;36" | "1;32" | "2")
}

pub fn check_ansi(out: &str) -> Result<(), String> {
    let mut chars = out.char_indices().peekable();
    let mut open = false;
    while let Some((i, c)) = chars.next() {
        if c == '\n' {
            if open {
                return Err(format!("unclosed colour at byte {i}"));
            }
        } else if c == '\x1b' {
            if chars.peek().map(|p| p.1) != Some('[') {
                return Err(format!("bare ESC at {i}"));
            }
            chars.next();
            let mut code = String::new();
            loop {
                match chars.next() {
                    Some((_, 'm')) => break,
                    Some((_, d)) => code.push(d),
                    None => return Err("unterminated SGR".into()),
                }
            }
            if !is_sgr_ok(&code) {
                return Err(format!("SGR {code:?} not in the allowed set"));
            }
            if code == "0" {
                if !open {
                    return Err(format!("reset without open at {i}"));
                }
                open = false;
            } else {
                if open {
                    return Err(format!("nested SGR at {i}"));
                }
                open = true;
            }
        }
    }
    if open {
        return Err("colour left open at end".into());
    }
    Ok(())
}

pub struct Expect<'a> {
    pub src: &'a str,
    pub name: &'a str,
    pub width: usize,
    pub color: bool,
    pub command: &'a str,
}

pub fn basic(out: &str, e: &Expect<'_>) -> Result<String, String> {
    let plain = if e.color {
        check_ansi(out)?;
        strip_ansi(out)
    } else {
        if out.contains('\x1b') {
            return Err("ESC in colourless output".into());
        }
        out.to_string()
    };
    if !plain.is_empty() && !plain.ends_with('\n') {
        return Err("output does not end with a newline".into());
    }
    if plain.contains('\r') {
        return Err("carriage return in output".into());
    }
    if let Some(c) = plain.chars().find(|&c| hostile(c)) {
        return Err(format!("hostile character U+{:04X} in output", c as u32));
    }
    let mut in_raw = false;
    for line in plain.lines() {
        let t = line.trim_start();
        if t.starts_with("= rustc said") {
            in_raw = true;
        } else if t.starts_with("= ") {
            in_raw = false;
        }
        let exempt = t.starts_with("= more: ")
            || t.starts_with("more: ")
            || (t.starts_with("... and ")
                && (t.contains(" diagnostics: ") || t.contains(" diagnostic: ")))
            || (in_raw && t.starts_with("| "));
        if !exempt && cols(line) > e.width {
            return Err(format!(
                "line of {} columns exceeds {}: {line:?}",
                cols(line),
                e.width
            ));
        }
    }
    Ok(plain)
}

pub fn cited(line: &str, name: &str) -> Option<(usize, usize)> {
    let at = line.find("--> ")? + 4;
    let after = &line[at..];
    let colon = after.find(':')?;
    let printed = &after[..colon];
    let same = printed == name
        || printed
            .strip_prefix("...")
            .is_some_and(|tail| name.ends_with(tail));
    if !same {
        return None;
    }
    let rest = after[colon..].strip_prefix(':')?;
    let l: String = rest.chars().take_while(|c| c.is_ascii_digit()).collect();
    let rest = rest[l.len()..].strip_prefix(':')?;
    let c: String = rest.chars().take_while(|c| c.is_ascii_digit()).collect();
    Some((l.parse().ok()?, c.parse().ok()?))
}

fn mark_runs(row: &str, expected: usize) -> Vec<(char, usize, usize)> {
    let body = match row.trim_start().strip_prefix("| ") {
        Some(b) => b,
        None => return Vec::new(),
    };
    let mut runs = Vec::new();
    let mut at = 0;
    let mut it = body.chars().peekable();
    while runs.len() < expected {
        match it.peek().copied() {
            Some(' ') => {
                it.next();
                at += 1;
            }
            Some(c) if matches!(c, '^' | '~' | '-') => {
                let from = at;
                while it.peek() == Some(&c) {
                    it.next();
                    at += 1;
                }
                runs.push((c, from, at));
            }
            _ => break,
        }
    }
    runs
}

pub fn display_width_of(line: &str) -> usize {
    expected_display_prefix(line, usize::MAX)
}

pub fn display_col(line: &str, char_col: usize) -> usize {
    expected_display_prefix(line, char_col - 1)
}

fn expected_display_prefix(line: &str, nchars: usize) -> usize {
    line.trim_end_matches('\r')
        .chars()
        .take(nchars)
        .map(|c| {
            if c == '\t' {
                4
            } else if hostile(c) {
                format!("\\u{{{:x}}}", c as u32).len()
            } else {
                width_of(c)
            }
        })
        .sum()
}

pub fn expected_cover(line: &str, start_col: usize, end_col: Option<usize>) -> String {
    let chars: Vec<char> = line.trim_end_matches('\r').chars().collect();
    let from = start_col - 1;
    let to = end_col.map_or(chars.len(), |e| e - 1).min(chars.len());
    let part: String = chars[from.min(chars.len())..to.max(from.min(chars.len()))]
        .iter()
        .collect();
    expected_display(&part)
}

pub fn check_pair(human: &str, json: &Value, e: &Expect<'_>) -> Result<(), String> {
    let plain = basic(human, e)?;
    check_json(json, e)?;
    let lines: Vec<&str> = plain.lines().collect();
    let src_lines = src_lines(e.src);
    let diags = json["diagnostics"].as_array().unwrap();
    let mut arrow_at: Vec<(usize, String)> = Vec::new();
    for (i, l) in lines.iter().enumerate() {
        if l.contains("--> ") && l.ends_with(']') {
            if let Some(open) = l.rfind(" [d") {
                let tag = &l[open + 2..l.len() - 1];
                let id = tag.split(' ').next().unwrap().to_string();
                arrow_at.push((i, id));
            }
        }
    }
    let ids_human: Vec<&str> = arrow_at.iter().map(|a| a.1.as_str()).collect();
    let ids_json: Vec<&str> = diags.iter().map(|d| d["id"].as_str().unwrap()).collect();
    if ids_human != ids_json {
        return Err(format!("human shows {ids_human:?}, JSON has {ids_json:?}"));
    }
    for (d, (at, id)) in diags.iter().zip(&arrow_at) {
        let line = lines[*at];
        let level = d["disclosure"]["level"].as_u64().unwrap();
        match d["location"].as_object() {
            Some(loc) => {
                let sl = loc["range"]["start_line"].as_u64().unwrap();
                let sc = loc["range"]["start_column"].as_u64().unwrap();
                let (l, c) =
                    cited(line, e.name).ok_or_else(|| format!("{id}: no location in {line:?}"))?;
                if (l as u64, c as u64) != (sl, sc) {
                    return Err(format!("{id}: human cites {l}:{c}, JSON {sl}:{sc}"));
                }
                let tilde = {
                    let at = line.find("--> ").unwrap() + 4 + e.name.len();
                    let rest = &line[at..];
                    let rest = rest
                        .trim_start_matches(':')
                        .trim_start_matches(|c: char| c.is_ascii_digit())
                        .trim_start_matches(':')
                        .trim_start_matches(|c: char| c.is_ascii_digit());
                    rest.chars().take_while(|c| *c == '~').count()
                };
                let seg = line.contains("(whole construct") || tilde == 1;
                let expr = line.contains("whole expression") || tilde == 2;
                let want = loc["precision"].as_str().unwrap();
                if seg != (want == "segment") || expr != (want == "expression") {
                    return Err(format!("{id}: precision {want} but line is {line:?}"));
                }
                let related = line[line.find("--> ").unwrap()..].contains("related");
                if related != (loc["role"] != "primary") {
                    return Err(format!("{id}: role {} but line is {line:?}", loc["role"]));
                }
            }
            None => {
                if !line.contains("(no source location:") && !line.contains("(no location)") {
                    return Err(format!("{id}: unmapped but line is {line:?}"));
                }
            }
        }
        if level >= 1 {
            check_block(&lines, *at, d, &src_lines)?;
        }
    }
    Ok(())
}

fn check_block(lines: &[&str], arrow: usize, d: &Value, src_lines: &[&str]) -> Result<(), String> {
    let id = d["id"].as_str().unwrap();
    let mut end = arrow + 1;
    while end < lines.len() && !lines[end].is_empty() {
        end += 1;
    }
    let block = &lines[arrow + 1..end];
    let mut json_lines: std::collections::BTreeMap<u64, Vec<&Value>> =
        std::collections::BTreeMap::new();
    for s in d["snippet"].as_array().unwrap() {
        json_lines.insert(
            s["line"].as_u64().unwrap(),
            s["annotations"].as_array().unwrap().iter().collect(),
        );
    }
    let mut seen: Vec<u64> = Vec::new();
    let mut i = 0;
    let mut in_generated = false;
    while i < block.len() {
        let t = block[i].trim_start();
        if t.starts_with("= generated Rust:") {
            in_generated = true;
        } else if t.starts_with("= ") {
            in_generated = false;
        }
        let digits: String = t.chars().take_while(|c| c.is_ascii_digit()).collect();
        if !in_generated && !digits.is_empty() && t[digits.len()..].starts_with(" | ") {
            let n: u64 = digits.parse().unwrap();
            if n == 0 || n as usize > src_lines.len() {
                return Err(format!("{id}: source row {n} does not exist"));
            }
            seen.push(n);
            let shown = &t[digits.len() + 3..];
            let want = expected_display(src_lines[n as usize - 1]);
            let core = shown.strip_prefix("...").unwrap_or(shown);
            let windowed_left = core.len() != shown.len();
            let core2 = core.strip_suffix("...").unwrap_or(core);
            let windowed = windowed_left || core2.len() != core.len();
            if !want.contains(core2) {
                return Err(format!("{id}: row {n} {shown:?} is not part of {want:?}"));
            }
            if !windowed && shown != want {
                return Err(format!("{id}: row {n} {shown:?} != {want:?}"));
            }
            let anns = json_lines.get(&n).cloned().unwrap_or_default();
            let mut j = i + 1;
            if !anns.is_empty() {
                let row = block
                    .get(j)
                    .copied()
                    .filter(|r| r.trim_start().starts_with("| "))
                    .ok_or_else(|| format!("{id}: no mark row under line {n}"))?;
                let text = src_lines[n as usize - 1];
                let mut expected: std::collections::BTreeSet<usize> =
                    std::collections::BTreeSet::new();
                for a in &anns {
                    let sc = a["start_column"].as_u64().unwrap() as usize;
                    let ec = a["end_column"].as_u64().unwrap() as usize;
                    let el = a["end_line"].as_u64().unwrap();
                    let from = display_col(text, sc);
                    let to = if el != n {
                        display_width_of(text.trim_end().trim_end_matches('\r'))
                    } else {
                        display_col(text, ec)
                    };
                    let to = to.max(from + 1);
                    expected.extend(from..to);
                }
                let marks_body = row.trim_start().strip_prefix("| ").unwrap();
                let lead = if windowed_left { 3 } else { 0 };
                let shown_cols = cols(core2);
                let mark_cols: std::collections::BTreeSet<usize> = {
                    let mut set = std::collections::BTreeSet::new();
                    for (at, c) in marks_body.chars().enumerate() {
                        if matches!(c, '^' | '~' | '-') {
                            set.insert(at);
                        }
                    }
                    set
                };
                let offsets: Vec<usize> = if windowed {
                    let total = cols(&want);
                    (0..=total.saturating_sub(shown_cols))
                        .filter(|o| slice_cols(&want, *o, *o + shown_cols) == core2)
                        .collect()
                } else {
                    vec![0]
                };
                let located = d["location"]
                    .as_object()
                    .filter(|l| l["range"]["start_line"] == n);
                let primary_cols: Vec<std::collections::BTreeSet<usize>> = anns
                    .iter()
                    .filter(|a| match (&located, d["location"].is_object()) {
                        (Some(l), _) => {
                            a["start_column"] == l["range"]["start_column"]
                                && a["end_column"] == l["range"]["end_column"]
                        }
                        (None, true) => false,
                        (None, false) => a["role"] == "primary",
                    })
                    .map(|a| {
                        let sc = a["start_column"].as_u64().unwrap() as usize;
                        let ec = a["end_column"].as_u64().unwrap() as usize;
                        let el = a["end_line"].as_u64().unwrap();
                        let from = display_col(text, sc);
                        let to = if el != n {
                            display_width_of(text.trim_end().trim_end_matches('\r'))
                        } else {
                            display_col(text, ec)
                        };
                        (from..to.max(from + 1)).collect()
                    })
                    .collect();
                let ok = offsets.iter().any(|o| {
                    let primary_in_view = primary_cols
                        .iter()
                        .all(|cols| cols.iter().any(|c| *c >= *o && *c <= *o + shown_cols));
                    let want_marks: std::collections::BTreeSet<usize> = expected
                        .iter()
                        .filter(|c| {
                            **c >= *o
                                && (**c < *o + shown_cols
                                    || (**c == *o + shown_cols && *o + shown_cols == cols(&want)))
                        })
                        .map(|c| c - o + lead)
                        .collect();
                    let hi = want_marks.iter().max().map_or(0, |m| m + 1);
                    let got_in_region: std::collections::BTreeSet<usize> =
                        mark_cols.iter().copied().filter(|c| *c <= hi).collect();
                    primary_in_view && want_marks == got_in_region
                });
                if !ok {
                    return Err(format!("{id}: line {n}: marks {:?} do not match the annotation columns {:?} (row {row:?}, shown {shown:?}, windowed {windowed})", mark_cols, expected));
                }
                j += 1;
            }
            i = j;
            continue;
        }
        i += 1;
    }
    for n in json_lines.keys() {
        if !seen.contains(n) {
            return Err(format!(
                "{id}: JSON snippet line {n} is not shown in the block"
            ));
        }
    }
    if let Some(loc) = d["location"].as_object().filter(|l| l["role"] == "primary") {
        let r = &loc["range"];
        let line = r["start_line"].as_u64().unwrap();
        let tied = d["snippet"].as_array().unwrap().iter().any(|s| {
            s["line"] == line
                && s["annotations"].as_array().unwrap().iter().any(|a| {
                    a["role"] == "primary"
                        && a["start_column"] == r["start_column"]
                        && a["end_line"] == r["end_line"]
                        && a["end_column"] == r["end_column"]
                })
        });
        if !tied {
            return Err(format!(
                "{id}: no primary snippet annotation matches location.range {r}"
            ));
        }
    }
    Ok(())
}

pub fn check_json(v: &Value, e: &Expect<'_>) -> Result<(), String> {
    if keys(v) != JSON_TOP_KEYS {
        return Err(format!("top-level keys {:?}", keys(v)));
    }
    if v["version"] != 1 {
        return Err("version".into());
    }
    if keys(&v["counts"]) != JSON_COUNTS_KEYS {
        return Err(format!("counts keys {:?}", keys(&v["counts"])));
    }
    let level = v["detail"]["level"].as_u64().unwrap();
    let mut last = 0u64;
    let mut seen = std::collections::BTreeSet::new();
    for d in v["diagnostics"].as_array().unwrap() {
        let dl = d["disclosure"]["level"].as_u64().unwrap();
        if dl > level {
            return Err("diagnostic expanded deeper than requested".into());
        }
        let want = expected_diag_keys(dl);
        if keys(d) != want {
            return Err(format!(
                "diag keys at level {dl}: {:?} != {want:?}",
                keys(d)
            ));
        }
        let id = d["id"].as_str().unwrap();
        let n: u64 = id
            .strip_prefix('d')
            .and_then(|x| x.parse().ok())
            .ok_or("id shape")?;
        if !seen.insert(n) {
            return Err(format!("duplicate id {id}"));
        }
        if n <= last && last != 0 {
            return Err(format!("ids not ascending at {id}"));
        }
        last = n;
        if let Some(loc) = d["location"].as_object() {
            let r = &loc["range"];
            check_range(r, e.src)?;
        }
        for h in d["disclosure"]["next"].as_array().unwrap() {
            let args: Vec<&str> = h["args"]
                .as_array()
                .unwrap()
                .iter()
                .map(|a| a.as_str().unwrap())
                .collect();
            let cmd = format!("{} {}", e.command, args.join(" "));
            if h["command"] != cmd.as_str() {
                return Err(format!("hint command {:?} != {cmd:?}", h["command"]));
            }
            let noise_ok = args.len() == 4 || (args.len() == 5 && args[4] == "--show-noise");
            if !noise_ok || args[0] != "--only" || args[1] != id || args[2] != "--detail" {
                return Err(format!("hint args {args:?}"));
            }
            let want_detail = h["detail"].as_u64().unwrap();
            if want_detail <= dl
                || h["detail_name"]
                    != ["summary", "snippet", "context", "raw"][want_detail as usize]
                || args[3] != h["detail_name"].as_str().unwrap()
            {
                return Err(format!("hint level {want_detail} for a diagnostic at {dl}"));
            }
        }
        if dl < 3 && d["disclosure"]["next"].as_array().unwrap().len() as u64 != 3 - dl {
            return Err(format!("{id}: wrong number of hints at level {dl}"));
        }
        if dl == 3 && !d["disclosure"]["next"].as_array().unwrap().is_empty() {
            return Err("hints at the deepest level".into());
        }
        if dl >= 1 {
            for s in d["snippet"].as_array().unwrap() {
                let line = s["line"].as_u64().unwrap() as usize;
                let src = src_lines(e.src);
                if line == 0 || line > src.len() {
                    return Err(format!("{id}: snippet line {line} does not exist"));
                }
                let full = src[line - 1].trim_end_matches('\r');
                match (s.get("text_start_column"), s.get("text_end_column")) {
                    (None, None) => {
                        if s["text"] != full {
                            return Err(format!(
                                "{id}: snippet line {line} text does not match the source"
                            ));
                        }
                    }
                    (Some(from), Some(to)) => {
                        let (from, to) = (
                            from.as_u64().unwrap() as usize,
                            to.as_u64().unwrap() as usize,
                        );
                        let want: String = full.chars().skip(from - 1).take(to - from).collect();
                        if full.chars().count() <= 2000 || s["text"] != want.as_str() {
                            return Err(format!(
                                "{id}: snippet line {line}: a cut text must be the stated columns of a long line"
                            ));
                        }
                    }
                    _ => return Err(format!("{id}: snippet line {line}: half a column range")),
                }
                for a in s["annotations"].as_array().unwrap() {
                    let sc = a["start_column"].as_u64().unwrap();
                    let ec = a["end_column"].as_u64().unwrap();
                    let el = a["end_line"].as_u64().unwrap() as usize;
                    if sc == 0 || el < line || (el == line && ec < sc) {
                        return Err(format!("{id}: annotation {a}"));
                    }
                }
            }
        }
    }
    for h in v["disclosure"]["next"].as_array().unwrap() {
        let args: Vec<&str> = h["args"]
            .as_array()
            .unwrap()
            .iter()
            .map(|a| a.as_str().unwrap())
            .collect();
        if h["command"] != format!("{} {}", e.command, args.join(" ")).as_str() {
            return Err("top-level hint command".into());
        }
    }
    Ok(())
}

pub fn expected_diag_keys(level: u64) -> Vec<String> {
    let mut want: Vec<&str> = JSON_DIAG_L0.to_vec();
    if level >= 1 {
        want.extend_from_slice(JSON_DIAG_L1);
    }
    if level >= 2 {
        want.extend_from_slice(JSON_DIAG_L2);
    }
    if level >= 3 {
        want.extend_from_slice(JSON_DIAG_L3);
    }
    let mut w: Vec<String> = want.into_iter().map(str::to_string).collect();
    w.sort();
    w
}

pub fn check_range(r: &Value, src: &str) -> Result<(), String> {
    let start = r["start"].as_u64().unwrap() as usize;
    let end = r["end"].as_u64().unwrap() as usize;
    if start > end || end > src.len() || !src.is_char_boundary(start) || !src.is_char_boundary(end)
    {
        return Err(format!(
            "range {r} is not a char-aligned range of the source"
        ));
    }
    let pos = |off: usize| {
        let before = &src[..off];
        let line = before.matches('\n').count() + 1;
        let col = before.rsplit('\n').next().unwrap().chars().count() + 1;
        (line as u64, col as u64)
    };
    let (sl, sc) = pos(start);
    let (el, ec) = pos(end);
    if (sl, sc, el, ec)
        != (
            r["start_line"].as_u64().unwrap(),
            r["start_column"].as_u64().unwrap(),
            r["end_line"].as_u64().unwrap(),
            r["end_column"].as_u64().unwrap(),
        )
    {
        return Err(format!(
            "range {r} has positions {sl}:{sc}-{el}:{ec} by the independent count"
        ));
    }
    Ok(())
}

pub const JSON_TOP_KEYS: &[&str] = &[
    "counts",
    "detail",
    "diagnostics",
    "disclosure",
    "file",
    "hidden",
    "unknown_ids",
    "version",
];
pub const JSON_COUNTS_KEYS: &[&str] = &[
    "errors",
    "filtered",
    "hidden_echo",
    "hidden_noise",
    "meta",
    "omitted",
    "other",
    "shown",
    "warnings",
];
pub const JSON_DIAG_L0: &[&str] = &[
    "code",
    "disclosure",
    "id",
    "level",
    "location",
    "repeats",
    "rustc_message",
    "title",
    "unmapped",
];
pub const JSON_DIAG_L1: &[&str] = &[
    "construct",
    "echo_of",
    "echoes",
    "explanation",
    "same_cause_as",
    "snippet",
];
pub const JSON_DIAG_L2: &[&str] = &["generated", "notes", "provenance", "related", "suggestions"];
pub const JSON_DIAG_L3: &[&str] = &["rendered"];

pub fn keys(v: &Value) -> Vec<String> {
    let mut k: Vec<String> = v.as_object().unwrap().keys().cloned().collect();
    k.sort();
    k
}

pub fn options_from_command(
    command: &str,
    base: &str,
    like: &marigold_grammar::report::RenderOptions,
) -> Result<marigold_grammar::report::RenderOptions, String> {
    use marigold_grammar::report::{Detail, RenderOptions};
    let rest = command
        .strip_prefix(base)
        .ok_or_else(|| format!("{command:?} does not start with {base:?}"))?;
    let mut o = RenderOptions::default()
        .with_width(like.width)
        .with_color(like.color)
        .with_command(base);
    let mut tokens = rest.split_whitespace();
    while let Some(t) = tokens.next() {
        match t {
            "--only" => {
                let v = tokens.next().ok_or("--only needs ids")?;
                o = o.with_only(v.split(',').map(str::to_string).collect::<Vec<_>>());
            }
            "--detail" => {
                let v = tokens.next().ok_or("--detail needs a value")?;
                o = o.with_detail(Detail::parse(v).ok_or_else(|| format!("bad detail {v:?}"))?);
            }
            "--limit" => {
                let v = tokens.next().ok_or("--limit needs a value")?;
                o = o.with_limit(v.parse().map_err(|_| format!("bad limit {v:?}"))?);
            }
            "--show-noise" => o = o.with_show_noise(true),
            other => return Err(format!("unknown argument {other:?} in {command:?}")),
        }
    }
    Ok(o)
}

pub fn human_hints(human: &str) -> Vec<(String, String)> {
    let mut out = Vec::new();
    for line in human.lines() {
        let t = line.trim_start();
        let t = t.strip_prefix("= ").unwrap_or(t);
        if t.starts_with("... and ") {
            if let Some((_, cmd)) = t
                .split_once(" diagnostics: ")
                .or_else(|| t.split_once(" diagnostic: "))
            {
                out.push((cmd.to_string(), "list them all".to_string()));
            }
        } else if let Some(rest) = t.strip_prefix("more: ") {
            match rest.rfind("   (") {
                Some(i) => out.push((
                    rest[..i].to_string(),
                    rest[i + 4..].trim_end_matches(')').to_string(),
                )),
                None => out.push((rest.to_string(), String::new())),
            }
        }
    }
    out
}

pub fn expanded_ids(human: &str) -> Vec<String> {
    human
        .lines()
        .filter(|l| l.trim_start().starts_with("--> ") && l.ends_with(']'))
        .filter_map(|l| {
            let open = l.rfind(" [d")?;
            Some(l[open + 2..l.len() - 1].split(' ').next()?.to_string())
        })
        .collect()
}

pub fn approx_shown(plain: &str) -> bool {
    plain.lines().any(|l| {
        let t = l.trim_start();
        if let Some(body) = t.strip_prefix("| ") {
            let run: String = body
                .trim_start()
                .chars()
                .take_while(|c| matches!(c, '^' | '~' | '-'))
                .collect();
            return run.contains('~');
        }
        if t.contains(" --> ") && t.ends_with(']') {
            let at = t.find(" --> ").unwrap() + 5;
            let loc = t[at..].split(' ').next().unwrap_or("");
            return loc.ends_with('~');
        }
        t.split_whitespace()
            .any(|w| w.ends_with("~)") && w.contains(':'))
    })
}
