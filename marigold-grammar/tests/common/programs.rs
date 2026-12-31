//! The programs that every code-generation test of the instrumented and the node-join checks
//! share. `Opts` says how the instrumented code of a program is generated.
#![allow(dead_code)]

#[derive(Clone, Copy, Debug)]
pub enum Opts {
    Plain,
    File,
    Discriminated,
    Hostile,
}

impl Opts {
    pub fn tag(self) -> &'static str {
        match self {
            Opts::Plain => "plain",
            Opts::File => "file=demo.marigold",
            Opts::Discriminated => "discriminator=ab12",
            Opts::Hostile => "program=d\"\u{e9}\\ file=f\"\\\u{e9}.mg",
        }
    }
}

pub const PROGRAMS: &[(&str, &str, Opts)] = &[
    ("range_return", "range(0, 10).return", Opts::Plain),
    ("range_inclusive", "range(0, =10).return", Opts::Plain),
    ("enum_range", "enum Color { Red, Green, Blue }\nrange(Color).return", Opts::Plain),
    ("map", "range(0, 5).map(double).return", Opts::Plain),
    ("filter", "range(0, 100).filter(is_even).return", Opts::Plain),
    ("filter_map", "range(0, 100).filter_map(maybe_double).return", Opts::Plain),
    ("fold", "range(0, 100).fold(0, add).return", Opts::Plain),
    ("keep_first_n", "range(0, 100).filter(is_even).keep_first_n(5, compare).return", Opts::Plain),
    ("permutations", "range(0, 10).permutations(2).return", Opts::Plain),
    ("permutations_with_replacement", "range(0, 10).permutations_with_replacement(2).return", Opts::Plain),
    ("combinations", "range(0, 10).combinations(3).return", Opts::Plain),
    (
        "color_palette",
        "range(0, 255).permutations_with_replacement(3).combinations(5).keep_first_n(20, compare_contrast).return",
        Opts::Plain,
    ),
    ("chained_maps", "range(0, 3).map(to_sensor).map(get_reading).return", Opts::Plain),
    ("read_file_ok", "read_file(\"data.csv\", csv, struct=Data).ok().map(transform).return", Opts::Plain),
    ("read_file_ok_or_panic", "read_file(\"data.csv\", csv, struct=Data).ok_or_panic().filter(keep).return", Opts::Plain),
    ("read_file_gz", "read_file(\"data.csv.gz\", csv, struct=Data).ok_or_panic().return", Opts::Plain),
    ("read_file_permutations", "read_file(\"data.csv\", csv, struct=Data).permutations(2).return", Opts::Plain),
    ("select_all", "select_all(range(0, 10), range(0, 20)).return", Opts::Plain),
    (
        "select_all_with_functions",
        "select_all(range(0, 10).map(double), range(0, 20).filter(is_even)).filter(is_odd).return",
        Opts::Plain,
    ),
    (
        "select_all_nested",
        "select_all(select_all(range(0, 1), range(1, 2).map(f)), range(2, 3)).return",
        Opts::Plain,
    ),
    (
        "write_file_csv",
        "read_file(\"in.csv\", csv, struct=Data).ok_or_panic().write_file(\"out/out.csv\", csv)",
        Opts::Plain,
    ),
    (
        "write_file_gz",
        "read_file(\"in.csv\", csv, struct=Data).ok_or_panic().write_file(\"out/out.csv.gz\", csv)",
        Opts::Plain,
    ),
    (
        "write_file_no_compression",
        "range(0, 3).map(to_row).write_file(\"out.csv.gz\", csv, compression=none)",
        Opts::Plain,
    ),
    (
        "named_variable_multi_consumer",
        "fn doubled_plus_ten(i: i32) -> i32 {\n    (i * 2) + 10\n}\n\ndigits = range(0, 10)\n\ndigits\n    .return\n\ndigits\n    .filter(is_even)\n    .map(doubled_plus_ten)\n    .return",
        Opts::Plain,
    ),
    (
        "named_from_prior_variable",
        "digits = range(0, 10)\n\nodd_digits = digits\n    .filter(is_odd)\n\nodd_digits\n    .map(double)\n    .return\n\ndigits.return",
        Opts::Plain,
    ),
    (
        "named_variable_write_file",
        "rows = range(0, 3).map(to_row)\nrows.write_file(\"rows.csv\", csv)\nrows.return",
        Opts::Plain,
    ),
    (
        "named_collecting",
        "digits = range(0, 5)\n\ndigits.permutations(2).return\n\nodd = digits.combinations(2)\n\nodd.return",
        Opts::Plain,
    ),
    (
        "named_collecting_write_file",
        "d = range(0, 5)\nd.keep_first_n(2, cmp).write_file(\"k.csv\", csv)\ne = d.permutations_with_replacement(2).map(f)\ne.return",
        Opts::Plain,
    ),
    ("multiple_streams", "range(0, 3).return\nrange(5, 8).map(double).return", Opts::Plain),
    ("duplicate_streams", "range(0, 3).return\nrange(0, 3).return", Opts::Plain),
    (
        "struct_decl",
        "struct Ship { class: string_8, hull: u32, tag: Option<u8> }\nrange(0, 3).map(make_ship).return",
        Opts::Plain,
    ),
    (
        "bounded_struct",
        "struct Sensor { reading: int[-40, 85] }\nfn to_sensor(i: i32) -> Sensor { Sensor { reading: i as i8 } }\nrange(0, 3).map(to_sensor).return",
        Opts::Plain,
    ),
    (
        "enum_decl_values",
        "enum Hull { Spherical = \"spherical\", Split = \"split\" }\nrange(Hull).return",
        Opts::Plain,
    ),
    (
        "enum_decl_default_sized",
        "enum Hull { Spherical = \"spherical\", default Other(string_10) }\nrange(0, 2).return",
        Opts::Plain,
    ),
    ("fn_decl", "fn add_one(i: i32) -> i32 { i + 1 }\nrange(0, 3).map(add_one).return", Opts::Plain),
    (
        "out_of_order",
        "range(0, 2).return\nfn f(x: i32) -> i32 { x }\nx = range(0, 3).map(f)\nstruct S { a: u8 }\nenum E { A }\nx.write_file(\"o.csv\", csv)\nrange(E).return",
        Opts::Plain,
    ),
    (
        "all_stream_functions",
        "range(0, =10).permutations(2).combinations(2).permutations_with_replacement(2).keep_first_n(3, cmp).fold(0, add).map(a).filter(b).filter_map(c).return",
        Opts::Plain,
    ),
    (
        "unicode_and_comments",
        "struct R { a: i32 }\nenum Mood { Happy = \"\u{1F600}\", Sad = \"\u{fc}n\u{ef}\" }\nfn pick(x: &str) -> bool { /* \u{e9} */ x == \"\u{65e5}\u{672c}\u{8a9e}}\" }\nread_file(\"d\u{e4}t\u{20ac}.csv\", csv, struct=R).ok().return\nrange(0, 1).write_file(\"\u{65e5}\u{672c}\u{8a9e}/\u{f6}.csv\", csv)",
        Opts::Plain,
    ),
    (
        "crlf_and_trailing_blanks",
        "x = range(0, 5)  \r\n\r\n  y = x.map(f)\r\nfn f(x: i32) -> i32 {\r\n  x\r\n}\r\n\r\ny.return  \r\n",
        Opts::Plain,
    ),
    ("multiline_chain", "x = range(0, 5)\n  .map(f)\n  .filter(g)\nx\n  .return", Opts::Plain),
    (
        "two_of_each",
        "a = range(0, 2)\nb = range(2, 4)\na.return\nrange(9, 10).write_file(\"p.csv\", csv)\nb.return\nrange(7, 8).return\na.write_file(\"q.csv\", csv)\nrange(1, 2).write_file(\"r.csv\", csv)",
        Opts::Plain,
    ),
    ("with_file_chain", "range(0, 3).map(f).filter(g).return", Opts::File),
    ("with_file_named", "x = range(0, 3).map(f)\ny = x.permutations(2)\ny.return\nx.write_file(\"o.csv\", csv)", Opts::File),
    ("discriminated_chain", "range(0, 3).map(f).filter(g).return", Opts::Discriminated),
    ("discriminated_named", "x = range(0, 3).map(f)\ny = x.combinations(2)\ny.return\nx.return", Opts::Discriminated),
    (
        "select_all_named",
        "x = select_all(range(0, 1), range(1, 2).map(f))\nx.filter(g).return\nx.write_file(\"s.csv\", csv)",
        Opts::Plain,
    ),
    (
        "fold_named",
        "d = range(0, 5)\nd.fold(0, add).return\ne = d.filter_map(h)\ne.ok_or_panic().return",
        Opts::Plain,
    ),
    (
        "hostile_id_literal",
        "range(0, 1).write_file(\"mg1-0123456789abcdef\", csv)\nread_file(\"mg1-0123456789abcdef\", csv, struct=S).ok().return",
        Opts::Plain,
    ),
    ("empty", "", Opts::Plain),
    ("only_declarations", "enum E { A }\nstruct S { a: u8 }\nfn f(x: i32) -> i32 { x }", Opts::Plain),
    (
        "tab_and_cr_inside_chain",
        "range(0, 1)\t.\tmap(f)\r\n.return",
        Opts::Plain,
    ),
    (
        "spaced_chain",
        "range( 0 , 1 ) . map( f ) . filter( g ) . return",
        Opts::Plain,
    ),
    (
        "read_file_spaced_literal",
        "read_file(\"a  b.csv\", csv, struct=S).ok().return\nstruct S { a: u8 }",
        Opts::Plain,
    ),
    (
        "read_file_infer_compression_false",
        "read_file(\"x.csv.gz\", csv, struct=S, infer_compression=false).ok().return",
        Opts::Plain,
    ),
    (
        "read_file_infer_compression_true",
        "read_file(\"x.csv\", csv, struct=S, infer_compression=true).ok().return",
        Opts::Plain,
    ),
    (
        "write_file_explicit_gz_on_plain_path",
        "range(0, 1).write_file( \"a b.csv\" , csv , compression = gz )",
        Opts::Plain,
    ),
    (
        "hostile_options",
        "x = range(0, 3).map(f)\nx.return\nx.write_file(\"o.csv\", csv)",
        Opts::Hostile,
    ),
    (
        "read_file_tab_in_literal",
        "read_file(\"a\tb.csv\", csv, struct=S).ok().return",
        Opts::Plain,
    ),
    (
        "read_file_literal_ending_in_backslash",
        "read_file(\"a\\\", csv, struct=S).ok().return",
        Opts::Plain,
    ),
    (
        "read_file_spaced_arguments",
        "read_file( \"x.csv\" , csv , struct=S ).ok().return",
        Opts::Plain,
    ),
    (
        "select_all_read_file_ok_member",
        "select_all(read_file(\"a.csv\", csv, struct=S).ok(), range(0, 1)).return",
        Opts::Plain,
    ),
];
