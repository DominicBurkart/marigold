//! Proptest strategies and spacing variants shared by the integration tests that build random
//! Marigold programs.
#![allow(dead_code)]

use proptest::prelude::*;

/// The grammar skips ASCII whitespace between tokens, so one construct can be written many ways.
/// Every construct that has nested segments appears here with whitespace in each position the
/// grammar allows, with hyphenated names, and with stream variables named like input functions.
/// The mutation proptests find such programs by chance; these cases make them deterministic.
pub const WHITESPACE_VARIANTS: &[&str] = &[
    "v0. write_file(\"\u{65e5}0.csv\", csv)",
    "range(0, 1) . write_file(\"a.csv\", csv)",
    "range(0, 1).write_file( \"a.csv\" , csv )",
    "range(0, 1).write_file(\"a.csv\" , csv , compression = gz)",
    "range(0, 1).write_file(\"a.csv\",csv,compression=none)",
    "range(0, 1).write_file(\"a.csv\", csv\n)",
    "x = range(0, 1)\nx\n.\nwrite_file(\"a.csv\", csv)",
    "range(0, 1) . return",
    "range(0, 1)\n\t.\r\n\treturn",
    "x = range(0, 1)\nx . return",
    "x=range(0,1)\nx.return",
    "range( 0 , 1 ).return",
    "range(0 ,= 1).return",
    "range(\n0,\n=\n1\n).return",
    "range( E ).return\nenum E { A }",
    "read_file( \"d.csv\" , csv , struct = S ) . ok() . return\nstruct S { a: u8 }",
    "read_file(\"d.csv\",csv,struct=S,infer_compression=true).ok().return\nstruct S { a: u8 }",
    "read_file(\"d.csv.gz\" , csv , struct =S , infer_compression = false ).return\nstruct S { a: u8 }",
    "read_file(\"a,b(1).csv\",csv,struct=S).return\nstruct S { a: u8 }",
    "read_file(\"in6.csv\n\",csv,struct=S).return\nstruct S { a: u8 }",
    "read_file(\"a  b\t.csv.gz\", csv, struct=S).return\nstruct S { a: u8 }",
    "range(0, 1).write_file(\"o\n  1.csv\", csv)",
    "range(0, 1).map( f ).filter( g ).filter_map( h ).return",
    "range(0, 1)\n.\npermutations( 2 )\n.\ncombinations(\t2\t)\n.\npermutations_with_replacement(\n2\n).return",
    "range(0, 1).fold( 0 , f ).fold( z , f ).return",
    "range(0, 1).keep_first_n( 2 , cmp ).ok().ok_or_panic().return",
    "x =\n range(0, 1) . map(f)",
    "x = range(0, 1)\n  .map(f)\n  .filter(g)\nx.return",
    "x = range(0, 1)\ny = x . map(f)\ny . return",
    "x = range(0, 1)\ny=x.map(f)\ny.return",
    "x = range(0, 1)\ny =\n\tx\n\t.map(f)\ny.return",
    "select_all( range(0, 1) . map(f) , range(1, 2) ) . return",
    "select_all(\n\trange(0, 1),\n\trange(1, 2)\n)\n.\nfilter(g)\n.\nreturn",
    "select_all( select_all(range(1, 2)\t) , range(0, 1) . ok() ) . return",
    "x = select_all(range(0, 1))\nx . return",
    "struct\nS\n{\na : u8 ,\nb : string_1 ,\n}\nrange(0, 1).return",
    "structS{a:u8}\nrange(0, 1).return",
    "struct S { a : Option < u8 > , b : int[ 0 , 255 ] }",
    "enum\nE\n{ A , B = \"b\" , default Z }\nrange(E).return",
    "enumE{A}\nrange(E).return",
    "enum E { A , default Other ( string_10 ) }",
    "enum E { A , default Q = \"q\" }",
    "fn\nf ( x : i32 )\n->\ni32\n{ x }\nrange(0, 1).map(f).return",
    "fnf(x: i32) -> i32 {x}\nrange(0, 1).map(f).return",
    "fn f(x: i32) -> i32 { /* { */ x }\nrange(0, 1).map(f).return",
    "v0-a = range(0, 1)\nv0-a.return",
    "v0-a = range(0, 1)\nv0-a.write_file(\"a.csv\", csv)",
    "a-b = range(0, 1)\nc-d = a-b.map(f)\nc-d.return",
    "x- = range(0, 1)\nx-.return",
    "range = range(0, 1)\nrange.return",
    "range = range(0, 1)\nrange.map(f).return",
    "read_file = range(0, 1)\nread_file . write_file(\"a.csv\", csv)",
    "select_all = range(0, 1)\nselect_all-x = select_all.map(f)\nselect_all-x.return",
];

pub fn ws() -> impl Strategy<Value = &'static str> {
    prop_oneof![
        Just(""),
        Just(" "),
        Just("\n"),
        Just("\r\n"),
        Just("\t"),
        Just("  \r\n \t")
    ]
}

pub fn name(prefix: &'static str) -> impl Strategy<Value = String> {
    (0u32..4).prop_map(move |n| format!("{prefix}{n}"))
}

/// One stream function with random inner whitespace where the grammar allows it.
pub fn arb_fn() -> impl Strategy<Value = String> {
    (0u8..11, name("f"), name("g"), 1u32..4, ws(), ws()).prop_map(|(k, f, g, n, w1, w2)| match k {
        0 => format!("map({w1}{f}{w2})"),
        1 => format!("filter({w1}{f}{w2})"),
        2 => format!("filter_map({w1}{f}{w2})"),
        3 => format!("permutations({w1}{n}{w2})"),
        4 => format!("permutations_with_replacement({w1}{n}{w2})"),
        5 => format!("combinations({w1}{n}{w2})"),
        6 => format!("keep_first_n({w1}{n}{w2},{w1}{f}{w2})"),
        7 => format!("fold({w1}{n}{w2},{w1}{f}{w2})"),
        8 => format!("fold({w1}{g}{w2},{w2}{f}{w1})"),
        9 => "ok()".to_string(),
        _ => "ok_or_panic()".to_string(),
    })
}

pub fn dot(w1: &str, w2: &str) -> String {
    format!("{w1}.{w2}")
}

pub fn arb_leaf_input() -> impl Strategy<Value = String> {
    (0u8..4, 0u32..9, ws(), ws()).prop_map(|(k, n, w1, w2)| match k {
        0 => format!("range({w1}{n},{w2}{})", n + 3),
        1 => format!("range({n},{w1}={w2}{})", n + 3),
        2 => format!("read_file({w1}\"in{n}.csv\"{w2},csv,struct=R{n})"),
        _ => format!(
            "read_file(\"in{n}.csv.gz\",{w1}csv,struct=R{n}{w2},{w1}infer_compression={})",
            n % 2 == 0
        ),
    })
}

/// input, optionally wrapped in select_all (recursively), followed by 0..4 functions.
pub fn arb_input() -> impl Strategy<Value = String> {
    arb_leaf_input().prop_recursive(3, 12, 3, |inner| {
        (
            prop::collection::vec(
                (inner, prop::collection::vec(arb_fn(), 0..3), ws(), ws()),
                1..4,
            ),
            ws(),
        )
            .prop_map(|(branches, w)| {
                let parts: Vec<String> = branches
                    .into_iter()
                    .map(|(inp, fns, w1, w2)| {
                        let mut s = inp;
                        for f in fns {
                            s.push_str(&dot(w1, w2));
                            s.push_str(&f);
                        }
                        s.push_str(w2);
                        s
                    })
                    .collect();
                format!("select_all({w}{}{w})", parts.join(&format!(",{w}")))
            })
    })
}

pub fn arb_chain() -> impl Strategy<Value = String> {
    (
        arb_input(),
        prop::collection::vec(arb_fn(), 0..5),
        ws(),
        ws(),
    )
        .prop_map(|(inp, fns, w1, w2)| {
            let mut s = inp;
            for f in fns {
                s.push_str(&dot(w1, w2));
                s.push_str(&f);
            }
            s
        })
}

pub fn arb_output() -> impl Strategy<Value = String> {
    (0u8..6, 0u32..5).prop_map(|(k, n)| match k {
        0 | 1 => "return".to_string(),
        2 => format!("write_file(\"o{n}.csv\", csv)"),
        3 => format!("write_file(\"o{n}.csv.gz\",csv)"),
        4 => format!("write_file( \"\u{65e5}{n}.csv\" , csv , compression=gz )"),
        _ => format!("write_file(\"o{n}.csv\", csv, compression=none)"),
    })
}

pub fn arb_struct(i: usize) -> impl Strategy<Value = String> {
    (
        prop::collection::vec((0u8..6, 1u32..30), 0..4),
        ws(),
        any::<bool>(),
    )
        .prop_map(move |(fields, w, trailing)| {
            let fs: Vec<String> = fields
                .iter()
                .enumerate()
                .map(|(j, (k, n))| {
                    let ty = match k {
                        0 => "i32".to_string(),
                        1 => format!("string_{n}"),
                        2 => "Option<u8>".to_string(),
                        3 => "Vec<u8>".to_string(),
                        4 => format!("int[0, {n}]"),
                        _ => format!("uint[1, {}]", n + 1),
                    };
                    format!("f{j}{w}:{w}{ty}{w}")
                })
                .collect();
            let tail = if trailing && !fs.is_empty() { "," } else { "" };
            format!("struct S{i} {{{w}{}{tail}{w}}}", fs.join(","))
        })
}

pub fn arb_enum(i: usize) -> impl Strategy<Value = String> {
    (prop::collection::vec(any::<bool>(), 0..4), 0u8..4, ws()).prop_map(
        move |(variants, default, w)| {
            let mut parts: Vec<String> = variants
                .iter()
                .enumerate()
                .map(|(j, valued)| {
                    if *valued {
                        format!("V{j}{w}={w}\"\u{fc}{j}\"{w}")
                    } else {
                        format!("V{j}{w}")
                    }
                })
                .collect();
            match default {
                0 => {}
                1 => parts.push(format!("default{w} Dflt{w}")),
                2 => parts.push(format!("default{w} Dflt{w}({w}string_8{w})")),
                _ => parts.push(format!("default{w} Dflt{w}={w}\"d\"{w}")),
            }
            format!("enum E{i} {{{w}{}{w}}}", parts.join(","))
        },
    )
}

pub fn arb_fn_decl(i: usize) -> impl Strategy<Value = String> {
    (prop::collection::vec((any::<bool>(), 0u8..3), 0..3), 0u8..3, ws(), 1u32..99).prop_map(move |(params, ret, w, n)| {
        let ps: Vec<String> = params
            .iter()
            .enumerate()
            .map(|(j, (by_ref, t))| {
                let ty = ["i32", "string_10", "Vec<u8>"][*t as usize];
                format!("p{j}{w}:{w}{}{ty}", if *by_ref { "&" } else { "" })
            })
            .collect();
        let rty = ["i32", "bool", "string_5"][ret as usize];
        format!(
            "fn h{i}({}){w}->{w}{rty}{w}{{\r\n  /* \u{e9}\u{65e5} */ let s = \"}}{{\"; {n} // }}\r\n}}",
            ps.join(",")
        )
    })
}

/// A full program: 0..8 items of random kind (declarations and streams), unique names per
/// position, random separators.
pub fn arb_program2() -> impl Strategy<Value = String> {
    let item = |i: usize| -> BoxedStrategy<String> {
        prop_oneof![
            4 => (arb_chain(), arb_output(), ws(), ws()).prop_map(|(c, o, w1, w2)| format!("{c}{}{o}", dot(w1, w2))),
            3 => (arb_chain(), 0u32..3).prop_map(move |(c, n)| format!("w{n}_{i} = {c}")),
            2 => (0u32..3, prop::collection::vec(arb_fn(), 0..3), arb_output(), ws(), ws())
                .prop_map(|(n, fns, o, w1, w2)| {
                    let mut s = format!("w{n}_0");
                    for f in fns {
                        s.push_str(&dot(w1, w2));
                        s.push_str(&f);
                    }
                    s.push_str(&dot(w1, w2));
                    s.push_str(&o);
                    s
                }),
            2 => (0u32..3, prop::collection::vec(arb_fn(), 0..3), ws(), ws())
                .prop_map(move |(n, fns, w1, w2)| {
                    let mut s = format!("d{i} = w{n}_0");
                    for f in fns {
                        s.push_str(&dot(w1, w2));
                        s.push_str(&f);
                    }
                    s
                }),
            2 => arb_struct(i).boxed(),
            2 => arb_enum(i).boxed(),
            2 => arb_fn_decl(i).boxed(),
        ]
        .boxed()
    };
    let items: Vec<BoxedStrategy<String>> = (0..8).map(item).collect();
    (items, 0usize..=8, prop::collection::vec(ws(), 8), ws()).prop_map(|(items, n, seps, lead)| {
        let mut src = lead.to_string();
        for i in 0..n {
            src.push_str(&items[i]);
            src.push_str(if seps[i].is_empty() { "\n" } else { seps[i] });
        }
        src
    })
}
