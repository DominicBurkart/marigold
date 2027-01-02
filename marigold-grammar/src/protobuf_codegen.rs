//! Explicit protobuf numbers, `name: type = N`, and the `Message` implementations that
//! carry them to the runtime. Declaration order never decides the wire format.

use std::collections::{BTreeMap, HashMap, HashSet};

use pest::iterators::{Pair, Pairs};

use crate::parser::Rule;

const RUNTIME: &str = "::marigold::marigold_impl::protobuf";

/// The largest protobuf field number.
const MAX_FIELD_NUMBER: u32 = (1 << 29) - 1;

/// The number of a struct field, checked against the rules of protobuf.
fn field_number(owner: &str, field: &str, text: &str) -> Result<u32, String> {
    let number = text
        .parse::<u32>()
        .ok()
        .filter(|number| (1..=MAX_FIELD_NUMBER).contains(number))
        .ok_or_else(|| {
            format!(
                "struct `{owner}`: field `{field}` has number {text}; field numbers are 1 to \
                 {MAX_FIELD_NUMBER}"
            )
        })?;
    if (19000..=19999).contains(&number) {
        return Err(format!(
            "struct `{owner}`: field `{field}` has number {number}; protobuf reserves 19000 \
             to 19999"
        ));
    }
    Ok(number)
}

/// The number of an enum value, which protobuf holds in an `int32`.
fn value_number(owner: &str, variant: &str, text: &str) -> Result<i32, String> {
    text.parse().map_err(|_| {
        format!(
            "enum `{owner}`: variant `{variant}` has number {text}; value numbers are \
             32-bit integers"
        )
    })
}

/// The name of a field or variant and the text of its `= N`, if it has one.
fn numbered(pair: Pair<'_, Rule>) -> (&str, Option<&str>) {
    let mut inner = pair.into_inner();
    let name = inner.next().map_or("", |p| p.as_str());
    let number = inner
        .find(|p| p.as_rule() == Rule::field_number)
        .and_then(|p| p.into_inner().next())
        .map(|p| p.as_str());
    (name, number)
}

/// Check the numbers of a `struct` or `enum` declaration, whether or not the program
/// sends it: each one in range and none used twice.
pub(crate) fn check_declaration(declaration: Pair<'_, Rule>) -> Result<(), String> {
    let is_struct = declaration.as_rule() == Rule::struct_decl;
    let mut inner = declaration.into_inner();
    let owner = inner.next().map_or("", |p| p.as_str());
    let mut seen = HashMap::new();
    let members = inner.flatten().filter(|p| {
        matches!(
            p.as_rule(),
            Rule::struct_field | Rule::enum_variant | Rule::default_variant
        )
    });
    for member in members {
        let (name, number) = numbered(member);
        let Some(text) = number else { continue };
        let (number, kind, members) = if is_struct {
            let number = field_number(owner, name, text)?;
            (i64::from(number), "struct", "fields")
        } else {
            let number = value_number(owner, name, text)?;
            (i64::from(number), "enum", "variants")
        };
        if let Some(other) = seen.insert(number, name) {
            return Err(format!(
                "{kind} `{owner}`: {members} `{other}` and `{name}` both have number {number}"
            ));
        }
    }
    Ok(())
}

/// What a declaration contributes to a message.
enum Declaration<'a> {
    /// `(name, number, the name of the type if it is not built in)`.
    Struct(Vec<(&'a str, Option<&'a str>, Option<&'a str>)>),
    /// The number of each variant, or why the enum cannot be sent.
    Enum(Result<Vec<i32>, String>),
}

/// The name of the type of a field, if it is a declared or external one. `Option` is
/// looked through.
fn custom_type(field_type: Pair<'_, Rule>) -> Option<&str> {
    let inner = field_type.into_inner().next()?;
    match inner.as_rule() {
        Rule::optional_type => custom_type(inner.into_inner().next()?),
        Rule::type_expr => Some(inner.as_str().trim()),
        _ => None,
    }
}

fn enum_values(owner: &str, variants: Vec<Pair<'_, Rule>>) -> Result<Vec<i32>, String> {
    let mut values = Vec::new();
    for variant in variants {
        if variant.as_rule() == Rule::default_variant {
            return Err(format!(
                "enum `{owner}` has a `default` variant, which protobuf messages cannot hold"
            ));
        }
        let skipped = variant
            .clone()
            .into_inner()
            .any(|p| p.as_rule() == Rule::enum_value && p.as_str().ends_with("\"skip\""));
        let (name, number) = numbered(variant);
        if skipped {
            return Err(format!(
                "enum `{owner}`: variant `{name}` is skipped, which protobuf messages cannot \
                 hold"
            ));
        }
        let Some(number) = number else {
            return Err(format!(
                "enum `{owner}`: variant `{name}` has no number; every value of an enum in a \
                 protobuf message needs one, as in `{name} = 0`"
            ));
        };
        values.push(value_number(owner, name, number)?);
    }
    if !values.contains(&0) {
        return Err(format!(
            "enum `{owner}` needs a variant numbered 0, the value of a field left out of a \
             message"
        ));
    }
    Ok(values)
}

/// The `Field`s of the struct `name`, or why it is not a message.
fn fields(
    name: &str,
    declarations: &BTreeMap<&str, Declaration<'_>>,
    within: &mut HashSet<String>,
) -> Result<Vec<String>, String> {
    let Some(Declaration::Struct(members)) = declarations.get(name) else {
        return Err(format!("`{name}` is not a struct"));
    };
    if !within.insert(name.to_string()) {
        return Err(format!("struct `{name}` contains itself"));
    }
    let mut out = Vec::new();
    for &(field, number, custom) in members {
        let Some(number) = number else {
            return Err(format!(
                "struct `{name}`: field `{field}` has no number; every field of a protobuf \
                 message needs one, as in `{field}: type = 1`"
            ));
        };
        let number = field_number(name, field, number)?;
        out.push(match custom.and_then(|c| declarations.get_key_value(c)) {
            Some((&nested, Declaration::Struct(_))) => {
                self::fields(nested, declarations, within)?;
                format!(
                    "{RUNTIME}::Field::message({number}, <{nested} as {RUNTIME}::Message>::FIELDS)"
                )
            }
            Some((_, Declaration::Enum(values))) => {
                let values: Vec<String> = values.clone()?.iter().map(i32::to_string).collect();
                format!(
                    "{RUNTIME}::Field::enumeration({number}, &[{}])",
                    values.join(", ")
                )
            }
            // A scalar, or a type declared outside the program.
            None => format!("{RUNTIME}::Field::new({number})"),
        });
    }
    within.remove(name);
    Ok(out)
}

/// The `Message` implementation of every declared struct that can be a protobuf message,
/// by struct name, for a program which uses protobuf. A struct the program names as a
/// message, but which cannot be one, is an error. A sink's type is not named in the
/// source, so there `rustc` reports the missing implementation.
pub(crate) fn message_impls(program: Pairs<'_, Rule>) -> Result<HashMap<String, String>, String> {
    let mut declarations = BTreeMap::new();
    let mut named = Vec::new();
    let mut uses_protobuf = false;
    for pair in program.flatten() {
        match pair.as_rule() {
            Rule::struct_decl => {
                let mut inner = pair.into_inner();
                let name = inner.next().map_or("", |p| p.as_str());
                let members = inner
                    .flatten()
                    .filter(|p| p.as_rule() == Rule::struct_field)
                    .map(|field| {
                        let custom = field
                            .clone()
                            .into_inner()
                            .find(|p| p.as_rule() == Rule::field_type)
                            .and_then(custom_type);
                        let (field, number) = numbered(field);
                        (field, number, custom)
                    })
                    .collect();
                declarations.insert(name, Declaration::Struct(members));
            }
            Rule::enum_decl => {
                let mut inner = pair.into_inner();
                let name = inner.next().map_or("", |p| p.as_str());
                let variants = inner
                    .flatten()
                    .filter(|p| matches!(p.as_rule(), Rule::enum_variant | Rule::default_variant))
                    .collect();
                declarations.insert(name, Declaration::Enum(enum_values(name, variants)));
            }
            Rule::grpc_serve_output | Rule::grpc_send_output => uses_protobuf = true,
            rule @ (Rule::grpc_serve_input | Rule::grpc_call_input) => {
                uses_protobuf = true;
                if let Some(item) = pair.into_inner().nth(1) {
                    let construct = match rule {
                        Rule::grpc_serve_input => "std.net.grpc.serve",
                        _ => "std.net.grpc.call",
                    };
                    named.push((construct, item.as_str()));
                }
            }
            rule @ (Rule::net_kafka_consume_input | Rule::net_kafka_produce_fn) => {
                let Some(codec) = pair.into_inner().find(|p| p.as_rule() == Rule::kafka_codec)
                else {
                    continue;
                };
                let mut codec = codec.into_inner();
                if codec
                    .next()
                    .is_some_and(|format| format.as_str() == "protobuf")
                {
                    uses_protobuf = true;
                    if let (Rule::net_kafka_consume_input, Some(item)) = (rule, codec.next()) {
                        named.push(("std.net.kafka.consume", item.as_str()));
                    }
                }
            }
            _ => {}
        }
    }
    let mut impls = HashMap::new();
    if !uses_protobuf {
        return Ok(impls);
    }
    for (construct, name) in named {
        // A struct declared outside the program implements `Message` by itself.
        if matches!(declarations.get(name), Some(Declaration::Struct(_))) {
            fields(name, &declarations, &mut HashSet::new())
                .map_err(|e| format!("{construct} sends `{name}` as a protobuf message: {e}"))?;
        }
    }
    for (&name, declaration) in &declarations {
        if !matches!(declaration, Declaration::Struct(_)) {
            continue;
        }
        if let Ok(fields) = fields(name, &declarations, &mut HashSet::new()) {
            impls.insert(
                name.to_string(),
                format!(
                    "\nimpl {RUNTIME}::Message for {name} {{\n    \
                     const FIELDS: &'static [{RUNTIME}::Field] = &[{}];\n}}",
                    fields.join(", ")
                ),
            );
        }
    }
    Ok(impls)
}

#[cfg(test)]
mod tests {
    use crate::marigold_parse;

    const SINK: &str = "range(0, 1).std.net.grpc.serve(\":1/p.S/Out\")";
    const SOURCE: &str = "std.net.grpc.serve(\":1/p.S/In\", struct=R).return";

    fn generated(program: &str) -> String {
        marigold_parse(program)
            .unwrap_or_else(|e| panic!("{program}: {e}"))
            .replace("::marigold::marigold_impl::protobuf::", "")
    }

    fn error(program: &str) -> String {
        marigold_parse(program).expect_err(program).to_string()
    }

    #[test]
    fn numbered_structs_become_messages() {
        let code = generated(&format!(
            "enum C {{ Red = \"r\" = 1, Green = 0, Blue = -1 }}\n\
             struct Inner {{ id: u32 = 7 }}\n\
             struct R {{ a: string_8 = 2, b: Option<Inner> = 1, c: C = 536870911, \
             d: int[0, 9] = 18999, e: Option<uint[0, 9]> = 20000 }}\n{SOURCE}"
        ));
        assert!(
            code.contains(
                "impl Message for R {\n    const FIELDS: &'static [Field] = &[Field::new(2), \
                 Field::message(1, <Inner as Message>::FIELDS), \
                 Field::enumeration(536870911, &[1, 0, -1]), Field::new(18999), \
                 Field::new(20000)];\n}"
            ),
            "{code}"
        );
        assert!(code.contains("impl Message for Inner"), "{code}");
    }

    #[test]
    fn a_program_without_protobuf_needs_and_gets_nothing() {
        let code = generated("struct R { a: u8 = 1, b: u8 }\nrange(0, 1).return");
        assert!(!code.contains("impl Message"), "{code}");
        assert!(code.contains("a: u8,"), "{code}");
    }

    #[test]
    fn an_unnumbered_struct_a_sink_may_not_need_is_left_alone() {
        let code = generated(&format!("struct R {{ a: u8 }}\n{SINK}"));
        assert!(!code.contains("impl Message"), "{code}");
    }

    #[test]
    fn a_named_struct_must_be_a_message() {
        for (declarations, reason) in [
            ("struct R { a: u8 = 1, b: u8 }", "field `b` has no number"),
            (
                "struct I { x: u8 }\nstruct R { i: Option<I> = 1 }",
                "struct `I`: field `x` has no number",
            ),
            (
                "enum C { A = 0, B }\nstruct R { c: C = 1 }",
                "variant `B` has no number",
            ),
            (
                "enum C { A = 1 }\nstruct R { c: C = 1 }",
                "needs a variant numbered 0",
            ),
            (
                "enum C { A = 0, default D }\nstruct R { c: C = 1 }",
                "`default` variant",
            ),
            (
                "enum C { A = \"skip\" = 0 }\nstruct R { c: C = 1 }",
                "is skipped",
            ),
        ] {
            let error = error(&format!("{declarations}\n{SOURCE}"));
            assert!(error.contains(reason), "{declarations}: {error}");
        }
    }

    #[test]
    fn clients_need_numbers_too() {
        let call = "std.net.grpc.call(\"http://h:1/p.S/M\", struct=R).return";
        let error = error(&format!("struct R {{ a: u8 }}\n{call}"));
        assert!(
            error.contains("std.net.grpc.call") && error.contains("has no number"),
            "{error}"
        );
        for program in [call, "range(0, 1).std.net.grpc.send(\"http://h:1/p.S/M\")"] {
            let code = generated(&format!("struct R {{ a: u8 = 3 }}\n{program}"));
            assert!(code.contains("impl Message for R"), "{program}: {code}");
        }
    }

    #[test]
    fn kafka_protobuf_needs_numbers_and_other_formats_do_not() {
        let consume = "std.net.kafka.consume(\"h:1\", \"t\", protobuf<R>).return";
        let produce = "range(0, 1).std.net.kafka.produce(\"h:1\", \"t\", protobuf)";
        let error = error(&format!("struct R {{ a: u8 }}\n{consume}"));
        assert!(
            error.contains("std.net.kafka.consume") && error.contains("has no number"),
            "{error}"
        );
        for program in [consume, produce] {
            let code = generated(&format!("struct R {{ a: u8 = 3 }}\n{program}"));
            assert!(code.contains("impl Message for R"), "{program}: {code}");
        }
        let json = "std.net.kafka.consume(\"h:1\", \"t\", json<R>).return";
        let code = generated(&format!("struct R {{ a: u8 = 3 }}\n{json}"));
        assert!(!code.contains("impl Message"), "{code}");
    }

    #[test]
    fn numbers_are_checked_in_every_program() {
        for (declaration, reason) in [
            ("struct R { a: u8 = 0 }", "field numbers are 1 to 536870911"),
            (
                "struct R { a: u8 = -1 }",
                "field numbers are 1 to 536870911",
            ),
            (
                "struct R { a: u8 = 536870912 }",
                "field numbers are 1 to 536870911",
            ),
            ("struct R { a: u8 = 19000 }", "reserves 19000 to 19999"),
            ("struct R { a: u8 = 19999 }", "reserves 19000 to 19999"),
            (
                "struct R { a: u8 = 3, b: u8 = 3 }",
                "`a` and `b` both have number 3",
            ),
            ("enum C { A = 1, B = 1 }", "`A` and `B` both have number 1"),
            ("enum C { A = 2147483648 }", "32-bit integers"),
        ] {
            let error = error(&format!("{declaration}\nrange(0, 1).return"));
            assert!(error.contains(reason), "{declaration}: {error}");
            let diagnostics = crate::marigold_check(declaration);
            assert!(
                diagnostics.iter().any(|d| d.message.contains(reason)),
                "{declaration}: {diagnostics:?}"
            );
        }
    }

    #[test]
    fn a_checked_program_reports_a_missing_number() {
        let diagnostics = crate::marigold_check(&format!("struct R {{ a: u8 }}\n{SOURCE}"));
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("has no number")),
            "{diagnostics:?}"
        );
    }
}
