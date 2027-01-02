//! [JSON:API 1.1](https://jsonapi.org/format/1.1/) documents.
//!
//! [`DocumentReader`] and [`DocumentWriter`] work over any [`tokio::io::AsyncRead`] and
//! [`tokio::io::AsyncWrite`] (feature `json`); `read_file` and `write_file` (feature `io`) are
//! what marigold programs use. Documents are split by [`crate::json`].
//!
//! # How resources map to items
//!
//! Each resource object in the document's `data` is one item:
//!
//! | resource object | item |
//! |---|---|
//! | `id` | field `id` |
//! | `type` | field `type` |
//! | member of `attributes` | field of the same name |
//!
//! `id` is always a JSON string in a document. The `id` field may be a string or an integer:
//! integers are parsed from the string when reading and written as a string. A struct without an
//! `id` or `type` field ignores that member when reading.
//!
//! When writing, every resource needs an `id`. Its `type` is the item's `type` field if it has a
//! non-null one, else the `default_type` given to the writer, else the item's struct name.
//!
//! # What is not supported
//!
//! `relationships`, `included`, `links` and `meta` are not surfaced to items and are never
//! written. `included` is checked to be an array of objects and then discarded; together with the other
//! top-level members beside `data` it must fit in the size bound of one resource. Unrecognized
//! members are ignored, as the specification requires.
mod read;
mod write;

#[cfg(all(test, feature = "io"))]
mod tests;

#[cfg(feature = "io")]
pub use read::read_file;
pub use read::{DocumentReader, ErrorObject, ReadError};
#[cfg(feature = "io")]
pub use write::write_file;
pub use write::{DocumentWriter, WriteError};

/// Whether `name` is a valid JSON:API member name (also required of `type` values).
fn is_member_name(name: &str) -> bool {
    let globally_allowed = |c: char| c.is_ascii_alphanumeric() || c >= '\u{80}';
    match (name.chars().next(), name.chars().next_back()) {
        (Some(first), Some(last)) => {
            globally_allowed(first)
                && globally_allowed(last)
                && name
                    .chars()
                    .all(|c| globally_allowed(c) || matches!(c, '-' | '_' | ' '))
        }
        _ => false,
    }
}

/// The members of a JSON object, in order, with their values unparsed.
///
/// Keeping values raw preserves integers that do not fit a `serde_json::Value`.
struct Members(Vec<(String, Box<serde_json::value::RawValue>)>);

impl<'de> serde::Deserialize<'de> for Members {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct V;
        impl<'de> serde::de::Visitor<'de> for V {
            type Value = Members;

            fn expecting(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                f.write_str("a JSON object")
            }

            fn visit_map<A: serde::de::MapAccess<'de>>(
                self,
                mut map: A,
            ) -> Result<Members, A::Error> {
                let mut members = Vec::new();
                let mut seen = std::collections::HashSet::new();
                while let Some((key, value)) = map.next_entry::<String, _>()? {
                    if !seen.insert(key.clone()) {
                        return Err(serde::de::Error::custom(format!(
                            "duplicate member `{key}`"
                        )));
                    }
                    members.push((key, value));
                }
                Ok(Members(members))
            }
        }
        deserializer.deserialize_map(V)
    }
}
