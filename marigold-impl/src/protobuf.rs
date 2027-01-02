//! Protocol Buffers encoding of Marigold structs, driven by [`serde`].
//!
//! Marigold programs declare structs, not `.proto` files. A peer with its own `.proto` file
//! interoperates if the two agree as follows.
//!
//! * **Field numbers are explicit.** A struct is a message only if it implements
//!   [`Message`], which gives the number of every field. Declaration order never decides
//!   the wire format, and fields are written in the order of their numbers. Names do not
//!   matter. **The numbers of enum values are explicit too.**
//! * Types map as follows.
//!
//! | Marigold / Rust | protobuf (proto3) |
//! |---|---|
//! | `bool` | `bool` |
//! | `i8`, `i16`, `i32` | `int32` |
//! | `i64`, `isize` | `int64` |
//! | `u8`, `u16`, `u32` | `uint32` |
//! | `u64`, `usize` | `uint64` |
//! | `f32` / `f64` | `float` / `double` |
//! | `char`, `string_N` | `string` |
//! | `i128`, `u128` | `string` (decimal; protobuf has no 128-bit integer) |
//! | unit-only `enum` | `enum`, with the numbers given by [`Field::enumeration`] |
//! | nested struct | embedded message |
//! | `Option<T>` | `optional T` |
//!
//! A bounded `int[a, b]` or `uint[a, b]` is the Rust integer Marigold picks for it.
//!
//! As in proto3, a field that is not `Option` is left out when it holds its default value,
//! and a missing field decodes to that default (a missing `char` is an error, because there
//! is no default character). The default of an enum is the value numbered 0. A nested struct is always written. Unknown fields are skipped.
//!
//! Sequences, maps, tuples and enum variants that carry data are not supported, and neither
//! is a top-level value that is not a struct. Enums with skipped variants are not supported.

use prost::encoding::{
    decode_key, decode_varint, encode_key, encode_varint, skip_field, DecodeContext, WireType,
};
use serde::de::{self, DeserializeOwned, IntoDeserializer};
use serde::ser::{self, Impossible, Serialize};
use std::fmt;

/// Why a value could not be encoded or a message could not be decoded.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Error(String);

impl Error {
    fn new(message: impl Into<String>) -> Self {
        Error(message.into())
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for Error {}

impl ser::Error for Error {
    fn custom<T: fmt::Display>(message: T) -> Self {
        Error(message.to_string())
    }
}

impl de::Error for Error {
    fn custom<T: fmt::Display>(message: T) -> Self {
        Error(message.to_string())
    }
}

impl From<prost::DecodeError> for Error {
    fn from(e: prost::DecodeError) -> Self {
        Error(e.to_string())
    }
}

/// A type that can be sent as a protobuf message: the numbers of its fields.
///
/// ```
/// use marigold_impl::protobuf::{Field, Message};
///
/// #[derive(serde::Serialize)]
/// struct Reading {
///     sensor: u32,
///     value: i64,
/// }
///
/// impl Message for Reading {
///     const FIELDS: &'static [Field] = &[Field::new(1), Field::new(2)];
/// }
/// ```
#[diagnostic::on_unimplemented(
    message = "`{Self}` is not a protobuf message",
    note = "every field of a message needs a number, as in `name: string_64 = 1`"
)]
pub trait Message {
    /// One entry for each field of the struct, in the order serde visits them. That order
    /// only says which Rust field an entry describes; the number is what is on the wire.
    const FIELDS: &'static [Field];
}

/// The empty message.
impl Message for () {
    const FIELDS: &'static [Field] = &[];
}

/// The largest protobuf field number.
const MAX_FIELD_NUMBER: u32 = (1 << 29) - 1;

/// One field of a [`Message`]. Building one with a number protobuf does not allow panics,
/// which in a `const` is a compile error.
#[derive(Debug, Clone, Copy)]
pub struct Field {
    number: u32,
    shape: Shape,
}

#[derive(Debug, Clone, Copy)]
enum Shape {
    Scalar,
    Message(&'static [Field]),
    Enum(&'static [i32]),
}

impl Field {
    const fn with(number: u32, shape: Shape) -> Self {
        assert!(
            number >= 1 && number <= MAX_FIELD_NUMBER,
            "protobuf field numbers are 1 to 536870911"
        );
        assert!(
            number < 19000 || number > 19999,
            "protobuf reserves field numbers 19000 to 19999"
        );
        Field { number, shape }
    }

    /// A scalar or string field, or an `Option` of one.
    pub const fn new(number: u32) -> Self {
        Self::with(number, Shape::Scalar)
    }

    /// A nested message, or an `Option` of one, with the fields of its type.
    pub const fn message(number: u32, fields: &'static [Field]) -> Self {
        Self::with(number, Shape::Message(fields))
    }

    /// An enum, or an `Option` of one. `values` holds the number of each variant, in the
    /// order of the variants in the Rust enum.
    pub const fn enumeration(number: u32, values: &'static [i32]) -> Self {
        Self::with(number, Shape::Enum(values))
    }
}

/// The fields of a message may not share a number.
fn distinct(fields: &[Field]) -> Result<(), Error> {
    for (i, field) in fields.iter().enumerate() {
        if fields[..i].iter().any(|other| other.number == field.number) {
            return Err(Error::new(format!(
                "field number {} is used twice",
                field.number
            )));
        }
    }
    Ok(())
}

/// Encode a struct as one protobuf message.
pub fn to_vec<T: Message + Serialize + ?Sized>(value: &T) -> Result<Vec<u8>, Error> {
    let mut out = Vec::new();
    value.serialize(MessageSerializer {
        out: &mut out,
        schema: T::FIELDS,
    })?;
    Ok(out)
}

/// Decode one protobuf message into a struct.
pub fn from_slice<T: Message + DeserializeOwned>(bytes: &[u8]) -> Result<T, Error> {
    T::deserialize(MessageDeserializer {
        bytes,
        schema: T::FIELDS,
    })
}

fn unsupported<T>(what: &str) -> Result<T, Error> {
    Err(Error::new(format!("protobuf does not support {what}")))
}

macro_rules! reject_serialize {
    ($($method:ident($($ty:ty),*) -> $ok:ty, $what:literal;)*) => {
        $(fn $method(self, $(_: $ty),*) -> Result<$ok, Error> { unsupported($what) })*
    };
}

/// Serializes the top-level value, which must be a struct (or `()`, the empty message).
struct MessageSerializer<'a> {
    out: &'a mut Vec<u8>,
    schema: &'static [Field],
}

impl<'a> ser::Serializer for MessageSerializer<'a> {
    type Ok = ();
    type Error = Error;
    type SerializeSeq = Impossible<(), Error>;
    type SerializeTuple = Impossible<(), Error>;
    type SerializeTupleStruct = Impossible<(), Error>;
    type SerializeTupleVariant = Impossible<(), Error>;
    type SerializeMap = Impossible<(), Error>;
    type SerializeStruct = StructSerializer<'a>;
    type SerializeStructVariant = Impossible<(), Error>;

    fn serialize_struct(self, _: &'static str, _: usize) -> Result<StructSerializer<'a>, Error> {
        distinct(self.schema)?;
        Ok(StructSerializer {
            out: self.out,
            schema: self.schema,
            position: 0,
            fields: Vec::new(),
            nested: None,
        })
    }
    fn serialize_unit(self) -> Result<(), Error> {
        Ok(())
    }
    fn serialize_unit_struct(self, _: &'static str) -> Result<(), Error> {
        Ok(())
    }
    fn serialize_newtype_struct<T: Serialize + ?Sized>(
        self,
        _: &'static str,
        value: &T,
    ) -> Result<(), Error> {
        value.serialize(self)
    }

    reject_serialize! {
        serialize_bool(bool) -> (), "a top-level value that is not a struct";
        serialize_i8(i8) -> (), "a top-level value that is not a struct";
        serialize_i16(i16) -> (), "a top-level value that is not a struct";
        serialize_i32(i32) -> (), "a top-level value that is not a struct";
        serialize_i64(i64) -> (), "a top-level value that is not a struct";
        serialize_i128(i128) -> (), "a top-level value that is not a struct";
        serialize_u8(u8) -> (), "a top-level value that is not a struct";
        serialize_u16(u16) -> (), "a top-level value that is not a struct";
        serialize_u32(u32) -> (), "a top-level value that is not a struct";
        serialize_u64(u64) -> (), "a top-level value that is not a struct";
        serialize_u128(u128) -> (), "a top-level value that is not a struct";
        serialize_f32(f32) -> (), "a top-level value that is not a struct";
        serialize_f64(f64) -> (), "a top-level value that is not a struct";
        serialize_char(char) -> (), "a top-level value that is not a struct";
        serialize_str(&str) -> (), "a top-level value that is not a struct";
        serialize_bytes(&[u8]) -> (), "a top-level value that is not a struct";
        serialize_none() -> (), "a top-level Option";
        serialize_unit_variant(&'static str, u32, &'static str) -> (), "a top-level enum";
        serialize_seq(Option<usize>) -> Self::SerializeSeq, "a top-level sequence";
        serialize_tuple(usize) -> Self::SerializeTuple, "a top-level array or tuple";
        serialize_tuple_struct(&'static str, usize) -> Self::SerializeTupleStruct, "tuple structs";
        serialize_tuple_variant(&'static str, u32, &'static str, usize) -> Self::SerializeTupleVariant, "enum variants with data";
        serialize_map(Option<usize>) -> Self::SerializeMap, "maps";
        serialize_struct_variant(&'static str, u32, &'static str, usize) -> Self::SerializeStructVariant, "enum variants with data";
    }

    fn serialize_some<T: Serialize + ?Sized>(self, _: &T) -> Result<(), Error> {
        unsupported("a top-level Option")
    }
    fn serialize_newtype_variant<T: Serialize + ?Sized>(
        self,
        _: &'static str,
        _: u32,
        _: &'static str,
        _: &T,
    ) -> Result<(), Error> {
        unsupported("enum variants with data")
    }
}

struct StructSerializer<'a> {
    out: &'a mut Vec<u8>,
    schema: &'static [Field],
    position: usize,
    /// The encoded fields by number, to be written in the order of their numbers.
    fields: Vec<(u32, Vec<u8>)>,
    /// For an embedded message: its field number in the parent.
    nested: Option<u32>,
}

impl StructSerializer<'_> {
    fn next_field(&mut self, name: &str) -> Result<Field, Error> {
        let field = self.schema.get(self.position).copied();
        self.position += 1;
        field.ok_or_else(|| Error::new(format!("field `{name}` has no field number")))
    }
}

impl ser::SerializeStruct for StructSerializer<'_> {
    type Ok = ();
    type Error = Error;

    fn serialize_field<T: Serialize + ?Sized>(
        &mut self,
        name: &'static str,
        value: &T,
    ) -> Result<(), Error> {
        let field = self.next_field(name)?;
        let mut out = Vec::new();
        value.serialize(FieldSerializer {
            out: &mut out,
            number: field.number,
            shape: field.shape,
            explicit: false,
        })?;
        self.fields.push((field.number, out));
        Ok(())
    }

    fn skip_field(&mut self, name: &'static str) -> Result<(), Error> {
        self.next_field(name).map(drop)
    }

    fn end(mut self) -> Result<(), Error> {
        self.fields.sort_unstable_by_key(|(number, _)| *number);
        let body = self.fields.into_iter().flat_map(|(_, bytes)| bytes);
        match self.nested {
            None => self.out.extend(body),
            Some(number) => {
                let body: Vec<u8> = body.collect();
                FieldSerializer {
                    out: self.out,
                    number,
                    shape: Shape::Scalar,
                    explicit: true,
                }
                .delimited(&body)?;
            }
        }
        Ok(())
    }
}

struct FieldSerializer<'a> {
    out: &'a mut Vec<u8>,
    number: u32,
    shape: Shape,
    /// Set inside `Some`: the field has presence, so a default value is written too.
    explicit: bool,
}

impl FieldSerializer<'_> {
    fn varint(self, value: u64) -> Result<(), Error> {
        if self.explicit || value != 0 {
            encode_key(self.number, WireType::Varint, self.out);
            encode_varint(value, self.out);
        }
        Ok(())
    }

    fn delimited(self, value: &[u8]) -> Result<(), Error> {
        if self.explicit || !value.is_empty() {
            encode_key(self.number, WireType::LengthDelimited, self.out);
            encode_varint(value.len() as u64, self.out);
            self.out.extend_from_slice(value);
        }
        Ok(())
    }

    fn wide(self, is_default: bool, text: impl fmt::Display) -> Result<(), Error> {
        if is_default && !self.explicit {
            return Ok(());
        }
        self.delimited(text.to_string().as_bytes())
    }
}

impl<'a> ser::Serializer for FieldSerializer<'a> {
    type Ok = ();
    type Error = Error;
    type SerializeSeq = Impossible<(), Error>;
    type SerializeTuple = Impossible<(), Error>;
    type SerializeTupleStruct = Impossible<(), Error>;
    type SerializeTupleVariant = Impossible<(), Error>;
    type SerializeMap = Impossible<(), Error>;
    type SerializeStruct = StructSerializer<'a>;
    type SerializeStructVariant = Impossible<(), Error>;

    fn serialize_bool(self, v: bool) -> Result<(), Error> {
        self.varint(v.into())
    }
    // Negative `int32` and `int64` values are sign-extended to 64 bits.
    fn serialize_i8(self, v: i8) -> Result<(), Error> {
        self.varint(v as i64 as u64)
    }
    fn serialize_i16(self, v: i16) -> Result<(), Error> {
        self.varint(v as i64 as u64)
    }
    fn serialize_i32(self, v: i32) -> Result<(), Error> {
        self.varint(v as i64 as u64)
    }
    fn serialize_i64(self, v: i64) -> Result<(), Error> {
        self.varint(v as u64)
    }
    fn serialize_u8(self, v: u8) -> Result<(), Error> {
        self.varint(v.into())
    }
    fn serialize_u16(self, v: u16) -> Result<(), Error> {
        self.varint(v.into())
    }
    fn serialize_u32(self, v: u32) -> Result<(), Error> {
        self.varint(v.into())
    }
    fn serialize_u64(self, v: u64) -> Result<(), Error> {
        self.varint(v)
    }
    fn serialize_i128(self, v: i128) -> Result<(), Error> {
        self.wide(v == 0, v)
    }
    fn serialize_u128(self, v: u128) -> Result<(), Error> {
        self.wide(v == 0, v)
    }
    fn serialize_f32(self, v: f32) -> Result<(), Error> {
        if self.explicit || v.to_bits() != 0 {
            encode_key(self.number, WireType::ThirtyTwoBit, self.out);
            self.out.extend_from_slice(&v.to_le_bytes());
        }
        Ok(())
    }
    fn serialize_f64(self, v: f64) -> Result<(), Error> {
        if self.explicit || v.to_bits() != 0 {
            encode_key(self.number, WireType::SixtyFourBit, self.out);
            self.out.extend_from_slice(&v.to_le_bytes());
        }
        Ok(())
    }
    fn serialize_char(self, v: char) -> Result<(), Error> {
        self.delimited(v.encode_utf8(&mut [0; 4]).as_bytes())
    }
    fn serialize_str(self, v: &str) -> Result<(), Error> {
        self.delimited(v.as_bytes())
    }
    fn serialize_none(self) -> Result<(), Error> {
        if self.explicit {
            return unsupported("an Option inside an Option");
        }
        Ok(())
    }
    fn serialize_some<T: Serialize + ?Sized>(self, value: &T) -> Result<(), Error> {
        if self.explicit {
            return unsupported("an Option inside an Option");
        }
        value.serialize(FieldSerializer {
            explicit: true,
            ..self
        })
    }
    fn serialize_unit_variant(
        self,
        _: &'static str,
        index: u32,
        variant: &'static str,
    ) -> Result<(), Error> {
        let Shape::Enum(values) = self.shape else {
            return unsupported("an enum without value numbers");
        };
        let number = values
            .get(index as usize)
            .copied()
            .ok_or_else(|| Error::new(format!("variant `{variant}` has no number")))?;
        // Negative numbers are sign-extended, as for `int32`.
        self.varint(number as i64 as u64)
    }
    fn serialize_newtype_struct<T: Serialize + ?Sized>(
        self,
        _: &'static str,
        value: &T,
    ) -> Result<(), Error> {
        value.serialize(self)
    }
    fn serialize_struct(self, _: &'static str, _: usize) -> Result<StructSerializer<'a>, Error> {
        let Shape::Message(schema) = self.shape else {
            return unsupported("a struct field without field numbers");
        };
        distinct(schema)?;
        Ok(StructSerializer {
            out: self.out,
            schema,
            position: 0,
            fields: Vec::new(),
            nested: Some(self.number),
        })
    }

    reject_serialize! {
        serialize_bytes(&[u8]) -> (), "byte fields";
        serialize_unit() -> (), "unit fields";
        serialize_unit_struct(&'static str) -> (), "unit struct fields";
        serialize_seq(Option<usize>) -> Self::SerializeSeq, "sequence fields";
        serialize_tuple(usize) -> Self::SerializeTuple, "array and tuple fields";
        serialize_tuple_struct(&'static str, usize) -> Self::SerializeTupleStruct, "tuple structs";
        serialize_tuple_variant(&'static str, u32, &'static str, usize) -> Self::SerializeTupleVariant, "enum variants with data";
        serialize_map(Option<usize>) -> Self::SerializeMap, "map fields";
        serialize_struct_variant(&'static str, u32, &'static str, usize) -> Self::SerializeStructVariant, "enum variants with data";
    }

    fn serialize_newtype_variant<T: Serialize + ?Sized>(
        self,
        _: &'static str,
        _: u32,
        _: &'static str,
        _: &T,
    ) -> Result<(), Error> {
        unsupported("enum variants with data")
    }
}

/// One field as it appears on the wire.
#[derive(Clone)]
enum Value {
    Varint(u64),
    Fixed32([u8; 4]),
    Fixed64([u8; 8]),
    /// Every occurrence, in order: a string takes the last, an embedded message merges all.
    Bytes(Vec<Vec<u8>>),
}

/// Split a message into the values of the fields of `schema`, in the order of `schema`,
/// dropping unknown fields. A later scalar replaces an earlier one.
fn split(mut bytes: &[u8], schema: &[Field]) -> Result<Vec<Option<Value>>, Error> {
    distinct(schema)?;
    let mut values: Vec<Option<Value>> = vec![None; schema.len()];
    while !bytes.is_empty() {
        let (number, wire_type) = decode_key(&mut bytes)?;
        let slot = schema
            .iter()
            .position(|field| field.number == number)
            .and_then(|i| values.get_mut(i));
        let Some(slot) = slot else {
            skip_field(wire_type, number, &mut bytes, DecodeContext::default())?;
            continue;
        };
        *slot = Some(match wire_type {
            WireType::Varint => Value::Varint(decode_varint(&mut bytes)?),
            WireType::ThirtyTwoBit => Value::Fixed32(take(&mut bytes)?),
            WireType::SixtyFourBit => Value::Fixed64(take(&mut bytes)?),
            WireType::LengthDelimited => {
                let length = decode_varint(&mut bytes)?;
                if length > bytes.len() as u64 {
                    return Err(Error::new("truncated length-delimited field"));
                }
                let (head, tail) = bytes.split_at(length as usize);
                bytes = tail;
                let mut all = match slot.take() {
                    Some(Value::Bytes(all)) => all,
                    _ => Vec::new(),
                };
                all.push(head.to_vec());
                Value::Bytes(all)
            }
            WireType::StartGroup | WireType::EndGroup => return unsupported("groups"),
        });
    }
    Ok(values)
}

fn take<const N: usize>(bytes: &mut &[u8]) -> Result<[u8; N], Error> {
    let truncated = || Error::new("truncated fixed-width field");
    if bytes.len() < N {
        return Err(truncated());
    }
    let (head, tail) = bytes.split_at(N);
    *bytes = tail;
    head.try_into().map_err(|_| truncated())
}

struct MessageDeserializer<'a> {
    bytes: &'a [u8],
    schema: &'static [Field],
}

impl<'de> de::Deserializer<'de> for MessageDeserializer<'_> {
    type Error = Error;

    fn deserialize_any<V: de::Visitor<'de>>(self, _: V) -> Result<V::Value, Error> {
        unsupported("a top-level value that is not a struct")
    }

    fn deserialize_struct<V: de::Visitor<'de>>(
        self,
        _: &'static str,
        fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error> {
        if let Some(name) = fields.get(self.schema.len()) {
            return Err(Error::new(format!("field `{name}` has no field number")));
        }
        let values = split(self.bytes, self.schema)?;
        visitor.visit_map(Fields {
            fields: fields.iter(),
            schema: self.schema.iter(),
            values: values.into_iter(),
            current: None,
        })
    }

    fn deserialize_unit<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        split(self.bytes, &[])?;
        visitor.visit_unit()
    }

    fn deserialize_unit_struct<V: de::Visitor<'de>>(
        self,
        _: &'static str,
        visitor: V,
    ) -> Result<V::Value, Error> {
        self.deserialize_unit(visitor)
    }

    fn deserialize_newtype_struct<V: de::Visitor<'de>>(
        self,
        _: &'static str,
        visitor: V,
    ) -> Result<V::Value, Error> {
        visitor.visit_newtype_struct(self)
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string bytes byte_buf
        option seq tuple tuple_struct map enum identifier ignored_any
    }
}

struct Fields {
    fields: std::slice::Iter<'static, &'static str>,
    schema: std::slice::Iter<'static, Field>,
    values: std::vec::IntoIter<Option<Value>>,
    current: Option<(&'static str, Shape, Option<Value>)>,
}

impl<'de> de::MapAccess<'de> for Fields {
    type Error = Error;

    fn next_key_seed<K: de::DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, Error> {
        match (self.fields.next(), self.schema.next(), self.values.next()) {
            (Some(name), Some(field), Some(value)) => {
                self.current = Some((name, field.shape, value));
                let name: de::value::StrDeserializer<'_, Error> = (*name).into_deserializer();
                seed.deserialize(name).map(Some)
            }
            _ => Ok(None),
        }
    }

    fn next_value_seed<S: de::DeserializeSeed<'de>>(&mut self, seed: S) -> Result<S::Value, Error> {
        let (name, shape, value) = self
            .current
            .take()
            .ok_or_else(|| Error::new("value requested before its key"))?;
        seed.deserialize(FieldDeserializer { shape, value })
            .map_err(|e| Error::new(format!("field `{name}`: {e}")))
    }
}

struct FieldDeserializer {
    shape: Shape,
    value: Option<Value>,
}

impl FieldDeserializer {
    fn varint(self) -> Result<u64, Error> {
        match self.value {
            None => Ok(0),
            Some(Value::Varint(v)) => Ok(v),
            Some(_) => Err(Error::new("expected a varint")),
        }
    }

    fn occurrences(self) -> Result<Vec<Vec<u8>>, Error> {
        match self.value {
            None => Ok(Vec::new()),
            Some(Value::Bytes(all)) => Ok(all),
            Some(_) => Err(Error::new("expected a length-delimited value")),
        }
    }

    fn string(self) -> Result<String, Error> {
        let last = self.occurrences()?.pop().unwrap_or_default();
        String::from_utf8(last).map_err(|_| Error::new("string is not UTF-8"))
    }

    fn wide<N: std::str::FromStr + Default>(self) -> Result<N, Error> {
        let text = self.string()?;
        if text.is_empty() {
            return Ok(N::default());
        }
        text.parse()
            .map_err(|_| Error::new("not a decimal 128-bit integer"))
    }
}

macro_rules! via {
    ($target:ident: $($method:ident)*) => {
        $(fn $method<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
            self.$target(visitor)
        })*
    };
}

impl<'de> de::Deserializer<'de> for FieldDeserializer {
    type Error = Error;

    fn deserialize_any<V: de::Visitor<'de>>(self, _: V) -> Result<V::Value, Error> {
        unsupported("this field type")
    }

    via!(deserialize_i64: deserialize_i8 deserialize_i16 deserialize_i32);
    via!(deserialize_u64: deserialize_u8 deserialize_u16 deserialize_u32);
    via!(deserialize_string: deserialize_str);

    fn deserialize_bool<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_bool(self.varint()? != 0)
    }
    fn deserialize_i64<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_i64(self.varint()? as i64)
    }
    fn deserialize_u64<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_u64(self.varint()?)
    }
    fn deserialize_i128<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_i128(self.wide()?)
    }
    fn deserialize_u128<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_u128(self.wide()?)
    }
    fn deserialize_f32<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        match self.value {
            None => visitor.visit_f32(0.0),
            Some(Value::Fixed32(b)) => visitor.visit_f32(f32::from_le_bytes(b)),
            Some(_) => Err(Error::new("expected a 32-bit value")),
        }
    }
    fn deserialize_f64<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        match self.value {
            None => visitor.visit_f64(0.0),
            Some(Value::Fixed64(b)) => visitor.visit_f64(f64::from_le_bytes(b)),
            Some(_) => Err(Error::new("expected a 64-bit value")),
        }
    }
    fn deserialize_char<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        let text = self.string()?;
        let mut chars = text.chars();
        match (chars.next(), chars.next()) {
            (Some(c), None) => visitor.visit_char(c),
            _ => Err(Error::new("expected a string of one character")),
        }
    }
    fn deserialize_string<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_string(self.string()?)
    }
    fn deserialize_option<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        if self.value.is_none() {
            visitor.visit_none()
        } else {
            visitor.visit_some(self)
        }
    }
    fn deserialize_enum<V: de::Visitor<'de>>(
        self,
        _: &'static str,
        _: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error> {
        let Shape::Enum(values) = self.shape else {
            return unsupported("an enum without value numbers");
        };
        // An `int32`: the low 32 bits of the varint.
        let number = self.varint()? as i32;
        let index = values
            .iter()
            .position(|value| *value == number)
            .ok_or_else(|| Error::new(format!("no variant is numbered {number}")))?;
        visitor.visit_enum(Variant(index as u64))
    }
    fn deserialize_struct<V: de::Visitor<'de>>(
        self,
        name: &'static str,
        fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Error> {
        let Shape::Message(schema) = self.shape else {
            return unsupported("a struct field without field numbers");
        };
        let bytes = self.occurrences()?.concat();
        MessageDeserializer {
            bytes: &bytes,
            schema,
        }
        .deserialize_struct(name, fields, visitor)
    }
    fn deserialize_newtype_struct<V: de::Visitor<'de>>(
        self,
        _: &'static str,
        visitor: V,
    ) -> Result<V::Value, Error> {
        visitor.visit_newtype_struct(self)
    }
    fn deserialize_ignored_any<V: de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Error> {
        visitor.visit_unit()
    }

    serde::forward_to_deserialize_any! {
        bytes byte_buf unit unit_struct seq tuple tuple_struct map identifier
    }
}

/// The variant of an enum, by its index.
struct Variant(u64);

impl<'de> de::EnumAccess<'de> for Variant {
    type Error = Error;
    type Variant = UnitOnly;

    fn variant_seed<S: de::DeserializeSeed<'de>>(
        self,
        seed: S,
    ) -> Result<(S::Value, UnitOnly), Error> {
        let number: de::value::U64Deserializer<Error> = self.0.into_deserializer();
        Ok((seed.deserialize(number)?, UnitOnly))
    }
}

struct UnitOnly;

impl<'de> de::VariantAccess<'de> for UnitOnly {
    type Error = Error;

    fn unit_variant(self) -> Result<(), Error> {
        Ok(())
    }
    fn newtype_variant_seed<S: de::DeserializeSeed<'de>>(self, _: S) -> Result<S::Value, Error> {
        unsupported("enum variants with data")
    }
    fn tuple_variant<V: de::Visitor<'de>>(self, _: usize, _: V) -> Result<V::Value, Error> {
        unsupported("enum variants with data")
    }
    fn struct_variant<V: de::Visitor<'de>>(
        self,
        _: &'static [&'static str],
        _: V,
    ) -> Result<V::Value, Error> {
        unsupported("enum variants with data")
    }
}
