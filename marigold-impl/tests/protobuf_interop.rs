//! The serde protobuf codec against `prost`, the reference Rust implementation.
#![cfg(feature = "protobuf")]

use marigold_impl::protobuf::{from_slice, to_vec};
use prost::Message;
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq)]
enum Color {
    Red,
    Green,
    Blue,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
struct Inner {
    id: u32,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
struct Row {
    flag: bool,
    small: i8,
    signed: i32,
    big: i64,
    unsigned: u16,
    huge: u64,
    ratio: f32,
    precise: f64,
    letter: char,
    name: String,
    color: Color,
    inner: Inner,
    maybe: Option<u32>,
    wide: u128,
}

#[derive(Clone, PartialEq, Message)]
struct ProstInner {
    #[prost(uint32, tag = "1")]
    id: u32,
}

#[derive(Clone, PartialEq, Message)]
struct ProstRow {
    #[prost(bool, tag = "1")]
    flag: bool,
    #[prost(int32, tag = "2")]
    small: i32,
    #[prost(int32, tag = "3")]
    signed: i32,
    #[prost(int64, tag = "4")]
    big: i64,
    #[prost(uint32, tag = "5")]
    unsigned: u32,
    #[prost(uint64, tag = "6")]
    huge: u64,
    #[prost(float, tag = "7")]
    ratio: f32,
    #[prost(double, tag = "8")]
    precise: f64,
    #[prost(string, tag = "9")]
    letter: String,
    #[prost(string, tag = "10")]
    name: String,
    #[prost(int32, tag = "11")]
    color: i32,
    #[prost(message, optional, tag = "12")]
    inner: Option<ProstInner>,
    #[prost(uint32, optional, tag = "13")]
    maybe: Option<u32>,
    #[prost(string, tag = "14")]
    wide: String,
}

fn row() -> Row {
    Row {
        flag: true,
        small: -3,
        signed: i32::MIN,
        big: i64::MIN,
        unsigned: u16::MAX,
        huge: u64::MAX,
        ratio: -0.5,
        precise: 1e300,
        letter: 'é',
        name: "marigold".into(),
        color: Color::Blue,
        inner: Inner { id: 7 },
        maybe: Some(0),
        wide: u128::MAX,
    }
}

fn prost_row() -> ProstRow {
    ProstRow {
        flag: true,
        small: -3,
        signed: i32::MIN,
        big: i64::MIN,
        unsigned: u16::MAX.into(),
        huge: u64::MAX,
        ratio: -0.5,
        precise: 1e300,
        letter: "é".into(),
        name: "marigold".into(),
        color: 2,
        inner: Some(ProstInner { id: 7 }),
        maybe: Some(0),
        wide: u128::MAX.to_string(),
    }
}

#[test]
fn encodes_the_bytes_prost_encodes() {
    assert_eq!(to_vec(&row()).unwrap(), prost_row().encode_to_vec());
}

#[test]
fn decodes_what_prost_encodes() {
    assert_eq!(
        from_slice::<Row>(&prost_row().encode_to_vec()).unwrap(),
        row()
    );
}

#[test]
fn default_values_are_omitted_and_restored() {
    let zero = Row {
        flag: false,
        small: 0,
        signed: 0,
        big: 0,
        unsigned: 0,
        huge: 0,
        ratio: 0.0,
        precise: 0.0,
        letter: '\0',
        name: String::new(),
        color: Color::Red,
        inner: Inner { id: 0 },
        maybe: None,
        wide: 0,
    };
    let reference = ProstRow {
        letter: "\0".into(),
        inner: Some(ProstInner { id: 0 }),
        ..ProstRow::default()
    };
    let bytes = to_vec(&zero).unwrap();
    assert_eq!(bytes, reference.encode_to_vec());
    assert_eq!(from_slice::<Row>(&bytes).unwrap(), zero);
}

#[test]
fn unknown_fields_are_skipped_and_out_of_range_values_rejected() {
    #[derive(Deserialize, Debug, PartialEq)]
    struct Narrow {
        flag: bool,
        small: u8,
    }
    let bytes = prost_row().encode_to_vec();
    let error = from_slice::<Narrow>(&bytes).unwrap_err();
    assert!(error.to_string().contains("small"), "{error}");

    let mut message = prost_row();
    message.small = 200;
    assert_eq!(
        from_slice::<Narrow>(&message.encode_to_vec()).unwrap(),
        Narrow {
            flag: true,
            small: 200
        }
    );
}

#[test]
fn malformed_input_is_an_error() {
    assert!(from_slice::<Row>(&[0x52, 0xff]).is_err());
    assert!(from_slice::<Row>(&[0x08]).is_err());
    assert!(from_slice::<Row>(&[0x3d, 0x00]).is_err());
    assert!(from_slice::<Inner>(&[0x0a, 0x00]).is_err());
}

#[test]
fn shapes_protobuf_messages_cannot_hold_are_errors() {
    #[derive(Serialize)]
    struct Seq {
        items: Vec<u32>,
    }
    assert!(to_vec(&Seq { items: vec![1] }).is_err());
    assert!(to_vec(&5u32).is_err());
    assert!(to_vec(&[Inner { id: 1 }]).is_err());
}
