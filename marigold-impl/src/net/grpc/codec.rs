//! A tonic codec that moves whole messages as bytes, so that a message which does not
//! decode is reported where it is used instead of breaking the framing layer.

use tonic::codec::{Codec, DecodeBuf, Decoder, EncodeBuf, Encoder};
use tonic::codegen::Bytes;
use tonic::Status;

use bytes::{Buf, BufMut};

#[derive(Clone, Copy, Default)]
pub(super) struct RawCodec;

impl Codec for RawCodec {
    type Encode = Bytes;
    type Decode = Bytes;
    type Encoder = RawCodec;
    type Decoder = RawCodec;

    fn encoder(&mut self) -> RawCodec {
        RawCodec
    }

    fn decoder(&mut self) -> RawCodec {
        RawCodec
    }
}

impl Encoder for RawCodec {
    type Item = Bytes;
    type Error = Status;

    fn encode(&mut self, item: Bytes, dst: &mut EncodeBuf<'_>) -> Result<(), Status> {
        dst.put(item);
        Ok(())
    }
}

impl Decoder for RawCodec {
    type Item = Bytes;
    type Error = Status;

    fn decode(&mut self, src: &mut DecodeBuf<'_>) -> Result<Option<Bytes>, Status> {
        Ok(Some(src.copy_to_bytes(src.remaining())))
    }
}

/// [`RawCodec`] for a request stream that can be given up: encoding `None` fails, which
/// resets the call.
#[derive(Clone, Copy, Default)]
pub(super) struct AbortableCodec;

impl Codec for AbortableCodec {
    type Encode = Option<Bytes>;
    type Decode = Bytes;
    type Encoder = AbortableCodec;
    type Decoder = RawCodec;

    fn encoder(&mut self) -> AbortableCodec {
        AbortableCodec
    }

    fn decoder(&mut self) -> RawCodec {
        RawCodec
    }
}

impl Encoder for AbortableCodec {
    type Item = Option<Bytes>;
    type Error = Status;

    fn encode(&mut self, item: Option<Bytes>, buf: &mut EncodeBuf<'_>) -> Result<(), Status> {
        let message = item.ok_or_else(|| Status::cancelled("the request stream was given up"))?;
        RawCodec.encode(message, buf)
    }
}
