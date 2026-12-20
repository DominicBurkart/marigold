#[cfg(target_family = "wasm")]
use crate::blocking_fs as fs;
use std::io::Error;
use std::pin::Pin;
#[cfg(not(target_family = "wasm"))]
use tokio::fs;

#[derive(Debug)]
enum WriteTarget {
    File(Pin<Box<fs::File>>),
    #[allow(clippy::box_collection)]
    Vector(Pin<Box<Vec<u8>>>),
}

#[derive(Debug)]
pub struct Writer {
    inner: WriteTarget,
}

impl Writer {
    pub fn file(f: fs::File) -> Self {
        Writer {
            inner: WriteTarget::File(Box::pin(f)),
        }
    }

    pub fn vector() -> Self {
        Writer {
            inner: WriteTarget::Vector(Box::pin(Vec::new())),
        }
    }
}

impl tokio::io::AsyncWrite for Writer {
    fn poll_write(
        mut self: Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
        buf: &[u8],
    ) -> core::task::Poll<Result<usize, Error>> {
        match &mut self.inner {
            WriteTarget::File(f) => f.as_mut().as_mut().poll_write(cx, buf),
            WriteTarget::Vector(v) => v.as_mut().as_mut().poll_write(cx, buf),
        }
    }

    fn poll_flush(
        mut self: Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Result<(), Error>> {
        match &mut self.inner {
            WriteTarget::File(f) => f.as_mut().as_mut().poll_flush(cx),
            WriteTarget::Vector(v) => v.as_mut().as_mut().poll_flush(cx),
        }
    }

    fn poll_shutdown(
        mut self: Pin<&mut Self>,
        cx: &mut core::task::Context<'_>,
    ) -> core::task::Poll<Result<(), Error>> {
        match &mut self.inner {
            WriteTarget::File(f) => f.as_mut().as_mut().poll_shutdown(cx),
            WriteTarget::Vector(v) => v.as_mut().as_mut().poll_shutdown(cx),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::io::AsyncWriteExt;

    #[tokio::test]
    async fn vector_writer_write_flush_shutdown() {
        let mut writer = Writer::vector();
        writer.write_all(b"hello, world").await.unwrap();
        writer.flush().await.unwrap();
        writer.shutdown().await.unwrap();
    }

    #[tokio::test]
    async fn vector_writer_empty_write() {
        let mut writer = Writer::vector();
        writer.write_all(b"").await.unwrap();
        writer.flush().await.unwrap();
        writer.shutdown().await.unwrap();
    }

    #[tokio::test]
    async fn file_writer_write_flush_shutdown() {
        let path = crate::test_scratch_dir().join("marigold_writer_test.bin");
        let file = fs::File::create(&path).await.unwrap();
        let mut writer = Writer::file(file);
        writer.write_all(b"test content").await.unwrap();
        writer.flush().await.unwrap();
        writer.shutdown().await.unwrap();
        drop(writer);
        let content = std::fs::read(&path).unwrap();
        assert_eq!(content, b"test content");
        let _ = std::fs::remove_file(&path);
    }

    #[tokio::test]
    async fn file_writer_multiple_writes() {
        let path = crate::test_scratch_dir().join("marigold_writer_multi_test.bin");
        let file = fs::File::create(&path).await.unwrap();
        let mut writer = Writer::file(file);
        writer.write_all(b"part1").await.unwrap();
        writer.write_all(b"part2").await.unwrap();
        writer.flush().await.unwrap();
        writer.shutdown().await.unwrap();
        drop(writer);
        let content = std::fs::read(&path).unwrap();
        assert_eq!(content, b"part1part2");
        let _ = std::fs::remove_file(&path);
    }
}
