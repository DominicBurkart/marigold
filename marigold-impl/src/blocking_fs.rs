use std::io::{Error, Read, Write};
use std::path::Path;
use std::pin::Pin;
use std::task::{Context, Poll};
use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};

/// Implemented for every path type on targets with a host file system, and for none on
/// WebAssembly without WASI or Emscripten, so that a program which reads a file does not
/// build there.
#[diagnostic::on_unimplemented(
    message = "marigold: `read_file` needs `fs.read`, which this target does not provide"
)]
pub trait HostReads {}

/// [`HostReads`], for writing.
#[diagnostic::on_unimplemented(
    message = "marigold: `write_file` needs `fs.write`, which this target does not provide"
)]
pub trait HostWrites {}

#[cfg(not(all(
    target_family = "wasm",
    not(any(target_os = "wasi", target_os = "emscripten"))
)))]
impl<T: ?Sized> HostReads for T {}

#[cfg(not(all(
    target_family = "wasm",
    not(any(target_os = "wasi", target_os = "emscripten"))
)))]
impl<T: ?Sized> HostWrites for T {}

#[derive(Debug)]
pub struct File(std::fs::File);

impl File {
    pub async fn open(path: impl AsRef<Path> + HostReads) -> Result<File, Error> {
        std::fs::File::open(path).map(File)
    }

    pub async fn create(path: impl AsRef<Path> + HostWrites) -> Result<File, Error> {
        std::fs::File::create(path).map(File)
    }
}

pub async fn create_dir_all(path: impl AsRef<Path> + HostWrites) -> Result<(), Error> {
    std::fs::create_dir_all(path)
}

impl AsyncRead for File {
    fn poll_read(
        mut self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<Result<(), Error>> {
        let read = self.0.read(buf.initialize_unfilled());
        Poll::Ready(read.map(|n| buf.advance(n)))
    }
}

impl AsyncWrite for File {
    fn poll_write(
        mut self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<Result<usize, Error>> {
        Poll::Ready(self.0.write(buf))
    }

    fn poll_flush(mut self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<Result<(), Error>> {
        Poll::Ready(self.0.flush())
    }

    fn poll_shutdown(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Result<(), Error>> {
        self.poll_flush(cx)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use proptest::prelude::*;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    fn scratch(name: &str) -> std::path::PathBuf {
        crate::test_scratch_dir().join(format!("marigold_blocking_fs_{name}"))
    }

    async fn round_trip(path: &Path, contents: &[u8]) -> Vec<u8> {
        let mut file = File::create(path).await.unwrap();
        file.write_all(contents).await.unwrap();
        file.shutdown().await.unwrap();
        drop(file);
        let mut read = Vec::new();
        File::open(path)
            .await
            .unwrap()
            .read_to_end(&mut read)
            .await
            .unwrap();
        std::fs::remove_file(path).unwrap();
        read
    }

    #[tokio::test]
    async fn writes_then_reads_back_more_than_one_buffer() {
        let contents: Vec<u8> = (0..100_000u32).map(|i| (i % 251) as u8).collect();
        assert_eq!(round_trip(&scratch("large"), &contents).await, contents);
    }

    #[tokio::test]
    async fn an_empty_file_reads_as_empty() {
        assert!(round_trip(&scratch("empty"), b"").await.is_empty());
    }

    #[tokio::test]
    async fn create_dir_all_makes_missing_parents() {
        let root = scratch("dirs");
        create_dir_all(root.join("a/b")).await.unwrap();
        assert!(root.join("a/b").is_dir());
        std::fs::remove_dir_all(root).unwrap();
    }

    #[tokio::test]
    async fn opening_a_missing_file_is_not_found() {
        let error = File::open(scratch("missing")).await.unwrap_err();
        assert_eq!(error.kind(), std::io::ErrorKind::NotFound);
    }

    proptest! {
        #![proptest_config(ProptestConfig {
            cases: 32,
            failure_persistence: None,
            ..ProptestConfig::default()
        })]
        #[test]
        fn any_bytes_round_trip(contents in proptest::collection::vec(any::<u8>(), 0..4096)) {
            let read = tokio::runtime::Builder::new_current_thread()
                .build()
                .unwrap()
                .block_on(round_trip(&scratch("prop"), &contents));
            prop_assert_eq!(read, contents);
        }
    }
}
