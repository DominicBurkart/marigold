//! Generates the reference gRPC client for the interop tests from their `.proto` file, with
//! `protox` in place of `protoc`.

fn main() {
    println!("cargo:rerun-if-changed=proto");
    #[cfg(feature = "net-grpc")]
    {
        let descriptors = protox::compile(["proto/interop.proto"], ["proto"])
            .expect("could not parse the interop .proto file");
        tonic_prost_build::configure()
            .compile_fds(descriptors)
            .expect("could not generate the interop gRPC code");
    }
}
