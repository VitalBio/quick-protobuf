use pb_rs::{types::FileDescriptor, ConfigBuilder};
use std::path::PathBuf;

fn main() {
    let schema = PathBuf::from("tests/proto3/roundtrip.proto");
    println!("cargo:rerun-if-changed={}", schema.display());

    let out_dir = PathBuf::from(std::env::var_os("OUT_DIR").expect("missing OUT_DIR"));
    let configs = ConfigBuilder::new(&[schema], None, Some(&out_dir), &[])
        .expect("configure proto3 test schema")
        .headers(false)
        .build();
    FileDescriptor::run(&configs).expect("generate Rust for proto3 test schema");
}
