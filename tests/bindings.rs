// Compile the complete binding set during the transition to the new wire hashes.
#![allow(dead_code, unused_imports)]
#[path = "../../../crates/stateful-child/src/generated.rs"]
mod child;
#[path = "../../../crates/draft/src/generated.rs"]
mod draft;
#[path = "../../../crates/stateful-parent/src/generated.rs"]
mod parent;
#[path = "../../../crates/redactor/src/generated.rs"]
mod redactor;
#[path = "../../../crates/cos-sdk/src/protocols/generated/mod.rs"]
mod sdk;
#[path = "../../../crates/cos-store/src/generated.rs"]
mod store;
#[path = "../../../crates/mem-stream/src/generated.rs"]
mod stream;
#[path = "../../../crates/substrate-abi/src/generated.rs"]
mod substrate;
#[path = "../../../crates/substrate-sdk/src/generated.rs"]
mod substrate_sdk;
#[path = "../../../crates/fair-worker/src/generated.rs"]
mod worker;

#[test]
fn wire_vectors() {
    assert_eq!(
        sdk::BYTE_SINK_SCHEMA_HASH.0,
        0xc7e3814fc6c6bfce4df51cd8eaeed9e3
    );
    assert_eq!(
        sdk::BYTE_SOURCE_SCHEMA_HASH.0,
        0xda23acb5823cdfd02c145824b53aebb5
    );
    assert_eq!(sdk::IMAGE_SCHEMA_HASH.0, 0xd185830b12aa67d998b87ec44a97fa9b);
    assert_eq!(
        substrate_sdk::SELF_CONTROL_SCHEMA_HASH,
        substrate::SELF_CONTROL_SCHEMA_HASH
    );
    let mut buf = [0; 8];
    let dims = sdk::Dimensions {
        width: 640,
        height: 480,
    };
    dims.encode(&mut cos_abi::WireWriter::new(&mut buf))
        .unwrap();
    assert_eq!(buf, [128, 2, 0, 0, 224, 1, 0, 0]);
    assert_eq!(
        sdk::ImageFormat::decode(&mut cos_abi::WireReader::new(&buf)),
        Err(cos_abi::IpcError::InvalidArg)
    );
}
