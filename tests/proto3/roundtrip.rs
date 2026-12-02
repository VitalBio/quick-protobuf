use quick_protobuf::{deserialize_from_slice, serialize_into_slice, MessageWrite};

mod roundtrip {
    #![allow(unused_imports)]
    include!(concat!(env!("OUT_DIR"), "/roundtrip.rs"));
}

use roundtrip::{Child, Sample, State};

fn assert_round_trip(message: Sample, expected_wire: &[u8]) {
    assert_eq!(message.get_size(), expected_wire.len());

    let mut wire = vec![0xff; expected_wire.len()];
    serialize_into_slice(&message, &mut wire).unwrap();
    assert_eq!(wire, expected_wire);
    assert_eq!(
        deserialize_from_slice::<Sample>(&wire, false).unwrap(),
        message
    );
}

#[test]
fn absent_optionals_stay_absent() {
    let absent = Sample::default();

    let implicit_defaults = [
        0x10, 0x00, // implicit_count
        0x55, 0x00, 0x00, 0x00, 0x00, // implicit_flags
        0x58, 0x00, // implicit_enabled
        0x62, 0x00, // implicit_label
        0x6a, 0x00, // implicit_payload
        0x70, 0x00, // implicit_state
    ];
    assert_eq!(
        deserialize_from_slice::<Sample>(&implicit_defaults, false).unwrap(),
        absent
    );
    assert_round_trip(absent, &[]);
}

#[test]
fn present_defaults_keep_their_tags() {
    let message = Sample {
        count: Some(0),
        implicit_count: 0,
        flags: Some(0),
        enabled: Some(false),
        label: Some(Default::default()),
        payload: Some(Default::default()),
        state: Some(State::IDLE),
        child: Some(Child::default()),
        explicit_child: Some(Child::default()),
        implicit_flags: 0,
        implicit_enabled: false,
        implicit_label: Default::default(),
        implicit_payload: Default::default(),
        implicit_state: State::IDLE,
    };

    let expected_wire = [
        0x08, 0x00, // count
        0x1d, 0x00, 0x00, 0x00, 0x00, // flags
        0x20, 0x00, // enabled
        0x2a, 0x00, // label
        0x32, 0x00, // payload
        0x38, 0x00, // state
        0x42, 0x00, // child
        0x4a, 0x00, // explicit_child
    ];
    assert_round_trip(message, &expected_wire);
}

#[test]
fn non_default_values_round_trip() {
    let message = Sample {
        count: Some(150),
        implicit_count: 150,
        flags: Some(1),
        enabled: Some(true),
        label: Some("ok".parse().unwrap()),
        payload: Some(heapless::Vec::from_slice(&[0xff]).unwrap()),
        state: Some(State::ACTIVE),
        child: Some(Child { id: 3 }),
        explicit_child: Some(Child { id: 3 }),
        implicit_flags: 1,
        implicit_enabled: true,
        implicit_label: "ok".parse().unwrap(),
        implicit_payload: heapless::Vec::from_slice(&[0xff]).unwrap(),
        implicit_state: State::ACTIVE,
    };

    let expected_wire = [
        0x08, 0x96, 0x01, // count
        0x10, 0x96, 0x01, // implicit_count
        0x1d, 0x01, 0x00, 0x00, 0x00, // flags
        0x20, 0x01, // enabled
        0x2a, 0x02, b'o', b'k', // label
        0x32, 0x01, 0xff, // payload
        0x38, 0x01, // state
        0x42, 0x02, 0x08, 0x03, // child
        0x4a, 0x02, 0x08, 0x03, // explicit_child
        0x55, 0x01, 0x00, 0x00, 0x00, // implicit_flags
        0x58, 0x01, // implicit_enabled
        0x62, 0x02, b'o', b'k', // implicit_label
        0x6a, 0x01, 0xff, // implicit_payload
        0x70, 0x01, // implicit_state
    ];
    assert_round_trip(message, &expected_wire);
}
