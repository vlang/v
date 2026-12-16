module mqtt

import time

fn test_variable_int_roundtrip() {
	for n in [u32(0), 127, 128, 16383, 16384, 2097151, 2097152, 268435455] {
		encoded := encode_variable_int(n)
		mut r := new_packet_reader(encoded)
		decoded := r.read_variable_int() or { panic(err) }
		assert decoded == n, '${n}'
		assert r.remaining() == 0
	}
}

fn test_golden_connect_v311() {
	p := Packet(Connect{
		options: ConnectOptions{
			client_id:  'test'
			keep_alive: 60 * time.second
		}
	})
	got := p.encode(.v3_1_1) or { panic(err) }
	expected := [u8(0x10), 0x10, 0x00, 0x04, 0x4d, 0x51, 0x54, 0x54, 0x04, 0x02, 0x00, 0x3c, 0x00,
		0x04, 0x74, 0x65, 0x73, 0x74]
	assert got == expected
	decoded := decode(got) or { panic(err) }
	connect := decoded as Connect
	assert connect.options.client_id == 'test'
	assert connect.options.keep_alive == 60 * time.second
	assert connect.options.clean_start
}

fn test_connect_with_credentials_and_will() {
	options := ConnectOptions{
		client_id:      'dev-1'
		version:        .v5_0
		clean_start:    false
		keep_alive:     30 * time.second
		username:       'user'
		password:       'secret'
		session_expiry: 120 * time.second
		will:           Will{
			topic:   'devices/dev-1/status'
			payload: 'offline'.bytes()
			qos:     .at_least_once
			retain:  true
			delay:   5 * time.second
		}
		properties:     [user_property('source', 'test')]
	}
	got := Packet(Connect{
		options: options
	}).encode(.v5_0) or { panic(err) }
	decoded := decode(got) or { panic(err) }
	connect := decoded as Connect
	assert connect.options.client_id == 'dev-1'
	assert connect.options.version == .v5_0
	assert !connect.options.clean_start
	assert connect.options.username == 'user'
	assert connect.options.password == 'secret'
	assert connect.options.session_expiry == 120 * time.second
	assert decoded.encode(.v5_0)! == got
	assert connect.options.properties.len == 2
	assert connect.options.properties.any(it.id == .user_property)
	assert connect.options.properties.any(it.id == .session_expiry_interval)
	will := connect.options.will or { panic('missing will') }
	assert will.topic == 'devices/dev-1/status'
	assert will.payload == 'offline'.bytes()
	assert will.qos == .at_least_once
	assert will.retain
	assert will.delay == 5 * time.second
}

fn test_publish_roundtrip() {
	for qos in [QoS.at_most_once, .at_least_once, .exactly_once] {
		p := Packet(Publish{
			topic:     'sensors/temperature'
			payload:   '21.5'.bytes()
			qos:       qos
			packet_id: if qos == .at_most_once { u16(0) } else { u16(7) }
			retain:    true
		})
		got := p.encode(.v3_1_1) or { panic(err) }
		decoded := decode(got) or { panic(err) }
		msg := decoded as Publish
		assert msg.topic == 'sensors/temperature'
		assert msg.payload == '21.5'.bytes()
		assert msg.qos == qos
		assert msg.retain
		assert msg.packet_id == if qos == .at_most_once { u16(0) } else { u16(7) }
	}
}

fn test_publish_v5_properties() {
	p := Packet(Publish{
		topic:      'a/b'
		payload:    [u8(0), 1, 2]
		qos:        .at_least_once
		packet_id:  3
		properties: [user_property('k', 'v'), subscription_identifier_property(9)]
	})
	got := p.encode(.v5_0) or { panic(err) }
	decoded := decode_with_version(got, .v5_0) or { panic(err) }
	msg := decoded as Publish
	assert msg.payload == [u8(0), 1, 2]
	assert msg.properties.len == 2
	assert msg.properties[0].id == .user_property
	assert msg.properties[1].id == .subscription_identifier
	assert msg.properties[1].value as u32 == 9
}

fn test_qos_ack_roundtrip() {
	acks := [Packet(PubAck{
		packet_id: 4
	}), Packet(PubRec{
		packet_id: 5
	}), Packet(PubRel{
		packet_id: 6
	}), Packet(PubComp{
		packet_id: 7
	})]
	expected_ids := [u16(4), 5, 6, 7]
	for i, ack in acks {
		got := ack.encode(.v3_1_1) or { panic(err) }
		decoded := decode(got) or { panic(err) }
		assert decoded.packet_type() == ack.packet_type()
		id := match decoded {
			PubAck { decoded.packet_id }
			PubRec { decoded.packet_id }
			PubRel { decoded.packet_id }
			PubComp { decoded.packet_id }
			else { u16(0) }
		}
		assert id == expected_ids[i]
	}
}

fn test_qos_ack_v5_reason_code() {
	p := Packet(PubAck{
		packet_id:   4
		reason_code: 0x10
		properties:  [user_property('why', 'no matching subscribers')]
	})
	got := p.encode(.v5_0) or { panic(err) }
	decoded := decode_with_version(got, .v5_0) or { panic(err) }
	ack := decoded as PubAck
	assert ack.packet_id == 4
	assert ack.reason_code == 0x10
	assert ack.properties.len == 1
}

fn test_subscribe_and_suback() {
	sub := Packet(Subscribe{
		packet_id:     11
		subscriptions: [
			Subscription{
				filter: 'building/+/temperature'
				qos:    .exactly_once
			},
			Subscription{
				filter:              'alarm/#'
				qos:                 .at_least_once
				no_local:            true
				retain_as_published: true
				retain_handling:     2
			},
		]
	})
	if _ := sub.encode(.v3_1_1) {
		assert false, 'MQTT 3.1.1 must reject MQTT 5 subscription flags'
	}
	got := sub.encode(.v5_0)!
	decoded := decode_with_version(got, .v5_0)!
	s := decoded as Subscribe
	assert s.packet_id == 11
	assert s.subscriptions.len == 2
	assert s.subscriptions[0].filter == 'building/+/temperature'
	assert s.subscriptions[0].qos == .exactly_once
	assert s.subscriptions[1].no_local
	assert s.subscriptions[1].retain_as_published
	assert s.subscriptions[1].retain_handling == 2

	ack := Packet(SubAck{
		packet_id:    11
		reason_codes: [u8(2), 0x80]
	})
	ack_bytes := ack.encode(.v3_1_1) or { panic(err) }
	ack_decoded := decode(ack_bytes) or { panic(err) }
	sa := ack_decoded as SubAck
	assert sa.packet_id == 11
	assert sa.reason_codes == [u8(2), 0x80]
}

fn test_unsubscribe_and_unsuback() {
	unsub := Packet(Unsubscribe{
		packet_id: 12
		filters:   ['a/b', 'c/#']
	})
	got := unsub.encode(.v3_1_1) or { panic(err) }
	decoded := decode(got) or { panic(err) }
	u := decoded as Unsubscribe
	assert u.packet_id == 12
	assert u.filters == ['a/b', 'c/#']

	ack := Packet(UnsubAck{
		packet_id:    12
		reason_codes: [u8(0), 0x11]
	})
	ack_bytes := ack.encode(.v5_0) or { panic(err) }
	ack_decoded := decode_with_version(ack_bytes, .v5_0) or { panic(err) }
	ua := ack_decoded as UnsubAck
	assert ua.packet_id == 12
	assert ua.reason_codes == [u8(0), 0x11]
}

fn test_ping_and_disconnect() {
	ping := Packet(PingReq{}).encode(.v3_1_1) or { panic(err) }
	assert ping == [u8(0xc0), 0x00]
	assert decode([u8(0xd0), 0x00]) or { panic(err) } is PingResp

	disconnect := Packet(Disconnect{
		reason_code: 0x8e
		properties:  [user_property('k', 'v')]
	}).encode(.v5_0) or { panic(err) }
	decoded := decode_with_version(disconnect, .v5_0) or { panic(err) }
	d := decoded as Disconnect
	assert d.reason_code == 0x8e
	assert d.properties.len == 1
}

fn decode_error(data []u8) string {
	decode(data) or { return err.msg() }
	return 'no error'
}

fn test_malformed_packets_are_rejected() {
	// A CONNECT header that promises more bytes than are present.
	assert decode_error([u8(0x10), 0x05, 0x00]) != 'no error'
	// Packet type 0 does not exist.
	assert decode_error([u8(0x00), 0x00]) != 'no error'
	// PINGREQ with a payload.
	assert decode_error([u8(0xc0), 0x01, 0x00]) != 'no error'
	// PUBREL with the wrong reserved flags.
	assert decode_error([u8(0x60), 0x02, 0x00, 0x01]) != 'no error'
	// A PUBLISH topic that is not valid UTF-8.
	assert decode_error([u8(0x30), 0x06, 0x00, 0x02, 0xff, 0xfe, 0x68, 0x69]) != 'no error'
	// A PUBLISH topic containing U+0000.
	assert decode_error([u8(0x30), 0x06, 0x00, 0x02, 0x00, 0x61, 0x68, 0x69]) != 'no error'
}

fn test_remaining_length_must_match() {
	// PINGREQ declares two remaining bytes but carries none.
	assert decode_error([u8(0xc0), 0x02]) != 'no error'
	// A truncated variable byte integer (continuation bit set on the last byte).
	assert decode_error([u8(0x30), 0x80]) != 'no error'
}

fn test_binary_property_roundtrip_and_invalid_types() ! {
	raw := [u8(0), 0xff, 1].bytestr()
	props := [Property{ id: .correlation_data, value: PropertyValue(raw) }]
	mut r := new_packet_reader(encode_properties(props)!)
	decoded := decode_properties(mut r)!
	assert decoded[0].value as string == raw
	if _ := encode_properties([Property{ id: .server_keep_alive, value: PropertyValue(raw) }]) {
		assert false, 'accepted wrong wire type'
	}
	if _ := Packet(Publish{ topic: 'x'.repeat(65536) }).encode(.v3_1_1) {
		assert false, 'wrapped string length'
	}
	if _ := decode([u8(0x82), 6, 0, 1, 0, 1, 97, 4]) {
		assert false, 'accepted MQTT 5 subscription options under 3.1.1'
	}
}
