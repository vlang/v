import json2

// No definition is available to C. Instantiating either serializer for the
// skipped field fails at compile time, even if a runtime guard skips the call.
struct C.OpaqueHandle {}

struct Packet {
	id     int
	handle &C.OpaqueHandle = unsafe { nil } @[skip]
}

struct Envelope {
	Packet
	handle2 &C.OpaqueHandle = unsafe { nil } @[skip]
}

fn test_skipped_opaque_fields_do_not_instantiate_serializers() ! {
	packet := Packet{ id: 1 }
	assert json2.encode(packet) == '{"id":1}'
	decoded := json2.decode[Packet]('{"handle":0,"id":2}')!
	assert decoded.id == 2
	envelope := Envelope{ Packet: packet }
	assert json2.encode(envelope) == '{"id":1}'
	nested := json2.decode[Envelope]('{"handle2":0,"id":3}')!
	assert nested.id == 3
}
