module main

import encoding.cbor

const zero_uint_wire = [u8(0x00)]

fn test_smoke_uint() {
	out := cbor.encode[u64](u64(0), cbor.EncodeOpts{ initial_cap: zero_uint_wire.len })!
	assert out == zero_uint_wire
}
