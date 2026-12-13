module main

import encoding.cbor

const zero_uint_data = [u8(0x00)]!

// The tests only read this view of the static byte array.
const zero_uint_wire = unsafe { (&zero_uint_data[0]).vbytes(zero_uint_data.len) }

fn test_smoke_uint() {
	out := cbor.encode[u64](u64(0), cbor.EncodeOpts{ initial_cap: zero_uint_wire.len })!
	assert out == zero_uint_wire
}
