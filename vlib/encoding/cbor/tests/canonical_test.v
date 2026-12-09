// Canonical encoding (RFC 8949 §4.2.1, "core deterministic encoding"):
// map keys are sorted by length-first lexicographic order of their
// encoded forms. Used for hashable / signable payloads.
module main

import encoding.cbor

const unsorted_text_key_map = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'e'
			})
			value: cbor.Value(cbor.Text{
				value: 'E'
			})
		},
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'b'
			})
			value: cbor.Value(cbor.Text{
				value: 'B'
			})
		},
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'd'
			})
			value: cbor.Value(cbor.Text{
				value: 'D'
			})
		},
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'a'
			})
			value: cbor.Value(cbor.Text{
				value: 'A'
			})
		},
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'c'
			})
			value: cbor.Value(cbor.Text{
				value: 'C'
			})
		},
	]
})

const canonical_text_key_order_data = [u8(0xa5), 0x61, 0x61, 0x61, 0x41, 0x61, 0x62, 0x61, 0x42,
	0x61, 0x63, 0x61, 0x43, 0x61, 0x64, 0x61, 0x44, 0x61, 0x65, 0x61, 0x45]!

// The test only reads this view of the static byte array.
const canonical_text_key_order_wire = unsafe { (&canonical_text_key_order_data[0]).vbytes(canonical_text_key_order_data.len) }

fn test_canonical_sorts_text_keys() {
	// Canonical output orders the fixture keys "a", "b", "c", "d", "e".
	got := cbor.encode_value(unsorted_text_key_map, cbor.EncodeOpts{
		canonical:   true
		initial_cap: canonical_text_key_order_wire.len
	})!
	assert got == canonical_text_key_order_wire, 'canonical: got ${got.hex()}, want ${canonical_text_key_order_wire.hex()}'
}

const mixed_length_key_map = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'aa'
			})
			value: cbor.Value(cbor.new_uint(2))
		},
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'a'
			})
			value: cbor.Value(cbor.new_uint(1))
		},
	]
})

const canonical_length_first_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x62, 0x61, 0x61, 0x02]!

// The test only reads this view of the static byte array.
const canonical_length_first_wire = unsafe { (&canonical_length_first_data[0]).vbytes(canonical_length_first_data.len) }

fn test_canonical_length_first_then_lex() {
	// Length-first ordering: shorter keys first.
	// {"a": 1, "aa": 2}  →  short before long.
	got := cbor.encode_value(mixed_length_key_map, cbor.EncodeOpts{
		canonical:   true
		initial_cap: canonical_length_first_wire.len
	})!
	// Encoded keys "a"=0x6161 (2 bytes), "aa"=0x626161 (3 bytes).
	// Length-first: "a" first, then "aa".
	// Result: a2 61 61 01 62 61 61 02
	assert got == canonical_length_first_wire, 'length-first: got ${got.hex()}'
}

const self_described_zero_data = [u8(0xd9), 0xd9, 0xf7, 0x00]!

// The test only reads this view of the static byte array.
const self_described_zero_wire = unsafe { (&self_described_zero_data[0]).vbytes(self_described_zero_data.len) }

fn test_self_describe_prefix() {
	bytes := cbor.encode[u64](u64(0), cbor.EncodeOpts{ self_describe: true, initial_cap: self_described_zero_wire.len })!
	// Magic prefix: d9 d9 f7 then 0x00.
	assert bytes == self_described_zero_wire
}

// ---------------------------------------------------------------------
// Struct-as-map canonical encoding: declaration order MUST NOT leak
// into the wire form when canonical mode is on. Otherwise hash- or
// signature-based payloads (COSE, CWT, DAG-CBOR) lose stability across
// V versions whenever a field is added or reordered in source.
// ---------------------------------------------------------------------

struct OutOfOrder {
	zeta  int
	alpha int
	mid   int
}

const canonical_struct_data = [u8(0xa3), 0x63, 0x6d, 0x69, 0x64, 0x03, 0x64, 0x7a, 0x65, 0x74,
	0x61, 0x01, 0x65, 0x61, 0x6c, 0x70, 0x68, 0x61, 0x02]!

// The test only reads this view of the static byte array.
const canonical_struct_wire = unsafe { (&canonical_struct_data[0]).vbytes(canonical_struct_data.len) }

fn test_canonical_struct_sorts_keys_by_encoded_form() {
	v := OutOfOrder{
		zeta:  1
		alpha: 2
		mid:   3
	}
	got := cbor.encode[OutOfOrder](v, cbor.EncodeOpts{
		canonical:   true
		initial_cap: canonical_struct_wire.len
	})!
	// Length-first lex on encoded keys: "mid" (4B) < "zeta" (5B) < "alpha" (6B).
	// a3 636d6964 03 647a657461 01 65616c706861 02
	assert got == canonical_struct_wire, 'declaration order leaked: got ${got.hex()}'
}

const declaration_order_struct_data = [u8(0xa3), 0x64, 0x7a, 0x65, 0x74, 0x61, 0x01, 0x65, 0x61,
	0x6c, 0x70, 0x68, 0x61, 0x02, 0x63, 0x6d, 0x69, 0x64, 0x03]!

// The test only reads this view of the static byte array.
const declaration_order_struct_wire = unsafe { (&declaration_order_struct_data[0]).vbytes(declaration_order_struct_data.len) }

fn test_canonical_struct_preserves_declaration_order_when_off() {
	// Default (non-canonical) keeps source order — important for human
	// inspection and matches the documented permissive behaviour.
	v := OutOfOrder{
		zeta:  1
		alpha: 2
		mid:   3
	}
	got := cbor.encode[OutOfOrder](v, cbor.EncodeOpts{ initial_cap: declaration_order_struct_wire.len })!
	// a3 647a657461 01 65616c706861 02 636d6964 03
	assert got == declaration_order_struct_wire, 'non-canonical reorder: got ${got.hex()}'
}
