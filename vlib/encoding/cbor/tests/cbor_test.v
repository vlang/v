// Canonical encoding (RFC 8949 §4.2.1, "core deterministic encoding"):
// map keys are sorted by length-first lexicographic order of their
// encoded forms. Used for hashable / signable payloads.
module main

import encoding.cbor
import math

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

// Real-world conformance: drives CBOR-Web-Token (RFC 8392) and COSE
// (RFC 8152) sample structures. These are the canonical CBOR payloads
// used by IoT auth, OAuth 2.0 PoP, and EAT (RFC 9711). They exercise
// canonical encoding, signed/MAC/COSE_Sign1 structures, and standard
// claim-set integer keys.

@[inline]
fn borrow_cose_wire(wire string) []u8 {
	// These fixtures are static string literals that the codec only reads.
	return unsafe { wire.str.vbytes(wire.len) }
}

fn b_eq(a []u8, b []u8) bool {
	if a.len != b.len {
		return false
	}
	for i in 0 .. a.len {
		if a[i] != b[i] {
			return false
		}
	}
	return true
}

// --------------------------------------------------------------------
// RFC 8392 §A.1 — Example CWT Claims Set
//
//   {
//     1: "coap://as.example.com",  // iss
//     2: "erikw",                   // sub
//     3: "coap://light.example.com",// aud
//     4: 1444064944,                // exp
//     5: 1443944944,                // nbf
//     6: 1443944944,                // iat
//     7: h'0b71'                    // cti
//   }
const a1_claims_bytes = '\xa7\x01\x75\x63\x6f\x61\x70\x3a\x2f\x2f\x61\x73\x2e\x65\x78\x61\x6d\x70\x6c\x65\x2e\x63\x6f\x6d\x02\x65\x65\x72\x69\x6b\x77' +
	'\x03\x78\x18\x63\x6f\x61\x70\x3a\x2f\x2f\x6c\x69\x67\x68\x74\x2e\x65\x78\x61\x6d\x70\x6c\x65\x2e\x63\x6f\x6d\x04\x1a\x56\x12\xae' +
	'\xb0\x05\x1a\x56\x10\xd9\xf0\x06\x1a\x56\x10\xd9\xf0\x07\x42\x0b\x71'

const a1_claims_wire = borrow_cose_wire(a1_claims_bytes)
const a1_cti_wire = borrow_cose_wire('\x0b\x71')

fn test_rfc8392_a1_cwt_claims_set() {
	v := cbor.decode[cbor.Value](a1_claims_wire, cbor.DecodeOpts{}) or {
		panic('decode CWT claims: ${err}')
	}
	if v !is cbor.Map {
		assert false, 'CWT claim set must decode to a Map'
		return
	}
	m := v as cbor.Map
	assert m.pairs.len == 7

	// Helper: find pair by integer key.
	mut by_key := map[u64]cbor.Value{}
	for pair in m.pairs {
		key := pair.key
		if key !is cbor.IntNum {
			assert false, 'CWT claim key must be an integer (got ${key.type_name()})'
			return
		}
		k := key as cbor.IntNum
		assert !k.negative
		by_key[k.magnitude] = pair.value
	}

	// iss / sub / aud / exp / nbf / iat / cti
	iss := by_key[1] or {
		assert false, 'missing iss'
		return
	}
	assert (iss as cbor.Text).value == 'coap://as.example.com'
	sub := by_key[2] or {
		assert false, 'missing sub'
		return
	}
	assert (sub as cbor.Text).value == 'erikw'
	aud := by_key[3] or {
		assert false, 'missing aud'
		return
	}
	assert (aud as cbor.Text).value == 'coap://light.example.com'
	exp := by_key[4] or {
		assert false, 'missing exp'
		return
	}
	exp_int := exp as cbor.IntNum
	assert !exp_int.negative && exp_int.magnitude == 1444064944
	nbf := by_key[5] or {
		assert false, 'missing nbf'
		return
	}
	nbf_int := nbf as cbor.IntNum
	assert !nbf_int.negative && nbf_int.magnitude == 1443944944
	iat := by_key[6] or {
		assert false, 'missing iat'
		return
	}
	iat_int := iat as cbor.IntNum
	assert !iat_int.negative && iat_int.magnitude == 1443944944
	cti := by_key[7] or {
		assert false, 'missing cti'
		return
	}
	cti_bs := cti as cbor.Bytes
	assert b_eq(cti_bs.data, a1_cti_wire)

	// Re-encode through the Value tree: must be byte-identical (RFC 8392
	// claim sets are already in canonical form per §7).
	out := cbor.encode_value(v, cbor.EncodeOpts{ initial_cap: a1_claims_wire.len })!
	assert out == a1_claims_wire, 'CWT round-trip mismatch'
}

// --------------------------------------------------------------------
// RFC 8392 §A.3 — COSE_Mac0-tagged CWT (tag 17 = CBOR_Tag_COSE_Mac0)
// The outer is `61(...)` = tag 61 (CWT) wrapping a COSE_Mac0 (tag 17).
// We don't validate the MAC — only the CBOR structure parses cleanly,
// the protected header is a bstr, the claim payload is a bstr containing
// the §A.1 claims, and the tag is correctly identified.
// Tag 61 (CWT) → tag 17 (COSE_Mac0) → [protected={1:5}, {}, payload, mac_tag]
// Constructed from §A.1 claims + §A.3 example MAC.
const a3_mac_bytes = '\xd8\x3d' + // CWT tag
'\xd1' + // COSE_Mac0 tag
'\x84' + // array(4)
'\x43\xa1\x01\x05' + // bstr(3): {1:5} (HMAC 256/64)
'\xa0' + // {}
'\x58\x50' + a1_claims_bytes + // bstr(80): claims
'\x48\x09\x31\x01\xef\x6d\x78\x92\x00' // bstr(8): MAC

const a3_mac_wire = borrow_cose_wire(a3_mac_bytes)

fn test_rfc8392_a3_cose_mac0_cwt() {
	v := cbor.decode[cbor.Value](a3_mac_wire, cbor.DecodeOpts{}) or {
		panic('decode CWT-Mac0: ${err}')
	}
	// Outer is tag 61 (CWT).
	if v !is cbor.Tag {
		assert false, 'expected tag 61'
		return
	}
	cwt_tag := v as cbor.Tag
	assert cwt_tag.number == 61, 'outer tag = ${cwt_tag.number}, want 61'

	// Inner is tag 17 (COSE_Mac0).
	inner := cwt_tag.content()
	if inner !is cbor.Tag {
		assert false, 'expected tag 17 inside CWT'
		return
	}
	mac0 := inner as cbor.Tag
	assert mac0.number == 17, 'inner tag = ${mac0.number}, want 17'

	// COSE_Mac0 = [protected, unprotected, payload, tag]
	body := mac0.content()
	if body !is cbor.Array {
		assert false, 'COSE_Mac0 must be array'
		return
	}
	arr := body as cbor.Array
	assert arr.elements.len == 4, 'COSE_Mac0 must have 4 elements, got ${arr.elements.len}'

	// protected is a bstr wrapping a CBOR-encoded map.
	protected_bs := arr.elements[0] as cbor.Bytes
	protected_map := cbor.decode[cbor.Value](protected_bs.data, cbor.DecodeOpts{}) or {
		panic('decode protected header: ${err}')
	}
	assert protected_map is cbor.Map

	// unprotected is an empty map.
	assert arr.elements[1] is cbor.Map
	assert (arr.elements[1] as cbor.Map).pairs.len == 0

	// payload is a bstr that decodes to the §A.1 claims set.
	payload_bs := arr.elements[2] as cbor.Bytes
	claims := cbor.decode[cbor.Value](payload_bs.data, cbor.DecodeOpts{}) or {
		panic('decode payload: ${err}')
	}
	assert claims is cbor.Map
	claims_map := claims as cbor.Map
	assert claims_map.pairs.len == 7, 'expected 7 claims, got ${claims_map.pairs.len}'

	// Round-trip: re-encode the entire structure and compare bytes.
	out := cbor.encode_value(v, cbor.EncodeOpts{ initial_cap: a3_mac_wire.len })!
	assert out == a3_mac_wire, 'CWT-Mac0 round-trip mismatch'
}

// --------------------------------------------------------------------
// RFC 8152 §C.2.1 — COSE_Sign1 single-signer ECDSA example
// 18([h'a201260300', {}, h'546869732069732074686520636f6e74656e742e',
//     h'6520bbaf2081d7e0ed0f95f76eb0733d667005f7467cec4b87b9381a6ba1ed' +
//       'e8e00df29f32a37230f39a842a54821fdd223092819d7728efb9d3a0080b75'])
//
// The fully-encoded form is published in the working group test
// vectors. We encode it from its components to validate that the
// pieces round-trip — that's the meaningful interop check (the actual
// signature isn't verified).
const es256_protected_wire = borrow_cose_wire('\xa1\x01\x26')
const sign1_payload_bytes = borrow_cose_wire('This is the content.')
const sign1_signature_bytes = borrow_cose_wire('\x8e\xb3\x3e\x4c\xa3\x1d\x1c\x46\x5a\xb0\x5a\xac\x34\xcc\x6b\x23' +
	'\xd5\x8f\xef\x5c\x08\x31\x06\xc4\xd2\x5a\x91\xae\xf0\xb0\x11\x7e' +
	'\x2a\xf9\xa2\x91\xaa\x32\xe1\x4a\xb8\x34\xdc\x56\xed\x2a\x22\x34' +
	'\x44\x54\x7e\x01\xf1\x1d\x3b\x09\x16\xe5\xa4\xc3\x45\xca\xcb\x36')

fn test_cose_sign1_structure() {
	// Tag, array, headers, and payloads occupy 94 bytes.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 94 })
	p.pack_tag(18) // COSE_Sign1
	p.pack_array_header(4)
	// protected (bstr containing {1: -7})  −7 = ECDSA w/ SHA-256
	p.pack_bytes(es256_protected_wire)
	// unprotected (empty map)
	p.pack_map_header(0)
	// payload
	p.pack_bytes(sign1_payload_bytes)
	// signature (truncated example)
	p.pack_bytes(sign1_signature_bytes)

	out := p.bytes()

	// Decode back and validate the COSE_Sign1 shape.
	v := cbor.decode[cbor.Value](out, cbor.DecodeOpts{}) or { panic('decode Sign1: ${err}') }
	tag := v as cbor.Tag
	assert tag.number == 18, 'tag = ${tag.number}, want 18 (COSE_Sign1)'

	body := tag.content() as cbor.Array
	assert body.elements.len == 4

	protected := body.elements[0] as cbor.Bytes
	hdr := cbor.decode[cbor.Value](protected.data, cbor.DecodeOpts{}) or {
		panic('decode protected: ${err}')
	}
	hdr_map := hdr as cbor.Map
	assert hdr_map.pairs.len == 1
	// alg label = 1, value = -7
	alg_key := hdr_map.pairs[0].key as cbor.IntNum
	assert !alg_key.negative && alg_key.magnitude == 1
	alg_val := hdr_map.pairs[0].value as cbor.IntNum
	assert alg_val.negative && alg_val.magnitude == 6 // -7 = -1 - 6

	payload := body.elements[2] as cbor.Bytes
	assert payload.data.bytestr() == 'This is the content.'

	// Roundtrip the whole thing through Value tree.
	rt := cbor.encode_value(v, cbor.EncodeOpts{ initial_cap: out.len })!
	assert b_eq(rt, out), 'COSE_Sign1 round-trip mismatch'
}

// --------------------------------------------------------------------
// RFC 8152 §3 — Sig_structure used as Signature Input
// Sig_structure = [context, body_protected, external_aad, payload]
// This covers canonical encoding requirements (§4.4): when computing
// the to-be-signed bytes, the structure MUST be deterministically encoded.
const sig_structure_empty_aad = []u8{}
const sig_structure_payload_bytes = borrow_cose_wire('payload bytes')

fn test_sig_structure_canonical() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true, initial_cap: 31 })
	p.pack_array_header(4)
	p.pack_text('Signature1')
	p.pack_bytes(es256_protected_wire)
	p.pack_bytes(sig_structure_empty_aad) // external_aad
	p.pack_bytes(sig_structure_payload_bytes)
	encoded := p.bytes()

	// Re-encode in canonical mode through the Value tree must be identical.
	v := cbor.decode[cbor.Value](encoded, cbor.DecodeOpts{}) or { panic(err) }
	mut p2 := cbor.new_packer(cbor.EncodeOpts{ canonical: true, initial_cap: encoded.len })
	p2.pack_value(v)!
	rt := p2.bytes()
	assert b_eq(rt, encoded), 'Sig_structure canonical round-trip differs'
}

// Generic encode[T]/decode[T] coverage. Exercises every supported V
// type family — primitives, arrays, maps, structs (with attributes),
// optional fields, enums, RawMessage, Marshaler/Unmarshaler — and
// asserts byte-exact output for at least one case per family so we
// catch silent encoding drift.

fn beq(a []u8, b []u8) bool {
	if a.len != b.len {
		return false
	}
	for i in 0 .. a.len {
		if a[i] != b[i] {
			return false
		}
	}
	return true
}

// ---------------------------------------------------------------------
// Primitive round-trips
// ---------------------------------------------------------------------

fn test_round_trip_primitives() {
	bytes_bool := cbor.encode[bool](true, cbor.EncodeOpts{ initial_cap: 1 })!
	assert cbor.decode[bool](bytes_bool, cbor.DecodeOpts{})! == true

	bytes_i32 := cbor.encode[i32](-42, cbor.EncodeOpts{ initial_cap: 2 })!
	assert cbor.decode[i32](bytes_i32, cbor.DecodeOpts{})! == -42

	bytes_u64 := cbor.encode[u64](u64(0x1234_5678_9abc_def0), cbor.EncodeOpts{ initial_cap: 9 })!
	assert cbor.decode[u64](bytes_u64, cbor.DecodeOpts{})! == 0x1234_5678_9abc_def0

	bytes_f64 := cbor.encode[f64](3.141592653589793, cbor.EncodeOpts{ initial_cap: 9 })!
	assert cbor.decode[f64](bytes_f64, cbor.DecodeOpts{})! == 3.141592653589793

	bytes_str := cbor.encode[string]('hello, 世界', cbor.EncodeOpts{ initial_cap: 14 })!
	assert cbor.decode[string](bytes_str, cbor.DecodeOpts{})! == 'hello, 世界'
}

// ---------------------------------------------------------------------
// Arrays and maps
// ---------------------------------------------------------------------

const roundtrip_int_array = [1, 2, 3, 4, 5]

fn test_array_round_trip() {
	bytes := cbor.encode[[]int](roundtrip_int_array, cbor.EncodeOpts{ initial_cap: 6 })!
	got := cbor.decode[[]int](bytes, cbor.DecodeOpts{})!
	assert got == roundtrip_int_array
}

const roundtrip_int_map = {
	'a': 1
	'b': 2
	'c': 3
}

fn test_map_round_trip() {
	bytes := cbor.encode[map[string]int](roundtrip_int_map, cbor.EncodeOpts{ initial_cap: 10 })!
	got := cbor.decode[map[string]int](bytes, cbor.DecodeOpts{})!
	for k, v in roundtrip_int_map {
		assert got[k] == v
	}
	assert got.len == roundtrip_int_map.len
}

const roundtrip_nested_map_array = [
	{
		'k': 'v1'
	},
	{
		'k': 'v2'
	},
]

fn test_nested_array_map() {
	bytes := cbor.encode[[]map[string]string](roundtrip_nested_map_array, cbor.EncodeOpts{ initial_cap: 13 })!
	got := cbor.decode[[]map[string]string](bytes, cbor.DecodeOpts{})!
	assert got.len == 2
	assert got[0]['k'] == 'v1'
	assert got[1]['k'] == 'v2'
}

// ---------------------------------------------------------------------
// Structs — attributes, optional, rename strategies
// ---------------------------------------------------------------------

struct Person {
	name string
	age  int
}

fn test_struct_basic() {
	p := Person{
		name: 'Alice'
		age:  42
	}
	// Map header, the name pair, and the age pair occupy 18 bytes.
	bytes := cbor.encode[Person](p, cbor.EncodeOpts{ initial_cap: 18 })!
	got := cbor.decode[Person](bytes, cbor.DecodeOpts{})!
	assert got.name == 'Alice'
	assert got.age == 42
}

struct WithAttrs {
	user_id  string @[cbor: 'uid']
	password string @[skip]
	internal string @[cbor: '-']
	keep     string
}

fn test_struct_attributes() {
	p := WithAttrs{
		user_id:  'u-1'
		password: 'secret'
		internal: 'hidden'
		keep:     'visible'
	}
	bytes := cbor.encode[WithAttrs](p, cbor.EncodeOpts{ initial_cap: 22 })!
	// Decode generically to inspect structure.
	v := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{})!
	assert v is cbor.Map
	assert v.get('uid') != none
	assert v.get('keep') != none
	assert v.get('password') == none
	assert v.get('internal') == none
	got := cbor.decode[WithAttrs](bytes, cbor.DecodeOpts{})!
	assert got.user_id == 'u-1'
	assert got.keep == 'visible'
}

struct WithOption {
	name string
	tag  ?string
}

fn test_struct_option_field() {
	none_p := WithOption{
		name: 'a'
		tag:  none
	}
	bytes := cbor.encode[WithOption](none_p, cbor.EncodeOpts{ initial_cap: 13 })!
	got := cbor.decode[WithOption](bytes, cbor.DecodeOpts{})!
	assert got.name == 'a'
	assert got.tag == none

	some_p := WithOption{
		name: 'b'
		tag:  ?string('hot')
	}
	bytes2 := cbor.encode[WithOption](some_p, cbor.EncodeOpts{ initial_cap: 16 })!
	got2 := cbor.decode[WithOption](bytes2, cbor.DecodeOpts{})!
	assert got2.name == 'b'
	assert got2.tag != none
	assert got2.tag or { '' } == 'hot'
}

@[cbor_rename_all: 'kebab-case']
struct WithRename {
	user_name string
	user_age  int
}

fn test_struct_rename_all() {
	p := WithRename{
		user_name: 'Bob'
		user_age:  30
	}
	bytes := cbor.encode[WithRename](p, cbor.EncodeOpts{ initial_cap: 26 })!
	v := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{})!
	if v is cbor.Map {
		assert v.get('user-name') != none
		assert v.get('user-age') != none
	}
	// And the rename round-trips.
	got := cbor.decode[WithRename](bytes, cbor.DecodeOpts{})!
	assert got.user_name == 'Bob'
	assert got.user_age == 30
}

// ---------------------------------------------------------------------
// Enum
// ---------------------------------------------------------------------

enum Color {
	red
	green
	blue
}

fn test_enum_round_trip() {
	bytes := cbor.encode[Color](Color.green, cbor.EncodeOpts{ initial_cap: 1 })!
	got := cbor.decode[Color](bytes, cbor.DecodeOpts{})!
	assert got == Color.green
}

// ---------------------------------------------------------------------
// RawMessage — preserves bytes byte-for-byte
// ---------------------------------------------------------------------

const raw_message_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x62, 0x82, 0x02, 0x03]!

// The tests only read this view of the static byte array.
const raw_message_wire = unsafe { (&raw_message_data[0]).vbytes(raw_message_data.len) }

fn test_raw_message_round_trip() {
	raw := cbor.decode[cbor.RawMessage](raw_message_wire, cbor.DecodeOpts{})!
	again := cbor.encode[cbor.RawMessage](raw, cbor.EncodeOpts{ initial_cap: raw_message_wire.len })!
	assert beq(again, raw_message_wire)
}

// ---------------------------------------------------------------------
// Marshaler / Unmarshaler — user-controlled wire format
// ---------------------------------------------------------------------

struct Ipv4 {
mut:
	octets [4]u8
}

// to_cbor encodes the IPv4 octets as a CBOR byte string.
pub fn (ip Ipv4) to_cbor() []u8 {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 + ip.octets.len })
	// pack_bytes copies the octets into the packer's buffer.
	p.pack_bytes(unsafe { (&ip.octets[0]).vbytes(ip.octets.len) })
	return p.bytes().clone()
}

pub fn (mut ip Ipv4) from_cbor(data []u8) ! {
	mut u := cbor.new_unpacker(data, cbor.DecodeOpts{})
	bytes := u.unpack_bytes()!
	if bytes.len != 4 {
		return error('Ipv4: expected 4 bytes, got ${bytes.len}')
	}
	ip.octets[0] = bytes[0]
	ip.octets[1] = bytes[1]
	ip.octets[2] = bytes[2]
	ip.octets[3] = bytes[3]
}

const ipv4_wire_data = [u8(0x44), 0xc0, 0xa8, 0x01, 0x01]!

// The assertion only reads the static wire fixture.
const ipv4_wire = unsafe { (&ipv4_wire_data[0]).vbytes(ipv4_wire_data.len) }

fn test_marshaler_round_trip() {
	ip := Ipv4{
		octets: [u8(192), 168, 1, 1]!
	}
	bytes := cbor.encode[Ipv4](ip, cbor.EncodeOpts{ initial_cap: ipv4_wire.len })!
	// Wire bytes: 0x44 (bytes len 4) followed by 4 octets.
	assert beq(bytes, ipv4_wire)
	got := cbor.decode[Ipv4](bytes, cbor.DecodeOpts{})!
	assert got.octets[0] == 192
	assert got.octets[1] == 168
	assert got.octets[2] == 1
	assert got.octets[3] == 1
}

// ---------------------------------------------------------------------
// Integer-range checks on decode
// ---------------------------------------------------------------------

fn test_int_range_overflow_rejected() {
	// 256 doesn't fit u8.
	bytes := cbor.encode[u16](u16(256), cbor.EncodeOpts{ initial_cap: 3 })!
	if _ := cbor.decode[u8](bytes, cbor.DecodeOpts{}) {
		assert false, 'expected u8 range error'
	}
}

fn test_int_round_trips_full_width() {
	// `int` is 64-bit on this build, so its bounds are not i32's.
	for value in [int(0), 1, -1, max_int, min_int] {
		bytes := cbor.encode[int](value, cbor.EncodeOpts{ initial_cap: 9 })!
		got := cbor.decode[int](bytes, cbor.DecodeOpts{})!
		assert got == value, 'int round trip failed for ${value}'
	}
	// A value just past i32's range is still rejected by the i32 target.
	too_wide := cbor.encode[i64](i64(max_i32) + 1, cbor.EncodeOpts{ initial_cap: 9 })!
	if _ := cbor.decode[i32](too_wide, cbor.DecodeOpts{}) {
		assert false, 'expected i32 range error'
	}
}

fn test_negative_to_unsigned_rejected() {
	bytes := cbor.encode[i64](-1, cbor.EncodeOpts{ initial_cap: 1 })!
	if _ := cbor.decode[u64](bytes, cbor.DecodeOpts{}) {
		assert false, 'expected u64 range error'
	}
}

const zero_uint_data = [u8(0x00)]!

// The tests only read this view of the static byte array.
const zero_uint_wire = unsafe { (&zero_uint_data[0]).vbytes(zero_uint_data.len) }

fn test_smoke_uint() {
	out := cbor.encode[u64](u64(0), cbor.EncodeOpts{ initial_cap: zero_uint_wire.len })!
	assert out == zero_uint_wire
}

// Tests that the decoder is safe against adversarial input: malformed
// initial bytes, premature EOF, depth bombs, indefinite-length nesting,
// and invalid UTF-8.

// ---------------------------------------------------------------------
// EOF handling
// ---------------------------------------------------------------------

const truncated_uint_data = [u8(0x18)]!
const truncated_array_data = [u8(0x83), 0x01]!
const truncated_text_data = [u8(0x65), 0x61, 0x62]!

// The decoder only reads these views of static byte arrays.
const truncated_uint_wire = unsafe { (&truncated_uint_data[0]).vbytes(truncated_uint_data.len) }
const truncated_array_wire = unsafe { (&truncated_array_data[0]).vbytes(truncated_array_data.len) }
const truncated_text_wire = unsafe { (&truncated_text_data[0]).vbytes(truncated_text_data.len) }

fn test_eof_truncated_uint() {
	// 0x18 = uint(1-byte arg), but no following byte.
	if _ := cbor.decode[u64](truncated_uint_wire, cbor.DecodeOpts{}) {
		assert false, 'expected EOF error'
	}
}

fn test_eof_truncated_array() {
	// 0x83 = array of 3, but only 1 element follows.
	if _ := cbor.decode[[]int](truncated_array_wire, cbor.DecodeOpts{}) {
		assert false, 'expected EOF error in array'
	}
}

fn test_eof_truncated_string() {
	// 0x65 = text len 5, but only 2 bytes follow.
	if _ := cbor.decode[string](truncated_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected EOF error in text'
	}
}

// ---------------------------------------------------------------------
// Reserved additional info
// ---------------------------------------------------------------------

const reserved_info_data = [u8(0x1c)]!

// The decoder only reads this view of the static byte array.
const reserved_info_wire = unsafe { (&reserved_info_data[0]).vbytes(reserved_info_data.len) }

fn test_reserved_info_rejected() {
	// 0x1c = major 0, info 28 (reserved).
	if _ := cbor.decode[cbor.Value](reserved_info_wire, cbor.DecodeOpts{}) {
		assert false, 'expected malformed for info 28'
	}
}

// ---------------------------------------------------------------------
// Depth bomb
// ---------------------------------------------------------------------

const deep_array_levels = 1000
// One indefinite-array start per level, followed by the matching breaks.
const deeply_nested_array_wire = []u8{len: 2 * deep_array_levels, init: if index < deep_array_levels {
	u8(0x9f)
} else {
	u8(0xff)
}}

fn test_depth_bomb_rejected() {
	if _ := cbor.decode[cbor.Value](deeply_nested_array_wire, cbor.DecodeOpts{ max_depth: 16 }) {
		assert false, 'expected MaxDepthError'
	}
}

// ---------------------------------------------------------------------
// Indefinite-length string with mismatched chunk
// ---------------------------------------------------------------------

const indef_text_with_byte_chunk_data = [u8(0x7f), 0x42, 0x01, 0x02, 0x02, 0x03, 0xff]!
const nested_indef_text_data = [u8(0x7f), 0x7f, 0x60, 0xff, 0xff]!

// The decoder only reads these views of static byte arrays.
const indef_text_with_byte_chunk_wire = unsafe { (&indef_text_with_byte_chunk_data[0]).vbytes(indef_text_with_byte_chunk_data.len) }
const nested_indef_text_wire = unsafe { (&nested_indef_text_data[0]).vbytes(nested_indef_text_data.len) }

fn test_indef_text_with_byte_chunk_rejected() {
	// 0x7f = indef text. 0x42 = bytes(2). Should fail.
	if _ := cbor.decode[string](indef_text_with_byte_chunk_wire, cbor.DecodeOpts{}) {
		assert false, 'expected malformed for mixed indef-text chunk'
	}
}

fn test_nested_indef_text_rejected() {
	// 0x7f7f...ff is indef text containing indef text — disallowed.
	if _ := cbor.decode[string](nested_indef_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected malformed for nested indef text'
	}
}

// ---------------------------------------------------------------------
// UTF-8 validation
// ---------------------------------------------------------------------

const invalid_utf8_text_data = [u8(0x62), 0xc3, 0x28]!
const overlong_utf8_text_data = [u8(0x62), 0xc0, 0xaf]!
const surrogate_utf8_text_data = [u8(0x63), 0xed, 0xa0, 0x80]!

// The decoder only reads these views of static byte arrays.
const invalid_utf8_text = unsafe { (&invalid_utf8_text_data[0]).vbytes(invalid_utf8_text_data.len) }
const overlong_utf8_text_wire = unsafe { (&overlong_utf8_text_data[0]).vbytes(overlong_utf8_text_data.len) }
const surrogate_utf8_text_wire = unsafe { (&surrogate_utf8_text_data[0]).vbytes(surrogate_utf8_text_data.len) }

fn test_invalid_utf8_rejected() {
	// 0x62 = text len 2, then invalid 2-byte sequence 0xc3 0x28.
	if _ := cbor.decode[string](invalid_utf8_text, cbor.DecodeOpts{}) {
		assert false, 'expected InvalidUtf8Error'
	}
}

fn test_invalid_utf8_can_be_disabled() {
	// Same input but with validate_utf8 = false succeeds (caller
	// accepts responsibility for handling raw bytes).
	got := cbor.decode[string](invalid_utf8_text, cbor.DecodeOpts{ validate_utf8: false }) or {
		panic('expected success: ${err}')
	}
	assert got.len == 2
}

fn test_invalid_utf8_overlong_rejected() {
	// "/" = 0x2f, but encoded as 2-byte overlong 0xc0 0xaf — rejected.
	if _ := cbor.decode[string](overlong_utf8_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected InvalidUtf8Error for overlong'
	}
}

fn test_invalid_utf8_surrogate_rejected() {
	// U+D800 (high surrogate) in 3-byte form: 0xed 0xa0 0x80.
	if _ := cbor.decode[string](surrogate_utf8_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected InvalidUtf8Error for surrogate'
	}
}

// ---------------------------------------------------------------------
// Unknown fields in struct decode
// ---------------------------------------------------------------------

struct Strict {
	a int
}

const unknown_struct_field_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x62, 0x02]!

// The tests only read this view of the static byte array.
const unknown_struct_field_wire = unsafe { (&unknown_struct_field_data[0]).vbytes(unknown_struct_field_data.len) }

fn test_unknown_field_tolerated_by_default() {
	// {"a": 1, "b": 2}
	bytes := unknown_struct_field_wire
	got := cbor.decode[Strict](bytes, cbor.DecodeOpts{})!
	assert got.a == 1
}

fn test_unknown_field_rejected_when_opted_in() {
	bytes := unknown_struct_field_wire
	if _ := cbor.decode[Strict](bytes, cbor.DecodeOpts{ deny_unknown_fields: true }) {
		assert false, 'expected UnknownFieldError'
	}
}

fn test_unknown_field_error_names_the_key() {
	cbor.decode[Strict](unknown_struct_field_wire, cbor.DecodeOpts{ deny_unknown_fields: true }) or {
		if err is cbor.UnknownFieldError {
			assert err.name == 'b'
			return
		}
		assert false, 'expected UnknownFieldError, got ${err}'
		return
	}
	assert false, 'expected UnknownFieldError'
}

fn test_duplicate_struct_key_rejected_when_opted_in() {
	// {"a": 1, "a": 2}
	bytes := [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x61, 0x02]
	got := cbor.decode[Strict](bytes, cbor.DecodeOpts{})!
	assert got.a == 2
	if _ := cbor.decode[Strict](bytes, cbor.DecodeOpts{ deny_duplicate_keys: true }) {
		assert false, 'expected duplicate key error'
	} else {
		assert err.msg().contains('duplicate map key "a"')
	}
}

fn test_canonical_map_sorts_encoded_keys() {
	m := {
		'bb': 2
		'a':  1
	}
	bytes := cbor.encode[map[string]int](m, cbor.EncodeOpts{ canonical: true, initial_cap: 8 })!
	assert bytes == [u8(0xa2), 0x61, 0x61, 0x01, 0x62, 0x62, 0x62, 0x02]
}

// ---------------------------------------------------------------------
// Native tag 0/1 content-type validation (RFC 8949 §3.4.1). Unlike a
// permissive decoder, we reject tag 0 wrapping non-text and tag 1
// wrapping non-numbers — same behaviour as QCBOR (the IETF reference).
// These cases come from the cbor-wg/bad conformance corpus.
// ---------------------------------------------------------------------

const tag0_map_wire_data = [u8(0xc0), 0xa1, 0x61, 0x61, 0x00]!
const tag1_map_wire_data = [u8(0xc1), 0xa1, 0x61, 0x61, 0x00]!
const tag0_text_wire_data = [u8(0xc0), 0x74, `2`, `0`, `1`, `3`, `-`, `0`, `3`, `-`, `2`, `1`,
	`T`, `2`, `0`, `:`, `0`, `4`, `:`, `0`, `0`, `Z`]!
const tag1_int_wire_data = [u8(0xc1), 0x1a, 0x51, 0x4b, 0x67, 0xb0]!
const tag1_float_wire_data = [u8(0xc1), 0xfb, 0x41, 0xd4, 0x52, 0xd9, 0xec, 0x20, 0x00, 0x00]!

// The decoder only reads these views of static byte arrays.
const tag0_map_wire = unsafe { (&tag0_map_wire_data[0]).vbytes(tag0_map_wire_data.len) }
const tag1_map_wire = unsafe { (&tag1_map_wire_data[0]).vbytes(tag1_map_wire_data.len) }
const tag0_text_wire = unsafe { (&tag0_text_wire_data[0]).vbytes(tag0_text_wire_data.len) }
const tag1_int_wire = unsafe { (&tag1_int_wire_data[0]).vbytes(tag1_int_wire_data.len) }
const tag1_float_wire = unsafe { (&tag1_float_wire_data[0]).vbytes(tag1_float_wire_data.len) }

fn test_tag0_wrapping_map_rejected() {
	// c0 a1 61 61 00 = tag(0, {"a": 0}) — tag 0 must be tstr.
	if _ := cbor.decode[cbor.Value](tag0_map_wire, cbor.DecodeOpts{}) {
		assert false, 'expected tag-0 type rejection'
	}
}

fn test_tag1_wrapping_map_rejected() {
	// c1 a1 61 61 00 = tag(1, {"a": 0}) — tag 1 must be int or float.
	if _ := cbor.decode[cbor.Value](tag1_map_wire, cbor.DecodeOpts{}) {
		assert false, 'expected tag-1 type rejection'
	}
}

fn test_tag0_wrapping_text_accepted() {
	// c0 74 ... = tag(0, "2013-03-21T20:04:00Z") — well-formed.
	v := cbor.decode[cbor.Value](tag0_text_wire, cbor.DecodeOpts{}) or {
		assert false, 'tag 0 + text MUST be accepted: ${err}'
		return
	}
	assert v is cbor.Tag
}

fn test_tag1_wrapping_int_or_float_accepted() {
	v := cbor.decode[cbor.Value](tag1_int_wire, cbor.DecodeOpts{}) or {
		assert false, 'tag 1 + int MUST be accepted: ${err}'
		return
	}
	assert v is cbor.Tag

	v2 := cbor.decode[cbor.Value](tag1_float_wire, cbor.DecodeOpts{}) or {
		assert false, 'tag 1 + float MUST be accepted: ${err}'
		return
	}
	assert v2 is cbor.Tag
}

// ---------------------------------------------------------------------
// Header-length overflow: lengths beyond i64::max must be rejected,
// not silently wrapped to -1 (which would alias the indefinite-length
// sentinel and steer callers into the wrong loop). See decoder.v
// `unpack_array_header` / `unpack_map_header`.
// ---------------------------------------------------------------------

const oversized_array_data = [u8(0x9b), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const oversized_map_data = [u8(0xbb), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const max_i64_array_data = [u8(0x9b), 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!

// The decoder only reads these views of static byte arrays.
const oversized_array_wire = unsafe { (&oversized_array_data[0]).vbytes(oversized_array_data.len) }
const oversized_map_wire = unsafe { (&oversized_map_data[0]).vbytes(oversized_map_data.len) }
const max_i64_array_wire = unsafe { (&max_i64_array_data[0]).vbytes(max_i64_array_data.len) }

fn test_array_header_oversized_length_rejected() {
	// 9b ff ff ff ff ff ff ff ff = array, info=27, arg=u64::max.
	mut u := cbor.new_unpacker(oversized_array_wire, cbor.DecodeOpts{})
	if n := u.unpack_array_header() {
		assert false, 'expected oversized length rejection, got ${n}'
	}
}

fn test_map_header_oversized_length_rejected() {
	// bb ff ff ff ff ff ff ff ff = map, info=27, arg=u64::max.
	mut u := cbor.new_unpacker(oversized_map_wire, cbor.DecodeOpts{})
	if n := u.unpack_map_header() {
		assert false, 'expected oversized length rejection, got ${n}'
	}
}

fn test_array_header_at_i64_max_accepted() {
	// 9b 7f ff ff ff ff ff ff ff = array, info=27, arg=i64::max — boundary.
	mut u := cbor.new_unpacker(max_i64_array_wire, cbor.DecodeOpts{})
	n := u.unpack_array_header() or {
		assert false, 'i64::max boundary must succeed: ${err}'
		return
	}
	assert n == max_i64
}

// ---------------------------------------------------------------------
// skip_value MUST enforce RFC 8949 §3.2.3 chunk rules for indefinite
// strings: each chunk must be a definite-length string of the same
// major type. Otherwise the skip path silently accepts what
// unpack_text / unpack_bytes correctly reject — letting malformed
// CBOR through RawMessage / Unmarshaler / unknown-field skipping.
// ---------------------------------------------------------------------

const cross_type_indef_text_data = [u8(0x7f), 0x41, 0x00, 0xff]!

// The tests only read this view of the static byte array.
const cross_type_indef_text = unsafe { (&cross_type_indef_text_data[0]).vbytes(cross_type_indef_text_data.len) }

fn test_skip_value_rejects_cross_type_indef_string_chunk() {
	// 7f 41 00 ff = indef text containing one bytes chunk (major=2),
	// then break. Same chunk-type rule applies to skip_value as to
	// unpack_text — both reject cross-type chunks.
	mut u := cbor.new_unpacker(cross_type_indef_text, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject cross-type indef chunk'
	}
}

// 7f 7f 61 61 ff ff = indef text whose chunk is itself indefinite.
const nested_indef_text_chunk_data = [u8(0x7f), 0x7f, 0x61, 0x61, 0xff, 0xff]!

// The tests only read this view of the static byte array.
const nested_indef_text_chunk_wire = unsafe { (&nested_indef_text_chunk_data[0]).vbytes(nested_indef_text_chunk_data.len) }

fn test_skip_value_rejects_nested_indef_string_chunk() {
	mut u := cbor.new_unpacker(nested_indef_text_chunk_wire, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject nested indef chunk'
	}
}

fn test_raw_message_rejects_malformed_indef_string() {
	// Same payload as above, but exercised through the RawMessage path
	// (which calls skip_value internally to compute the slice bounds).
	mut u := cbor.new_unpacker(cross_type_indef_text, cbor.DecodeOpts{})
	if _ := u.unpack_raw() {
		assert false, 'unpack_raw must reject cross-type indef chunk'
	}
}

// Coverage for the parts of the cbor API that the rest of the suite does not
// touch: the `Value` sumtype accessors and constructors, the decoder's
// type-dispatched reads, and the Packer's float widths and buffer controls.
//
// Everything here is deterministic and pure -- no clocks, no filesystem, no
// network. Assertions are on measured behaviour, not on what the RFC suggests
// the behaviour ought to be.

fn hx(bs []u8) string {
	return bs.hex()
}

// ---------------------------------------------------------------------
// Value: constructors and the integer accessors
// ---------------------------------------------------------------------

fn test_new_int_covers_both_signs() {
	assert cbor.new_int(0).as_int() or { panic('new_int(0) must be readable') } == 0
	assert cbor.new_int(1).as_int() or { panic('new_int(1)') } == 1
	assert cbor.new_int(-1).as_int() or { panic('new_int(-1)') } == -1
	assert cbor.new_int(i64(-9223372036854775808)).as_int() or { panic('i64::min') } == i64(-9223372036854775808)
	assert cbor.new_int(i64(9223372036854775807)).as_int() or { panic('i64::max') } == i64(9223372036854775807)
}

fn test_new_negative_uses_the_encoded_argument() {
	// new_negative(x) means the integer -1 - x, so 0 is -1.
	assert cbor.new_negative(0).as_int() or { panic('new_negative(0)') } == -1
	assert cbor.new_negative(1).as_int() or { panic('new_negative(1)') } == -2
	// i64::min is representable as magnitude i64::max, since -1 - max is min.
	assert cbor.new_negative(u64(9223372036854775807)).as_int() or { panic('magnitude i64::max') } == i64(-9223372036854775808)
}

const accessor_above_i64_max = cbor.new_uint(u64(9223372036854775808))
const accessor_negative_max_magnitude = cbor.new_negative(u64(18446744073709551615))
const accessor_max_uint = cbor.new_uint(u64(18446744073709551615))
const accessor_negative_one = cbor.new_int(-1)
const accessor_one = cbor.new_int(1)

fn test_as_int_returns_none_outside_i64_range() {
	// 2^63 does not fit i64 as an unsigned value.
	if _ := accessor_above_i64_max.as_int() {
		assert false, 'unsigned magnitude above i64::max must not be coerced'
	}
	// -1 - (2^64-1) is far below i64::min.
	if _ := accessor_negative_max_magnitude.as_int() {
		assert false, 'negative magnitude u64::max must not be coerced'
	}
}

fn test_as_uint_rejects_negative_values() {
	if _ := accessor_negative_one.as_uint() {
		assert false, 'a negative integer has no unsigned reading'
	}
	if _ := accessor_negative_max_magnitude.as_uint() {
		assert false, 'new_negative is negative by construction'
	}
	assert accessor_max_uint.as_uint() or { panic('u64::max') } == u64(18446744073709551615)
}

fn test_new_text_new_bytes_and_new_tag_constructors() {
	assert cbor.new_text('abc').as_string() or { panic('text') } == 'abc'
	assert cbor.new_bytes([u8(1), 2, 3]).as_bytes() or { panic('bytes') } == [u8(1), 2, 3]
	number, content := cbor.new_tag(3, cbor.new_int(7)).as_tag() or { panic('tag') }
	assert number == u64(3)
	assert content.as_int() or { panic('tag content') } == 7
}

// ---------------------------------------------------------------------
// Value: is_nil / is_undefined
// ---------------------------------------------------------------------

const accessor_null_value = cbor.Value(cbor.Null{})
const accessor_undefined_value = cbor.Value(cbor.Undefined{})
const accessor_zero = cbor.new_int(0)
const accessor_null_text = cbor.new_text('null')

fn test_is_nil_and_is_undefined_only_match_their_own_variant() {
	assert accessor_null_value.is_nil()
	assert accessor_null_value.is_undefined() == false
	assert accessor_undefined_value.is_undefined()
	assert accessor_undefined_value.is_nil() == false
	assert accessor_zero.is_nil() == false
	assert accessor_null_text.is_undefined() == false
}

// ---------------------------------------------------------------------
// Value: len
// ---------------------------------------------------------------------

const length_array_value = cbor.Value(cbor.Array{
	elements: [cbor.new_int(1), cbor.new_int(2), cbor.new_int(3)]
})
const length_map_value = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.new_text('a')
			value: cbor.new_int(1)
		},
		cbor.MapPair{
			key:   cbor.new_text('b')
			value: cbor.new_int(2)
		},
	]
})
const length_byte_string_value = cbor.new_bytes([u8(1), 2])
const length_text_value = cbor.new_text('abcd')

fn test_len_counts_the_content_of_container_and_string_variants() {
	assert length_array_value.len() == 3
	assert length_map_value.len() == 2
	assert length_text_value.len() == 4
	assert length_byte_string_value.len() == 2
}

const accessor_true_value = cbor.Value(cbor.Bool{ value: true })
const accessor_float_value = cbor.new_float(2.5)
const accessor_int_42 = cbor.new_int(42)

fn test_len_is_zero_for_scalar_variants() {
	assert accessor_int_42.len() == 0
	assert accessor_float_value.len() == 0
	assert accessor_null_value.len() == 0
	assert accessor_undefined_value.len() == 0
	assert accessor_true_value.len() == 0
}

// ---------------------------------------------------------------------
// Value: at and get
// ---------------------------------------------------------------------

const indexed_array_value = cbor.Value(cbor.Array{
	elements: [cbor.new_int(10), cbor.new_int(20), cbor.new_int(30)]
})
const non_array_text_value = cbor.new_text('not an array')

fn test_at_indexes_arrays_and_reports_misses() {
	assert indexed_array_value.at(0) or { panic('at(0)') }.as_int() or { panic('at(0) int') } == 10
	assert indexed_array_value.at(2) or { panic('at(2)') }.as_int() or { panic('at(2) int') } == 30
	if _ := indexed_array_value.at(3) {
		assert false, 'index == len is out of range'
	}
	if _ := indexed_array_value.at(-1) {
		assert false, 'a negative index is out of range'
	}
	if _ := non_array_text_value.at(0) {
		assert false, 'at must not read from a Text value'
	}
}

const mixed_key_map_value = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.new_text('a')
			value: cbor.new_int(1)
		},
		cbor.MapPair{
			key:   cbor.new_text('b')
			value: cbor.new_text('two')
		},
		cbor.MapPair{
			key:   cbor.new_int(9)
			value: cbor.new_int(3)
		},
	]
})

fn test_get_looks_up_string_keys_only() {
	assert mixed_key_map_value.get('a') or { panic('get(a)') }.as_int() or { panic('get(a) int') } == 1
	assert mixed_key_map_value.get('b') or { panic('get(b)') }.as_string() or { panic('get(b) text') } == 'two'
	if _ := mixed_key_map_value.get('missing') {
		assert false, 'an absent key must read as none'
	}
	// A non-Text key is never compared against a string, even when the
	// integer would format to it.
	if _ := mixed_key_map_value.get('9') {
		assert false, 'an integer key must not match the string "9"'
	}
	if _ := accessor_one.get('a') {
		assert false, 'get must not read from a non-Map value'
	}
}

const single_element_array_value = cbor.Value(cbor.Array{
	elements: [cbor.new_int(1)]
})
const single_entry_map_value = cbor.Value(cbor.Map{
	pairs: [cbor.MapPair{
		key:   cbor.new_text('k')
		value: cbor.new_int(1)
	}]
})
const accessor_text_x = cbor.new_text('x')

fn test_as_array_and_as_map_return_none_on_the_wrong_variant() {
	assert single_element_array_value.as_array() or { panic('as_array') }.len == 1
	assert single_entry_map_value.as_map() or { panic('as_map') }.len == 1
	if _ := accessor_text_x.as_array() {
		assert false, 'a Text value is not an Array'
	}
	if _ := accessor_one.as_map() {
		assert false, 'an IntNum value is not a Map'
	}
}

// ---------------------------------------------------------------------
// Value: as_bool / as_float / as_string / as_bytes / as_tag
// ---------------------------------------------------------------------

const accessor_false_value = cbor.Value(cbor.Bool{
	value: false
})
const accessor_byte_string_value = cbor.new_bytes([u8(0xde), 0xad])
const accessor_single_byte_value = cbor.new_bytes([u8(1)])
const accessor_expected_bytes = [u8(0xde), 0xad]
const accessor_hi_text = cbor.new_text('hi')
const accessor_text_a = cbor.new_text('a')

fn test_as_bool_as_float_as_string_as_bytes_match_only_their_variant() {
	assert accessor_true_value.as_bool() or { panic('as_bool') }
	assert accessor_false_value.as_bool() or { panic('as_bool false') } == false
	assert accessor_float_value.as_float() or { panic('as_float') } == 2.5
	assert accessor_hi_text.as_string() or { panic('as_string') } == 'hi'
	assert accessor_byte_string_value.as_bytes() or { panic('as_bytes') } == accessor_expected_bytes

	if _ := accessor_one.as_bool() {
		assert false, 'an integer is not a CBOR bool'
	}
	if _ := accessor_one.as_float() {
		assert false, 'an integer is not a CBOR float'
	}
	if _ := accessor_single_byte_value.as_string() {
		assert false, 'a byte string is not a text string'
	}
	if _ := accessor_text_a.as_bytes() {
		assert false, 'a text string is not a byte string'
	}
}

const accessor_int_tag = cbor.new_tag(1, cbor.new_int(5))
const accessor_empty_tag = cbor.Value(cbor.Tag{
	number: u64(7)
})

fn test_as_tag_reads_number_and_content_and_none_elsewhere() {
	number, content := accessor_int_tag.as_tag() or { panic('as_tag') }
	assert number == u64(1)
	assert content.as_int() or { panic('tag content') } == 5
	// A Tag with no stored content reads as Null rather than panicking.
	enum2, empty_content := accessor_empty_tag.as_tag() or { panic('empty as_tag') }
	assert enum2 == u64(7)
	assert empty_content.is_nil()
	if _, _ := accessor_one.as_tag() {
		assert false, 'a non-Tag value must read as none'
	}
}

const direct_content_bytes = borrow_wire_bytes('\x07')

const direct_content_tag = cbor.Tag{
	number:      u64(4)
	content_box: [cbor.new_bytes(direct_content_bytes)]
}
const accessor_bytes_tag = cbor.new_tag(4, cbor.new_bytes(direct_content_bytes))

fn test_tag_content_direct_accessor_matches_as_tag() {
	// The doc-comment path: read the stored box directly rather than through
	// the sumtype accessor.
	direct := direct_content_tag.content().as_bytes() or { panic('Tag.content') }
	assert direct.len == 1 && direct[0] == 7
	// An empty box reads as Null rather than panicking.
	empty := cbor.Tag{
		number: u64(9)
	}
	assert empty.content().is_nil()

	_, content := accessor_bytes_tag.as_tag() or { panic('as_tag') }
	tagged := content.as_bytes() or { panic('tag bytes') }
	assert tagged.len == 1 && tagged[0] == 7
}

// ---------------------------------------------------------------------
// Value: encode/decode round trips
// ---------------------------------------------------------------------

const roundtrip_values = [
	cbor.new_int(0),
	cbor.new_int(42),
	cbor.new_int(-42),
	cbor.new_text('hello'),
	cbor.new_bytes(borrow_wire_bytes('\x01\x02\x03')),
	cbor.Value(cbor.Bool{ value: true }),
	cbor.Value(cbor.Bool{ value: false }),
	cbor.Value(cbor.Null{}),
	cbor.Value(cbor.Undefined{}),
	cbor.new_tag(1, cbor.new_int(5)),
	cbor.Value(cbor.Array{
		elements: [cbor.new_int(1), cbor.new_text('two'), cbor.Value(cbor.Bool{ value: false })]
	}),
]!

fn test_value_round_trip_preserves_the_data_item() {
	for v in roundtrip_values {
		enc := cbor.encode[cbor.Value](v, cbor.EncodeOpts{ initial_cap: 7 }) or { panic('encode') }
		back := cbor.decode[cbor.Value](enc, cbor.DecodeOpts{}) or { panic('decode') }
		// NOTE: `new_float` sets bits=.@none while a decoded float records the
		// width it arrived at, so floats are compared by value below rather
		// than with `==` on the whole sumtype.
		if x := v.as_float() {
			assert back.as_float() or { panic('float round trip') } == x
			continue
		}
		assert back == v, '${v.type_name()} did not survive a round trip'
	}
}

// ---------------------------------------------------------------------
// Unpacker: position bookkeeping and peek_kind
// ---------------------------------------------------------------------

@[inline]
fn borrow_wire_bytes(wire string) []u8 {
	// The fixtures are static string literals, and the unpacker only reads them.
	return unsafe { wire.str.vbytes(wire.len) }
}

const cursor_two_uints_wire = borrow_wire_bytes('\x01\x02')

fn test_remaining_and_done_track_the_cursor() {
	mut u := cbor.new_unpacker(cursor_two_uints_wire, cbor.DecodeOpts{})
	assert u.remaining() == 2
	assert u.done() == false
	u.unpack_uint() or { panic('first uint') }
	assert u.remaining() == 1
	u.unpack_uint() or { panic('second uint') }
	assert u.remaining() == 0
	assert u.done()
}

struct KindCase {
	data []u8
	kind cbor.Kind
}

const peek_kind_cases = [
	KindCase{borrow_wire_bytes('\x00'), .unsigned}, // major 0, immediate
	KindCase{borrow_wire_bytes('\x17'), .unsigned},
	KindCase{borrow_wire_bytes('\x18\xff'), .unsigned}, // major 0, 1-byte argument follows
	KindCase{borrow_wire_bytes('\x20'), .negative}, // major 1
	KindCase{borrow_wire_bytes('\x37'), .negative},
	KindCase{borrow_wire_bytes('\x40'), .bytes}, // major 2, definite
	KindCase{borrow_wire_bytes('\x5f'), .bytes}, // major 2, indefinite
	KindCase{borrow_wire_bytes('\x60'), .text}, // major 3, definite
	KindCase{borrow_wire_bytes('\x7f'), .text}, // major 3, indefinite
	KindCase{borrow_wire_bytes('\x80'), .array_val},
	KindCase{borrow_wire_bytes('\x9f'), .array_val},
	KindCase{borrow_wire_bytes('\xa0'), .map_val},
	KindCase{borrow_wire_bytes('\xbf'), .map_val},
	KindCase{borrow_wire_bytes('\xc0'), .tag_val},
	KindCase{borrow_wire_bytes('\xc6'), .tag_val}, // tag 6
	KindCase{borrow_wire_bytes('\xd7'), .tag_val},
	KindCase{borrow_wire_bytes('\xe0'), .simple_val},
	KindCase{borrow_wire_bytes('\xf3'), .simple_val},
	KindCase{borrow_wire_bytes('\xf8\x20'), .simple_val},
	KindCase{borrow_wire_bytes('\xf4'), .bool_val}, // false
	KindCase{borrow_wire_bytes('\xf5'), .bool_val}, // true
	KindCase{borrow_wire_bytes('\xf6'), .null_val},
	KindCase{borrow_wire_bytes('\xf7'), .undefined},
	KindCase{borrow_wire_bytes('\xf9\x3c\x00'), .float_val}, // half
	KindCase{borrow_wire_bytes('\xfa\x3f\x80\x00\x00'), .float_val}, // single
	KindCase{borrow_wire_bytes('\xfb\x3f\xf0\x00\x00\x00\x00\x00\x00'), .float_val}, // double
	KindCase{borrow_wire_bytes('\xff'), .break_code},
]!

fn test_peek_kind_classifies_every_major_type_without_consuming() {
	for c in peek_kind_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		got := u.peek_kind() or { panic('peek_kind(${c.data.hex()})') }
		assert got == c.kind, 'peek_kind(${c.data.hex()}): got ${got}, want ${c.kind}'
		assert u.pos == 0, 'peek_kind(${c.data.hex()}) must not advance the cursor'
	}
}

fn test_peek_kind_at_end_of_input_is_an_error() {
	mut u := cbor.new_unpacker([]u8{}, cbor.DecodeOpts{})
	if _ := u.peek_kind() {
		assert false, 'peek_kind on empty input must error'
	}
}

// ---------------------------------------------------------------------
// Unpacker: unpack_bool / unpack_null
// ---------------------------------------------------------------------

const unpack_bool_wire = borrow_wire_bytes('\xf4\xf5')

fn test_unpack_bool_reads_both_values() {
	mut u := cbor.new_unpacker(unpack_bool_wire, cbor.DecodeOpts{})
	assert u.unpack_bool() or { panic('f4') } == false
	assert u.unpack_bool() or { panic('f5') }
}

const unpack_two_integers_data = [u8(0x01), 0x00]!
const unpack_two_nulls_data = [u8(0xf6), 0xf6]!

// These tests only read the views of static byte arrays.
const unpack_two_integers_wire = unsafe { (&unpack_two_integers_data[0]).vbytes(unpack_two_integers_data.len) }
const unpack_two_nulls_wire = unsafe { (&unpack_two_nulls_data[0]).vbytes(unpack_two_nulls_data.len) }

fn test_unpack_bool_rolls_back_on_a_type_mismatch() {
	mut u := cbor.new_unpacker(unpack_two_integers_wire, cbor.DecodeOpts{})
	if _ := u.unpack_bool() {
		assert false, '0x01 is not a CBOR bool'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
	// The rolled-back cursor makes the documented branch-then-read pattern work.
	assert u.unpack_uint() or { panic('uint after bool mismatch') } == 1
}

fn test_unpack_null_reads_and_rolls_back() {
	mut ok := cbor.new_unpacker(unpack_two_nulls_wire, cbor.DecodeOpts{})
	ok.unpack_null() or { panic('f6 must read as null') }
	assert ok.remaining() == 1

	mut bad := cbor.new_unpacker(unpack_two_integers_wire, cbor.DecodeOpts{})
	if _ := bad.unpack_null() {
		assert false, '0x01 is not null'
	}
	assert bad.pos == 0, 'a mismatch must leave the cursor where it was'
	assert bad.unpack_uint() or { panic('uint after null mismatch') } == 1
}

// ---------------------------------------------------------------------
// Unpacker: unpack_float
// ---------------------------------------------------------------------

const unpack_half_one_data = [u8(0xf9), 0x3c, 0x00]!
const unpack_half_one_and_a_half_data = [u8(0xf9), 0x3e, 0x00]!
const unpack_single_one_data = [u8(0xfa), 0x3f, 0x80, 0x00, 0x00]!
const unpack_double_one_data = [u8(0xfb), 0x3f, 0xf0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!
const unpack_half_negative_inf_data = [u8(0xf9), 0xfc, 0x00]!
const unpack_double_positive_inf_data = [u8(0xfb), 0x7f, 0xf0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!
const unpack_double_nan_data = [u8(0xfb), 0x7f, 0xf8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!
const unpack_uint_one_data = [u8(0x01)]!

// These tests only read the views of static byte arrays.
const unpack_half_one_wire = unsafe { (&unpack_half_one_data[0]).vbytes(unpack_half_one_data.len) }
const unpack_half_one_and_a_half_wire = unsafe { (&unpack_half_one_and_a_half_data[0]).vbytes(unpack_half_one_and_a_half_data.len) }
const unpack_single_one_wire = unsafe { (&unpack_single_one_data[0]).vbytes(unpack_single_one_data.len) }
const unpack_double_one_wire = unsafe { (&unpack_double_one_data[0]).vbytes(unpack_double_one_data.len) }
const unpack_half_negative_inf_wire = unsafe { (&unpack_half_negative_inf_data[0]).vbytes(unpack_half_negative_inf_data.len) }
const unpack_double_positive_inf_wire = unsafe { (&unpack_double_positive_inf_data[0]).vbytes(unpack_double_positive_inf_data.len) }
const unpack_double_nan_wire = unsafe { (&unpack_double_nan_data[0]).vbytes(unpack_double_nan_data.len) }
const unpack_uint_one_wire = unsafe { (&unpack_uint_one_data[0]).vbytes(unpack_uint_one_data.len) }

fn test_unpack_float_accepts_every_ieee_width() {
	mut half := cbor.new_unpacker(unpack_half_one_wire, cbor.DecodeOpts{})
	assert half.unpack_float() or { panic('half 1.0') } == 1.0
	mut half2 := cbor.new_unpacker(unpack_half_one_and_a_half_wire, cbor.DecodeOpts{})
	assert half2.unpack_float() or { panic('half 1.5') } == 1.5

	mut single := cbor.new_unpacker(unpack_single_one_wire, cbor.DecodeOpts{})
	assert single.unpack_float() or { panic('single 1.0') } == 1.0

	mut double := cbor.new_unpacker(unpack_double_one_wire, cbor.DecodeOpts{})
	assert double.unpack_float() or { panic('double 1.0') } == 1.0
}

fn test_unpack_float_reads_specials() {
	mut ninf := cbor.new_unpacker(unpack_half_negative_inf_wire, cbor.DecodeOpts{})
	neg := ninf.unpack_float() or { panic('half -inf') }
	assert neg == f64(math.inf(-1)), 'half -inf must read as negative infinity'

	mut pinf := cbor.new_unpacker(unpack_double_positive_inf_wire, cbor.DecodeOpts{})
	pos := pinf.unpack_float() or { panic('double +inf') }
	assert pos == f64(math.inf(1)), 'double +inf must read as positive infinity'

	mut dnan := cbor.new_unpacker(unpack_double_nan_wire, cbor.DecodeOpts{})
	qnan := dnan.unpack_float() or { panic('double nan') }
	assert qnan != qnan, 'a quiet NaN is not equal to itself'
}

fn test_unpack_float_rolls_back_on_a_type_mismatch() {
	mut u := cbor.new_unpacker(unpack_uint_one_wire, cbor.DecodeOpts{})
	if _ := u.unpack_float() {
		assert false, '0x01 is not a float'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
	assert u.unpack_uint() or { panic('uint after float mismatch') } == 1
}

// ---------------------------------------------------------------------
// Unpacker: unpack_simple
// ---------------------------------------------------------------------

struct SimpleCase {
	data []u8
	want u8
}

const unpack_simple_20_to_23_cases = [SimpleCase{borrow_wire_bytes('\xf4'), 20},
	SimpleCase{borrow_wire_bytes('\xf5'), 21}, SimpleCase{borrow_wire_bytes('\xf6'), 22},
	SimpleCase{borrow_wire_bytes('\xf7'), 23}]!
const unpack_simple_zero_data = [u8(0xe0)]!
const unpack_simple_19_data = [u8(0xf3)]!
const unpack_simple_32_data = [u8(0xf8), 0x20]!
const unpack_simple_255_data = [u8(0xf8), 0xff]!
const unpack_invalid_simple_31_data = [u8(0xf8), 0x1f]!

// These tests only read the views of static byte arrays.
const unpack_simple_zero_wire = unsafe { (&unpack_simple_zero_data[0]).vbytes(unpack_simple_zero_data.len) }
const unpack_simple_19_wire = unsafe { (&unpack_simple_19_data[0]).vbytes(unpack_simple_19_data.len) }
const unpack_simple_32_wire = unsafe { (&unpack_simple_32_data[0]).vbytes(unpack_simple_32_data.len) }
const unpack_simple_255_wire = unsafe { (&unpack_simple_255_data[0]).vbytes(unpack_simple_255_data.len) }
const unpack_invalid_simple_31_wire = unsafe { (&unpack_invalid_simple_31_data[0]).vbytes(unpack_invalid_simple_31_data.len) }

fn test_unpack_simple_reads_the_immediate_and_escaped_forms() {
	// Major type 7 with additional info 0..23 carries the value directly.
	mut e0 := cbor.new_unpacker(unpack_simple_zero_wire, cbor.DecodeOpts{})
	assert e0.unpack_simple() or { panic('e0') } == 0
	mut f3 := cbor.new_unpacker(unpack_simple_19_wire, cbor.DecodeOpts{})
	assert f3.unpack_simple() or { panic('f3') } == 19
	// The four decoded simple values report their own numbers.
	for c in unpack_simple_20_to_23_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		assert u.unpack_simple() or { panic('${c.data.hex()}') } == c.want, c.data.hex()
	}
	// The one-byte escaped form covers 32..255.
	mut f820 := cbor.new_unpacker(unpack_simple_32_wire, cbor.DecodeOpts{})
	assert f820.unpack_simple() or { panic('f820') } == 32
	mut f8ff := cbor.new_unpacker(unpack_simple_255_wire, cbor.DecodeOpts{})
	assert f8ff.unpack_simple() or { panic('f8ff') } == 255
}

fn test_unpack_simple_rejects_values_below_32_in_escaped_form() {
	// RFC 8949: 0..19 must use the immediate form, so f8 1f is malformed.
	mut u := cbor.new_unpacker(unpack_invalid_simple_31_wire, cbor.DecodeOpts{})
	if _ := u.unpack_simple() {
		assert false, 'f81f must be rejected'
	}
}

fn test_unpack_simple_rejects_a_float_initial_byte() {
	mut u := cbor.new_unpacker(unpack_half_one_wire, cbor.DecodeOpts{})
	if _ := u.unpack_simple() {
		assert false, 'a half-float header is not a simple value'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
}

// ---------------------------------------------------------------------
// Unpacker: unpack_int / unpack_int_full
// ---------------------------------------------------------------------

struct IntExpect {
	data []u8
	want i64
}

const unpack_int_cases = [
	IntExpect{borrow_wire_bytes('\x00'), 0},
	IntExpect{borrow_wire_bytes('\x01'), 1},
	IntExpect{borrow_wire_bytes('\x17'), 23},
	IntExpect{borrow_wire_bytes('\x18\x18'), 24}, // 1-byte argument
	IntExpect{borrow_wire_bytes('\x18\xff'), 255},
	IntExpect{borrow_wire_bytes('\x19\x01\x00'), 256}, // 2-byte argument
	IntExpect{borrow_wire_bytes('\x1a\xff\xff\xff\xff'), 4294967295}, // 4-byte argument
	IntExpect{borrow_wire_bytes('\x1b\x00\x00\x00\x01\x00\x00\x00\x00'), 4294967296}, // 8-byte argument
]!

fn test_unpack_int_reads_both_integer_major_types() {
	for c in unpack_int_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		got := u.unpack_int() or { panic('unpack_int(${c.data.hex()})') }
		assert got == c.want, 'unpack_int(${c.data.hex()}): got ${got}, want ${c.want}'
	}
}

const unpack_negative_int_cases = [IntExpect{borrow_wire_bytes('\x20'), -1},
	IntExpect{borrow_wire_bytes('\x37'), -24}, IntExpect{borrow_wire_bytes('\x38\x63'), -100}]!

fn test_unpack_int_negatives_are_minus_one_minus_the_argument() {
	for c in unpack_negative_int_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		got := u.unpack_int() or { panic('unpack_int(${c.data.hex()})') }
		assert got == c.want, 'unpack_int(${c.data.hex()}): got ${got}, want ${c.want}'
	}
}

struct IntCase {
	data      []u8
	negative  bool
	magnitude u64
}

const unpack_int_full_cases = [
	IntCase{borrow_wire_bytes('\x00'), false, 0},
	IntCase{borrow_wire_bytes('\x01'), false, 1},
	IntCase{borrow_wire_bytes('\x1b\xff\xff\xff\xff\xff\xff\xff\xff'), false, u64(18446744073709551615)},
	IntCase{borrow_wire_bytes('\x20'), true, 0},
	IntCase{borrow_wire_bytes('\x37'), true, 23},
	IntCase{borrow_wire_bytes('\x3b\xff\xff\xff\xff\xff\xff\xff\xff'), true, u64(18446744073709551615)},
]!

fn test_unpack_int_full_splits_sign_and_magnitude() {
	for c in unpack_int_full_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		negative, magnitude := u.unpack_int_full() or { panic('unpack_int_full(${c.data.hex()})') }
		assert negative == c.negative, 'sign for ${c.data.hex()}'
		assert magnitude == c.magnitude, 'magnitude for ${c.data.hex()}'
	}
}

const unpack_null_wire = borrow_wire_bytes('\xf6')

fn test_unpack_int_rejects_a_non_integer_initial_byte() {
	mut u := cbor.new_unpacker(unpack_null_wire, cbor.DecodeOpts{})
	if _ := u.unpack_int() {
		assert false, 'null is not an integer'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
}

// ---------------------------------------------------------------------
// Unpacker: break codes
// ---------------------------------------------------------------------

const unpack_break_wire = borrow_wire_bytes('\xff')
const unpack_uint_zero_wire = borrow_wire_bytes('\x00')

fn test_peek_break_looks_without_consuming() {
	mut u := cbor.new_unpacker(unpack_break_wire, cbor.DecodeOpts{})
	assert u.peek_break()
	assert u.pos == 0, 'peek_break must not advance the cursor'

	mut other := cbor.new_unpacker(unpack_uint_zero_wire, cbor.DecodeOpts{})
	assert other.peek_break() == false
	assert other.pos == 0

	empty := cbor.new_unpacker([]u8{}, cbor.DecodeOpts{})
	assert empty.peek_break() == false
}

fn test_expect_break_consumes_a_break_and_errors_otherwise() {
	mut ok := cbor.new_unpacker(unpack_break_wire, cbor.DecodeOpts{})
	ok.expect_break() or { panic('0xff must be accepted') }
	assert ok.done()

	mut bad := cbor.new_unpacker(unpack_uint_zero_wire, cbor.DecodeOpts{})
	if _ := bad.expect_break() {
		assert false, '0x00 is not a break code'
	}
	// NOTE: expect_break reads the byte before rejecting it, so unlike
	// unpack_bool it does not roll the cursor back.
	assert bad.pos == 1
}

// ---------------------------------------------------------------------
// Packer: booleans, floats and buffer controls
// ---------------------------------------------------------------------

fn test_pack_bool_emits_the_two_simple_value_bytes() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 2 })
	p.pack_bool(false)
	got_false := p.bytes()
	assert got_false.len == 1 && got_false[0] == 0xf4
	p.pack_bool(true)
	both := p.bytes()
	assert both.len == 2 && both[0] == 0xf4 && both[1] == 0xf5
}

const pack_half_max_wire = borrow_wire_bytes('\xf9\x7b\xff')
const pack_double_0_1_wire = borrow_wire_bytes('\xfb\x3f\xb9\x99\x99\x99\x99\x99\x9a')
const pack_half_inf_wire = borrow_wire_bytes('\xf9\x7c\x00')
const pack_half_nan_wire = borrow_wire_bytes('\xf9\x7e\x00')

fn test_pack_float_picks_the_shortest_preserving_width() {
	// Values exactly representable as half collapse to 3 bytes.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 9 })
	p.pack_float(1.0)
	assert p.bytes() == unpack_half_one_wire, '1.0 must encode as a half'
	p.reset()
	p.pack_float(1.5)
	assert p.bytes() == unpack_half_one_and_a_half_wire, '1.5 must encode as a half'
	p.reset()
	p.pack_float(65504.0) // the largest finite half
	assert p.bytes() == pack_half_max_wire, '65504.0 is still a half'

	// A value with no half reading falls to single, then to double.
	p.reset()
	p.pack_float(0.1)
	assert p.bytes() == pack_double_0_1_wire, '0.1 must encode as a double'

	// Specials always collapse to a half, including NaN, which is normalised
	// to the quiet NaN rather than reproducing the input payload.
	p.reset()
	p.pack_float(f64(math.inf(1)))
	assert p.bytes() == pack_half_inf_wire
	p.reset()
	p.pack_float(f64(math.inf(-1)))
	assert p.bytes() == unpack_half_negative_inf_wire
	p.reset()
	p.pack_float(f64(math.nan()))
	assert p.bytes() == pack_half_nan_wire
}

fn test_pack_float32_and_float16_bits_are_width_faithful() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 5 })
	p.pack_float32(f32(1.0))
	assert p.bytes() == unpack_single_one_wire
	p.reset()
	p.pack_float16_bits(u16(0x3c00))
	assert p.bytes() == unpack_half_one_wire
}

fn test_reset_empties_the_buffer() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 2 })
	p.pack_bool(true)
	p.pack_uint(7)
	assert p.bytes().len == 2
	p.reset()
	assert p.bytes().len == 0
	// The packer is reusable afterwards.
	p.pack_bool(false)
	got := p.bytes()
	assert got.len == 1 && got[0] == 0xf4
}

fn test_reserve_allocates_without_emitting_bytes() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	assert p.bytes().len == 0
	p.reserve(0)
	assert p.bytes().len == 0
	p.reserve(-1)
	assert p.bytes().len == 0
	p.reserve(4096)
	assert p.bytes().len == 0, 'reserve must not write anything'
	// A large write straight after a reserve still produces correct bytes.
	p.pack_bool(true)
	assert hx(p.bytes()) == 'f5'
	p.reset()
	for i in 0 .. 200 {
		p.pack_uint(u64(i))
	}
	assert p.bytes().len > 100, 'many writes must still accumulate'
}
