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
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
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
