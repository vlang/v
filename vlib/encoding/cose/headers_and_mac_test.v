// Tests for the Headers struct: encoding, decoding, canonical map order,
// extra labels, content-type variants and the "empty protected = empty
// bstr" rule of RFC 9052 §3.
module cose

import encoding.cbor
import encoding.hex
import encoding.base64

fn test_empty_protected_is_zero_length() {
	h := Headers{}
	assert h.is_empty()
	enc := h.encode_protected()!
	assert enc.len == 0
}

fn test_alg_only_protected_matches_es256_vector() {
	mut h := Headers{}
	h.algorithm = .es256
	enc := h.encode_protected()!
	// canonical CBOR map with one (1 -> -7) pair: A1 01 26
	assert enc == hex.decode('A10126')!
}

fn test_alg_and_ctyp_protected_matches_ecdsa01_vector() {
	mut h := Headers{}
	h.algorithm = .es256
	h.content_type_int = u64(0)
	enc := h.encode_protected()!
	// A2 01 26 03 00
	assert enc == hex.decode('A201260300')!
}

fn test_canonical_sorts_keys() {
	// Add labels out of order; canonical encoding must reorder them.
	mut h := Headers{}
	h.kid = 'k'.bytes()
	h.algorithm = .es256
	enc := h.encode_protected()!
	// kid (4) must come AFTER alg (1) in canonical order.
	// A2 01 26 04 41 6B
	assert enc == hex.decode('A201260441'.to_upper() + '6B')!
}

fn test_roundtrip_kid_and_alg() {
	mut h := Headers{}
	h.algorithm = .es256
	h.kid = 'my-key'.bytes()
	enc := h.encode_protected()!
	parsed := parse_protected(enc)!
	assert parsed.algorithm == ?Algorithm(.es256)
	assert (parsed.kid or { []u8{} }) == 'my-key'.bytes()
}

fn test_unknown_int_label_preserved_on_roundtrip() {
	mut h := Headers{}
	h.algorithm = .es256
	h.extra_int_labels << HeaderEntry{
		label: 99
		value: cbor.new_text('hello')
	}
	enc := h.encode_protected()!
	parsed := parse_protected(enc)!
	assert parsed.algorithm == ?Algorithm(.es256)
	assert parsed.extra_int_labels.len == 1
	assert parsed.extra_int_labels[0].label == 99
	assert (parsed.extra_int_labels[0].value.as_string() or { '' }) == 'hello'
}

fn test_text_label_preserved_on_roundtrip() {
	mut h := Headers{}
	h.extra_text_labels << TextHeaderEntry{
		label: 'app-id'
		value: cbor.new_int(42)
	}
	enc := h.encode_protected()!
	parsed := parse_protected(enc)!
	assert parsed.extra_text_labels.len == 1
	assert parsed.extra_text_labels[0].label == 'app-id'
	assert (parsed.extra_text_labels[0].value.as_int() or { 0 }) == 42
}

fn test_content_type_text_form_roundtrips() {
	mut h := Headers{}
	h.content_type_text = 'application/cbor'
	enc := h.encode_protected()!
	parsed := parse_protected(enc)!
	assert (parsed.content_type_text or { '' }) == 'application/cbor'
	assert parsed.content_type_int == none
}

fn test_critical_array_roundtrips() {
	mut h := Headers{}
	h.algorithm = .es256
	h.critical = [i64(99), i64(100)]
	enc := h.encode_protected()!
	parsed := parse_protected(enc)!
	assert parsed.critical == [i64(99), i64(100)]
}

fn test_unknown_alg_falls_back_to_extra_label() {
	// 1 -> -1000 is a valid CBOR map but not a known alg. Per
	// RFC 9052 §3 we should preserve the parameter rather than reject
	// the whole header — high-level sign/verify routines will fail
	// later with a clear error if the algorithm is actually needed.
	bad := hex.decode('A10139' + '03E7')! // -1000 = negative arg 999 (0x03E7)
	parsed := parse_protected(bad)!
	assert parsed.algorithm == none
	assert parsed.extra_int_labels.len == 1
	assert parsed.extra_int_labels[0].label == 1
}

fn test_text_algorithm_falls_back_to_extra_label() {
	parsed := parse_protected(hex.decode('a10163666f6f')!)!
	assert parsed.algorithm == none
	assert parsed.extra_int_labels.len == 1
	assert parsed.extra_int_labels[0].label == 1
	assert parsed.extra_int_labels[0].value.as_string() == ?string('foo')
}

fn test_rejects_numeric_content_type_above_coap_range() {
	if _ := parse_protected(hex.decode('a1031a00010000')!) {
		assert false, 'numeric content types above 65535 must be rejected'
	} else {
		assert err.msg().contains('content type exceeds 65535')
	}
	if _ := check_protected_headers(Headers{
		content_type_int: u64(65536)
	}, Headers{})
	{
		assert false, 'message creation must reject out-of-range content types'
	} else {
		assert err.msg().contains('content type exceeds 65535')
	}
}

fn test_rejects_iv_and_partial_iv_in_same_security_layer() {
	for buckets in [
		[
			Headers{
				iv:         [u8(1)]
				partial_iv: [u8(2)]
			},
			Headers{},
		],
		[
			Headers{
				iv: [u8(1)]
			},
			Headers{
				partial_iv: [u8(2)]
			},
		],
	] {
		if _ := check_protected_headers(buckets[0], buckets[1]) {
			assert false, 'iv and partial iv must be mutually exclusive'
		} else {
			assert err.msg().contains('iv and partial iv')
		}
	}
}

fn test_rejects_partial_iv_longer_than_13_bytes() {
	for headers in [
		Headers{
			partial_iv: []u8{len: 14}
		},
	] {
		if _ := headers.encode_map() {
			assert false, 'Partial IV must not exceed 13 bytes'
		} else {
			assert err.msg().contains('partial iv exceeds 13 bytes')
		}
	}
	if _ := parse_protected(hex.decode('a1064e' + '00'.repeat(14))!) {
		assert false, 'decoded Partial IV must not exceed 13 bytes'
	} else {
		assert err.msg().contains('partial iv exceeds 13 bytes')
	}
}

fn test_encode_rejects_duplicate_header_labels() {
	for headers in [
		Headers{
			algorithm:        .es256
			extra_int_labels: [
				HeaderEntry{
					label: 1
					value: cbor.new_int(-7)
				},
			]
		},
		Headers{
			extra_int_labels: [
				HeaderEntry{
					label: 42
					value: cbor.new_int(1)
				},
				HeaderEntry{
					label: 42
					value: cbor.new_int(2)
				},
			]
		},
		Headers{
			extra_text_labels: [
				TextHeaderEntry{
					label: 'private'
					value: cbor.new_int(1)
				},
				TextHeaderEntry{
					label: 'private'
					value: cbor.new_int(2)
				},
			]
		},
	] {
		if _ := headers.encode_map() {
			assert false, 'duplicate labels must be rejected before encoding'
		} else {
			assert err.msg().contains('duplicate header label')
		}
	}
}

fn test_message_encoders_validate_unprotected_headers() {
	invalid := Headers{
		kid:              'kid'.bytes()
		extra_int_labels: [
			HeaderEntry{
				label: label_kid
				value: cbor.new_bytes('duplicate'.bytes())
			},
		]
	}
	if _ := Sign1Message{
		unprotected: invalid
	}.encode(false)
	{
		assert false, 'Sign1 encoder must validate unprotected headers'
	}
	if _ := Mac0Message{
		unprotected: invalid
	}.encode(false)
	{
		assert false, 'Mac0 encoder must validate unprotected headers'
	}
	if _ := SignMessage{
		unprotected: invalid
		signatures:  [Signature{}]
	}.encode(false)
	{
		assert false, 'Sign encoder must validate unprotected headers'
	}
	if _ := MacMessage{
		unprotected: invalid
		recipients:  [Recipient{}]
	}.encode(false)
	{
		assert false, 'Mac encoder must validate unprotected headers'
	}
}

fn test_parse_rejects_duplicate_int_labels() {
	// map with duplicate alg labels: {1: -7, 1: -8}
	dup := hex.decode('A201260127')!
	if _ := parse_protected(dup) {
		assert false, 'duplicate integer labels must be rejected'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('duplicate header label 1')
	}
}

fn test_parse_rejects_duplicate_text_labels() {
	// map with duplicate text labels: {"x": 0, "x": 1}
	dup := hex.decode('A2617800617801')!
	if _ := parse_protected(dup) {
		assert false, 'duplicate text labels must be rejected'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('duplicate header label "x"')
	}
}

fn test_rejects_duplicate_critical_labels() {
	for encoded in [
		hex.decode('a2012602820101')!,
		hex.decode('a2028261786178617800')!,
	] {
		if _ := parse_protected(encoded) {
			assert false, 'crit labels must be unique'
		} else {
			assert err.msg().contains('crit contains duplicate label')
		}
	}
}

fn test_rejects_labels_repeated_across_header_buckets() {
	mut protected := Headers{}
	protected.algorithm = .es256
	mut unprotected := Headers{}
	unprotected.algorithm = .es256
	if _ := check_protected_headers(protected, unprotected) {
		assert false, 'integer labels must not appear in both header buckets'
	} else {
		assert err.msg().contains('both protected and unprotected')
	}

	protected = Headers{
		extra_text_labels: [
			TextHeaderEntry{
				label: 'app'
				value: cbor.new_int(1)
			},
		]
	}
	unprotected = Headers{
		extra_text_labels: [
			TextHeaderEntry{
				label: 'app'
				value: cbor.new_int(2)
			},
		]
	}
	if _ := check_protected_headers(protected, unprotected) {
		assert false, 'text labels must not appear in both header buckets'
	} else {
		assert err.msg().contains('both protected and unprotected')
	}
}

fn test_rejects_present_empty_crit() {
	if _ := parse_protected(hex.decode('a10280')!) {
		assert false, 'a present crit array must not be empty'
	} else {
		assert err.msg().contains('crit array must not be empty')
	}
}

fn test_preserves_text_labels_in_crit_for_validation() {
	mut h := Headers{}
	h.algorithm = .es256
	h.critical = [i64(1)]
	h.critical_text = ['app']
	h.extra_text_labels = [
		TextHeaderEntry{
			label: 'app'
			value: cbor.new_int(1)
		},
	]
	parsed := parse_protected(h.encode_protected()!)!
	assert parsed.critical == [i64(1)]
	assert parsed.critical_text == ['app']
	if _ := check_protected_headers(parsed, Headers{}) {
		assert false, 'text crit labels must be assessed during validation'
	} else {
		assert err.msg().contains('crit lists unknown label "app"')
	}
}

fn test_crit_rejects_its_own_label() {
	protected := Headers{
		critical: [i64(2)]
	}
	if _ := check_protected_headers(protected, Headers{}) {
		assert false, 'crit must not list label 2 itself'
	} else {
		assert err.msg().contains('crit must not list itself')
	}
}

fn test_extra_int_labels_reject_modelled_labels() {
	for label in [i64(2), 3, 4, 5, 6] {
		h := Headers{
			extra_int_labels: [
				HeaderEntry{
					label: label
					value: cbor.new_int(1)
				},
			]
		}
		if _ := h.encode_map() {
			assert false, 'modelled label ${label} must not be settable through extra_int_labels'
		} else {
			assert err.msg().contains('must not be set through extra_int_labels')
		}
	}
}

fn test_extra_alg_label_requires_int_or_text_value() {
	h := Headers{
		extra_int_labels: [
			HeaderEntry{
				label: 1
				value: cbor.new_bytes([u8(1)])
			},
		]
	}
	if _ := h.encode_map() {
		assert false, 'an extra alg label must carry an int or tstr value'
	} else {
		assert err.msg().contains('alg label is neither int nor tstr')
	}
}

fn test_extra_alg_label_still_round_trips() {
	h := Headers{
		extra_int_labels: [
			HeaderEntry{
				label: 1
				value: cbor.new_int(-1000)
			},
		]
	}
	parsed := parse_protected(h.encode_protected()!)!
	assert parsed.algorithm == none
	assert parsed.extra_int_labels.len == 1
	assert parsed.extra_int_labels[0].label == 1
	assert parsed.extra_int_labels[0].value.as_int() == ?i64(-1000)
}

fn test_accepts_well_formed_text_content_types() {
	for good in ['application/cbor', 'text/plain', 'application/coap-payload',
		'application/vnd.example+json', 'x/y', 'text/plain; charset=utf-8', 'application/cbor;a=1;b=2'] {
		h := Headers{
			content_type_text: good
		}
		parsed := parse_protected(h.encode_protected()!)!
		assert parsed.content_type_text == ?string(good)
	}
}

fn test_rejects_malformed_text_content_types() {
	// RFC 9052 §3.1 requires a type/subtype media type with no
	// surrounding whitespace; RFC 6838 §4.2 constrains each name.
	for bad in [' text/plain ', 'text/plain ', 'not-a-media-type', '', '///', 'a/b/c', 'text/',
		'/plain', '-x/y', 'x/(y)', '; charset=utf-8'] {
		h := Headers{
			content_type_text: bad
		}
		if _ := h.encode_map() {
			assert false, 'malformed content type "${bad}" must be rejected'
		} else {
			assert err.msg().contains('content type')
		}
	}
}

fn test_rejects_malformed_text_content_type_on_decode() {
	// {3: " text/plain "} — a peer may send what we refuse to build.
	encoded := cbor.encode(cbor.Value(cbor.Map{
		pairs: [
			cbor.MapPair{
				key:   cbor.new_int(3)
				value: cbor.new_text(' text/plain ')
			},
		]
	}), cbor.EncodeOpts{})!
	if _ := parse_headers_map(encoded) {
		assert false, 'a malformed content type must not survive decoding'
	} else {
		assert err.msg().contains('content type')
	}
}

fn test_numeric_content_type_shadows_an_unvalidated_text_one() {
	// `append_pairs` emits the int form when both are set, so the text
	// field never reaches the wire and must not be validated.
	h := Headers{
		content_type_int:  60
		content_type_text: 'not a media type'
	}
	parsed := parse_protected(h.encode_protected()!)!
	assert parsed.content_type_int == ?u64(60)
	assert parsed.content_type_text == none
}

fn test_accepts_media_type_parameters_containing_a_slash() {
	// Only the part before the first ';' is a media type; a parameter
	// value may itself contain '/' and must not be parsed as one.
	h := Headers{
		content_type_text: 'multipart/related; type="application/cbor"'
	}
	parsed := parse_protected(h.encode_protected()!)!
	assert parsed.content_type_text == ?string('multipart/related; type="application/cbor"')
}

// Tests for Sig_structure / MAC_structure construction. Reference values
// come from the cose-wg/Examples repository (Unlicense / public domain).
const sample_payload = 'This is the content.'.bytes()

// From ECDSA-01.json (ES256 sign1):
//   protected = bstr-wrapped CBOR map { alg: -7, ctyp: 0 }
//   external_aad = empty
//   payload = "This is the content."
//   ToBeSign_hex = 846A5369676E61747572653145A2012603004054...
fn test_sig_structure_sign1_matches_ecdsa01_vector() {
	body_protected := hex.decode('A201260300')!
	want :=
		hex.decode('846A5369676E61747572653145A2012603004054546869732069732074686520636F6E74656E742E')!
	got := sig_structure_sign1(body_protected, []u8{}, sample_payload)
	assert got == want
}

// From EdDSA-01.json (sign1):
//   protected = bstr-wrapped CBOR map { alg: -8, ctyp: 0 }
//   ToBeSign_hex = 846A5369676E61747572653145A2012703004054...
fn test_sig_structure_sign1_matches_eddsa01_vector() {
	body_protected := hex.decode('A201270300')!
	want :=
		hex.decode('846A5369676E61747572653145A2012703004054546869732069732074686520636F6E74656E742E')!
	got := sig_structure_sign1(body_protected, []u8{}, sample_payload)
	assert got == want
}

// From CWT/A_3.json (RFC 8392 Appendix A.3 — Signed CWT w/ ES256):
//   protected = bstr-wrapped { alg: -7 }
//   payload = the encoded CWT claims set
fn test_sig_structure_sign1_matches_cwt_a3_vector() {
	body_protected := hex.decode('A10126')!
	cwt_claims :=
		hex.decode('a70175636f61703a2f2f61732e6578616d706c652e636f6d02656572696b77037818636f61703a2f2f6c696768742e6578616d706c652e636f6d041a5612aeb0051a5610d9f0061a5610d9f007420b71')!
	want :=
		hex.decode('846A5369676E61747572653143A10126405850A70175636F61703A2F2F61732E6578616D706C652E636F6D02656572696B77037818636F61703A2F2F6C696768742E6578616D706C652E636F6D041A5612AEB0051A5610D9F0061A5610D9F007420B71')!
	got := sig_structure_sign1(body_protected, []u8{}, cwt_claims)
	assert got == want
}

// Sig_structure for COSE_Sign uses the "Signature" (no "1") tag and
// adds a sign_protected slot.
fn test_sig_structure_sign_includes_sign_protected() {
	body_protected := []u8{} // empty body protected
	sign_protected := hex.decode('A10126')! // {alg:-7}
	got := sig_structure_sign(body_protected, sign_protected, []u8{}, sample_payload)
	// 85 array(5) | 69 "Signature" (text 9) | 40 (empty bstr) |
	// 43 A10126 (3-byte bstr) | 40 (empty external) |
	// 54 (payload bstr 20) | "This is..."
	assert got[0] == 0x85
	assert got[1] == 0x69 // text(9)
	assert got[2..11] == 'Signature'.bytes()
	assert got[11] == 0x40 // empty body_protected
	assert got[12] == 0x43 // bstr of length 3
}

// From HMac-enc-01.json (HS256 mac0):
//   ToMac_hex = 84644D41433043A101054054...
fn test_mac_structure_mac0_matches_hmac_enc01_vector() {
	body_protected := hex.decode('A10105')! // {alg: 5} (HS256)
	want := hex.decode('84644D41433043A101054054546869732069732074686520636F6E74656E742E')!
	got := mac_structure_mac0(body_protected, []u8{}, sample_payload)
	assert got == want
}

fn test_external_aad_is_signed_in_sig_structure() {
	body_protected := hex.decode('A10126')!
	external := 'application context'.bytes()
	with_ext := sig_structure_sign1(body_protected, external, sample_payload)
	without_ext := sig_structure_sign1(body_protected, []u8{}, sample_payload)
	assert with_ext != without_ext
}

// Tests for RFC 9052 §4.4 / §6.3: the Sig_structure and MAC_structure
// must carry the protected bucket exactly as it was received, not a
// canonical re-serialisation of the parsed headers. A sender is free to
// use any legal CBOR encoding for that map, so re-encoding it would
// change the bytes under the signature and reject valid messages.

// Same ed25519 key pair as the cose-wg ed25519-sig-01 vector; EdDSA is
// deterministic (RFC 8032 §5.1.6), so these messages are reproducible.
// The fixtures are re-declared here instead of being shared with
// sign1_test.v because `v test` compiles each _test.v file on its own,
// so a file borrowing constants from a sibling could not be run alone.
const nc_eddsa_d_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60'
const nc_eddsa_x_hex = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a'
const nc_eddsa_d = hex.decode(nc_eddsa_d_hex)!
const nc_eddsa_x = hex.decode(nc_eddsa_x_hex)!
const nc_text = 'This is the content.'

// A protected bucket holding {1: -8 (EdDSA), 3: 0 (content type)} with
// the two labels in non-canonical order: label 3 comes before label 1.
// Canonical CBOR would emit a2 01 27 03 00.
const nc_sign1_protected = [u8(0xa2), 0x03, 0x00, 0x01, 0x27]

// The same map for a MAC message: {1: 5 (HMAC 256/256), 3: 0}, again
// with label 3 first. Canonical would be a2 01 05 03 00.
const nc_mac0_protected = [u8(0xa2), 0x03, 0x00, 0x01, 0x05]

// build_sign1_with_protected hand-assembles a COSE_Sign1 whose protected
// bstr is `raw` verbatim, signing over the Sig_structure built from those
// exact bytes.
fn build_sign1_with_protected(raw []u8, payload []u8, key Key) ![]u8 {
	tbs := sig_structure_sign1(raw, []u8{}, payload)
	sig := sign_with_key(.eddsa, key, tbs)!
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_sign1)
	p.pack_array_header(4)
	p.pack_bytes(raw)
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes(payload)
	p.pack_bytes(sig)
	return p.bytes()
}

// build_mac0_with_protected does the same for a COSE_Mac0.
fn build_mac0_with_protected(raw []u8, payload []u8, key Key) ![]u8 {
	tbm := mac_structure_mac0(raw, []u8{}, payload)
	tag := compute_mac(.hmac_256_256, key, tbm)!
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_mac0)
	p.pack_array_header(4)
	p.pack_bytes(raw)
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes(payload)
	p.pack_bytes(tag)
	return p.bytes()
}

// Keep the messages encoded so each test decodes its own mutable headers.
const nc_payload = nc_text.bytes()
const nc_private_key = Key.okp_private(.ed25519, nc_eddsa_x, nc_eddsa_d)
const nc_public_key = Key.okp_public(.ed25519, nc_eddsa_x)
const nc_mac_key = Key.symmetric([]u8{len: 32, init: 0x42})
const nc_sign1_message = build_sign1_with_protected(nc_sign1_protected, nc_payload, nc_private_key)!
const nc_mac0_message = build_mac0_with_protected(nc_mac0_protected, nc_payload, nc_mac_key)!

fn test_verify1_accepts_non_canonically_encoded_protected_header() {
	// Re-encoding the parsed headers would produce a2 01 27 03 00 and
	// break the signature; verification must use the received bytes.
	assert verify1(nc_sign1_message, nc_public_key)! == nc_payload
}

fn test_verify_mac0_accepts_non_canonically_encoded_protected_header() {
	assert verify_mac0(nc_mac0_message, nc_mac_key)! == nc_payload
}

fn test_verification_rejects_mutated_decoded_protected_headers() {
	mut signed := Sign1Message.decode(nc_sign1_message)!
	signed.protected.kid = 'changed'.bytes()
	if _ := signed.encode(true) {
		assert false, 'Sign1 encoding must reject a mutated protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}
	if _ := signed.verify(nc_public_key, nc_payload, []u8{}) {
		assert false, 'Sign1 verification must reject a mutated protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}

	mut maced := Mac0Message.decode(nc_mac0_message)!
	maced.protected.kid = 'changed'.bytes()
	if _ := maced.encode(true) {
		assert false, 'Mac0 encoding must reject a mutated protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}
	if _ := maced.verify(nc_mac_key, nc_payload, []u8{}) {
		assert false, 'Mac0 verification must reject a mutated protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}
}

fn test_sign1_decode_encode_round_trips_non_canonical_protected_bytes() {
	decoded := Sign1Message.decode(nc_sign1_message)!
	assert decoded.wire_protected_bytes()! == nc_sign1_protected
	// The parsed view is still correct, it is just not what goes into
	// the Sig_structure.
	assert (decoded.protected.algorithm or { Algorithm.es256 }) == .eddsa
	assert (decoded.protected.content_type_int or { u64(1) }) == u64(0)
	assert decoded.protected.encode_protected()! == [u8(0xa2), 0x01, 0x27, 0x03, 0x00]
	// The rest of this message is canonically encoded, so preserving the
	// protected bucket is enough to reproduce it byte for byte.
	assert decoded.encode(true)! == nc_sign1_message
}

fn test_mac0_decode_encode_round_trips_non_canonical_protected_bytes() {
	decoded := Mac0Message.decode(nc_mac0_message)!
	assert decoded.wire_protected_bytes()! == nc_mac0_protected
	assert decoded.encode(true)! == nc_mac0_message
}

fn test_sign1_resigning_drops_the_decoded_protected_bytes() {
	mut decoded := Sign1Message.decode(nc_sign1_message)!
	// Change the headers, then re-sign: the stale bytes from `decode`
	// must not survive, otherwise the new signature would cover headers
	// that are no longer the ones in the message.
	decoded.protected.content_type_int = none
	decoded.sign(nc_private_key, nc_payload, []u8{})!
	assert decoded.wire_protected_bytes()! == [u8(0xa1), 0x01, 0x27]

	out := decoded.encode(true)!
	assert out != nc_sign1_message
	assert verify1(out, nc_public_key)! == nc_payload
}

fn test_mac0_recomputing_drops_the_decoded_protected_bytes() {
	mut decoded := Mac0Message.decode(nc_mac0_message)!
	decoded.protected.content_type_int = none
	decoded.compute(nc_mac_key, nc_payload, []u8{})!
	assert decoded.wire_protected_bytes()! == [u8(0xa1), 0x01, 0x05]

	out := decoded.encode(true)!
	assert out != nc_mac0_message
	assert verify_mac0(out, nc_mac_key)! == nc_payload
}

fn test_resigning_validates_current_header_presence() {
	mut decoded := Sign1Message.decode(nc_sign1_message)!
	decoded.protected.content_type_int = none
	decoded.protected.critical = [i64(label_content_type)]
	if _ := decoded.sign(nc_private_key, nc_payload, []u8{}) {
		assert false, 'resigning must validate labels in the current header fields'
	} else {
		assert err.msg().contains('but it is not present')
	}
}

fn test_failed_signing_and_macing_preserve_received_protected_bytes() {
	mut signed := Sign1Message.decode(nc_sign1_message)!
	if _ := signed.sign(nc_public_key, nc_payload, []u8{}) {
		assert false, 'signing with a public key must fail'
	}
	assert signed.wire_protected_bytes()! == nc_sign1_protected
	assert signed.encode(true)! == nc_sign1_message
	signed.verify(nc_public_key, nc_payload, []u8{})!

	mut maced := Mac0Message.decode(nc_mac0_message)!
	if _ := maced.compute(Key.symmetric([u8(1)]), nc_payload, []u8{}) {
		assert false, 'MAC computation with a short key must fail'
	}
	assert maced.wire_protected_bytes()! == nc_mac0_protected
	assert maced.encode(true)! == nc_mac0_message
	maced.verify(nc_mac_key, nc_payload, []u8{})!
}

fn test_messages_built_in_memory_still_use_canonical_protected_bytes() {
	mut hp := Headers{}
	hp.algorithm = .eddsa
	hp.content_type_int = u64(0)

	mut m := Sign1Message{
		protected: hp
		payload:   nc_payload
	}
	assert m.wire_protected_bytes()! == [u8(0xa2), 0x01, 0x27, 0x03, 0x00]
	m.sign(nc_private_key, nc_payload, []u8{})!
	assert m.wire_protected_bytes()! == [u8(0xa2), 0x01, 0x27, 0x03, 0x00]
}

// sign1_with_split_protected builds a COSE_Sign1 whose signature covers
// `structure_protected` while the wire carries `wire_protected`. The
// algorithm goes in the unprotected bucket, as the cose-wg sign-pass-01
// vector does, so the two buckets can differ without the protected one
// carrying anything.
fn sign1_with_split_protected(structure_protected []u8, wire_protected []u8, payload []u8, key Key) ![]u8 {
	tbs := sig_structure_sign1(structure_protected, []u8{}, payload)
	sig := sign_with_key(.eddsa, key, tbs)!
	mut unprotected := Headers{}
	unprotected.algorithm = .eddsa
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_sign1)
	p.pack_array_header(4)
	p.pack_bytes(wire_protected)
	p.pack_value(unprotected.to_value())!
	p.pack_bytes(payload)
	p.pack_bytes(sig)
	return p.bytes()
}

fn test_empty_protected_bucket_keeps_its_spelling_but_not_its_bytes() {
	priv := Key.okp_private(.ed25519, nc_eddsa_x, nc_eddsa_d)
	mut pub_key := Key.okp_public(.ed25519, nc_eddsa_x)
	pub_key.alg = .eddsa
	payload := nc_text.bytes()

	// RFC 9052 §3 lets a sender spell an empty protected map instead of
	// the preferred zero-length bstr, and requires recipients to accept
	// it; §4.4 requires the Sig_structure to use a zero-length bstr when
	// there are no protected attributes. So the signature covers h'',
	// while the wire keeps whichever spelling arrived. h'a0' is the
	// shortest of those spellings: the indefinite-length form and the
	// non-minimal length prefixes mean the same thing.
	for spelling in [[u8(0xa0)], [u8(0xbf), 0xff], [u8(0xb8), 0x00]] {
		msg := sign1_with_split_protected([]u8{}, spelling, payload, priv)!
		decoded := Sign1Message.decode(msg)!
		assert decoded.protected.is_empty()
		assert decoded.protected.encode_protected()! == []u8{}
		assert decoded.wire_protected_bytes()! == spelling
		assert decoded.structure_protected_bytes()! == []u8{}
		assert decoded.encode(true)! == msg
		assert verify1(msg, pub_key)! == payload
	}

	// The converse must not hold: a signature computed over the spelled
	// bytes is not a signature over the structure the RFC prescribes, and
	// accepting both would make the choice a fallback rather than a rule.
	wrong := sign1_with_split_protected([u8(0xa0)], [u8(0xa0)], payload, priv)!
	if _ := verify1(wrong, pub_key) {
		assert false, 'a signature computed over the empty-map spelling must not verify'
	}
}

// A body bucket holding {4: h'6b' (kid), 3: 0 (content type)} with the
// labels in non-canonical order. Canonical would be a2 03 00 04 41 6b.
const nc_body_protected = [u8(0xa2), 0x04, 0x41, 0x6b, 0x03, 0x00]

fn test_sign_uses_the_received_protected_bytes_for_body_and_signer() {
	priv := Key.okp_private(.ed25519, nc_eddsa_x, nc_eddsa_d)
	pub_key := Key.okp_public(.ed25519, nc_eddsa_x)
	payload := nc_text.bytes()

	// COSE_Sign feeds both the body and the per-signer bucket into the
	// Sig_structure, so both have to survive the decode.
	tbs := sig_structure_sign(nc_body_protected, nc_sign1_protected, []u8{}, payload)
	sig := sign_with_key(.eddsa, priv, tbs)!
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_sign)
	p.pack_array_header(4)
	p.pack_bytes(nc_body_protected)
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes(payload)
	p.pack_array_header(1)
	p.pack_array_header(3)
	p.pack_bytes(nc_sign1_protected)
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes(sig)
	msg := p.bytes()

	decoded := SignMessage.decode(msg)!
	decoded.verify(0, pub_key)!
	assert decoded.wire_protected_bytes()! == nc_body_protected
	assert decoded.signatures[0].wire_protected_bytes()! == nc_sign1_protected
	assert decoded.encode(true)! == msg
	mut modified := decoded
	modified.signatures[0].protected.kid = 'changed'.bytes()
	if _ := modified.encode(true) {
		assert false, 'Sign encoding must reject a mutated signer protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}
	if _ := modified.verify(0, pub_key) {
		assert false, 'Sign verification must reject a mutated signer protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}
}

fn test_mac_uses_the_received_protected_bytes_for_body() {
	key := Key.symmetric([]u8{len: 32, init: 0x42})
	payload := nc_text.bytes()

	// Only the body bucket is covered by the MAC_structure. A direct
	// recipient is required to have an empty protected bucket.
	tbm := mac_structure_mac(nc_mac0_protected, []u8{}, payload)
	tag := compute_mac(.hmac_256_256, key, tbm)!
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_mac)
	p.pack_array_header(5)
	p.pack_bytes(nc_mac0_protected)
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes(payload)
	p.pack_bytes(tag)
	p.pack_array_header(1)
	p.pack_array_header(3)
	p.pack_bytes([]u8{})
	p.pack_value(Headers{
		extra_int_labels: [
			HeaderEntry{
				label: label_alg
				value: cbor.new_int(alg_direct)
			},
		]
	}.to_value())!
	p.pack_bytes([]u8{})
	msg := p.bytes()

	assert verify_mac(msg, key)! == payload
	decoded := MacMessage.decode(msg)!
	assert decoded.wire_protected_bytes()! == nc_mac0_protected
	assert decoded.recipients[0].wire_protected_bytes()! == []u8{}
	assert decoded.encode(true)! == msg
	mut modified := decoded
	modified.recipients[0].protected.kid = 'changed'.bytes()
	if _ := modified.encode(true) {
		assert false, 'Mac encoding must reject a mutated recipient protected view'
	} else {
		assert err.msg().contains('modified after decoding')
	}
}

fn test_mac0_empty_protected_bucket_uses_a_zero_length_structure() {
	key := Key.symmetric([]u8{len: 32, init: u8(index)})
	payload := nc_text.bytes()

	// RFC 9052 §6.3 states the MAC_structure rule in the same terms as
	// §4.4 does for Sig_structure: no protected attributes means a
	// zero-length bstr, whatever spelling reached the wire.
	tbm := mac_structure_mac0([]u8{}, []u8{}, payload)
	tag := compute_mac(.hmac_256_256, key, tbm)!
	mut unprotected := Headers{}
	unprotected.algorithm = .hmac_256_256
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_mac0)
	p.pack_array_header(4)
	p.pack_bytes([u8(0xa0)])
	p.pack_value(unprotected.to_value())!
	p.pack_bytes(payload)
	p.pack_bytes(tag)
	msg := p.bytes()

	mut bound := key
	bound.alg = .hmac_256_256
	decoded := Mac0Message.decode(msg)!
	assert decoded.wire_protected_bytes()! == [u8(0xa0)]
	assert decoded.structure_protected_bytes()! == []u8{}
	assert decoded.encode(true)! == msg
	assert verify_mac0(msg, bound)! == payload
}

fn test_sign_empty_protected_buckets_use_zero_length_structures() {
	priv := Key.okp_private(.ed25519, nc_eddsa_x, nc_eddsa_d)
	mut pub_key := Key.okp_public(.ed25519, nc_eddsa_x)
	pub_key.alg = .eddsa
	payload := nc_text.bytes()

	// The body and the per-signer bucket each get the rule applied on
	// their own; here both arrive spelled as the empty map.
	tbs := sig_structure_sign([]u8{}, []u8{}, []u8{}, payload)
	sig := sign_with_key(.eddsa, priv, tbs)!
	mut unprotected := Headers{}
	unprotected.algorithm = .eddsa
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_sign)
	p.pack_array_header(4)
	p.pack_bytes([u8(0xa0)])
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes(payload)
	p.pack_array_header(1)
	p.pack_array_header(3)
	p.pack_bytes([u8(0xbf), 0xff])
	p.pack_value(unprotected.to_value())!
	p.pack_bytes(sig)
	msg := p.bytes()

	decoded := SignMessage.decode(msg)!
	assert decoded.wire_protected_bytes()! == [u8(0xa0)]
	assert decoded.structure_protected_bytes()! == []u8{}
	assert decoded.signatures[0].wire_protected_bytes()! == [u8(0xbf), 0xff]
	assert decoded.signatures[0].structure_protected_bytes()! == []u8{}
	assert decoded.encode(true)! == msg
	decoded.verify(0, pub_key)!
}

// Tests for COSE_Mac — multi-recipient MACed messages (direct mode).

const mac_direct_key = base64.url_decode('hJtXIZ2uSN5kbQfbtTNWbpdmhkV8FJG-Onbc6mxCcYg')
const mac_test_key = []u8{len: 32, init: 1}
const mac_test_payload = 'payload'.bytes()

fn encode_mac_unchecked(m MacMessage) ![]u8 {
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_mac)
	p.pack_array_header(5)
	p.pack_bytes(m.wire_protected_bytes()!)
	p.pack_value(m.unprotected.to_value())!
	if payload := m.payload {
		p.pack_bytes(payload)
	} else {
		p.pack_null()
	}
	p.pack_bytes(m.tag)
	p.pack_array_header(u64(m.recipients.len))
	for recipient in m.recipients {
		p.pack_array_header(3)
		p.pack_bytes(recipient.wire_protected_bytes()!)
		p.pack_value(recipient.unprotected.to_value())!
		p.pack_bytes(recipient.encrypted_key)
	}
	return p.bytes()
}

fn test_mac_direct_recipient_roundtrip() {
	key := Key.symmetric(mac_direct_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	mut hu_recip := Headers{}
	hu_recip.kid = 'our-secret'.bytes()
	recip := Recipient{
		unprotected: hu_recip
	}
	signed := mac('This is the content.'.bytes(), key,
		protected:  hp
		recipients: [
			recip,
		]
	)!
	msg := MacMessage.decode(signed)!
	assert msg.recipients.len == 1
	assert msg.tag.len == 32
	got := verify_mac(signed, key)!
	assert got == 'This is the content.'.bytes()
	if _ := verify_mac(signed, key, detached_payload: 'other'.bytes()) {
		assert false, 'detached input must not override an attached payload'
	} else {
		assert err.msg().contains('cannot be used when the message contains an attached payload')
	}
}

fn test_mac_rejects_no_recipients() {
	key := Key.symmetric(mac_direct_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	if _ := mac(mac_test_payload, key, protected: hp) {
		assert false, 'must reject zero recipients'
	} else {
		assert err.msg().contains('exactly one recipient')
	}
}

fn test_mac_direct_mode_rejects_multiple_recipients() {
	key := Key.symmetric(mac_test_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	if _ := mac(mac_test_payload, key,
		protected:  hp
		recipients: [
			Recipient{},
			Recipient{},
		]
	) {
		assert false, 'direct mode must reject multiple recipients on creation'
	} else {
		assert err.msg().contains('exactly one recipient')
	}

	signed := mac(mac_test_payload, key, protected: hp, recipients: [Recipient{}])!
	mut decoded := MacMessage.decode(signed)!
	decoded.recipients << decoded.recipients[0]
	if _ := decoded.encode(true) {
		assert false, 'low-level encoding must reject multiple direct recipients'
	} else {
		assert err.msg().contains('exactly one recipient')
	}
	if _ := verify_mac(encode_mac_unchecked(decoded)!, key) {
		assert false, 'direct mode must reject multiple recipients on verification'
	} else {
		assert err.msg().contains('exactly one recipient')
	}
}

fn test_mac_decode_rejects_huge_recipients_count() {
	// COSE_Mac with a recipients-array length declared as 4 billion;
	// the sanity cap must reject it without allocating that much memory.
	mut bad := []u8{cap: 12}
	bad << 0xD8 // tag
	bad << 0x61 // tag 97
	bad << 0x85 // array(5)
	bad << 0x40 // bstr(0) — protected
	bad << 0xA0 // map(0) — unprotected
	bad << 0x40 // bstr(0) — payload
	bad << 0x40 // bstr(0) — tag
	// recipients array header: 0x9A 0xFFFFFFFF
	bad << 0x9A
	bad << 0xFF
	bad << 0xFF
	bad << 0xFF
	bad << 0xFF
	if _ := MacMessage.decode(bad) {
		assert false, 'must reject huge recipients count'
	} else {
		assert err is MalformedMessage
	}
}

fn test_mac_recipient_alg_direct_auto_added() {
	key := Key.symmetric(mac_direct_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	mut hu_recip := Headers{}
	hu_recip.kid = 'r1'.bytes()
	recip := Recipient{
		unprotected: hu_recip
	}
	signed := mac('p'.bytes(), key, protected: hp, recipients: [recip])!
	msg := MacMessage.decode(signed)!
	// The recipient's unprotected header must carry alg = direct (-6).
	first := msg.recipients[0]
	mut found_direct := false
	for e in first.unprotected.extra_int_labels {
		if e.label == 1 {
			if v := e.value.as_int() {
				if v == -6 {
					found_direct = true
				}
			}
		}
	}
	assert found_direct
}

fn test_mac_rejects_non_direct_recipient_algorithm() {
	key := Key.symmetric(mac_test_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	for recipient in [
		Recipient{
			protected: Headers{
				algorithm: .es256
			}
		},
		Recipient{
			unprotected: Headers{
				algorithm: .es256
			}
		},
	] {
		if _ := mac(mac_test_payload, key, protected: hp, recipients: [recipient]) {
			assert false, 'only direct recipient algorithms are supported'
		} else {
			assert err.msg().contains('protected headers must be empty')
				|| err.msg().contains('only direct')
		}
	}
}

fn test_mac_rejects_nonempty_direct_recipient_protected_headers() {
	key := Key.symmetric(mac_test_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	for protected in [
		Headers{
			extra_int_labels: [HeaderEntry{
				label: label_alg
				value: cbor.new_int(alg_direct)
			}]
		},
		Headers{
			kid: 'routing'.bytes()
		},
	] {
		if _ := mac(mac_test_payload, key,
			protected:  hp
			recipients: [Recipient{
				protected: protected
			}]
		) {
			assert false, 'direct recipients must have empty protected headers'
		} else {
			assert err.msg().contains('protected headers must be empty')
		}
	}
}

fn test_mac_rejects_nonempty_direct_encrypted_key() {
	key := Key.symmetric(mac_test_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	if _ := mac(mac_test_payload, key,
		protected:  hp
		recipients: [Recipient{
			encrypted_key: [u8(1)]
		}]
	) {
		assert false, 'creation must not discard a supplied encrypted key'
	} else {
		assert err.msg().contains('empty encrypted_key')
	}

	signed := mac(mac_test_payload, key, protected: hp, recipients: [Recipient{}])!
	mut msg := MacMessage.decode(signed)!
	msg.recipients[0].encrypted_key = [u8(1)]
	if _ := msg.encode(true) {
		assert false, 'low-level encoding must enforce direct recipient invariants'
	} else {
		assert err.msg().contains('empty encrypted_key')
	}
}

fn test_verify_mac_requires_direct_recipient_algorithm() {
	key := Key.symmetric(mac_test_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	signed := mac(mac_test_payload, key, protected: hp, recipients: [Recipient{}])!
	mut msg := MacMessage.decode(signed)!
	msg.recipients[0].unprotected = Headers{}
	if _ := msg.encode(true) {
		assert false, 'low-level encoding must require direct recipient algorithms'
	} else {
		assert err.msg().contains('missing alg = direct')
	}
	if _ := verify_mac(encode_mac_unchecked(msg)!, key) {
		assert false, 'verification must require alg = direct for every recipient'
	} else {
		assert err.msg().contains('missing alg = direct')
	}
}

fn test_mac_decodes_indefinite_length_arrays() {
	tag := [u8(1)]
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 14 })
	p.pack_array_indef()!
	p.pack_bytes([]u8{})
	p.pack_value(Headers{}.to_value())!
	p.pack_null()
	p.pack_bytes(tag)
	p.pack_array_indef()!
	p.pack_array_indef()!
	p.pack_bytes([]u8{})
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes([]u8{})
	p.pack_break()!
	p.pack_break()!
	p.pack_break()!
	msg := MacMessage.decode(p.bytes())!
	assert msg.payload == none
	assert msg.tag == tag
	assert msg.recipients.len == 1
}

// Tests for COSE_Mac0. HMAC tags are deterministic, so every test can
// match the reference vector bytes-exactly.
// HMAC-enc-01.json from cose-wg/Examples (Unlicense): HS256 mac0,
// implicit "direct" recipient, empty unprotected, no external AAD.
const hmac_hs256_key_b64u = 'hJtXIZ2uSN5kbQfbtTNWbpdmhkV8FJG-Onbc6mxCcYg'
const hmac_enc01_message = 'D18443A10105A054546869732069732074686520636F6E74656E742E5820A1A848D3471F9D61EE49018D244C824772F223AD4F935293F1789FC3A08D8C58'

const hmac_hs256_key = base64.url_decode(hmac_hs256_key_b64u)

fn test_mac0_hs256_matches_reference_vector() {
	key := Key.symmetric(hmac_hs256_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	got := mac0(sample_payload, key, protected: hp)!
	want := hex.decode(hmac_enc01_message)!
	assert got == want
}

fn test_verify_mac0_accepts_reference_vector() {
	key := Key.symmetric(hmac_hs256_key)
	msg := hex.decode(hmac_enc01_message)!
	payload := verify_mac0(msg, key)!
	assert payload == sample_payload
}

fn test_mac0_truncated_hs256_64_tag_size() {
	payload := 'hi'.bytes()
	key := Key.symmetric([]u8{len: 16, init: 0x42})
	mut hp := Headers{}
	hp.algorithm = .hmac_256_64
	signed := mac0(payload, key, protected: hp)!
	msg := Mac0Message.decode(signed)!
	// HMAC 256/64 truncates to 8 bytes per RFC 9053 §3.1.
	assert msg.tag.len == 8
	got := verify_mac0(signed, key)!
	assert got == payload
}

fn test_mac0_hs384_roundtrip() {
	payload := 'hello'.bytes()
	key := Key.symmetric([]u8{len: 48, init: 0x33})
	mut hp := Headers{}
	hp.algorithm = .hmac_384_384
	signed := mac0(payload, key, protected: hp)!
	msg := Mac0Message.decode(signed)!
	assert msg.tag.len == 48
	got := verify_mac0(signed, key)!
	assert got == payload
}

fn test_mac0_hs512_roundtrip() {
	payload := 'hello'.bytes()
	key := Key.symmetric([]u8{len: 64, init: 0x77})
	mut hp := Headers{}
	hp.algorithm = .hmac_512_512
	signed := mac0(payload, key, protected: hp)!
	msg := Mac0Message.decode(signed)!
	assert msg.tag.len == 64
	got := verify_mac0(signed, key)!
	assert got == payload
}

// HMAC-ENC-02: HS384 mac0 reference vector (cose-wg/Examples).
fn test_mac0_hs384_matches_reference_vector() {
	k := base64.url_decode('hJtXIZ2uSN5kbQfbtTNWbpdmhkV8FJG-Onbc6mxCcYgAESIzd4iZqiEiIyQlJico')
	key := Key.symmetric(k)
	mut hp := Headers{}
	hp.algorithm = .hmac_384_384
	got := mac0(sample_payload, key, protected: hp)!
	want :=
		hex.decode('D18443A10106A054546869732069732074686520636F6E74656E742E5830998D26C6459AAEECF44ED20CE00C8CCEDF0A1F3D22A92FC05DB08C5AEB1CB594CAAF5A5C5E2E9D01CCE7E77A93AA8C62')!
	assert got == want
}

// HMAC-ENC-03: HS512 mac0 reference vector (cose-wg/Examples).
fn test_mac0_hs512_matches_reference_vector() {
	k :=
		base64.url_decode('hJtXIZ2uSN5kbQfbtTNWbpdmhkV8FJG-Onbc6mxCcYgAESIzd4iZqiEiIyQlJicoqrvM3e7_paanqKmgsbKztA')
	key := Key.symmetric(k)
	mut hp := Headers{}
	hp.algorithm = .hmac_512_512
	got := mac0(sample_payload, key, protected: hp)!
	want :=
		hex.decode('D18443A10107A054546869732069732074686520636F6E74656E742E58404A555BF971F7C1891D9DDF304A1A132E2D6F817449474D813E6D04D65962BED8BBA70C17E1F5308FA39962959A4B9B8D7DA8E6D849B209DCD3E98CC0F11EDDF2')!
	assert got == want
}

fn test_verify_mac0_rejects_wrong_key() {
	wrong := Key.symmetric([u8(0x00)].repeat(32))
	msg := hex.decode(hmac_enc01_message)!
	if _ := verify_mac0(msg, wrong) {
		assert false, 'wrong key must not verify'
	} else {
		assert err is VerificationFailed
	}
}

fn test_verify_mac0_rejects_tampered_tag() {
	key := Key.symmetric(hmac_hs256_key)
	mut msg := hex.decode(hmac_enc01_message)!
	// Last byte is the tail of the tag bstr; flip a bit.
	msg[msg.len - 1] ^= 0x01
	if _ := verify_mac0(msg, key) {
		assert false, 'tampered tag must not verify'
	} else {
		assert err is VerificationFailed
	}
}

fn test_mac0_external_aad_is_authenticated() {
	key := Key.symmetric(hmac_hs256_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	a := mac0(sample_payload, key, protected: hp)!
	b := mac0(sample_payload, key, protected: hp, external_aad: 'context'.bytes())!
	assert a != b
}

fn test_mac0_detached_payload() {
	key := Key.symmetric(hmac_hs256_key)
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	signed := mac0([]u8{}, key, protected: hp, detached_payload: 'remote'.bytes())!
	msg := Mac0Message.decode(signed)!
	assert msg.payload == none
	got := verify_mac0(signed, key, detached_payload: 'remote'.bytes())!
	assert got == 'remote'.bytes()
}

fn test_verify_mac0_rejects_detached_override_of_attached_payload() {
	key := Key.symmetric([]u8{len: 32, init: 1})
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	maced := mac0('attached'.bytes(), key, protected: hp)!
	if _ := verify_mac0(maced, key, detached_payload: 'other'.bytes()) {
		assert false, 'detached input must not override an attached payload'
	} else {
		assert err.msg().contains('cannot be used when the message contains an attached payload')
	}
	msg := Mac0Message.decode(maced)!
	if _ := msg.verify(key, 'other'.bytes(), []u8{}) {
		assert false, 'low-level verification must not override an attached payload'
	} else {
		assert err.msg().contains('does not match the attached message payload')
	}
	mut uncomputed := Mac0Message{
		protected: hp
		payload:   'attached'.bytes()
	}
	if _ := uncomputed.compute(key, 'other'.bytes(), []u8{}) {
		assert false, 'low-level MAC computation must not override an attached payload'
	} else {
		assert err.msg().contains('does not match the attached message payload')
	}
}

const test_payload = 'payload'.bytes()
const key_32_hex = '11'.repeat(32)

fn test_mac0_rejects_undersized_hmac_keys() {
	algorithms := [Algorithm.hmac_256_64, .hmac_256_256, .hmac_384_384, .hmac_512_512]
	undersized := [15, 31, 47, 63]
	for i, alg in algorithms {
		mut hp := Headers{}
		hp.algorithm = alg
		if _ := mac0(test_payload, Key.symmetric([]u8{len: undersized[i]}), protected: hp) {
			assert false, '${alg.name()} must reject an undersized key'
		} else {
			assert err.msg().contains('key of at least')
		}
	}
}

fn test_mac0_enforces_key_operations() {
	mut hp := Headers{}
	hp.algorithm = .hmac_256_256
	key_bytes := []u8{len: 32, init: 1}
	mut create_key := Key.symmetric(key_bytes)
	create_key.key_ops = [.mac_verify]
	if _ := mac0(test_payload, create_key, protected: hp) {
		assert false, 'key_ops without mac_create must reject MAC creation'
	} else {
		assert err.msg().contains('key_ops')
	}

	signed := mac0(test_payload, Key.symmetric(key_bytes), protected: hp)!
	mut verify_key := Key.symmetric(key_bytes)
	verify_key.key_ops = [.mac_create]
	if _ := verify_mac0(signed, verify_key) {
		assert false, 'key_ops without mac_verify must reject MAC verification'
	} else {
		assert err.msg().contains('key_ops')
	}
}

fn test_mac0_rejects_invalid_header_buckets_on_creation() {
	key := Key.symmetric([]u8{len: 32, init: 1})
	mut protected := Headers{}
	protected.algorithm = .hmac_256_256
	if _ := mac0(test_payload, key,
		protected:   protected
		unprotected: Headers{
			algorithm: .hmac_256_256
		}
	) {
		assert false, 'MAC creation must reject duplicate header labels across buckets'
	} else {
		assert err is MalformedMessage
	}
}

fn test_unknown_decoded_key_algorithm_remains_constrained() {
	encoded := hex.decode('a30104031903e8205820' + key_32_hex)!
	key := Key.decode(encoded)!
	roundtripped := Key.decode(key.encode()!)!
	if _ := compute_mac(.hmac_256_256, roundtripped, test_payload) {
		assert false, 'an unsupported decoded algorithm must not become unconstrained'
	} else {
		assert err.msg().contains('unsupported algorithm 1000')
	}
}

fn test_text_decoded_key_algorithm_remains_constrained() {
	encoded := hex.decode('a301040363666f6f205820' + key_32_hex)!
	key := Key.decode(encoded)!
	roundtripped := Key.decode(key.encode()!)!
	if _ := compute_mac(.hmac_256_256, roundtripped, test_payload) {
		assert false, 'a text-valued decoded algorithm must not become unconstrained'
	} else {
		assert err.msg().contains('unsupported algorithm "foo"')
	}
}

fn test_key_decode_preserves_future_and_text_operations() {
	encoded := hex.decode('a3010404830a1903e866637573746f6d205820' + key_32_hex)!
	key := Key.decode(encoded)!
	roundtripped := Key.decode(key.encode()!)!
	roundtripped.check_operation(.mac_verify)!
	if _ := roundtripped.check_operation(.mac_create) {
		assert false, 'preserved unknown operations must not remove the key_ops restriction'
	} else {
		assert err.msg().contains('key_ops does not permit')
	}
	assert roundtripped.raw_key_ops.len == 2
}

fn test_key_decode_rejects_duplicate_operations() {
	for encoded in [
		hex.decode('a3010404820a0a205820' + key_32_hex)!,
		hex.decode('a30104048261616161205820' + key_32_hex)!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'key_ops entries must be unique'
		} else {
			assert err.msg().contains('duplicate key_ops entry')
		}
	}
}

fn test_key_decode_rejects_duplicate_labels() {
	for encoded in [
		hex.decode('a301040104205820' + key_32_hex)!,
		hex.decode('a40104617800617801205820' + key_32_hex)!,
		hex.decode('a401040305180307205820' + key_32_hex)!,
		hex.decode('a4010461780078017801205820' + key_32_hex)!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'duplicate COSE_Key labels must be rejected'
		} else {
			assert err.msg().contains('duplicate')
		}
	}
}

fn test_key_decode_rejects_non_label_map_keys() {
	encoded := hex.decode('a30104205820' + key_32_hex + '410000')!
	if _ := Key.decode(encoded) {
		assert false, 'COSE_Key labels must be integers or text strings'
	} else {
		assert err.msg().contains('label is neither int nor tstr')
	}
}

fn test_key_decode_rejects_symmetric_key_without_material() {
	if _ := Key.decode(hex.decode('a10104')!) {
		assert false, 'a symmetric COSE_Key must contain k'
	} else {
		assert err.msg().contains('missing k parameter')
	}
}

fn test_key_decode_rejects_present_empty_key_ops() {
	encoded := hex.decode('a301040480205820' + key_32_hex)!
	if _ := Key.decode(encoded) {
		assert false, 'a present key_ops array must not be empty'
	} else {
		assert err.msg().contains('key_ops array must not be empty')
	}
}

fn test_mac0_decodes_indefinite_length_outer_array() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_array_indef()!
	p.pack_bytes([]u8{})
	p.pack_value(Headers{}.to_value())!
	p.pack_null()
	p.pack_bytes([u8(1)])
	p.pack_break()!
	msg := Mac0Message.decode(p.bytes())!
	assert msg.payload == none
	assert msg.tag == [u8(1)]
}
