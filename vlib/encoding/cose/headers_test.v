// Tests for the Headers struct: encoding, decoding, canonical map order,
// extra labels, content-type variants and the "empty protected = empty
// bstr" rule of RFC 9052 §3.
module cose

import encoding.cbor
import encoding.hex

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
