// Tests for COSE_Mac — multi-recipient MACed messages (direct mode).
module cose

import encoding.base64
import encoding.cbor
import encoding.hex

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
const sample_payload = 'This is the content.'.bytes()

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
