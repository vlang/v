// Tests for COSE_Sign1: roundtrip per algorithm and bytes-exact match
// against cose-wg/Examples reference vectors. EdDSA signatures are
// deterministic (RFC 8032 §5.1.6) so we can compare bytes directly;
// ECDSA signatures use a fresh nonce each run, so for ES* we test by
// verifying the message produced by another implementation and by
// round-tripping our own output through verify1.
module cose

import encoding.base64
import encoding.cbor
import encoding.hex
import crypto.ecdsa

// EdDSA ed25519-sig-01 from cose-wg/Examples (Unlicense).
const eddsa_d_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60'
const eddsa_x_hex = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a'
const eddsa_d = hex.decode(eddsa_d_hex)!
const eddsa_x = hex.decode(eddsa_x_hex)!
const eddsa_sig01_message_hex = 'D28445A201270300A10442313154546869732069732074686520636F6E74656E742E58407142FD2FF96D56DB85BEE905A76BA1D0B7321A95C8C4D3607C5781932B7AFB8711497DFA751BF40B58B3BCC32300B1487F3DB34085EEF013BF08F4A44D6FEF0D'
const eddsa_sig01_message = hex.decode(eddsa_sig01_message_hex)!

// ECDSA ecdsa-sig-01 from cose-wg/Examples.
const ecdsa_p256_x_b64u = 'usWxHK2PmfnHKwXPS54m0kTcGJ90UiglWiGahtagnv8'
const ecdsa_p256_y_b64u = 'IBOL-C3BttVivg-lSreASjpkttcsz-1rb7btKLv8EX4'
const ecdsa_p256_d_b64u = 'V8kgd2ZBRuh2dgyVINBUqpPDr7BOMGcF22CQMIUHtNM'
const ecdsa_p256_x = base64.url_decode(ecdsa_p256_x_b64u)
const ecdsa_p256_y = base64.url_decode(ecdsa_p256_y_b64u)
const ecdsa_p256_d = base64.url_decode(ecdsa_p256_d_b64u)
const ecdsa_sig01_message = 'D28445A201260300A10442313154546869732069732074686520636F6E74656E742E58406520BBAF2081D7E0ED0F95F76EB0733D667005F7467CEC4B87B9381A6BA1EDE8E00DF29F32A37230F39A842A54821FDD223092819D7728EFB9D3A0080B75380B'
const key_bound_unprotected_alg_message = 'D28440A201260442313154546869732069732074686520636F6E74656E742E584087DB0D2E5571843B78AC33ECB2830DF7B6E0A4D5B7376DE336B23C591C90C425317E56127FBE04370097CE347087B233BF722B64072BEB4486BDA4031D27244F'

const sample_payload = 'This is the content.'.bytes()
const test_payload = 'payload'.bytes()

fn sign1_unchecked(payload []u8, key Key, protected Headers, unprotected Headers) ![]u8 {
	body_protected := protected.encode_protected()!
	tbs := sig_structure_sign1(body_protected, []u8{}, payload)
	signature := sign_with_key(.eddsa, key, tbs)!
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true })
	p.pack_tag(tag_sign1)
	p.pack_array_header(4)
	p.pack_bytes(body_protected)
	p.pack_value(unprotected.to_value())!
	p.pack_bytes(payload)
	p.pack_bytes(signature)
	return p.bytes()
}

fn test_sign1_eddsa_matches_reference_vector() {
	// EdDSA is deterministic, so we can match the reference bytes-exact.
	key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	hp.content_type_int = u64(0)
	mut hu := Headers{}
	hu.kid = '11'.bytes()
	got := sign1(sample_payload, key, protected: hp, unprotected: hu)!
	assert got == eddsa_sig01_message
}

fn test_verify1_accepts_reference_eddsa_message() {
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	payload := verify1(eddsa_sig01_message, pub_key)!
	assert payload == sample_payload
}

fn test_verify1_accepts_reference_ecdsa_p256_message() {
	pub_key := Key.ec2_public(.p_256, ecdsa_p256_x, ecdsa_p256_y)
	msg := hex.decode(ecdsa_sig01_message)!
	payload := verify1(msg, pub_key)!
	assert payload == sample_payload
}

fn test_verify1_accepts_key_bound_unprotected_algorithm() {
	mut key := Key.ec2_public(.p_256, ecdsa_p256_x, ecdsa_p256_y)
	key.alg = .es256
	payload := verify1(hex.decode(key_bound_unprotected_alg_message)!, key)!
	assert payload == sample_payload
}

fn test_sign1_ecdsa_p256_roundtrip() {
	payload := 'hello'.bytes()
	priv_key := Key.ec2_private(.p_256, ecdsa_p256_x, ecdsa_p256_y, ecdsa_p256_d)
	pub_key := Key.ec2_public(.p_256, ecdsa_p256_x, ecdsa_p256_y)
	mut hp := Headers{}
	hp.algorithm = .es256
	mut hu := Headers{}
	hu.kid = '11'.bytes()
	signed := sign1(payload, priv_key, protected: hp, unprotected: hu)!
	got := verify1(signed, pub_key)!
	assert got == payload
}

fn test_verify1_rejects_tampered_payload() {
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut msg := eddsa_sig01_message.clone()
	// Find the last byte of the payload bstr and flip a bit. The payload
	// "This is the content." (20 bytes) starts after the unprotected
	// map. We flip the first content byte by scanning for the bstr
	// header 0x54 (bstr of length 20).
	mut idx := 0
	for idx < msg.len {
		if msg[idx] == 0x54 && idx + 20 < msg.len {
			break
		}
		idx++
	}
	msg[idx + 1] ^= 0x01
	if _ := verify1(msg, pub_key) {
		assert false, 'tampered payload must not verify'
	} else {
		assert err is VerificationFailed
	}
}

fn test_verify1_rejects_wrong_key() {
	// Use a different Ed25519 public key (zeros) to verify the reference
	// message — it must fail.
	wrong_x := []u8{len: 32, init: 0}
	pub_key := Key.okp_public(.ed25519, wrong_x)
	if _ := verify1(eddsa_sig01_message, pub_key) {
		assert false, 'wrong key must not verify'
	} else {
		assert err is VerificationFailed
	}
}

fn test_verify1_rejects_unknown_critical_label() {
	// Per RFC 9052 §3.1, a verifier MUST fail when `crit` lists a
	// label it does not understand. Build a message whose protected
	// header carries a crit list referencing label 99 (unknown).
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	hp.critical = [i64(99)]
	signed := sign1_unchecked(test_payload, priv_key, hp, Headers{})!
	if _ := verify1(signed, pub_key) {
		assert false, 'must reject unknown crit label'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('crit lists unknown label')
	}
}

fn test_verify1_accepts_known_critical_label() {
	// `crit` listing only known labels (e.g. label 1 = alg) must
	// not block verification.
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	hp.critical = [i64(1)]
	signed := sign1(test_payload, priv_key, protected: hp)!
	got := verify1(signed, pub_key)!
	assert got == test_payload
}

fn test_verify1_rejects_critical_in_unprotected_header() {
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	mut hu := Headers{}
	hu.critical = [i64(1)]
	signed := sign1_unchecked(test_payload, priv_key, hp, hu)!
	if _ := verify1(signed, pub_key) {
		assert false, 'crit in unprotected headers must be rejected'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('crit label must be in protected headers')
	}
}

fn test_verify1_rejects_critical_label_missing_from_protected_header() {
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	hp.critical = [i64(4)]
	mut hu := Headers{}
	hu.kid = 'kid-1'.bytes()
	signed := sign1_unchecked(test_payload, priv_key, hp, hu)!
	if _ := verify1(signed, pub_key) {
		assert false, 'crit labels must be present in protected headers'
	} else {
		assert err is MalformedMessage
		assert err.msg().contains('not present in protected headers')
	}
}

fn test_sign1_rejects_key_alg_mismatch() {
	// A key declaring `alg = ES256` must not be silently used for an
	// EdDSA signing call: this catches a common copy-paste mistake.
	mut key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	key.alg = .es256 // wrong intent for an OKP key
	mut hp := Headers{}
	hp.algorithm = .eddsa
	if _ := sign1(test_payload, key, protected: hp) {
		assert false, 'must reject alg mismatch'
	} else {
		assert err is AlgorithmMismatch
	}
}

fn test_sign1_rejects_invalid_header_buckets_on_creation() {
	key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	mut protected := Headers{}
	protected.algorithm = .eddsa
	for unprotected in [
		Headers{
			algorithm: .eddsa
		},
		Headers{
			critical: [i64(1)]
		},
	] {
		if _ := sign1(test_payload, key,
			protected:   protected
			unprotected: unprotected
		) {
			assert false, 'message creation must reject invalid header buckets'
		} else {
			assert err is MalformedMessage
		}
	}
}

fn test_sign1_decode_preserves_text_algorithm() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_array_header(4)
	p.pack_bytes(hex.decode('a10163666f6f')!)
	p.pack_value(Headers{}.to_value())!
	p.pack_null()
	p.pack_bytes([]u8{})
	msg := Sign1Message.decode(p.bytes())!
	assert msg.protected.algorithm == none
	assert msg.protected.extra_int_labels.len == 1
	assert msg.protected.extra_int_labels[0].value.as_string() == ?string('foo')
}

fn test_sign1_external_aad_changes_signature() {
	key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	a := sign1(test_payload, key, protected: hp)!
	b := sign1(test_payload, key, protected: hp, external_aad: 'context'.bytes())!
	assert a != b
}

fn test_sign1_detached_payload_omits_payload_in_message() {
	detached := 'remote payload'.bytes()
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	signed := sign1([]u8{}, priv_key,
		protected:        hp
		detached_payload: detached
	)!
	// The encoded message must contain a CBOR null where the payload
	// would normally be. Decode and check.
	msg := Sign1Message.decode(signed)!
	assert msg.payload == none
	// Verifier needs the detached bytes back.
	got := verify1(signed, pub_key, detached_payload: detached)!
	assert got == detached
}

fn test_verify1_rejects_detached_override_of_attached_payload() {
	attached := 'attached'.bytes()
	other := 'other'.bytes()
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	signed := sign1(attached, priv_key, protected: hp)!
	if _ := verify1(signed, pub_key, detached_payload: other) {
		assert false, 'detached input must not override an attached payload'
	} else {
		assert err.msg().contains('cannot be used when the message contains an attached payload')
	}
	msg := Sign1Message.decode(signed)!
	if _ := msg.verify(pub_key, other, []u8{}) {
		assert false, 'low-level verification must not override an attached payload'
	} else {
		assert err.msg().contains('does not match the attached message payload')
	}
	mut unsigned := Sign1Message{
		protected: hp
		payload:   attached
	}
	if _ := unsigned.sign(priv_key, other, []u8{}) {
		assert false, 'low-level signing must not override an attached payload'
	} else {
		assert err.msg().contains('does not match the attached message payload')
	}
}

fn test_sign1_untagged_roundtrip() {
	priv_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	pub_key := Key.okp_public(.ed25519, eddsa_x)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	signed := sign1(test_payload, priv_key, protected: hp, untagged: true)!
	// First byte must be 0x84 (array(4)), not 0xD2 (tag 18).
	assert signed[0] == 0x84
	got := verify1(signed, pub_key)!
	assert got == test_payload
}

fn test_sign1_enforces_key_operations() {
	mut signing_key := Key.okp_private(.ed25519, eddsa_x, eddsa_d)
	signing_key.key_ops = [.verify]
	mut hp := Headers{}
	hp.algorithm = .eddsa
	if _ := sign1(test_payload, signing_key, protected: hp) {
		assert false, 'key_ops without sign must reject signing'
	} else {
		assert err.msg().contains('key_ops')
	}

	signed := sign1(test_payload, Key.okp_private(.ed25519, eddsa_x, eddsa_d), protected: hp)!
	mut verification_key := Key.okp_public(.ed25519, eddsa_x)
	verification_key.key_ops = [.sign]
	if _ := verify1(signed, verification_key) {
		assert false, 'key_ops without verify must reject verification'
	} else {
		assert err.msg().contains('key_ops')
	}
}

fn test_sign1_rejects_ed25519_public_key_mismatching_seed() {
	key := Key.okp_private(.ed25519, []u8{len: 32}, eddsa_d)
	mut hp := Headers{}
	hp.algorithm = .eddsa
	if _ := key.encode() {
		assert false, 'the key codec must reject inconsistent Ed25519 x/d material'
	} else {
		assert err.msg().contains('does not match private seed')
	}
	encoded := hex.decode('a401012006215820' + '00'.repeat(32) + '235820' + eddsa_d_hex)!
	if _ := Key.decode(encoded) {
		assert false, 'key decoding must reject inconsistent Ed25519 x/d material'
	} else {
		assert err.msg().contains('does not match private seed')
	}
	if _ := sign1(test_payload, key, protected: hp) {
		assert false, 'Ed25519 x must correspond to d'
	} else {
		assert err.msg().contains('does not match private seed')
	}
}

fn test_sign1_derives_public_key_when_private_okp_x_is_absent() {
	decoded := Key.decode(hex.decode('a301012006235820' + eddsa_d_hex)!)!
	key := Key.decode(decoded.encode()!)!
	mut hp := Headers{}
	hp.algorithm = .eddsa
	signed := sign1(test_payload, key, protected: hp)!
	public_key := Key.okp_public(.ed25519, eddsa_x)
	assert verify1(signed, public_key)! == test_payload
	assert verify1(signed, key)! == test_payload
}

fn test_sign1_rejects_ec_public_coordinates_mismatching_scalar() {
	mut x := ecdsa_p256_x.clone()
	x[0] ^= 1
	key := Key.ec2_private(.p_256, x, ecdsa_p256_y, ecdsa_p256_d)
	mut hp := Headers{}
	hp.algorithm = .es256
	if _ := sign1(test_payload, key, protected: hp) {
		assert false, 'EC2 x/y must correspond to d'
	} else {
		assert err.msg().contains('do not match private scalar')
	}
}

const key_32_hex = '11'.repeat(32)
const y_32_hex = '22'.repeat(32)

fn test_key_decode_preserves_unsupported_curve() {
	encoded := hex.decode('a301012004215820' + key_32_hex)!
	key := Key.decode(encoded)!
	roundtripped := Key.decode(key.encode()!)!
	if _ := verify_with_key(.eddsa, roundtripped, []u8{}, []u8{}) {
		assert false, 'an unsupported decoded curve must fail only when used'
	} else {
		assert err.msg().contains('unsupported curve 4')
	}
}

fn test_key_decode_preserves_text_curve() {
	encoded := hex.decode('a301012068582d637573746f6d215820' + key_32_hex)!
	key := Key.decode(encoded)!
	roundtripped := Key.decode(key.encode()!)!
	assert roundtripped.raw_curve_text == ?string('X-custom')
	if _ := verify_with_key(.eddsa, roundtripped, []u8{}, []u8{}) {
		assert false, 'an unsupported text curve must fail only when used'
	} else {
		assert err.msg().contains('unsupported curve "X-custom"')
	}
}

fn test_key_decode_rejects_incomplete_asymmetric_keys() {
	for encoded in [
		hex.decode('a10102')!,
		hex.decode('a201022001')!,
		hex.decode('a301022001215820' + key_32_hex)!,
		hex.decode('a201012006')!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'asymmetric keys must contain their mandatory parameters'
		} else {
			assert err.msg().contains('COSE_Key requires')
		}
	}
}

fn test_key_rejects_curve_incompatible_with_key_type() {
	for key in [
		Key.ec2_public(.ed25519, []u8{len: 32}, []u8{len: 32}),
		Key.okp_public(.p_256, []u8{len: 32}),
	] {
		if _ := key.encode() {
			assert false, 'known curves from another key family must be rejected'
		} else {
			assert err.msg().contains('key cannot use curve')
		}
	}
	for encoded in [
		hex.decode('a401022006215820' + key_32_hex + '225820' + y_32_hex)!,
		hex.decode('a301012001215820' + key_32_hex)!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'decoded keys must reject curves from another key family'
		} else {
			assert err.msg().contains('key cannot use curve')
		}
	}
}

fn test_key_encode_pads_ec2_coordinates_to_curve_width() {
	short_x := [u8(1)]
	short_y := [u8(2)]
	for curve, width in {
		Curve.p_256: 32
		Curve.p_384: 48
		Curve.p_521: 66
	} {
		key := Key.ec2_public(curve, short_x, short_y)
		decoded := Key.decode(key.encode()!)!
		x := decoded.x or { panic('missing x') }
		y := decoded.y or { panic('missing y') }
		assert x.len == width
		assert y.len == width
		assert x#[-1] == 1
		assert y#[-1] == 2
	}
}

fn test_key_decode_rejects_non_fixed_width_ec2_coordinates() {
	for encoded in [
		hex.decode('a40102200121581f' + '11'.repeat(31) + '225820' + y_32_hex)!,
		hex.decode('a401022001215820' + key_32_hex + '22581f' + '22'.repeat(31))!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'decoded EC2 coordinates must use their fixed curve width'
		} else {
			assert err.msg().contains('must each be 32 bytes')
		}
	}
}

fn test_key_codec_rejects_invalid_ed25519_widths() {
	for key in [
		Key.okp_public(.ed25519, [u8(1)]),
		Key.okp_private(.ed25519, []u8{len: 32}, [u8(1)]),
	] {
		if _ := key.encode() {
			assert false, 'Ed25519 x and d must each be 32 bytes'
		} else {
			assert err.msg().contains('must be 32 bytes')
		}
	}
	for encoded in [
		hex.decode('a301012006214101')!,
		hex.decode('a301012006234101')!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'decoded Ed25519 x and d must each be 32 bytes'
		} else {
			assert err.msg().contains('must be 32 bytes')
		}
	}
}

fn test_key_codec_rejects_invalid_ec2_private_scalar_width() {
	key := Key.ec2_private(.p_256, []u8{len: 32}, []u8{len: 32}, [u8(1)])
	if _ := key.encode() {
		assert false, 'EC2 private scalar must use the curve width'
	} else {
		assert err.msg().contains('private scalar d must be 32 bytes')
	}
	encoded := hex.decode('a501022001215820' + key_32_hex + '225820' + y_32_hex +
		'234101')!
	if _ := Key.decode(encoded) {
		assert false, 'decoded EC2 private scalar must use the curve width'
	} else {
		assert err.msg().contains('private scalar d must be 32 bytes')
	}
}

fn test_key_decode_rejects_unsupported_rsa_keys() {
	if _ := Key.decode(hex.decode('a10103')!) {
		assert false, 'unsupported RSA keys must not decode after discarding their parameters'
	} else {
		assert err.msg().contains('RSA keys are not supported')
	}
}

fn test_key_codec_rejects_incompatible_algorithm_constraints() {
	mut symmetric := Key.symmetric([]u8{len: 32})
	symmetric.alg = .es256
	mut ec2 := Key.ec2_public(.p_384, []u8{len: 48}, []u8{len: 48})
	ec2.alg = .es256
	for key in [symmetric, ec2] {
		if _ := key.encode() {
			assert false, 'algorithm constraint must match the key family and curve'
		} else {
			assert err.msg().contains('is incompatible')
		}
	}
	for encoded in [
		hex.decode('a301040326205820' + key_32_hex)!,
		hex.decode('a5010203262002215830' + '11'.repeat(48) + '225830' + '22'.repeat(48))!,
	] {
		if _ := Key.decode(encoded) {
			assert false, 'decoded algorithm constraint must match key family and curve'
		} else {
			assert err.msg().contains('is incompatible')
		}
	}
}

fn test_sign1_decodes_indefinite_length_outer_array() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_array_indef()!
	p.pack_bytes([]u8{})
	p.pack_value(Headers{}.to_value())!
	p.pack_null()
	p.pack_bytes([u8(1)])
	p.pack_break()!
	msg := Sign1Message.decode(p.bytes())!
	assert msg.payload == none
	assert msg.signature == [u8(1)]
}

// Tests for COSE_Sign — multi-signer signed messages.
const sign_p256_x = 'usWxHK2PmfnHKwXPS54m0kTcGJ90UiglWiGahtagnv8'
const sign_p256_y = 'IBOL-C3BttVivg-lSreASjpkttcsz-1rb7btKLv8EX4'
const sign_p256_d = 'V8kgd2ZBRuh2dgyVINBUqpPDr7BOMGcF22CQMIUHtNM'

const sign_eddsa_x_hex = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a'
const sign_eddsa_d_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60'

const sign_eddsa_x = hex.decode(sign_eddsa_x_hex)!
const sign_eddsa_d = hex.decode(sign_eddsa_d_hex)!
const sign_payload = 'payload'.bytes()

fn test_sign_two_signers_roundtrip() {
	// One ES256 signer + one EdDSA signer over the same payload.
	x_ec := base64.url_decode(sign_p256_x)
	y_ec := base64.url_decode(sign_p256_y)
	d_ec := base64.url_decode(sign_p256_d)

	mut hp_ec := Headers{}
	hp_ec.algorithm = .es256
	mut hu_ec := Headers{}
	hu_ec.kid = '11'.bytes()
	signer_ec := Signer{
		key:         Key.ec2_private(.p_256, x_ec, y_ec, d_ec)
		protected:   hp_ec
		unprotected: hu_ec
	}

	mut hp_ed := Headers{}
	hp_ed.algorithm = .eddsa
	mut hu_ed := Headers{}
	hu_ed.kid = 'ed'.bytes()
	signer_ed := Signer{
		key:         Key.okp_private(.ed25519, sign_eddsa_x, sign_eddsa_d)
		protected:   hp_ed
		unprotected: hu_ed
	}

	signed := sign('multi-signed payload'.bytes(), [signer_ec, signer_ed])!
	msg := SignMessage.decode(signed)!
	assert msg.signatures.len == 2
	assert (msg.payload or { []u8{} }) == 'multi-signed payload'.bytes()

	// Verify the EC signer
	pub_ec := Key.ec2_public(.p_256, x_ec, y_ec)
	msg.verify(0, pub_ec)!
	if _ := msg.verify(0, pub_ec, detached_payload: 'other'.bytes()) {
		assert false, 'detached input must not override an attached payload'
	} else {
		assert err.msg().contains('cannot be used when the message contains an attached payload')
	}
	// Verify the Ed signer
	pub_ed := Key.okp_public(.ed25519, sign_eddsa_x)
	msg.verify(1, pub_ed)!
}

fn test_sign_rejects_signer_without_alg() {
	bad_signer := Signer{
		key: Key.okp_private(.ed25519, sign_eddsa_x, sign_eddsa_d)
		// no protected.algorithm
	}
	if _ := sign(sign_payload, [bad_signer]) {
		assert false, 'must reject signer without algorithm'
	} else {
		assert err.msg().contains('must declare an algorithm')
	}
}

fn test_sign_rejects_more_than_max_signers() {
	if _ := sign(sign_payload, []Signer{len: max_signers + 1}) {
		assert false, 'creation must not exceed the decoder signer limit'
	} else {
		assert err.msg().contains('at most ${max_signers} signers')
	}
	if _ := SignMessage{
		signatures: []Signature{len: max_signers + 1}
	}.encode(false) {
		assert false, 'low-level encoding must not exceed the decoder signer limit'
	} else {
		assert err.msg().contains('between 1 and ${max_signers} signatures')
	}
}

fn test_sign_decode_rejects_huge_signers_count() {
	// Hand-built COSE_Sign with a signatures-array length declared as
	// 0x1A 0xFFFFFFFF (≈ 4 billion). Without a cap this would trigger
	// a multi-GB allocation. With the cap we should fail fast.
	mut bad := []u8{cap: 11}
	bad << 0xD8 // tag
	bad << 0x62 // tag 98
	bad << 0x84 // array(4)
	bad << 0x40 // bstr(0)
	bad << 0xA0 // map(0)
	bad << 0x40 // bstr(0) — payload
	// signatures array header: 0x9A LEN_4_BYTES = array of length n
	bad << 0x9A
	bad << 0xFF
	bad << 0xFF
	bad << 0xFF
	bad << 0xFF
	if _ := SignMessage.decode(bad) {
		assert false, 'must reject huge signers count'
	} else {
		assert err is MalformedMessage
	}
}

fn test_sign_verify_wrong_signer_fails() {
	mut hp := Headers{}
	hp.algorithm = .eddsa
	signer := Signer{
		key:       Key.okp_private(.ed25519, sign_eddsa_x, sign_eddsa_d)
		protected: hp
	}
	signed := sign(sign_payload, [signer])!
	msg := SignMessage.decode(signed)!
	wrong := Key.okp_public(.ed25519, []u8{len: 32, init: 0})
	if _ := msg.verify(0, wrong) {
		assert false, 'must not verify with wrong key'
	} else {
		assert err is VerificationFailed
	}
}

fn test_sign_decodes_indefinite_length_arrays() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_array_indef()!
	p.pack_bytes([]u8{})
	p.pack_value(Headers{}.to_value())!
	p.pack_null()
	p.pack_array_indef()!
	p.pack_array_indef()!
	p.pack_bytes([]u8{})
	p.pack_value(Headers{}.to_value())!
	p.pack_bytes([u8(1)])
	p.pack_break()!
	p.pack_break()!
	p.pack_break()!
	msg := SignMessage.decode(p.bytes())!
	assert msg.payload == none
	assert msg.signatures.len == 1
	assert msg.signatures[0].signature == [u8(1)]
}

// Tests for ES384 and ES512 (P-384 and P-521 curves), validating that
// the DER ↔ R||S conversion handles the wider integer widths correctly.
// Sign + verify roundtrip is the right invariant since ECDSA signatures
// are randomised.

// ecdsa-sig-02 (P-384) reference message and key.
const p384_x_b64u = 'kTJyP2KSsBBhnb4kjWmMF7WHVsY55xUPgb7k64rDcjatChoZ1nvjKmYmPh5STRKc'
const p384_y_b64u = 'mM0weMVU2DKsYDxDJkEP9hZiRZtB8fPfXbzINZj_fF7YQRynNWedHEyzAJOX2e8s'
const p384_d_b64u = 'ok3Nq97AXlpEusO7jIy1FZATlBP9PNReMU7DWbkLQ5dU90snHuuHVDjEPmtV0fTo'
const p384_sig02_message_hex = 'D28444A1013822A104445033383454546869732069732074686520636F6E74656E742E58605F150ABD1C7D25B32065A14E05D6CB1F665D10769FF455EA9A2E0ADAB5DE63838DB257F0949C41E13330E110EBA7B912F34E1546FB1366A2568FAA91EC3E6C8D42F4A67A0EDF731D88C9AEAD52258B2E2C4740EF614F02E9D91E9B7B59622A3C'

// ecdsa-sig-03 (P-521) — note: the file title says "P-512" but the
// IANA name is P-521 (521-bit curve, hence 66-byte coordinates).
const p521_x_b64u = 'AHKZLLOsCOzz5cY97ewNUajB957y-C-U88c3v13nmGZx6sYl_oJXu9A5RkTKqjqvjyekWF-7ytDyRXYgCF5cj0Kt'
const p521_y_b64u = 'AdymlHvOiLxXkEhayXQnNCvDX4h9htZaCJN34kfmC6pV5OhQHiraVySsUdaQkAgDPrwQrJmbnX9cwlGfP-HqHZR1'
const p521_d_b64u = 'AAhRON2r9cqXX1hg-RoI6R1tX5p2rUAYdmpHZoC1XNM56KtscrX6zbKipQrCW9CGZH3T4ubpnoTKLDYJ_fF3_rJt'
const p521_sig03_message = 'D28444A1013823A104581E62696C626F2E62616767696E7340686F626269746F6E2E6578616D706C6554546869732069732074686520636F6E74656E742E588401664DD6962091B5100D6E1833D503539330EC2BC8FD3E8996950CE9F70259D9A30F73794F603B0D3E7C5E9C4C2A57E10211F76E79DF8FFD1B79D7EF5B9FA7DA109001965FA2D37E093BB13C040399C467B3B9908C09DB2B0F1F4996FE07BB02AAA121A8E1C671F3F997ADE7D651081017057BD3A8A5FBF394972EA71CFDC15E6F8FE2E1'

const p384_x = base64.url_decode(p384_x_b64u)
const p384_y = base64.url_decode(p384_y_b64u)
const p521_x = base64.url_decode(p521_x_b64u)
const p521_y = base64.url_decode(p521_y_b64u)
const p384_sig02_message = hex.decode(p384_sig02_message_hex)!

fn test_verify1_accepts_p384_reference_vector() {
	pub_key := Key.ec2_public(.p_384, p384_x, p384_y)
	msg := p384_sig02_message
	payload := verify1(msg, pub_key)!
	assert payload == sample_payload
}

fn test_sign1_p384_roundtrip() {
	d := base64.url_decode(p384_d_b64u)
	priv_key := Key.ec2_private(.p_384, p384_x, p384_y, d)
	pub_key := Key.ec2_public(.p_384, p384_x, p384_y)
	mut hp := Headers{}
	hp.algorithm = .es384
	signed := sign1('p384'.bytes(), priv_key, protected: hp)!
	got := verify1(signed, pub_key)!
	assert got == 'p384'.bytes()
}

fn test_verify1_accepts_p521_reference_vector() {
	pub_key := Key.ec2_public(.p_521, p521_x, p521_y)
	msg := hex.decode(p521_sig03_message)!
	payload := verify1(msg, pub_key)!
	assert payload == sample_payload
}

fn test_sign1_p521_roundtrip() {
	d := base64.url_decode(p521_d_b64u)
	priv_key := Key.ec2_private(.p_521, p521_x, p521_y, d)
	pub_key := Key.ec2_public(.p_521, p521_x, p521_y)
	mut hp := Headers{}
	hp.algorithm = .es512
	signed := sign1('p521'.bytes(), priv_key, protected: hp)!
	got := verify1(signed, pub_key)!
	assert got == 'p521'.bytes()
}

// A public point that is not on the curve must be refused when the key
// is loaded, not merely produce a signature mismatch. `crypto.ecdsa`
// enforces that on both its backends — mbedTLS through
// `mbedtls_ecp_check_pubkey`, OpenSSL inside the point decoding of
// `EVP_PKEY_fromdata` — so the load is asserted directly here; the
// end-to-end `verify1` call then pins the same boundary as COSE sees
// it. No error string is matched: the wording is backend-specific.
fn test_verify1_rejects_public_point_off_the_curve() {
	msg := p384_sig02_message
	p384 := ecdsa.CurveOptions{
		nid: .secp384r1
	}
	for bad in [u8(0x00), 0x01, 0xff] {
		coord := []u8{len: 48, init: bad}
		mut point := []u8{len: 1, init: 0x04}
		point << coord
		point << coord
		if _ := ecdsa.PublicKey.from_uncompressed_bytes(point, p384) {
			assert false, 'a point off the curve must not load as a public key'
		}
		if _ := verify1(msg, Key.ec2_public(.p_384, coord, coord)) {
			assert false, 'a point off the curve must not verify'
		}
	}
}

// Tests for ec_signature.v — DER ↔ raw R||S conversion. The reference
// values come from RFC 6979 (ECDSA deterministic signatures) and from
// hand-built DER blobs that exercise the leading-zero / MSB-set edge
// cases of the format.

fn test_der_to_raw_p256_roundtrip() {
	// R/S of length exactly 32 bytes, no DER padding needed.
	r := hex.decode('6520BBAF2081D7E0ED0F95F76EB0733D667005F7467CEC4B87B9381A6BA1EDE8')!
	s := hex.decode('00DF29F32A37230F39A842A54821FDD223092819D7728EFB9D3A0080B75380B')!
	mut raw := []u8{}
	raw << r
	raw << s
	assert raw.len == 64

	der := raw_to_der(raw, 32)!
	back := der_to_raw(der, 32)!
	assert back == raw
}

fn test_der_to_raw_strips_sign_byte() {
	// DER integer with leading 0x00 inserted because R's MSB is 1.
	// SEQUENCE (0x30) of two INTEGERs:
	//   0x02 0x21 0x00 R...   (33-byte INTEGER, first content byte 0x00)
	//   0x02 0x20 S...        (32-byte INTEGER)
	r_padded := hex.decode('00FFEEDDCCBBAA99887766554433221100FFEEDDCCBBAA99887766554433221100')!
	s := hex.decode('1122334455667788990011223344556677889900112233445566778899001122')!
	mut der := []u8{}
	der << 0x30
	der << u8(2 + r_padded.len + 2 + s.len)
	der << 0x02
	der << u8(r_padded.len)
	der << r_padded
	der << 0x02
	der << u8(s.len)
	der << s
	raw := der_to_raw(der, 32)!
	assert raw.len == 64
	// R is the original 32 high bytes (sign-disambiguation 0x00 dropped),
	// S is the 32-byte original.
	assert raw[..32] == r_padded[1..]
	assert raw[32..] == s
}

fn test_raw_to_der_inserts_sign_byte_when_msb_set() {
	// Build a raw signature whose R has MSB set; the resulting DER must
	// contain a leading 0x00 to keep the integer positive.
	mut raw := []u8{len: 64}
	raw[0] = 0xff // R[0] MSB set
	raw[32] = 0x01 // S[0] no MSB
	der := raw_to_der(raw, 32)!
	// Find the first INTEGER content byte (after 0x30 LEN 0x02 INTLEN).
	assert der[0] == 0x30
	mut idx := 2 // skip SEQUENCE tag and length
	assert der[idx] == 0x02
	int_len := int(der[idx + 1])
	assert int_len == 33 // 32 bytes + leading 0x00
	assert der[idx + 2] == 0x00
	assert der[idx + 3] == 0xff
}

fn test_raw_to_der_strips_internal_leading_zero() {
	// Raw R that already has a leading 0x00 (the high byte of the
	// curve scalar happens to be zero) must NOT keep it in DER beyond
	// what the sign-disambiguation rule requires.
	mut raw := []u8{len: 64}
	raw[1] = 0x42 // R = 00 42 00 ... — DER should encode as 0x02 0x1F 0x42 ...
	raw[32] = 0x01 // S = 01 00 ...
	der := raw_to_der(raw, 32)!
	assert der[0] == 0x30
	idx := 2
	assert der[idx] == 0x02
	int_len := int(der[idx + 1])
	// R magnitude after stripping leading zeros is 31 bytes: starts at
	// raw[1]=0x42 and ends at raw[31]=0x00.
	assert int_len == 31
	assert der[idx + 2] == 0x42
}

fn test_der_to_raw_left_pads_short_integer() {
	// DER R with 30 effective bytes (leading zeros in scalar) must be
	// left-padded to 32 in the raw form.
	r_short := hex.decode('1122334455667788991122334455667788991122334455667788991122334455')!
	r_short_30 := r_short[2..] // 30 bytes
	s := hex.decode('1122334455667788990011223344556677889900112233445566778899001122')!
	mut der := []u8{}
	der << 0x30
	der << u8(2 + r_short_30.len + 2 + s.len)
	der << 0x02
	der << u8(r_short_30.len)
	der << r_short_30
	der << 0x02
	der << u8(s.len)
	der << s
	raw := der_to_raw(der, 32)!
	assert raw.len == 64
	assert raw[0] == 0x00
	assert raw[1] == 0x00
	assert raw[2..32] == r_short_30
}

fn test_raw_to_der_rejects_wrong_length() {
	bad := []u8{len: 60} // P-256 expects 64
	if _ := raw_to_der(bad, 32) {
		assert false, 'should have rejected wrong-length raw'
	} else {
		assert err is MalformedMessage
	}
}

fn test_der_to_raw_rejects_truncated() {
	bad := [u8(0x30), 0x05, 0x02, 0x01, 0x01]
	if _ := der_to_raw(bad, 32) {
		assert false, 'should have rejected truncated DER'
	} else {
		assert err is MalformedMessage
	}
}

fn test_long_form_length_p521() {
	// P-521 signatures often exceed 0x7f bytes, so the SEQUENCE length
	// uses the long form (0x81 LEN). Build a minimal example and ensure
	// it round-trips.
	mut raw := []u8{len: 132}
	for i in 0 .. 132 {
		raw[i] = u8(i)
	}
	der := raw_to_der(raw, 66)!
	// The DER should start with 0x30 0x81 ... (long form, single byte).
	assert der[0] == 0x30
	assert der[1] == 0x81
	back := der_to_raw(der, 66)!
	assert back == raw
}
