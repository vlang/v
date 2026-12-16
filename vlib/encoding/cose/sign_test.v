// Tests for COSE_Sign — multi-signer signed messages.
module cose

import encoding.base64
import encoding.cbor
import encoding.hex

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
