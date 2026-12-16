module webauthn

import crypto.ecdsa
import crypto.ed25519
import crypto.sha256
import encoding.base64
import encoding.cbor
import encoding.cose

const test_rp_id = 'example.com'
const test_origin = 'https://example.com'
const test_challenge = 'dGVzdC1jaGFsbGVuZ2U'

// client_data_json builds the clientDataJSON a browser would send.
fn client_data_json(typ string, challenge string, origin string) []u8 {
	return ('{"type":"${typ}","challenge":"${challenge}","origin":"${origin}"}').bytes()
}

// auth_data builds authenticator data, optionally with attested credential
// data when the AT flag is set.
fn auth_data(rp_id string, flags u8, sign_count u32, credential_id []u8, cose_key []u8) []u8 {
	mut data := sha256.sum256(rp_id.bytes())
	data << flags
	data << u8(sign_count >> 24)
	data << u8(sign_count >> 16)
	data << u8(sign_count >> 8)
	data << u8(sign_count)
	if flags & flag_attested_credential_data != 0 {
		data << []u8{len: 16} // aaguid
		data << u8(credential_id.len >> 8)
		data << u8(credential_id.len)
		data << credential_id
		data << cose_key
	}
	return data
}

// attestation_object builds a CBOR attestationObject.
fn attestation_object(fmt string, auth_data []u8, att_stmt cbor.Value) []u8 {
	value := cbor.Value(cbor.Map{
		pairs: [
			cbor.MapPair{
				key:   cbor.new_text('fmt')
				value: cbor.new_text(fmt)
			},
			cbor.MapPair{
				key:   cbor.new_text('attStmt')
				value: att_stmt
			},
			cbor.MapPair{
				key:   cbor.new_text('authData')
				value: cbor.new_bytes(auth_data)
			},
		]
	})
	return cbor.encode(value, cbor.EncodeOpts{}) or { panic(err) }
}

// empty_att_stmt is the empty attestation statement map used by fmt "none".
fn empty_att_stmt() cbor.Value {
	return cbor.Value(cbor.Map{})
}

// cose_es256_key encodes an ECDSA P-256 public key as a COSE_Key.
fn cose_es256_key(public_key ecdsa.PublicKey) ![]u8 {
	point := public_key.uncompressed_bytes()!
	assert point.len == 65
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_map_header(5)
	p.pack_int(1)
	p.pack_int(2) // kty: EC2
	p.pack_int(3)
	p.pack_int(-7) // alg: ES256
	p.pack_int(-1)
	p.pack_int(1) // crv: P-256
	p.pack_int(-2)
	p.pack_bytes(point[1..33]) // x
	p.pack_int(-3)
	p.pack_bytes(point[33..65]) // y
	return p.bytes()
}

// cose_eddsa_key encodes an Ed25519 public key as a COSE_Key.
fn cose_eddsa_key(public_key ed25519.PublicKey) []u8 {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_map_header(4)
	p.pack_int(1)
	p.pack_int(1) // kty: OKP
	p.pack_int(3)
	p.pack_int(-8) // alg: EdDSA
	p.pack_int(-1)
	p.pack_int(6) // crv: Ed25519
	p.pack_int(-2)
	p.pack_bytes([]u8(public_key))
	return p.bytes()
}

// rsa_cose_key encodes an RS256 RSA public key. vlib has no RSA, so this only
// has to be well-formed enough to be recognised and rejected.
fn rsa_cose_key() []u8 {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_map_header(4)
	p.pack_int(1)
	p.pack_int(3) // kty: RSA
	p.pack_int(3)
	p.pack_int(-257) // alg: RS256
	p.pack_int(-1)
	p.pack_bytes([]u8{len: 256}) // n
	p.pack_int(-2)
	p.pack_bytes([u8(0x01), 0x00, 0x01]) // e
	return p.bytes()
}

// sign_es256 signs the WebAuthn assertion message for an ES256 key.
fn sign_es256(private_key ecdsa.PrivateKey, auth_data []u8, client_data []u8) ![]u8 {
	mut signed := auth_data.clone()
	signed << sha256.sum256(client_data)
	return private_key.sign(signed)!
}

// sign_eddsa signs the WebAuthn assertion message for an EdDSA key.
fn sign_eddsa(private_key ed25519.PrivateKey, auth_data []u8, client_data []u8) ![]u8 {
	mut signed := auth_data.clone()
	signed << sha256.sum256(client_data)
	return private_key.sign(signed)!
}

fn test_new_challenge() {
	challenge := new_challenge()!
	assert challenge.len > 0
	assert !challenge.contains('=')
	assert !challenge.contains('+')
	assert !challenge.contains('/')
	assert base64.url_decode(challenge).len == 32
	other := new_challenge()!
	assert other != challenge
}

fn test_verify_registration_none() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	credential_id := [u8(0x01), 0x02, 0x03, 0x04]
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		3, credential_id, cose_key)
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	result := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	)!
	assert result.credential_id == credential_id
	assert result.algorithm == .es256
	assert result.attestation_format == 'none'
	assert result.sign_count == 3
	assert result.user_present
	assert !result.user_verified
	assert result.public_key.kty == .ec2
	assert result.aaguid.len == 16
	assert result.rp_id_hash == sha256.sum256(test_rp_id.bytes())
}

fn test_verify_registration_packed_self_attestation() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	credential_id := [u8(0x0a), 0x0b]
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, credential_id, cose_key)
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	mut signed := auth.clone()
	signed << sha256.sum256(client)
	sig := private_key.sign(signed)!
	stmt := cbor.Value(cbor.Map{
		pairs: [
			cbor.MapPair{
				key:   cbor.new_text('alg')
				value: cbor.new_int(-7)
			},
			cbor.MapPair{
				key:   cbor.new_text('sig')
				value: cbor.new_bytes(sig)
			},
		]
	})
	result := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('packed', auth, stmt)
	)!
	assert result.attestation_format == 'packed'
	assert result.credential_id == credential_id
}

fn test_verify_assertion_es256() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, flag_user_present, 7, []u8{}, []u8{})
	client := client_data_json('webauthn.get', test_challenge, test_origin)
	signature := sign_es256(private_key, auth, client)!
	result := verify_assertion(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		authenticator_data: auth
		signature:          signature
		public_key:         cose.Key.decode(cose_key)!
		stored_sign_count:  6
	)!
	assert result.sign_count == 7
	assert !result.counter_regressed
	assert !result.possible_clone
	assert result.user_present
	assert !result.user_verified
	assert result.rp_id_hash == sha256.sum256(test_rp_id.bytes())
}

fn test_verify_assertion_eddsa() {
	public_key, private_key := ed25519.generate_key()!
	cose_key := cose_eddsa_key(public_key)
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_user_verified), 1,
		[]u8{}, []u8{})
	client := client_data_json('webauthn.get', test_challenge, test_origin)
	signature := sign_eddsa(private_key, auth, client)!
	result := verify_assertion(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		authenticator_data: auth
		signature:          signature
		public_key:         cose.Key.decode(cose_key)!
		stored_sign_count:  1
	)!
	assert result.sign_count == 1
	assert result.counter_regressed
	assert result.possible_clone
	assert result.user_verified
}

fn test_reject_wrong_challenge() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	credential_id := [u8(0x01)]
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, credential_id, cose_key)
	client := client_data_json('webauthn.create', 'b3RoZXItY2hhbGxlbmdl', test_origin)
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('challenge')
		return
	}
	assert false, 'expected a challenge mismatch error'
}

fn test_reject_empty_challenge() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], cose_key)
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          ''
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('challenge')
		return
	}
	assert false, 'expected an empty challenge error'
}

fn test_reject_wrong_origin() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], cose_key)
	// A prefix of the allowed origin must not be accepted either.
	client := client_data_json('webauthn.create', test_challenge, 'https://example.co')
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('origin')
		return
	}
	assert false, 'expected an origin error'
}

fn test_reject_wrong_type() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], cose_key)
	client := client_data_json('webauthn.get', test_challenge, test_origin)
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('type')
		return
	}
	assert false, 'expected a type error'
}

fn test_reject_missing_user_presence() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	// AT set, UP clear.
	auth := auth_data(test_rp_id, flag_attested_credential_data, 0, [u8(0x01)], cose_key)
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('user presence')
		return
	}
	assert false, 'expected a user presence error'
}

fn test_reject_wrong_rp_id_hash() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data('evil.example.com', u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], cose_key)
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('rpIdHash')
		return
	}
	assert false, 'expected an rpIdHash error'
}

fn test_reject_bad_signature() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, flag_user_present, 7, []u8{}, []u8{})
	client := client_data_json('webauthn.get', test_challenge, test_origin)
	mut signature := sign_es256(private_key, auth, client)!
	signature[0] ^= 0xff
	_ := verify_assertion(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		authenticator_data: auth
		signature:          signature
		public_key:         cose.Key.decode(cose_key)!
		stored_sign_count:  6
	) or {
		assert err.msg().contains('signature')
		return
	}
	assert false, 'expected a signature error'
}

fn test_reject_unsupported_rs256() {
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], rsa_cose_key())
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('unsupported algorithm')
		assert err.msg().contains('RS256')
		return
	}
	assert false, 'expected an unsupported algorithm error'
}

fn test_sign_count_regression() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, flag_user_present, 5, []u8{}, []u8{})
	client := client_data_json('webauthn.get', test_challenge, test_origin)
	signature := sign_es256(private_key, auth, client)!
	result := verify_assertion(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		authenticator_data: auth
		signature:          signature
		public_key:         cose.Key.decode(cose_key)!
		stored_sign_count:  10
	)!
	assert result.sign_count == 5
	assert result.stored_sign_count == 10
	assert result.counter_regressed
	assert result.possible_clone
}

fn test_sign_count_zero_is_not_a_clone_signal() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	// Many authenticators do not implement a counter and always send 0.
	auth := auth_data(test_rp_id, flag_user_present, 0, []u8{}, []u8{})
	client := client_data_json('webauthn.get', test_challenge, test_origin)
	signature := sign_es256(private_key, auth, client)!
	result := verify_assertion(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		authenticator_data: auth
		signature:          signature
		public_key:         cose.Key.decode(cose_key)!
		stored_sign_count:  0
	)!
	assert result.counter_regressed
	assert !result.possible_clone
}

fn test_reject_cross_origin() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], cose_key)
	client := ('{"type":"webauthn.create","challenge":"${test_challenge}",' +
		'"origin":"${test_origin}","crossOrigin":true}').bytes()
	_ := verify_registration(
		rp_id:              test_rp_id
		origins:            [test_origin]
		challenge:          test_challenge
		client_data_json:   client
		attestation_object: attestation_object('none', auth, empty_att_stmt())
	) or {
		assert err.msg().contains('crossOrigin')
		return
	}
	assert false, 'expected a crossOrigin error'
}

fn test_reject_missing_user_verification_when_required() {
	public_key, private_key := ecdsa.generate_key()!
	defer {
		private_key.free()
		public_key.free()
	}
	cose_key := cose_es256_key(public_key)!
	auth := auth_data(test_rp_id, u8(flag_user_present | flag_attested_credential_data),
		0, [u8(0x01)], cose_key)
	client := client_data_json('webauthn.create', test_challenge, test_origin)
	_ := verify_registration(
		rp_id:                     test_rp_id
		origins:                   [test_origin]
		challenge:                 test_challenge
		client_data_json:          client
		attestation_object:        attestation_object('none', auth, empty_att_stmt())
		require_user_verification: true
	) or {
		assert err.msg().contains('user verification')
		return
	}
	assert false, 'expected a user verification error'
}
