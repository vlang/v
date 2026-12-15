module main

// Note: this should be in vlib/crypto/ed25519/ed25519_test.v
// but is currently one folder below, because of a V parser/symbol registration bug.
// TODO: move this test back to vlib/crypto/ed25519/ed25519_test.v
import crypto.ed25519
import encoding.hex

// RFC 8032 section 7.1, tests 1 and 2. V stores the seed followed by the public key.
const first_key_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60' +
	'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a'
const second_key_hex = '4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb' +
	'3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c'

fn test_sign_verify() ! {
	private := ed25519.PrivateKey(hex.decode(first_key_hex)!)
	public := private.public_key()
	message := 'test message'.bytes()
	sig := ed25519.sign(private, message)!
	assert ed25519.verify(public, message, sig)!
	assert !ed25519.verify(public, 'wrong message'.bytes(), sig)!
}

fn test_equal() ! {
	private := ed25519.PrivateKey(hex.decode(first_key_hex)!)
	other := ed25519.PrivateKey(hex.decode(second_key_hex)!)
	public := private.public_key()
	assert public.equal(public)
	assert private.equal(private)
	assert !public.equal(other.public_key())
	assert !private.equal(other)
}

fn test_malleability() {
	// https://tools.ietf.org/html/rfc8032#section-5.1.7 adds an additional test
	// that s be in [0, order). This prevents someone from adding a multiple of
	// order to s and obtaining a second valid signature for the same message.
	msg := [u8(0x54), 0x65, 0x73, 0x74]
	sig := [u8(0x7c), 0x38, 0xe0, 0x26, 0xf2, 0x9e, 0x14, 0xaa, 0xbd, 0x05, 0x9a, 0x0f, 0x2d, 0xb8,
		0xb0, 0xcd, 0x78, 0x30, 0x40, 0x60, 0x9a, 0x8b, 0xe6, 0x84, 0xdb, 0x12, 0xf8, 0x2a, 0x27,
		0x77, 0x4a, 0xb0, 0x67, 0x65, 0x4b, 0xce, 0x38, 0x32, 0xc2, 0xd7, 0x6f, 0x8f, 0x6f, 0x5d,
		0xaf, 0xc0, 0x8d, 0x93, 0x39, 0xd4, 0xee, 0xf6, 0x76, 0x57, 0x33, 0x36, 0xa5, 0xc5, 0x1e,
		0xb6, 0xf9, 0x46, 0xb3, 0x1d]
	publickey := [u8(0x7d), 0x4d, 0x0e, 0x7f, 0x61, 0x53, 0xa6, 0x9b, 0x62, 0x42, 0xb5, 0x22, 0xab,
		0xbe, 0xe6, 0x85, 0xfd, 0xa4, 0x42, 0x0f, 0x88, 0x34, 0xb1, 0x08, 0xc3, 0xbd, 0xae, 0x36,
		0x9e, 0xf5, 0x49, 0xfa]
	// verify should fail on provided bytes
	res := ed25519.verify(publickey, msg, sig) or { false }
	assert res == false
}
