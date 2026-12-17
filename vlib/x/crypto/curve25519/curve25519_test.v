// Copyright © 2025 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// This test mostly taken and adapted from the golang version of the same library.
module curve25519

import rand
import encoding.hex
import json2
import os
import time

const bytes_error = 'byte-error-error'.repeat(2).bytes() // []u8{len:32}

fn test_curve25519_shared_secret() ! {
	// From RFC 7748 Test vector:
	// Alice's private key, a:
	a := hex.decode('77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a')!
	// Alice's public key, X25519(a, 9):
	a_pbk := hex.decode('8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a')!
	// Bob's private key, b:
	b := hex.decode('5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb')!
	// Bob's public key, X25519(b, 9):
	b_pbk := hex.decode('de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f')!
	// Their shared secret, K:
	k := hex.decode('4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742')!

	// check for alice generated public key was equal
	mut a_pvk := PrivateKey.new_from_seed(a)!
	assert a_pvk.public_key()!.bytes()! == a_pbk

	// check for Bob generated public key was equal
	mut b_pvk := PrivateKey.new_from_seed(b)!
	b_pubkey := b_pvk.public_key()!
	assert b_pubkey.bytes()! == b_pbk

	// shared secret
	sec := derive_shared_secret(mut a_pvk, b_pubkey)!
	assert sec == k
}

fn test_private_key() ! {
	mut pv0 := PrivateKey.new()!
	mut pv1 := pv0

	// private key equality
	assert pv0.equal(pv1)
	assert pv0.bytes()! == pv1.bytes()!

	// public key equality
	pb0 := pv0.public_key()!
	pb1 := pv1.public_key()!
	assert pb0.equal(pb1)

	// scalar multiplication
	x0 := pv0.x25519(pb0.key)!
	x1 := pv1.x25519(pb1.key)!
	assert x0 == x1
	// free the resources
	unsafe {
		pv0.free()
		pv1.free()
	}
}

fn test_equal_tells_keys_apart() ! {
	bytes := []u8{len: 32, init: u8(index + 1)}
	mut last_changed := bytes.clone()
	last_changed[31] ^= 1
	key := PrivateKey.new_from_seed(bytes)!
	assert key.equal(PrivateKey.new_from_seed(bytes)!)
	assert !key.equal(PrivateKey.new_from_seed(last_changed)!)
	public := PublicKey.new_from_bytes(bytes)!
	assert public.equal(PublicKey.new_from_bytes(bytes)!)
	assert !public.equal(PublicKey.new_from_bytes(last_changed)!)
}

fn test_x25519_basepoint() {
	mut x := []u8{len: 32}
	x[0] = 1

	for i := 0; i < 200; i++ {
		x = x25519(mut x, base_point) or { bytes_error }
		assert x != bytes_error
	}
	expected_hex := '89161fde887b2b53de549af483940106ecc114d6982daa98256de23bdf77661a'

	result := hex.encode(x)
	assert result == expected_hex
}

struct LowOrderPoint {
	point []u8
	err   IError
}

const loworder_points = [
	// zeros point
	LowOrderPoint{[u8(0x00), 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x00, 0x00, 0x00, 0x00, 0x00], error('x25519: unallowed zeros/scalar point')},
	LowOrderPoint{[u8(0x01), 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x00, 0x00, 0x00, 0x00, 0x00], error('bad input point: low order point')},
	LowOrderPoint{[u8(0xe0), 0xeb, 0x7a, 0x7c, 0x3b, 0x41, 0xb8, 0xae, 0x16, 0x56, 0xe3, 0xfa,
		0xf1, 0x9f, 0xc4, 0x6a, 0xda, 0x09, 0x8d, 0xeb, 0x9c, 0x32, 0xb1, 0xfd, 0x86, 0x62, 0x05,
		0x16, 0x5f, 0x49, 0xb8, 0x00], error('bad input point: low order point')},
	LowOrderPoint{[u8(0x5f), 0x9c, 0x95, 0xbc, 0xa3, 0x50, 0x8c, 0x24, 0xb1, 0xd0, 0xb1, 0x55,
		0x9c, 0x83, 0xef, 0x5b, 0x04, 0x44, 0x5c, 0xc4, 0x58, 0x1c, 0x8e, 0x86, 0xd8, 0x22, 0x4e,
		0xdd, 0xd0, 0x9f, 0x11, 0x57], error('bad input point: low order point')},
	LowOrderPoint{[u8(0xec), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0x7f], error('bad input point: low order point')},
	LowOrderPoint{[u8(0xed), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0x7f], error('bad input point: low order point')},
	LowOrderPoint{[u8(0xee), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0xff, 0xff, 0xff, 0x7f], error('bad input point: low order point')},
]

fn test_low_order_points() ! {
	nil_bytes := []u8{len: 32}
	mut s := rand.bytes(scalar_size)!
	for p in loworder_points {
		out := x25519(mut s, p.point) or {
			assert err == p.err
			continue
		}

		assert out != nil_bytes
	}
}

// Usage example of the `curve25519` module

fn test_curve25519_shared_secret_key_exchange() ! {
	// Alice generates a private key
	mut alice_pvkey := PrivateKey.new()!
	// Alice's PublicKey to be shared with Bob
	alice_pbkey := alice_pvkey.public_key()!

	// The other peer, Bob, has a different private key
	mut bob_pvkey := PrivateKey.new()!
	// Bob's public key to be shared
	bob_pbkey := bob_pvkey.public_key()!

	// Let the two peers exchange their respective public keys
	//
	// Alice derives the shared secret, using her own private key, and the public key that Bob shared
	alice_shared_sec := derive_shared_secret(mut alice_pvkey, bob_pbkey)!

	// Bob derives the shared secret, using his own private key, and the public key that Alice shared
	bob_shared_sec := derive_shared_secret(mut bob_pvkey, alice_pbkey)!

	// the two shared secrets (derived by Alice, and derived by Bob), should be the same
	//
	assert alice_shared_sec == bob_shared_sec
}

// Runs the Wycheproof X25519 vectors of `crypto.x25519`, see the README.md beside them.
struct WycheproofFile {
	number_of_tests int               @[json: numberOfTests]
	test_groups     []WycheproofGroup @[json: testGroups]
}

struct WycheproofGroup {
	tests []WycheproofCase
}

struct WycheproofCase {
	tc_id   int @[json: tcId]
	comment string
	flags   []string
	public  string
	private string
	shared  string
}

fn test_wycheproof_x25519() ! {
	path := os.join_path(@VEXEROOT, 'vlib', 'crypto', 'x25519', 'testdata', 'x25519_test.json')
	vectors := json2.decode[WycheproofFile](os.read_file(path)!)!
	mut matched := 0
	mut refused := 0
	for group in vectors.test_groups {
		for tc in group.tests {
			name := 'tcId ${tc.tc_id} (${tc.comment})'
			point := hex.decode(tc.public)!
			expected := hex.decode(tc.shared)!
			mut scalar := hex.decode(tc.private)!
			mut key := PrivateKey.new_from_seed(scalar)!
			if tc.tc_id == 511 {
				// the private key is -1 modulo the order, so its public key is the base point
				public_key := key.public_key()!
				assert public_key.bytes()! == base_point, name
			}

			if 'ZeroSharedSecret' in tc.flags {
				// RFC 7748, section 6.1 allows aborting on an all-zero shared secret,
				// and this module always does.
				if out := x25519(mut scalar, point) {
					assert false, '${name}: x25519 returned ${out.hex()}'
				}
				if out := key.x25519(point) {
					assert false, '${name}: PrivateKey.x25519 returned ${out.hex()}'
				}
				if peer := PublicKey.new_from_bytes(point) {
					if out := derive_shared_secret(mut key, peer) {
						assert false, '${name}: derive_shared_secret returned ${out.hex()}'
					}
				}
				refused++
				continue
			}

			from_function := x25519(mut scalar, point) or { return error('${name}: ${err}') }
			assert from_function == expected, name
			from_key := key.x25519(point) or { return error('${name}: ${err}') }
			assert from_key == expected, name
			peer := PublicKey.new_from_bytes(point)!
			derived := derive_shared_secret(mut key, peer) or { return error('${name}: ${err}') }
			assert derived == expected, name
			matched++
		}
	}
	// Guards against a decoding change that silently skips vectors.
	assert vectors.number_of_tests == 518
	assert matched == 487
	assert refused == 31
}

struct ReverseDerivator {}

fn (d ReverseDerivator) derive(sec []u8, _opt DeriveOpts) ![]u8 {
	return sec.reverse()
}

struct ZeroDerivator {}

fn (d ZeroDerivator) derive(sec []u8, _opt DeriveOpts) ![]u8 {
	return []u8{len: sec.len}
}

fn test_derive_shared_secret_options() ! {
	mut alice := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 1)})!
	mut bob := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 2)})!
	bob_public := bob.public_key()!
	plain := derive_shared_secret(mut alice, bob_public)!
	// the derivator is used only when asked for
	assert derive_shared_secret(mut alice, bob_public, derivator: ReverseDerivator{})! == plain
	assert derive_shared_secret(mut alice, bob_public, should_derive: true)! == plain
	assert derive_shared_secret(mut alice, bob_public,
		should_derive: true
		derivator:     ReverseDerivator{}
	)! == plain.reverse()
	if _ := derive_shared_secret(mut alice, bob_public,
		should_derive: true
		derivator:     ZeroDerivator{}
	)
	{
		assert false, 'accepted a derived secret of zeros'
	} else {
		assert err.msg() == 'zeroes shared secret after derivation'
	}
}

fn test_private_key_refuses_bad_points() ! {
	mut key := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 1)})!
	for point, message in {
		[]u8{len: point_size - 1, init: 7}.hex(): 'bad point size, should be 32'
		[]u8{len: point_size}.hex():              'x25519: get zeros point'
		key.bytes()!.hex():                       'pv.key identical with point'
	} {
		if _ := key.x25519(hex.decode(point)!) {
			assert false, 'accepted ${point}'
		} else {
			assert err.msg() == message
		}
	}
	own_public := key.public_key()!
	if _ := derive_shared_secret(mut key, own_public) {
		assert false, 'accepted the public key of the same private key'
	} else {
		assert err.msg() == 'unallowed equal public key between peer'
	}
}

fn test_freed_private_key_is_refused() ! {
	mut key := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 1)})!
	mut peer := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 2)})!
	peer_public := peer.public_key()!
	unsafe { key.free() }
	if _ := key.public_key() {
		assert false, 'public_key accepted a freed key'
	} else {
		assert err.msg() == 'your key has been marked as freed'
	}
	if _ := key.x25519(peer_public.bytes()!) {
		assert false, 'x25519 accepted a freed key'
	} else {
		assert err.msg() == 'PrivateKey has been marked as freed'
	}
	if _ := derive_shared_secret(mut key, peer_public) {
		assert false, 'derive_shared_secret accepted a freed key'
	} else {
		assert err.msg() == 'your key has been marked as freed'
	}
}

// Code outside the module uses its types in its own declarations. testdata/old_path_uses.vv has
// the uses that stop working when the types become aliases of those in `crypto.x25519`.
fn test_code_that_uses_the_old_path() {
	if time.now() >= time.new(year: 2027, month: 6, day: 30) {
		// the compiler refuses the import from that day on
		return
	}
	src := os.join_path(@DIR, 'testdata', 'old_path_uses.vv')
	// Ignore the caller's VFLAGS, which could be for a target that does not run here.
	os.unsetenv('VFLAGS')
	res := os.exec([@VEXE, 'run', src])
	assert res.exit_code == 0, res.output
	assert res.output.contains('will be deprecated after 2027-06-30'), res.output
	assert res.output.contains('use crypto.x25519 instead'), res.output
	assert res.output.contains('all uses work'), res.output
}
