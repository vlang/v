// Tests for who owns the key bytes: what `free` wipes, and what the constructors copy.
module x25519

import encoding.hex
import os

fn test_private_key_free_wipes_key() {
	mut bytes := []u8{len: scalar_size, init: u8(index + 1)}
	// unsafe: the key shares memory with `bytes`. `array.free` does not release a slice, so the
	// wiped memory can still be read through `bytes` without reading freed memory.
	mut key := &PrivateKey{
		key: unsafe { bytes[..] }
	}
	unsafe { key.free() }
	assert bytes.len == scalar_size
	assert bytes.all(it == 0)
	if _ := key.bytes() {
		assert false, 'a freed key must not be readable'
	}
	// a second call does nothing, not even to memory that has been used again since
	bytes[0] = 1
	unsafe { key.free() }
	assert bytes[0] == 1
}

// The test above uses a slice, which `array.free` leaves as it is, so it cannot see a wipe that
// comes after the release. Reading released memory is not allowed, so this checks the order of
// the two calls in the generated C instead.
fn test_private_key_free_wipes_before_release() {
	src := os.join_path(@DIR, 'testdata', 'private_key_free.vv')
	// Ignore the caller's VFLAGS (for example -prod or -cc), which could change the generated C.
	os.unsetenv('VFLAGS')
	res := os.exec([@VEXE, '-o', '-', src])
	assert res.exit_code == 0, res.output
	header := 'PrivateKey__free(x25519__PrivateKey* pv) {'
	assert res.output.contains(header), 'PrivateKey.free is not in the generated C'
	body := res.output.all_after(header).all_before('\n}')
	wipe := body.index('subtle__secure_zero(&pv->key);') or { -1 }
	release := body.index('array__free(&pv->key);') or { -1 }
	assert wipe >= 0, body
	assert release > wipe, body
}

fn test_public_key_new_from_bytes_copies_input() ! {
	original := []u8{len: point_size, init: u8(index + 1)}
	mut input := original.clone()
	key := PublicKey.new_from_bytes(input)!
	input[0] = 0xff
	input[point_size - 1] = 0xff
	assert key.bytes()! == original
}

fn test_public_key_new_from_bytes_refuses_bad_input() {
	for bad in [[]u8{len: point_size - 1, init: 1}, []u8{len: point_size + 1, init: 1},
		[]u8{len: point_size}] {
		if _ := PublicKey.new_from_bytes(bad) {
			assert false, 'accepted ${bad.len} bytes: ${bad.hex()}'
		}
	}
}

fn test_private_key_new_from_seed_copies_input() ! {
	original := []u8{len: scalar_size, init: u8(index + 1)}
	mut seed := original.clone()
	key := PrivateKey.new_from_seed(seed)!
	// clamping works on the copy, so the caller's seed is unchanged
	assert seed == original
	before := key.bytes()!
	seed[1] = 0xff
	assert key.bytes()! == before
}

fn test_private_key_new_from_seed_clamps() ! {
	key := PrivateKey.new_from_seed([]u8{len: scalar_size, init: 0xff})!
	mut expected := []u8{len: scalar_size, init: 0xff}
	expected[0] = 248
	expected[31] = 127
	assert key.bytes()! == expected
}

fn test_private_key_new_clamps() ! {
	// The bits that RFC 7748, section 5 fixes are random before the clamping, so one key could
	// have them right by chance. 32 keys practically cannot.
	for _ in 0 .. 32 {
		bytes := PrivateKey.new()!.bytes()!
		assert bytes.len == scalar_size
		assert bytes[0] & 7 == 0
		assert bytes[31] & 0xc0 == 0x40
	}
}

fn test_bytes_returns_a_copy() ! {
	key := PrivateKey.new_from_seed([]u8{len: scalar_size, init: u8(index + 1)})!
	public := PublicKey.new_from_bytes([]u8{len: point_size, init: u8(index + 1)})!
	mut private_bytes := key.bytes()!
	mut public_bytes := public.bytes()!
	private_before := private_bytes.clone()
	public_before := public_bytes.clone()
	private_bytes[1] ^= 0xff
	public_bytes[1] ^= 0xff
	assert key.bytes()! == private_before
	assert public.bytes()! == public_before
}

// `array.clone` copies the whole capacity of an array, so bytes past the end of the caller's array
// would end up in the key, where `free` does not reach them.
fn test_constructors_copy_only_the_key_bytes() ! {
	mut input := []u8{len: 64, init: u8(index + 1)}
	input.trim(32)
	assert input.cap == 64
	assert PrivateKey.new_from_seed(input)!.key.cap == scalar_size
	assert PublicKey.new_from_bytes(input)!.key.cap == point_size
}

fn test_private_key_new_from_seed_refuses_bad_size() {
	for size in [scalar_size - 1, scalar_size + 1] {
		if _ := PrivateKey.new_from_seed([]u8{len: size, init: 1}) {
			assert false, 'accepted ${size} bytes'
		}
	}
}

// RFC 7748, section 5 fixes five bits of a scalar. This scalar has all of them the other way.
fn scalar_with_wrong_fixed_bits() []u8 {
	mut scalar := []u8{len: scalar_size, init: u8(index + 1)}
	scalar[0] = 0x07
	scalar[31] = 0x80
	return scalar
}

fn test_x25519_keeps_the_callers_scalar() ! {
	original := scalar_with_wrong_fixed_bits()
	mut clamped := original.clone()
	clamp(mut clamped)!
	assert clamped != original
	peer := []u8{len: point_size, init: 7}
	for point in [base_point, peer] {
		scalar := original.clone()
		out := x25519(scalar, point)!
		assert scalar == original
		// the fixed bits still count as RFC 7748 says
		from_clamped := x25519(clamped, point)!
		assert out == from_clamped
	}
	// refused points leave it unchanged too
	mut low_order := []u8{len: point_size}
	low_order[0] = 1
	for point in [low_order, []u8{len: point_size}, []u8{len: point_size - 1, init: 7}] {
		scalar := original.clone()
		if _ := x25519(scalar, point) {
			assert false, 'accepted ${point.hex()}'
		}
		assert scalar == original
	}
}

fn test_x25519_refuses_zero_scalar() {
	for point in [base_point, []u8{len: point_size, init: 7}] {
		scalar := []u8{len: scalar_size}
		if _ := x25519(scalar, point) {
			assert false, 'accepted a scalar of zeros'
		}
	}
}

fn test_x25519_refuses_bad_scalar_size() {
	for size in [0, scalar_size - 1, scalar_size + 1] {
		for point in [base_point, []u8{len: point_size, init: 7}] {
			scalar := []u8{len: size, init: 1}
			if _ := x25519(scalar, point) {
				assert false, 'accepted ${size} bytes'
			}
		}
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
	if _ := derive_shared_secret(key, peer_public) {
		assert false, 'derive_shared_secret accepted a freed key'
	} else {
		assert err.msg() == 'your key has been marked as freed'
	}
}

fn test_derive_shared_secret_refuses_own_public_key() ! {
	key := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 1)})!
	own_public := key.public_key()!
	if _ := derive_shared_secret(key, own_public) {
		assert false, 'derive_shared_secret accepted the public key of the same private key'
	} else {
		assert err.msg() == 'unallowed equal public key between peer'
	}
}

fn test_private_key_methods_keep_the_keys() ! {
	seed := scalar_with_wrong_fixed_bits()
	key := PrivateKey.new_from_seed(seed)!
	peer := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 2)})!
	peer_public := peer.public_key()!
	before := key.bytes()!
	peer_before := peer_public.bytes()!
	own_public := key.public_key()!
	assert key.bytes()! == before
	key.x25519(peer_before)!
	assert key.bytes()! == before
	derive_shared_secret(key, peer_public)!
	assert key.bytes()! == before
	derive_shared_secret(key, peer_public, should_derive: true)!
	assert key.bytes()! == before
	assert peer_public.bytes()! == peer_before
	// refused calls leave it unchanged too
	if _ := derive_shared_secret(key, own_public) {
		assert false, 'accepted the public key of the same private key'
	}
	if _ := key.x25519([]u8{len: point_size}) {
		assert false, 'accepted a point of zeros'
	}
	assert key.bytes()! == before
}

fn test_private_key_x25519_refuses_bad_points() ! {
	key := PrivateKey.new_from_seed([]u8{len: 32, init: u8(index + 1)})!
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
}
