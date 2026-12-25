// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of secret scalars that the scalar arithmetic and the scalar multiplication leave
// in heap memory, live or released. See crypto/subtle/testdata/key_scan.c for how the search works.
module edwards25519

import crypto.subtle

#flag @VEXEROOT/vlib/crypto/subtle/testdata/key_scan.o
#include "@VEXEROOT/vlib/builtin/track_heap_decls.h"

@[c_extern]
fn C.key_scan_reset()

@[c_extern]
fn C.key_scan_add(pattern voidptr, size i32)

@[c_extern]
fn C.key_scan_begin()

@[c_extern]
fn C.key_scan_end() u64

// part_size is how many bytes of a secret have to be in one place to count as a copy of it.
const part_size = 12

// add_pattern registers the first and the last part of the `size` bytes at `secret`, so that a
// wipe that covers only one end of them is noticed.
fn add_pattern(secret voidptr, size int) {
	assert size >= part_size
	C.key_scan_add(secret, part_size)
	C.key_scan_add(unsafe { &u8(secret) + size - part_size }, part_size)
}

fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

fn scalar_from(seed u8) Scalar {
	mut wide := []u8{len: 64, init: u8(index * 13 + seed)}
	mut s := Scalar{}
	s.set_uniform_bytes(wide) or { panic(err) }
	return s
}

fn test_multiply_add_leaves_no_input() {
	if skip_prealloc() {
		return
	}
	x := scalar_from(1)
	y := scalar_from(2)
	z := scalar_from(3)
	C.key_scan_reset()
	add_pattern(&x.s[0], 32) // bits 0, 1
	add_pattern(&y.s[0], 32) // bits 2, 3
	add_pattern(&z.s[0], 32) // bits 4, 5
	C.key_scan_begin()
	mut out := Scalar{}
	out.multiply_add(x, y, z)
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
	mut want := Scalar{}
	want.multiply(x, y)
	want.add(want, z)
	assert out == want
}

fn test_bytes_and_equal_leave_no_copy() {
	if skip_prealloc() {
		return
	}
	mut x := scalar_from(4)
	y := scalar_from(5)
	C.key_scan_reset()
	add_pattern(&x.s[0], 32) // bits 0, 1
	add_pattern(&y.s[0], 32) // bits 2, 3
	C.key_scan_begin()
	mut b := x.bytes()
	same := b[0] == x.s[0] && b[31] == x.s[31]
	subtle.secure_zero(mut b)
	unsafe { b.free() }
	eq := x.equal(y)
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
	assert same
	assert eq == 0
}

fn test_setting_a_scalar_leaves_no_input() {
	if skip_prealloc() {
		return
	}
	wide := []u8{len: 64, init: u8(index * 17 + 5)}
	C.key_scan_reset()
	add_pattern(wide.data, 32) // bits 0, 1: the first half of the input
	add_pattern(unsafe { &u8(wide.data) + 32 }, 32) // bits 2, 3: the second half
	// Clamping changes bytes 0 and 31, so its working copy matches neither pattern above.
	mut clamped := [32]u8{}
	for i in 0 .. 32 {
		clamped[i] = wide[i]
	}
	clamped[0] &= 248
	clamped[31] &= 63
	clamped[31] |= 64
	add_pattern(&clamped[0], 32) // bits 4, 5: the clamped first half
	C.key_scan_begin()
	mut s := Scalar{}
	// unsafe: views, so that `-ownership` does not move `wide` into the calls.
	s.set_uniform_bytes(unsafe { wide[..] }) or { panic(err) }
	mut t := Scalar{}
	t.set_bytes_with_clamping(unsafe { wide[..32] }) or { panic(err) }
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
}

fn test_scalar_mult_leaves_no_digits() {
	if skip_prealloc() {
		return
	}
	mut x := scalar_from(9)
	// The first call builds the base point table: hundreds of allocations, none of them secret.
	mut warm := Point{}
	warm.scalar_base_mult(mut x)
	digits := x.signed_radix16()
	C.key_scan_reset()
	add_pattern(digits.data, digits.len) // bits 0, 1
	C.key_scan_begin()
	mut p := Point{}
	p.scalar_base_mult(mut x)
	found_base := C.key_scan_end()
	C.key_scan_begin()
	mut q := Point{}
	q.scalar_mult(mut x, new_generator_point())
	found_mult := C.key_scan_end()
	assert found_base == 0, 'scalar_base_mult: found ${found_base:b}'
	assert found_mult == 0, 'scalar_mult: found ${found_mult:b}'
	assert p.equal(q) == 1
}

fn test_multi_scalar_mult_leaves_no_scalar_or_digits() {
	if skip_prealloc() {
		return
	}
	mut x := scalar_from(11)
	mut y := scalar_from(12)
	digits_x := x.signed_radix16()
	digits_y := y.signed_radix16()
	g := new_generator_point()
	mut warm := Point{}
	warm.multi_scalar_mult([x, y], [g, g])
	scalars := [x, y]
	points := [g, g]
	C.key_scan_reset()
	add_pattern(&x.s[0], 32) // bits 0, 1
	add_pattern(&y.s[0], 32) // bits 2, 3
	add_pattern(digits_x.data, digits_x.len) // bits 4, 5
	add_pattern(digits_y.data, digits_y.len) // bits 6, 7
	C.key_scan_begin()
	mut p := Point{}
	p.multi_scalar_mult(scalars, points)
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
	mut sum := Scalar{}
	sum.add(x, y)
	mut q := Point{}
	q.scalar_base_mult(mut sum)
	assert p.equal(q) == 1
}

fn test_wipe_zeroes_the_scalar() {
	mut s := scalar_from(13)
	assert s != sc_zero
	s.wipe()
	assert s == sc_zero
}
