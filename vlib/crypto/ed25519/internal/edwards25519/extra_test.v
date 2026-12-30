module edwards25519

import os
import rand
import encoding.hex

const github_job = os.getenv('GITHUB_JOB')

fn testsuite_begin() {
	if github_job != '' {
		// ensure that the CI does not run flaky tests:
		rand.seed([u32(0xffff24), 0xabcd])
	}
}

// test_bytes_montgomery tests the set_bytes_with_clamping+bytes_montgomery path
// equivalence to curve25519.X25519 for basepoint scalar multiplications.
//
// Note that you can't actually implement X25519 with this package because
// there is no SetBytesMontgomery, and it would not be possible to implement
// it properly: points on the twist would get rejected, and the Scalar returned
// by set_bytes_with_clamping does not preserve its cofactor-clearing properties.
//
// Disabled curve25519 not available yet, but maybe can use own curve25519
/*
fn fn_mon(scalar [32]u8) bool {
               mut s := new_scalar().set_bytes_with_clamping(scalar[..])
               p := (&Point{}).scalar_base_mult(s)
               got := p.bytes_montgomery()
               want, _ := curve25519.X25519(scalar[..], curve25519.Basepoint)
               return bytes.equal(got, want)
       }

fn test_bytes_montgomery() {
       /* f := fn(scalar [32]u8) bool {
               s := new_scalar().set_bytes_with_clamping(scalar[..])
               p := (&Point{}).scalar_base_mult(s)
               got := p.bytes_montgomery()
               want, _ := curve25519.X25519(scalar[..], curve25519.Basepoint)
               return bytes.equal(got, want)
       } */
       if err := quick.Check(f, nil); err != nil {
               t.Error(err)
       }
}*/

fn test_bytes_montgomery_sodium() {
	// Generated with libsodium.js 1.0.18
	// crypto_sign_keypair().pubkey
	pubkey := '3bf918ffc2c955dc895bf145f566fb96623c1cadbe040091175764b5fde322c0'
	mut p := Point{}
	p.set_bytes(hex.decode(pubkey)!)!

	// crypto_sign_ed25519_pk_to_curve25519(pubkey)
	want := 'efc6c9d0738e9ea18d738ad4a2653631558931b0f1fde4dd58c436d19686dc28'
	got := hex.encode(p.bytes_montgomery())
	assert got == want
}

fn test_bytes_montgomery_infinity() {
	mut p := new_identity_point()
	want := '0000000000000000000000000000000000000000000000000000000000000000'
	got := hex.encode(p.bytes_montgomery())

	assert got == want
}

const loworder_string = '26e8958fc2b227b045c3f489f2ef98f0d5dfac05d3c63339b13802886d53fc85'

fn test_mult_by_cofactor() ! {
	mut loworder := Point{}
	loworder.set_bytes(hex.decode(loworder_string)!)!

	// Use the generator directly to avoid rebuilding the fixed-base table twice.
	b := new_generator_point()
	mut s := new_scalar()
	s.set_uniform_bytes(rand.bytes(64)!)!
	mut p := Point{}
	p.scalar_mult(mut s, b)
	mut p8 := Point{}
	p8.mult_by_cofactor(p)
	assert check_on_curve(p8)

	// 8 * p == (8 * s) * B
	mut eight := Scalar{}
	eight.s[0] = 8
	s.multiply(s, eight)
	mut pp := Point{}
	pp.scalar_mult(mut s, b)
	assert p8.equal(pp) == 1

	// 8 * p == 8 * (loworder + p)
	pp.add(p, loworder)
	pp.mult_by_cofactor(pp)
	assert p8.equal(pp) == 1

	// 8 * p == p + p + p + p + p + p + p + p
	pp.set(new_identity_point())
	for _ in 0 .. 8 {
		pp.add(pp, p)
	}
	assert p8.equal(pp) == 1
}

fn invert_works(mut xinv Scalar, x NotZeroScalar) bool {
	xinv.invert(x)
	mut check := Scalar{}
	check.multiply(x, xinv)
	return check == sc_one && is_reduced(xinv)
}

fn test_scalar_invert() {
	nsc := generate_notzero_scalar(5) or { panic(err) }
	mut xsc := generate_scalar(5) or { panic(err) }
	assert invert_works(mut xsc, nsc) == true

	mut zero := new_scalar()
	mut xx := new_scalar()
	xx.invert(zero)
	assert xx.equal(zero) == 1
}

// All three inputs use the same generator B, so xB + yB + zB = (x + y + z)B.
fn check_generator_sum(p Point, x Scalar, y Scalar, z Scalar, check_fixed_base bool) {
	mut sum := Scalar{}
	sum.add(x, y)
	sum.add(sum, z)

	// Read the little-endian scalar from the highest bit down. This reference
	// uses neither the signed digit recodings nor the lookup tables under test.
	b := new_generator_point()
	mut expected := new_identity_point()
	for i := sum.s.len * 8 - 1; i >= 0; i-- {
		expected.add(expected, expected)
		if (sum.s[i / 8] >> (i % 8)) & 1 != 0 {
			expected.add(expected, b)
		}
	}
	// Cross-check once per algorithm since scalar_base_mult rebuilds its table.
	if check_fixed_base {
		mut fixed := Point{}
		fixed.scalar_base_mult(mut sum)
		assert check_on_curve(fixed)
		assert fixed.equal(expected) == 1
	}
	assert check_on_curve(p, expected)
	assert expected.equal(p) == 1
}

fn test_multiscalarmultmatchesbasemult() ! {
	b := new_generator_point()
	for i in 0 .. 6 {
		x := generate_scalar(100)!
		y := generate_scalar(5)!
		z := generate_scalar(2)!
		mut p := Point{}
		p.multi_scalar_mult([x, y, z], [b, b, b])
		check_generator_sum(p, x, y, z, i == 0)
	}
}

fn test_vartimemultiscalarmultmatchesbasemult() ! {
	b := new_generator_point()
	for i in 0 .. 5 {
		x := generate_scalar(100)!
		y := generate_scalar(5)!
		z := generate_scalar(2)!
		mut p := Point{}
		p.vartime_multiscalar_mult([x, y, z], [b, b, b])
		check_generator_sum(p, x, y, z, i == 0)
	}
}

// scalar_with_a_top_digit returns a random scalar whose highest radix-16 digit is not zero, so that
// multi_scalar_mult's first round of additions changes the sum.
fn scalar_with_a_top_digit() !Scalar {
	mut s := generate_scalar(100)!
	for s.signed_radix16()[63] == 0 {
		s = generate_scalar(100)!
	}
	return s
}

// The value v held before the call must not reach the result. The encodings are compared because
// `equal` also accepts the invalid point (0:0:0:0), which a sum started from Point{} ends in.
fn test_multiscalar_mults_ignore_the_previous_value_of_v() ! {
	b := new_generator_point()
	mut b2 := Point{}
	b2.add(b, b)
	mut x := scalar_with_a_top_digit()!
	mut y := scalar_with_a_top_digit()!
	mut xb := Point{}
	xb.scalar_mult(mut x, b)
	mut yb2 := Point{}
	yb2.scalar_mult(mut y, b2)
	mut sum := Point{}
	sum.add(xb, yb2)
	expected := sum.bytes()
	mut identity := new_identity_point()
	expected_empty := identity.bytes()
	for name, start in {
		'zero value': Point{}
		'identity':   new_identity_point()
		'an input':   b
		'other':      xb
	} {
		mut p := start
		mut returned := p.multi_scalar_mult([x, y], [b, b2])
		assert p.bytes() == expected, 'multi_scalar_mult, v was ${name}'
		assert returned.bytes() == expected, 'multi_scalar_mult returned, v was ${name}'
		mut q := start
		returned = q.vartime_multiscalar_mult([x, y], [b, b2])
		assert q.bytes() == expected, 'vartime_multiscalar_mult, v was ${name}'
		assert returned.bytes() == expected, 'vartime_multiscalar_mult returned, v was ${name}'
		// A sum of no terms is the identity.
		mut e := start
		returned = e.multi_scalar_mult([]Scalar{}, []Point{})
		assert e.bytes() == expected_empty, 'multi_scalar_mult of nothing, v was ${name}'
		assert returned.bytes() == expected_empty, 'multi_scalar_mult of nothing returned, v was ${name}'
		mut f := start
		returned = f.vartime_multiscalar_mult([]Scalar{}, []Point{})
		assert f.bytes() == expected_empty, 'vartime_multiscalar_mult of nothing, v was ${name}'
		assert returned.bytes() == expected_empty, 'vartime_multiscalar_mult of nothing returned, v was ${name}'
	}
	// v may be one of the points itself.
	for i in 0 .. 2 {
		mut points := [b, b2]
		points[i].multi_scalar_mult([x, y], points)
		assert points[i].bytes() == expected, 'multi_scalar_mult, v is points[${i}]'
		points = [b, b2]
		points[i].vartime_multiscalar_mult([x, y], points)
		assert points[i].bytes() == expected, 'vartime_multiscalar_mult, v is points[${i}]'
	}
}

fn test_extended_coordinates_roundtrip() ! {
	mut p := new_generator_point()
	x, y, z, t := p.extended_coordinates()
	mut q := Point{}
	q.set_extended_coordinates(x, y, z, t)!
	assert q.equal(p) == 1
}

fn test_set_extended_coordinates_rejects_off_curve() {
	mut p := new_generator_point()
	x, y, z, t := p.extended_coordinates()
	mut bad_t := t
	bad_t.zero()
	mut q := Point{}
	q.set_extended_coordinates(x, y, z, bad_t) or {
		assert err.msg() == 'edwards25519: invalid point coordinates'
		return
	}
	assert false, 'off-curve coordinates must be rejected'
}
