import math.big

fn test_get_bit_negative_small_integers() {
	for value in i64(-256) .. 0 {
		x := big.integer_from_i64(value)
		for index in u32(0) .. 64 {
			assert x.get_bit(index) == (((u64(value) >> index) & 1) != 0)
		}
		assert x.get_bit(64)
		assert x.get_bit(127)
		assert x.get_bit(u32(0xffffffff))
	}
}

fn test_get_bit_negative_borrow_across_digits() {
	minus_one := big.one_int.neg()
	for shift in u32(60) .. 193 {
		negative := minus_one.left_shift(shift)
		for index in u32(0) .. shift + 65 {
			assert negative.get_bit(index) == (index >= shift)
		}
		below := negative - big.one_int
		assert below.get_bit(0)
		assert below.get_bit(shift - 1)
		assert !below.get_bit(shift)
		assert below.get_bit(shift + 1)
		above := negative + big.one_int
		assert above.get_bit(0)
		assert !above.get_bit(shift - 1)
		assert above.get_bit(shift)
	}
}

fn test_modular_powers_negative_bases() {
	small := []big.Integer{len: 20, init: big.integer_from_int(index)}
	negative := small.map(it.neg())
	for value in -40 .. 0 {
		base := big.integer_from_int(value)
		for modulus in 1 .. 20 {
			m := small[modulus]
			negative_m := negative[modulus]
			mut expected := 1 % modulus
			for exponent in 0 .. 12 {
				want := small[expected]
				assert base.mod_pow(u64(exponent), m) == want
				assert base.mod_pow(u64(exponent), negative_m) == want
				assert base.big_mod_pow(small[exponent], m)! == want
				assert base.big_mod_pow(small[exponent], negative_m)! == want
				expected = ((expected * value) % modulus + modulus) % modulus
			}
		}
	}
}

fn test_modular_powers_negative_base_large_exponents() {
	exponent := big.integer_from_string('18446744073709551617')!
	// Odd, power-of-two and other even moduli exercise every windowed algorithm.
	for modulus in [97, 128, 100] {
		m := big.integer_from_int(modulus)
		negative_m := m.neg()
		for value in [-3, -1, -97, -128]! {
			base := big.integer_from_int(value)
			mut e := u64(0xffffffffffffffff)
			mut x := ((value % modulus) + modulus) % modulus
			mut expected := 1
			for e > 0 {
				if e & 1 != 0 {
					expected = (expected * x) % modulus
				}
				x = (x * x) % modulus
				e >>= 1
			}
			// 2^64 + 1 = (2^64 - 1) + 2.
			expected = (expected * value * value) % modulus
			want := big.integer_from_int(expected)
			assert base.big_mod_pow(exponent, m)! == want
			assert base.big_mod_pow(exponent, negative_m)! == want
		}
	}
}

fn test_modular_powers_large_bases_power_of_two_moduli() {
	exponent := big.integer_from_string('18446744073709551617')!
	// The high bits do not affect a power-of-two remainder. Keep the base much
	// larger than the modulus to exercise the mask-based reduction for both signs.
	high := big.one_int.left_shift(600000)
	for value in [0, 1, 3, 127, 128]! {
		residue := big.integer_from_int(value)
		base := high + residue
		negative_base := base.neg()
		for bits in [u32(7), 60, 61, 120]! {
			m := big.one_int.left_shift(bits)
			// 2^64 + 1 = (2^64 - 1) + 2, with the reference reduced before powering.
			expected := (residue.mod_pow(u64(0xffffffffffffffff), m) * residue * residue) % m
			// The exponent is odd, so (-base)^e == -(base^e).
			expected_neg := expected.neg().mod_euclid(m)
			for modulus in [m, m.neg()]! {
				got := base.big_mod_pow(exponent, modulus)!
				assert got == expected, '${bits} ${value}: ${got} != ${expected}'
				got_neg := negative_base.big_mod_pow(exponent, modulus)!
				assert got_neg == expected_neg, '${bits} -${value}: ${got_neg} != ${expected_neg}'
			}
		}
	}
}

fn test_mod_inverse_negative_operands() {
	prime := 97
	m := big.integer_from_int(prime)
	assert big.integer_from_int(-3).mod_inverse(m)! == big.integer_from_int(32)
	for value in -200 .. 0 {
		a := big.integer_from_int(value)
		if value % prime != 0 {
			inverse := a.mod_inverse(m)!
			assert inverse >= big.zero_int
			assert inverse < m
			assert (a * inverse).mod_euclid(m) == big.one_int
		}
	}
	if _ := big.integer_from_int(-3).mod_inverse(m.neg()) {
		assert false, 'negative moduli must be rejected'
	}
	if _ := big.integer_from_int(-6).mod_inverse(big.integer_from_int(9)) {
		assert false, 'non-coprime operands must be rejected'
	}
}

fn test_big_mod_pow_even_moduli_with_wide_power_of_two_factors() {
	// mont_even combines a^e mod m1 (odd) and a^e mod 2^k (k > digit_bits here). When the
	// odd residue is the larger one, their difference must be negated modulo 2^k with all
	// k bits, also when the difference fits in fewer digits than 2^k.
	exponents := [big.one_int.left_shift(60), big.one_int.left_shift(64) + big.one_int]
	odd_factors := [big.integer_from_int(3), big.integer_from_int(97),
		big.integer_from_string('1152921504606846977')!]!
	powers_of_two := [u32(61), 99, 120, 121]!.map(big.one_int.left_shift(it))
	for value in [-10, -3, -2, 2, 3, 6, 10]! {
		base := big.integer_from_int(value)
		for exponent in exponents {
			// Each factor has the same residue across all pairings with the other factors.
			mut odd_residues := []big.Integer{cap: odd_factors.len}
			for m1 in odd_factors {
				odd_residues << base.big_mod_pow(exponent, m1)!
			}
			for m2 in powers_of_two {
				even_residue := base.big_mod_pow(exponent, m2)!
				for i, m1 in odd_factors {
					m := m1 * m2
					r := base.big_mod_pow(exponent, m)!
					assert r >= big.zero_int && r < m
					assert r.mod_euclid(m1) == odd_residues[i]
					assert r.mod_euclid(m2) == even_residue
					assert base.big_mod_pow(exponent, m.neg())! == r
				}
			}
		}
	}
	// Reference values from Python's pow(base, exponent, 3 * 2^99).
	m := big.integer_from_int(3).left_shift(99)
	want := big.one_int.left_shift(100)
	assert big.integer_from_int(2).big_mod_pow(big.one_int.left_shift(60), m)! == want
	assert big.integer_from_int(-2).big_mod_pow(big.one_int.left_shift(60) + big.one_int, m)! == want
}

fn test_modular_power_large_positive_base_power_of_two() {
	// 4096 hexadecimal f digits followed by 0003.
	high := big.one_int.left_shift(4096 * 4) - big.one_int
	base := high.left_shift(16) + big.three_int
	exponent := big.integer_from_string('18446744073709551617')!
	for modulus in [128, 256, 1024] {
		m := big.integer_from_int(modulus)
		want := big.integer_from_int(3).big_mod_pow(exponent, m)!
		assert base.big_mod_pow(exponent, m)! == want
		assert base.big_mod_pow(exponent, m.neg())! == want
	}
}
