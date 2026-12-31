import crypto.sha256
import math.big
import rand
import rand.splitmix64

fn test_bin_str() {
	assert big.one_int.bin_str() == '1'
	assert big.two_int.bin_str() == '10'
	assert big.three_int.bin_str() == '11'
	assert big.integer_from_int(255).bin_str() == '11111111'
	assert big.integer_from_int(256).bin_str() == '100000000'
	assert big.integer_from_int(-255).bin_str() == '-11111111'
	assert big.zero_int.bin_str() == '0'
}

fn test_abs() {
	assert big.integer_from_int(0).abs() == big.zero_int
	assert big.integer_from_int(9).abs() == big.integer_from_int(9)
	assert big.integer_from_int(-9).abs() == big.integer_from_int(9)
	assert big.zero_int.abs() == big.zero_int
}

fn test_abs_cmp_compares_magnitudes_only() {
	five := big.integer_from_int(5)
	minus_five := big.integer_from_int(-5)
	assert big.three_int.abs_cmp(five) == -1
	assert five.abs_cmp(big.three_int) == 1
	assert minus_five.abs_cmp(big.three_int) == 1
	assert minus_five.abs_cmp(big.integer_from_int(-3)) == 1
	assert big.integer_from_int(4).abs_cmp(big.integer_from_int(4)) == 0
	assert big.integer_from_int(-7).abs_cmp(big.integer_from_int(-7)) == 0
	assert big.zero_int.abs_cmp(big.zero_int) == 0
}

fn test_div_checked() {
	q := big.integer_from_int(17).div_checked(big.integer_from_int(5)) or { panic(err) }
	assert q == big.integer_from_int(3)
	assert big.integer_from_int(-17).div_checked(big.integer_from_int(5)) or { panic(err) } == big.integer_from_int(-3)
	assert big.zero_int.div_checked(big.two_int) or { panic(err) } == big.zero_int
	big.integer_from_int(17).div_checked(big.zero_int) or {
		assert err.msg() == 'math.big: Cannot divide by zero'
		return
	}
	assert false, 'div_checked(17, 0) should have failed'
}

fn test_mod_euclid_checked() {
	assert big.integer_from_int(7).mod_euclid_checked(big.integer_from_int(3)) or { panic(err) } == big.integer_from_int(1)
	assert big.integer_from_int(-7).mod_euclid_checked(big.integer_from_int(3)) or { panic(err) } == big.integer_from_int(2)
	assert big.integer_from_int(-6).mod_euclid_checked(big.integer_from_int(3)) or { panic(err) } == big.zero_int
	assert big.zero_int.mod_euclid_checked(big.integer_from_int(3)) or { panic(err) } == big.zero_int
	big.integer_from_int(-7).mod_euclid_checked(big.zero_int) or {
		assert err.msg() == 'math.big: Cannot divide by zero'
		return
	}
	assert false, 'mod_euclid_checked(-7, 0) should have failed'
}

// NOTE: the documentation says the result of mod_euclid is non-negative for a positive
// divisor; for a negative divisor the observed behaviour is also non-negative because
// divisor.abs() is added. The result is not the Euclidean remainder with the divisor's sign.
fn test_mod_euclid_checked_negative_divisor_keeps_current_behaviour() {
	assert big.integer_from_int(-7).mod_euclid_checked(big.integer_from_int(-3)) or { panic(err) } == big.integer_from_int(2)
	assert big.integer_from_int(7).mod_euclid_checked(big.integer_from_int(-3)) or { panic(err) } == big.integer_from_int(1)
}

fn test_factorial_checked() {
	assert big.zero_int.factorial_checked() or { panic(err) } == big.one_int
	assert big.integer_from_int(5).factorial_checked() or { panic(err) } == big.integer_from_int(120)
	big.integer_from_int(-1).factorial_checked() or {
		assert err.msg() == 'math.big: Cannot calculate factorial of negative integer'
		return
	}
	assert false, 'factorial_checked(-1) should have failed'
}

fn test_isqrt_checked() {
	assert big.zero_int.isqrt_checked() or { panic(err) } == big.zero_int
	assert big.one_int.isqrt_checked() or { panic(err) } == big.one_int
	assert big.integer_from_int(144).isqrt_checked() or { panic(err) } == big.integer_from_int(12)
	assert big.integer_from_int(145).isqrt_checked() or { panic(err) } == big.integer_from_int(12)
	assert big.integer_from_int(1000000).isqrt_checked() or { panic(err) } == big.integer_from_int(1000)
	big.integer_from_int(-4).isqrt_checked() or {
		assert err.msg() == 'math.big: Cannot calculate square root of negative integer'
		return
	}
	assert false, 'isqrt_checked(-4) should have failed'
}

const isqrt_inputs = [2, 3, 5, 10, 17, 99, 101, 1000]!

// NOTE: the doc comment calls the result "the closest integer square root", but the
// observed behaviour is the floor: isqrt_checked(145) == 12, not 13.
fn test_isqrt_checked_is_floor() {
	for n in isqrt_inputs {
		input := big.integer_from_int(n)
		r := input.isqrt_checked() or { panic(err) }
		next := r + big.one_int
		assert r * r <= input
		assert next * next > input
	}
}

fn test_from_json_number_and_to_json() {
	assert big.zero_int.to_json() == '0'
	assert big.integer_from_int(-5).to_json() == '-5'

	mut a := big.zero_int
	a.from_json_number('42') or { panic(err) }
	assert a == big.integer_from_int(42)
	assert a.to_json() == '42'

	mut b := big.zero_int
	b.from_json_number('-123456789012345678901234567890') or { panic(err) }
	assert b == big.integer_from_string('-123456789012345678901234567890') or { panic(err) }
	assert b.signum == -1
	assert b.to_json() == '-123456789012345678901234567890'

	mut c := big.zero_int
	c.from_json_number('1.5') or {
		assert err.msg() == 'expected integer but got real number'
		return
	}
	assert false, 'from_json_number("1.5") should have failed'
}

fn test_is_probably_prime_checked() {
	assert big.two_int.is_probably_prime_checked(5) or { panic(err) }
	assert big.integer_from_int(7919).is_probably_prime_checked(5) or { panic(err) }
	assert !big.integer_from_int(7917).is_probably_prime_checked(5) or { panic(err) }
	assert !big.integer_from_int(561).is_probably_prime_checked(5) or { panic(err) }
	assert !big.integer_from_int(1).is_probably_prime_checked(5) or { panic(err) }
	assert !big.integer_from_int(0).is_probably_prime_checked(5) or { panic(err) }
	assert !big.integer_from_int(-3).is_probably_prime_checked(5) or { panic(err) }
}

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

const negative_base_moduli = [97, 128, 100]!
const negative_bases = [-3, -1, -97, -128]!

fn test_modular_powers_negative_base_large_exponents() {
	exponent := big.integer_from_string('18446744073709551617')!
	// Odd, power-of-two and other even moduli exercise every windowed algorithm.
	for modulus in negative_base_moduli {
		m := big.integer_from_int(modulus)
		negative_m := m.neg()
		for value in negative_bases {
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

const large_base_residues = [0, 1, 3, 127, 128]!
const modulus_bit_shifts = [u32(7), 60, 61, 120]!

fn test_modular_powers_large_bases_power_of_two_moduli() {
	exponent := big.integer_from_string('18446744073709551617')!
	// The high bits do not affect a power-of-two remainder. Keep the base much
	// larger than the modulus to exercise the mask-based reduction for both signs.
	high := big.one_int.left_shift(600000)
	for value in large_base_residues {
		residue := big.integer_from_int(value)
		base := high + residue
		negative_base := base.neg()
		for bits in modulus_bit_shifts {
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

const even_modulus_bases = [-10, -3, -2, 2, 3, 6, 10]!

fn test_big_mod_pow_even_moduli_with_wide_power_of_two_factors() {
	// mont_even combines a^e mod m1 (odd) and a^e mod 2^k (k > digit_bits here). When the
	// odd residue is the larger one, their difference must be negated modulo 2^k with all
	// k bits, also when the difference fits in fewer digits than 2^k.
	exponents := [big.one_int.left_shift(60), big.one_int.left_shift(64) + big.one_int]
	odd_factors := [big.integer_from_int(3), big.integer_from_int(97),
		big.integer_from_string('1152921504606846977')!]!
	powers_of_two := [u32(61), 99, 120, 121]!.map(big.one_int.left_shift(it))
	for value in even_modulus_bases {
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

const power_of_two_moduli = [128, 256, 1024]!

fn test_modular_power_large_positive_base_power_of_two() {
	// 4096 hexadecimal f digits followed by 0003.
	high := big.one_int.left_shift(4096 * 4) - big.one_int
	base := high.left_shift(16) + big.three_int
	exponent := big.integer_from_string('18446744073709551617')!
	for modulus in power_of_two_moduli {
		m := big.integer_from_int(modulus)
		want := big.integer_from_int(3).big_mod_pow(exponent, m)!
		assert base.big_mod_pow(exponent, m)! == want
		assert base.big_mod_pow(exponent, m.neg())! == want
	}
}

fn parse(s string) big.Integer {
	return big.integer_from_string(s) or { panic('cannot parse ${s}') }
}

fn test_small_numbers() {
	primes := [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61]!
	for p in primes {
		assert big.integer_from_int(p).is_probably_prime(20), '${p} should be prime'
	}
	composites := [0, 1, 4, 6, 8, 9, 10, 12, 15, 21, 25, 27, 33, 35, 39, 49, 51, 55, 57]!
	for c in composites {
		assert !big.integer_from_int(c).is_probably_prime(20), '${c} should be composite'
	}
}

fn test_negative_and_zero() {
	assert !big.integer_from_int(0).is_probably_prime(20)
	assert !big.integer_from_int(-2).is_probably_prime(20)
	assert !big.integer_from_int(-7).is_probably_prime(20)
	assert !big.integer_from_int(-561).is_probably_prime(20)
}

fn test_carmichael_numbers() {
	// Absolute pseudoprimes: composite, yet pass the Fermat test for every
	// base coprime to them. A naive Fermat test reports these as prime.
	carmichael := ['561', '1105', '1729', '2465', '2821', '6601', '8911', '10585', '15841', '29341',
		'41041', '62745', '63973', '75361', '101101', '340561', '825265']!
	for c in carmichael {
		assert !parse(c).is_probably_prime(20), '${c} is a Carmichael number'
	}
}

fn test_strong_pseudoprimes() {
	// Composites that survive Miller-Rabin against the first few prime bases.
	// These are the values that make a fixed-base-only implementation wrong.
	// spsp base 2
	assert !parse('2047').is_probably_prime(20)
	// spsp bases 2, 3
	assert !parse('1373653').is_probably_prime(20)
	// spsp bases 2, 3, 5
	assert !parse('25326001').is_probably_prime(20)
	// spsp bases 2, 3, 5, 7
	assert !parse('3215031751').is_probably_prime(20)
	// spsp first 5 primes
	assert !parse('2152302898747').is_probably_prime(20)
	// spsp first 6 primes
	assert !parse('3474749660383').is_probably_prime(20)
	// spsp first 7 primes
	assert !parse('341550071728321').is_probably_prime(20)
	// spsp first 9 primes
	assert !parse('3825123056546413051').is_probably_prime(20)
	// spsp first 12 primes
	assert !parse('318665857834031151167461').is_probably_prime(20)
	// spsp first 13 primes
	assert !parse('3317044064679887385961981').is_probably_prime(20)
}

fn test_mersenne_primes() {
	// 2^31 - 1
	assert parse('2147483647').is_probably_prime(20)
	// 2^61 - 1
	assert parse('2305843009213693951').is_probably_prime(20)
	// 2^89 - 1
	assert parse('618970019642690137449562111').is_probably_prime(20)
	// 2^107 - 1
	assert parse('162259276829213363391578010288127').is_probably_prime(20)
	// 2^127 - 1
	assert parse('170141183460469231731687303715884105727').is_probably_prime(20)
}

fn test_fermat_primes_with_unit_miller_rabin_exponent() {
	// These decompose p - 1 into d * 2^s with d == 1.
	assert big.integer_from_int(257).is_probably_prime(20)
	assert big.integer_from_int(65537).is_probably_prime(20)
}

fn test_mersenne_composites() {
	// 2^11 - 1
	assert !parse('2047').is_probably_prime(20)
	// 2^23 - 1
	assert !parse('8388607').is_probably_prime(20)
	// 2^29 - 1
	assert !parse('536870911').is_probably_prime(20)
	// 2^37 - 1
	assert !parse('137438953471').is_probably_prime(20)
}

const perfect_square_roots = [u64(1000003), 1000033, 32416190071]!

fn test_perfect_squares() {
	// A perfect square admits no D with Jacobi(D / n) == -1, so the Lucas
	// step has to terminate on its own rather than search forever.
	for n in perfect_square_roots {
		x := big.integer_from_u64(n)
		assert !(x * x).is_probably_prime(20)
	}
}

fn test_large_primes() {
	// Verified against an independent Miller-Rabin implementation.
	assert parse('108088063435698740984721578578639788695211488257777317159208121754987034915181').is_probably_prime(40)
	assert parse('13072341731781637478543110202182709643196526891726746125798087730494475533760525940644433783483689624697551241382508919700393467667516668276328127648845601').is_probably_prime(40)
}

fn test_primality_witnesses_do_not_use_global_rng() {
	old_rng := rand.get_current_rng()
	defer {
		rand.set_rng(old_rng)
	}
	seed := [u32(1234), 5678]
	mut installed_rng := splitmix64.SplitMix64RNG{}
	mut control_rng := splitmix64.SplitMix64RNG{}
	installed_rng.seed(seed)
	control_rng.seed(seed)
	rand.set_rng(installed_rng)
	assert parse('170141183460469231731687303715884105727').is_probably_prime(1)
	assert rand.u64() == control_rng.u64()
}

fn test_large_composite() {
	assert !parse('52289366927126549914172440808730838572786107566906984503192350921977902135042103762577735133934758498790204965530035678801573870670066673105312510595382406').is_probably_prime(40)
}

fn test_semiprime() {
	// The RSA-style case: a product of two large primes must be rejected.
	p := parse('108088063435698740984721578578639788695211488257777317159208121754987034915181')
	q := parse('2305843009213693951')
	assert !(p * q).is_probably_prime(40)
}

fn test_default_rounds() {
	// rounds <= 0 selects the default instead of skipping the test.
	assert parse('170141183460469231731687303715884105727').is_probably_prime(0)
	assert !parse('3317044064679887385961981').is_probably_prime(-1)
}

fn test_jacobi() {
	// Reference values for (a / n).
	assert big.jacobi(big.integer_from_int(1), big.integer_from_int(1)) == 1
	assert big.jacobi(big.integer_from_int(0), big.integer_from_int(1)) == 1
	assert big.jacobi(big.integer_from_int(2), big.integer_from_int(3)) == -1
	assert big.jacobi(big.integer_from_int(4), big.integer_from_int(3)) == 1
	assert big.jacobi(big.integer_from_int(3), big.integer_from_int(9)) == 0
	assert big.jacobi(big.integer_from_int(1001), big.integer_from_int(9907)) == -1
	assert big.jacobi(big.integer_from_int(19), big.integer_from_int(45)) == 1
	assert big.jacobi(big.integer_from_int(8), big.integer_from_int(21)) == -1
	// Negative arguments are reduced modulo n first.
	assert big.jacobi(big.integer_from_int(5), big.integer_from_int(21)) == 1
	assert big.jacobi(big.integer_from_int(-1), big.integer_from_int(3)) == -1
	assert big.jacobi(big.integer_from_int(-1), big.integer_from_int(5)) == 1
}

fn test_named_consts() {
	assert big.zero_int == big.integer_from_int(0)
	assert big.one_int == big.integer_from_int(1)
	assert big.two_int == big.integer_from_int(2)
	assert big.three_int == big.integer_from_int(3)
}

fn test_indexed_consts() {
	assert big.c0 == big.integer_from_int(0)
	assert big.c1 == big.integer_from_int(1)
	assert big.c2 == big.integer_from_int(2)
	assert big.c3 == big.integer_from_int(3)
	assert big.c4 == big.integer_from_int(4)
	assert big.c5 == big.integer_from_int(5)
	assert big.c6 == big.integer_from_int(6)
	assert big.c7 == big.integer_from_int(7)
	assert big.c8 == big.integer_from_int(8)
	assert big.c9 == big.integer_from_int(9)
	assert big.c10 == big.integer_from_int(10)
	assert big.c11 == big.integer_from_int(11)
	assert big.c12 == big.integer_from_int(12)
	assert big.c13 == big.integer_from_int(13)
	assert big.c14 == big.integer_from_int(14)
	assert big.c15 == big.integer_from_int(15)
	assert big.c16 == big.integer_from_int(16)
	assert big.c17 == big.integer_from_int(17)
	assert big.c18 == big.integer_from_int(18)
	assert big.c19 == big.integer_from_int(19)
	assert big.c20 == big.integer_from_int(20)
}

fn test_exponentiation() {
	exponent := u32(66_777)
	result := big.integer_from_int(2).pow(exponent)
	assert result == big.integer_from_int(1).left_shift(exponent)

	decimal := result.str()
	assert decimal.len == 20_102
	// The hash covers every decimal digit. Generated with Python:
	// hashlib.sha256(str(1 << 66777).encode()).hexdigest()
	assert sha256.hexhash(decimal) == '52e360b1abe62e4949116fecc34f595d563ab39589e0b600bbc4a5bc49732732'
}

fn test_dividing_big_numbers() {
	exponent := u32(249_999)
	// Preserve the operands 4 * 10^exponent and 2 * 10^exponent.
	// Build the power of two with a shift to keep the intermediate products smaller.
	base := big.integer_from_int(5).pow(exponent)
	a := base.left_shift(exponent + 2)
	b := base.left_shift(exponent + 1)
	assert a.bit_len() == 830481
	assert b.bit_len() == 830480
	c := a / b
	assert c.str() == '2'
	assert c.bit_len() == 2
}

// radix_str_panic records in `messages` the message of the panic that radix_str raises, if any.
fn radix_str_panic(value big.Integer, radix u32, mut messages []string) {
	defer {
		if msg := recover() {
			messages << msg
		}
	}
	_ := value.radix_str(radix)
}

fn test_radix_str_panics_on_an_unsupported_radix_instead_of_looping() {
	five := big.integer_from_int(5)
	for radix in [u32(1), 37, 100] {
		mut messages := []string{}
		radix_str_panic(five, radix, mut messages)
		assert messages == ['math.big: Radix must be between 2 and 36 (inclusive)']
	}
	assert five.radix_str(0) == '0'
	assert five.radix_str(36) == '5'
}
