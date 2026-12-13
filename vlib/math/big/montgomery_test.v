module big

fn parse(s string) Integer {
	return integer_from_string(s) or { panic('cannot parse ${s}') }
}

// r_of returns the montgomery radix used for the modulus `m`.
fn r_of(m Integer) Integer {
	return one_int.left_shift(u32(m.digits.len * digit_bits))
}

struct MontgomeryTestModulus {
	decimal string
	modulus Integer
	context MontgomeryContext
}

fn make_test_modulus(decimal string) MontgomeryTestModulus {
	m := parse(decimal)
	return MontgomeryTestModulus{
		decimal: decimal
		modulus: m
		context: m.montgomery()
	}
}

// moduli spanning both cases that matter: a top digit with its high bit set,
// where twice the modulus no longer fits in the accumulator, and one without.
const test_moduli = [
	make_test_modulus('1162278682028009299004281299775925417'),
	make_test_modulus('1000000000000000000000000000000000001'),
	make_test_modulus('170141183460469231731687303715884105727'),
	make_test_modulus('618970019642690137449562111'),
	make_test_modulus('18446744073709551629'),
	make_test_modulus('13072341731781637478543110202182709643196526891726746125798087730494475533760525940644433783483689624697551241382508919700393467667516668276328127648845601'),
]!

// The product of a digit and its inverse wraps on purpose; only its low digit_bits bits count.
@[ignore_overflow]
fn test_mod_inv_digit() {
	for d in [u64(1), 3, 5, 7, 9, 12345, 987654321, max_digit]! {
		assert (d * mod_inv_digit(d)) & max_digit == 1, 'inverse of ${d}'
	}
}

fn test_n0inv_makes_low_digit_vanish() {
	base := one_int.left_shift(u32(digit_bits))
	expected := base - one_int
	for fixture in test_moduli {
		m := fixture.modulus
		ctx := fixture.context
		// n * n0inv == -1 (mod base) is what cancels the low digit during
		// reduction.
		assert (m * integer_from_u64(ctx.n0inv)) % base == expected, fixture.decimal
	}
}

fn test_rr_is_r_squared() {
	for fixture in test_moduli {
		m := fixture.modulus
		r := r_of(m)
		assert fixture.context.rr == (r * r) % m, fixture.decimal
	}
}

fn test_to_mont_and_back() {
	inputs := ['0', '1', '2', '123456789012345678901234567890']!
	values := inputs.map(parse(it))
	for fixture in test_moduli {
		m := fixture.modulus
		ctx := fixture.context
		r := r_of(m)
		for i, xs in inputs {
			x := values[i] % m
			xm := x.to_mont(ctx)
			assert xm == (x * r) % m, '${fixture.decimal} ${xs}'
			assert xm.from_mont(ctx) == x, '${fixture.decimal} ${xs}'
		}
	}
}

fn test_mont_mul_is_multiplication() {
	a := parse('123456789012345678901234567890')
	b := parse('987654321098765432109876543210')
	for fixture in test_moduli {
		m := fixture.modulus
		ctx := fixture.context
		r := r_of(m)
		x := a % m
		y := b % m
		got := x.to_mont(ctx).mont_mul(y.to_mont(ctx), ctx)
		assert got == ((x * y) % m * r) % m, fixture.decimal
	}
}

fn test_mont_mul_edge_operands() {
	for fixture in test_moduli {
		m := fixture.modulus
		ctx := fixture.context
		zero_m := zero_int.to_mont(ctx)
		one_m := one_int.to_mont(ctx)
		max_m := (m - one_int).to_mont(ctx)
		assert zero_m.mont_mul(max_m, ctx) == zero_m, fixture.decimal
		assert one_m.mont_mul(max_m, ctx) == max_m, fixture.decimal
		// (m - 1)^2 == 1 (mod m)
		assert max_m.mont_mul(max_m, ctx).from_mont(ctx) == one_int, fixture.decimal
	}
}

fn test_big_mod_pow_against_known_values() {
	// A modulus whose top digit has its high bit set exercises the carry above
	// the accumulator, which a shorter modulus never reaches.
	m := parse('1162278682028009299004281299775925417')
	b := parse('945596254727652808979496128754971402')
	e := parse('123456789012345678901234567890')
	assert b.big_mod_pow(e, m)! == parse('1077005272560686094056654269825388903')

	m2 := parse('13072341731781637478543110202182709643196526891726746125798087730494475533760525940644433783483689624697551241382508919700393467667516668276328127648845601')
	assert two_int.big_mod_pow(integer_from_int(1000), m2)! == parse('5848170423500259450307411250576052705164922792243947095124701618904319708904943405613438880505126197401303359111611077481205722733257374715695004680230675')
}

fn test_big_mod_pow_matches_mod_pow() {
	base := parse('123456789012345678901234567890')
	exponents := [u64(2), 3, 17, 65537, 4294967311, (u64(1) << digit_bits) + 65537]!
	big_exponents := exponents.map(integer_from_u64(it))
	for fixture in test_moduli {
		m := fixture.modulus
		b := base % m
		for i, e in exponents {
			assert b.big_mod_pow(big_exponents[i], m)! == b.mod_pow(e, m), '${fixture.decimal} ${e}'
		}
	}
}

fn test_mont_mul_at_subquadratic_threshold() {
	m := one_int.left_shift(u32(montgomery_subquadratic_limit * digit_bits)) - integer_from_int(59)
	ctx := m.montgomery()
	x := parse('1234567890123456789012345678901234567890')
	y := parse('9876543210987654321098765432109876543210')
	xm := x.to_mont(ctx)
	ym := y.to_mont(ctx)
	product := xm.mont_mul(ym, ctx)
	assert ctx.ni != zero_int
	assert product == xm.mont_mul_cios(ym, ctx)
	assert product.from_mont(ctx) == (x * y) % m
}

fn test_fermat_little_theorem() {
	// a^(p-1) == 1 (mod p) for prime p, which fails loudly on any reduction bug.
	primes := ['170141183460469231731687303715884105727', '618970019642690137449562111',
		'2305843009213693951']
	for ps in primes {
		p := parse(ps)
		e := p - one_int
		for a in [u64(2), 3, 5, 12345]! {
			assert integer_from_u64(a).big_mod_pow(e, p)! == one_int, '${ps} ${a}'
		}
	}
}
