module math

$if windows && tinyc {
	#flag windows @VEXEROOT/vlib/math/fma_windows_tcc.def
}

@[noalloc; nosuspend]
fn C.fma(f64, f64, f64) f64

struct FmaRandom {
mut:
	state u64
}

fn (mut random FmaRandom) next() f64 {
	random.state ^= random.state << 13
	random.state ^= random.state >> 7
	random.state ^= random.state << 17
	return f64_from_bits(random.state)
}

fn assert_fma_matches_reference(x f64, y f64, z f64) {
	want := if z == 0 && x != 0 && y != 0 {
		// A zero addend needs only one rounded multiplication. UCRT's fma can
		// lose the sign when the product rounds to zero.
		x * y
	} else {
		C.fma(x, y, z)
	}
	got := fma_software(x, y, z)
	if is_nan(want) {
		assert is_nan(got)
		return
	}
	$if openbsd {
		// OpenBSD's hosted fma returns positive zero for nonzero sums that round to
		// negative zero. Compare only the value of a zero there; the underflow test
		// below checks the sign of such results against exact references.
		if want == 0 && got == 0 {
			return
		}
	}
	assert f64_bits(got) == f64_bits(want), '${f64_bits(x).hex()}, ${f64_bits(y).hex()}, ${f64_bits(z).hex()}: ${f64_bits(got).hex()} != ${f64_bits(want).hex()}'
}

fn test_software_fma_matches_hosted_reference_across_binary64_exponents() {
	$if !freestanding {
		mut random := FmaRandom{ state: 0x937a1bd3c4e56f89 }
		for _ in 0 .. 100000 {
			x := random.next()
			y := random.next()
			z := random.next()
			assert_fma_matches_reference(x, y, z)
		}
		for _ in 0 .. 10000 {
			x := random.next()
			y := random.next()
			product := x * y
			if !is_nan(product) && !is_inf(product, 0) {
				assert_fma_matches_reference(x, y, -product)
			}
		}
	}
}

fn test_software_fma_negative_underflow_rounds_to_negative_zero() {
	// Each exact sum is strictly between -2^-1075 and zero, so it rounds to negative
	// zero. OpenBSD's hosted fma returned positive zero for both.
	for operands in [[u64(0x014aba6e0cb63a63), 0xbcb501d467c3aed7, 0x118bdf],
		[u64(0xbb77a3211191817f), 0x03afa9eb3c871dbd, 0x5d8e2d4969]] {
		x := f64_from_bits(operands[0])
		y := f64_from_bits(operands[1])
		z := f64_from_bits(operands[2])
		assert f64_bits(fma_software(x, y, z)) == u64(0x8000000000000000), operands.str()
	}
}

fn test_software_fma_preserves_negative_zero_with_a_zero_addend() {
	x := f64_from_bits(u64(0x18897b178cc016e5))
	y := f64_from_bits(u64(0x8cb17f9b8e108f88))
	assert f64_bits(fma_software(x, y, 0.0)) == u64(0x8000000000000000)
}
