import math

fn test_modulo() {
	assert math.modulo_euclid(5, 1) == 0
	assert math.modulo_floored(5, 1) == 0
	assert math.modulo_truncated(5, 1) == 0
	assert math.modulo_euclid(5, 2) == 1
	assert math.modulo_floored(5, 2) == 1
	assert math.modulo_truncated(5, 2) == 1
	assert math.modulo_euclid(5, 3) == 2
	assert math.modulo_floored(5, 3) == 2
	assert math.modulo_truncated(5, 3) == 2
	assert math.modulo_euclid(5, 4) == 1
	assert math.modulo_floored(5, 4) == 1
	assert math.modulo_truncated(5, 4) == 1
	assert math.modulo_euclid(5, 5) == 0
	assert math.modulo_floored(5, 5) == 0
	assert math.modulo_truncated(5, 5) == 0
	assert math.modulo_euclid(-5, 1) == 0
	assert math.modulo_floored(-5, 1) == 0
	assert math.modulo_truncated(-5, 1) == 0
	assert math.modulo_euclid(-5, 2) == 1
	assert math.modulo_floored(-5, 2) == 1
	assert math.modulo_truncated(-5, 2) == -1
	assert math.modulo_euclid(-5, 3) == 1
	assert math.modulo_floored(-5, 3) == 1
	assert math.modulo_truncated(-5, 3) == -2
	assert math.modulo_euclid(-5, 4) == 3
	assert math.modulo_floored(-5, 4) == 3
	assert math.modulo_truncated(-5, 4) == -1
	assert math.modulo_euclid(-5, 5) == 0
	assert math.modulo_floored(-5, 5) == 0
	assert math.modulo_truncated(-5, 5) == 0
	assert math.modulo_euclid(1, 5) == 1
	assert math.modulo_floored(1, 5) == 1
	assert math.modulo_truncated(1, 5) == 1
	assert math.modulo_euclid(2, 5) == 2
	assert math.modulo_floored(2, 5) == 2
	assert math.modulo_truncated(2, 5) == 2
	assert math.modulo_euclid(3, 5) == 3
	assert math.modulo_floored(3, 5) == 3
	assert math.modulo_truncated(3, 5) == 3
	assert math.modulo_euclid(4, 5) == 4
	assert math.modulo_floored(4, 5) == 4
	assert math.modulo_truncated(4, 5) == 4
	assert math.modulo_euclid(-1, 5) == 4
	assert math.modulo_floored(-1, 5) == 4
	assert math.modulo_truncated(-1, 5) == -1
	assert math.modulo_euclid(-2, 5) == 3
	assert math.modulo_floored(-2, 5) == 3
	assert math.modulo_truncated(-2, 5) == -2
	assert math.modulo_euclid(-3, 5) == 2
	assert math.modulo_floored(-3, 5) == 2
	assert math.modulo_truncated(-3, 5) == -3
	assert math.modulo_euclid(-4, 5) == 1
	assert math.modulo_floored(-4, 5) == 1
	assert math.modulo_truncated(-4, 5) == -4
	assert math.modulo_euclid(-1, -5) == 4
	assert math.modulo_floored(-1, -5) == -1
	assert math.modulo_truncated(-1, -5) == -1
	assert math.modulo_euclid(-2, -5) == 3
	assert math.modulo_floored(-2, -5) == -2
	assert math.modulo_truncated(-2, -5) == -2
	assert math.modulo_euclid(-3, -5) == 2
	assert math.modulo_floored(-3, -5) == -3
	assert math.modulo_truncated(-3, -5) == -3
	assert math.modulo_euclid(-4, -5) == 1
	assert math.modulo_floored(-4, -5) == -4
	assert math.modulo_truncated(-4, -5) == -4
}

fn test_divide_both_positive() {
	assert math.divide_euclid(10, 2) == math.DivResult[int]{5, 0}
	assert math.divide_floored(10, 2) == math.DivResult[int]{5, 0}
	assert math.divide_truncated(10, 2) == math.DivResult[int]{5, 0}

	assert math.divide_euclid(10, 3) == math.DivResult[int]{3, 1}
	assert math.divide_floored(10, 3) == math.DivResult[int]{3, 1}
	assert math.divide_truncated(10, 3) == math.DivResult[int]{3, 1}

	assert math.divide_euclid(10, 5) == math.DivResult[int]{2, 0}
	assert math.divide_floored(10, 5) == math.DivResult[int]{2, 0}
	assert math.divide_truncated(10, 5) == math.DivResult[int]{2, 0}

	assert math.divide_euclid(10, 7) == math.DivResult[int]{1, 3}
	assert math.divide_floored(10, 7) == math.DivResult[int]{1, 3}
	assert math.divide_truncated(10, 7) == math.DivResult[int]{1, 3}
}

fn test_divide_positive_divident_and_negative_divisor() {
	assert math.divide_euclid(10, -2) == math.DivResult[int]{-5, 0}
	assert math.divide_floored(10, -2) == math.DivResult[int]{-5, 0}
	assert math.divide_truncated(10, -2) == math.DivResult[int]{-5, 0}

	assert math.divide_euclid(10, -3) == math.DivResult[int]{-3, 1}
	assert math.divide_floored(10, -3) == math.DivResult[int]{-4, -2}
	assert math.divide_truncated(10, -3) == math.DivResult[int]{-3, 1}

	assert math.divide_euclid(10, -5) == math.DivResult[int]{-2, 0}
	assert math.divide_floored(10, -5) == math.DivResult[int]{-2, 0}
	assert math.divide_truncated(10, -5) == math.DivResult[int]{-2, 0}

	assert math.divide_euclid(10, -7) == math.DivResult[int]{-1, 3}
	assert math.divide_floored(10, -7) == math.DivResult[int]{-2, -4}
	assert math.divide_truncated(10, -7) == math.DivResult[int]{-1, 3}
}

fn test_divide_negative_divident_and_positive_divisor() {
	assert math.divide_euclid(-10, 2) == math.DivResult[int]{-5, 0}
	assert math.divide_floored(-10, 2) == math.DivResult[int]{-5, 0}
	assert math.divide_truncated(-10, 2) == math.DivResult[int]{-5, 0}

	assert math.divide_euclid(-10, 3) == math.DivResult[int]{-4, 2}
	assert math.divide_floored(-10, 3) == math.DivResult[int]{-4, 2}
	assert math.divide_truncated(-10, 3) == math.DivResult[int]{-3, -1}

	assert math.divide_euclid(-10, 5) == math.DivResult[int]{-2, 0}
	assert math.divide_floored(-10, 5) == math.DivResult[int]{-2, 0}
	assert math.divide_truncated(-10, 5) == math.DivResult[int]{-2, 0}

	assert math.divide_euclid(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.divide_floored(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.divide_truncated(-10, 7) == math.DivResult[int]{-1, -3}
}

fn test_divide_both_negative() {
	assert math.divide_euclid(-10, -2) == math.DivResult[int]{5, 0}
	assert math.divide_floored(-10, -2) == math.DivResult[int]{5, 0}
	assert math.divide_truncated(-10, -2) == math.DivResult[int]{5, 0}

	assert math.divide_euclid(-10, -3) == math.DivResult[int]{4, 2}
	assert math.divide_floored(-10, -3) == math.DivResult[int]{3, -1}
	assert math.divide_truncated(-10, -3) == math.DivResult[int]{3, -1}

	assert math.divide_euclid(-10, -5) == math.DivResult[int]{2, 0}
	assert math.divide_floored(-10, -5) == math.DivResult[int]{2, 0}
	assert math.divide_truncated(-10, -5) == math.DivResult[int]{2, 0}

	assert math.divide_euclid(-10, -7) == math.DivResult[int]{2, 4}
	assert math.divide_floored(-10, -7) == math.DivResult[int]{1, -3}
	assert math.divide_truncated(-10, -7) == math.DivResult[int]{1, -3}
}

fn test_floored_division_invariants_issue_31082() {
	// The issue asks for a floored `div`/`mod` pair with:
	// (a div b) * b + (a mod b) == a, (a div b) * b <= a,
	// and `mod` taking the sign of the divisor.
	assert math.divide_floored(-10, 7) == math.DivResult[int]{-2, 4}
	assert math.modulo_floored(-10, 7) == 4
	assert -10 % 7 == -3
	for a in [-10, -7, -5, -1, 0, 1, 5, 7, 10]! {
		for b in [-7, -3, -1, 1, 3, 7]! {
			d := math.divide_floored(a, b)
			assert d.quot * b + d.rem == a
			if b > 0 {
				assert d.quot * b <= a
			} else {
				assert d.quot * b >= a
			}
			assert d.rem == math.modulo_floored(a, b)
			if b > 0 {
				assert d.rem >= 0 && d.rem < b
			} else {
				assert d.rem <= 0 && d.rem > b
			}
		}
	}
	// Same invariants hold for wider integer types.
	assert math.divide_floored(i64(-10), i64(7)) == math.DivResult[i64]{-2, 4}
	assert math.modulo_floored(i64(-10), i64(7)) == 4
}

fn test_wrapping_u8() {
	assert (math.wrapping[u8](200) + math.wrapping[u8](100)).value == 44
	assert (math.wrapping[u8](255) + math.wrapping[u8](1)).value == 0
	assert (math.wrapping[u8](0) - math.wrapping[u8](1)).value == 255
	assert (math.wrapping[u8](16) * math.wrapping[u8](16)).value == 0
	assert (math.wrapping[u8](200) % math.wrapping[u8](7)).value == 4
	assert math.wrapping[u8](1).neg().value == 255
}

fn test_wrapping_i8() {
	assert (math.wrapping[i8](100) + math.wrapping[i8](100)).value == -56
	assert (math.wrapping[i8](127) + math.wrapping[i8](1)).value == -128
	assert (math.wrapping[i8](-128) - math.wrapping[i8](1)).value == 127
	assert (math.wrapping[i8](-128) / math.wrapping[i8](-1)).value == -128
	assert math.wrapping[i8](-128).neg().value == -128
	assert (math.wrapping[i8](-128) % math.wrapping[i8](-1)).value == 0
}

fn test_wrapping_u64_i64() {
	max_u64 := math.maxof[u64]()
	min_i64 := math.minof[i64]()
	max_i64 := math.maxof[i64]()
	assert (math.wrapping[u64](max_u64) + math.wrapping[u64](1)).value == 0
	assert (math.wrapping[u64](max_u64) * math.wrapping[u64](2)).value == max_u64 - 1
	assert (math.wrapping[i64](min_i64) - math.wrapping[i64](1)).value == max_i64
	assert (math.wrapping[i64](min_i64) / math.wrapping[i64](-1)).value == min_i64
	assert (math.wrapping[i64](max_i64) + math.wrapping[i64](1)).value == min_i64
}

fn test_wrapping_other_widths() {
	assert (math.wrapping[u32](4000000000) + math.wrapping[u32](4000000000)).value == 3705032704
	assert (math.wrapping[i16](20000) + math.wrapping[i16](20000)).value == -25536
	assert (math.wrapping[u16](60000) * math.wrapping[u16](2)).value == 54464
	assert (math.wrapping[i32](-2147483648) - math.wrapping[i32](1)).value == 2147483647
}

fn test_wrapping_helpers() {
	assert math.wrapping(3) == math.wrapping(1) + math.wrapping(2)
	assert math.wrapping[u8](44).str() == '44'
	assert math.saturating(7).value == 7
}

fn test_saturating_u8() {
	assert (math.saturating[u8](200) + math.saturating[u8](100)).value == 255
	assert (math.saturating[u8](255) + math.saturating[u8](1)).value == 255
	assert (math.saturating[u8](5) - math.saturating[u8](10)).value == 0
	assert (math.saturating[u8](16) * math.saturating[u8](16)).value == 255
	assert (math.saturating[u8](7) / math.saturating[u8](2)).value == 3
	assert math.saturating[u8](5).neg().value == 0
	assert math.saturating[u8](0).neg().value == 0
}

fn test_saturating_i8() {
	assert (math.saturating[i8](100) + math.saturating[i8](100)).value == 127
	assert (math.saturating[i8](-100) + math.saturating[i8](-100)).value == -128
	assert (math.saturating[i8](-120) - math.saturating[i8](20)).value == -128
	assert (math.saturating[i8](-128) / math.saturating[i8](-1)).value == 127
	assert math.saturating[i8](-128).neg().value == 127
	assert math.saturating[i8](5).neg().value == -5
	assert (math.saturating[i8](5) - math.saturating[i8](10)).value == -5
}

fn test_saturating_u64_i64() {
	max_u64 := math.maxof[u64]()
	min_i64 := math.minof[i64]()
	max_i64 := math.maxof[i64]()
	assert (math.saturating[u64](max_u64) + math.saturating[u64](1)).value == max_u64
	assert (math.saturating[u64](max_u64) * math.saturating[u64](2)).value == max_u64
	assert (math.saturating[u64](0) - math.saturating[u64](1)).value == 0
	assert (math.saturating[i64](min_i64) - math.saturating[i64](1)).value == min_i64
	assert (math.saturating[i64](max_i64) + math.saturating[i64](1)).value == max_i64
	assert (math.saturating[i64](min_i64) / math.saturating[i64](-1)).value == max_i64
	assert (math.saturating[i64](min_i64) * math.saturating[i64](min_i64)).value == max_i64
	assert (math.saturating[i64](min_i64) * math.saturating[i64](0)).value == 0
}

fn test_saturating_other_widths() {
	assert (math.saturating[u16](60000) + math.saturating[u16](60000)).value == 65535
	assert (math.saturating[u16](100) - math.saturating[u16](200)).value == 0
	assert (math.saturating[i32](2000000000) * math.saturating[i32](2)).value == 2147483647
	assert (math.saturating[i32](-2147483648) / math.saturating[i32](-1)).value == 2147483647
	assert math.saturating[i32](-3).str() == '-3'
}

fn test_minimum_remainder_negative_one() {
	min_i64 := math.minof[i64]()
	assert (math.wrapping[i64](min_i64) % math.wrapping[i64](-1)).value == 0
	assert (math.saturating[i64](min_i64) % math.saturating[i64](-1)).value == 0
	assert (math.wrapping[i32](math.minof[i32]()) % math.wrapping[i32](-1)).value == 0
	assert (math.saturating[i32](math.minof[i32]()) % math.saturating[i32](-1)).value == 0
	assert (math.saturating[i8](-128) % math.saturating[i8](-1)).value == 0
}
