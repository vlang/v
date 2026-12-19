import simd as _

fn C.strtod(s &char, endptr &&char) f64

fn test_strtod_with_simd() {
	// A null end pointer tells strtod not to report where parsing stopped.
	assert C.strtod(c'55.25', unsafe { nil }) == 55.25
}
