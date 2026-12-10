module big

const decimal_power_digits = 144

struct DecimalPower {
	value Integer
	width int
}

// decimal_powers returns 10^144, 10^288, 10^576 and so on, each the square of the one before,
// ending at the first 10^width with 2 * width >= size.
fn decimal_powers(size int) []DecimalPower {
	// Reuse successive squares throughout one conversion, without shared mutable state.
	mut count := 1
	mut width := decimal_power_digits
	for width * 2 < size {
		count++
		width *= 2
	}
	// Allocate once so growing the cache does not leave displaced array storage.
	mut powers := []DecimalPower{cap: count}
	mut ten := integer_from_int(10)
	defer { unsafe { ten.free() } }
	powers << DecimalPower{
		value: ten.pow(decimal_power_digits)
		width: decimal_power_digits
	}
	for _ in 1 .. count {
		last := powers.len - 1
		next_width := powers[last].width * 2
		next_value := powers[last].value * powers[last].value
		powers << DecimalPower{
			value: next_value
			width: next_width
		}
	}
	return powers
}
