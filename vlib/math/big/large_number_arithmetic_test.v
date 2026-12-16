import crypto.sha256
import math.big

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
