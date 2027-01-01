module math

fn test_modinv() {
	assert modinv(3, 11) == 4
}

fn test_modinv_negative_residue() {
	assert modinv(-3, 11) == 7
}

fn test_modinv_large_modulus() {
	max := i64(9223372036854775807)
	assert modinv(1, max) == 1
	assert modinv(-1, max) == max - 1
}
