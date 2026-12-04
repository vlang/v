module math

fn test_modinv() {
	assert modinv(3, 11) == 4
}

fn test_modinv_negative_residue() {
	assert modinv(-3, 11) == 7
}
