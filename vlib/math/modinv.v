module math

// modinv returns the modular inverse of a mod m, or 0 if none.
pub fn modinv(a i64, m i64) i64 {
	if m <= 0 {
		return 0
	}
	// Normalize the residue into [0, m) first: extended_gcd(-3, 11) reports
	// gcd -1, which is coprime but fails a `g != 1` check. Add m only to a
	// negative residue: `(a % m) + m` overflows when m is close to max_i64.
	mut am := a % m
	if am < 0 {
		am += m
	}
	g, x, _ := extended_gcd(am, m)
	if g != 1 {
		return 0
	}
	res := x % m
	if res < 0 {
		return res + m
	}
	return res
}
