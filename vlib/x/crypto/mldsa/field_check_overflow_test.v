// vtest vflags: -check-overflow
module mldsa

// Built with `-check-overflow`, field_reduce_once returns `a - q` when `a >= q` and `a`
// otherwise, for the values below.
fn test_field_reduce_once_runs_with_overflow_checks() {
	for a in [u32(0), 1, 5, q - 1, q, q + 1, 2 * q - 1, 0x7fff_ffff, 0x8000_0000, 0xffff_ffff] {
		expected := if a >= q { a - q } else { a }
		assert u32(field_reduce_once(a)) == expected, 'a = ${a}'
	}
}
