import semver

// SemVer 2.0.0 items 2 and 9: numeric identifiers must not include leading zeros.
fn test_leading_zeros_are_invalid() {
	for input in ['01.0.0', '1.01.0', '1.0.01', '00.0.0', '1.0.0-01', '1.0.0-alpha.01', '1.0.0-00',
		'01.0.0+build'] {
		assert !semver.is_valid(input), input
		if v := semver.from(input) {
			assert false, '${input} parsed as ${v}'
		}
	}
}

fn test_zero_and_alphanumeric_identifiers_stay_valid() {
	for input in ['0.0.0', '10.20.30', '1.0.0-0', '1.0.0-0.0', '1.0.0-0a', '1.0.0-alpha.0', '1.0.0-01a',
		'1.0.0-0-1', '1.0.0+01', '1.0.0+build.007', '1.0.0-rc.1+001'] {
		assert semver.is_valid(input), input
		semver.from(input) or { assert false, '${input}: ${err}' }
	}
}
