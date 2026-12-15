import semver

// SemVer 2.0.0 items 9 and 10: identifiers MUST NOT be empty, so a `-` or `+`
// must be followed by at least one identifier, and `..` is not allowed.
const versions_with_empty_identifiers = [
	'1.0.0-',
	'1.0.0+',
	'1.0.0-+build',
	'1.0.0-alpha+',
	'1.0.0-alpha..1',
	'1.0.0-.alpha',
	'1.0.0-alpha.',
	'1.0.0+.build',
	'1.0.0+build.',
	'1.0.0+build..1',
	'1.0.0-alpha+build..1',
]

fn test_empty_identifiers_are_invalid() {
	for input in versions_with_empty_identifiers {
		assert !semver.is_valid(input), input
		if v := semver.from(input) {
			assert false, '${input} parsed as ${v}'
		}
	}
}

fn test_non_empty_identifiers_stay_valid() {
	for input in ['1.0.0', '1.0.0-alpha', '1.0.0-alpha.1', '1.0.0-0.3.7', '1.0.0-x-y.z--', '1.0.0+build',
		'1.0.0+build.1-rc', '1.0.0-beta+exp.sha.5114f85', '1.0.0---+--',
		'1.2.3----RC-SNAPSHOT.12.9.1--.12+788'] {
		assert semver.is_valid(input), input
		v := semver.from(input)!
		assert v.str() == input
	}
	v := semver.from('1.0.0-alpha.1+build.2')!
	assert v.prerelease == 'alpha.1'
	assert v.metadata == 'build.2'
}
