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

fn test_operator_ranges_with_a_wildcard_major() {
	minimum := semver.build(0, 0, 0)
	release := semver.build(1, 2, 3)
	later := semver.build(9, 9, 9)
	prerelease := semver.from('1.2.3-alpha')!
	for wildcard in ['*', 'x', 'X'] {
		for operator in ['>=', '<=', '='] {
			range := operator + wildcard
			assert minimum.satisfies(range)
			assert release.satisfies(range)
			assert later.satisfies(range)
			assert !prerelease.satisfies(range)
		}
		for operator in ['>', '<'] {
			range := operator + wildcard
			assert !minimum.satisfies(range)
			assert !later.satisfies(range)
		}
	}
}

fn test_operator_ranges_with_a_partial_or_patch_wildcard() {
	before_minor := semver.build(1, 1, 9)
	start_of_minor := semver.build(1, 2, 0)
	first_patch := semver.build(1, 2, 1)
	later_patch := semver.build(1, 2, 9)
	next_minor := semver.build(1, 3, 0)
	for partial in ['1.2', '1.2.x', '1.2.X', '1.2.*'] {
		assert start_of_minor.satisfies('>=' + partial)
		assert !before_minor.satisfies('>=' + partial)
		assert later_patch.satisfies('<=' + partial)
		assert !next_minor.satisfies('<=' + partial)
		assert !first_patch.satisfies('>' + partial)
		assert next_minor.satisfies('>' + partial)
		assert before_minor.satisfies('<' + partial)
		assert !start_of_minor.satisfies('<' + partial)
		assert later_patch.satisfies('=' + partial)
		assert !next_minor.satisfies('=' + partial)
	}
}

fn test_prerelease_hyphens_and_metadata_wildcard_characters_are_identifiers() {
	for version in ['1.2.3-a-.b', '1.2.3-a.-b', '1.2.3-a.-', '1.2.3--'] {
		parsed := semver.from(version)!
		assert parsed.satisfies(version)
		assert parsed.satisfies('>=' + version)
	}
	for version in ['1.2.3+x', '1.2.3+build.X', '1.2.3-alpha+x'] {
		parsed := semver.from(version)!
		assert parsed.satisfies('>=' + version)
		assert parsed.satisfies('<=' + version)
	}
	release := semver.build(1, 2, 3)
	for malformed in ['1.2.3-a..b', '1.2.3-.a', '1.2.3-a.', '1.2-a', '1.2.'] {
		assert !release.satisfies(malformed)
	}
}

fn test_composed_ranges_exclude_the_next_series_prerelease() {
	for range in ['1.2.x >=1.3.0-alpha', '~1.2.3 >=1.3.0-alpha'] {
		assert !semver.from('1.3.0-alpha')!.satisfies(range)
	}
	assert !semver.from('2.0.0-alpha')!.satisfies('^1.2.3 >=2.0.0-alpha')
	assert !semver.from('1.0.0-alpha')!.satisfies('0.x >=1.0.0-alpha')
	assert !semver.from('0.2.0-alpha')!.satisfies('0.1.x >=0.2.0-alpha')
	assert !semver.from('0.1.0-alpha')!.satisfies('^0.0 >=0.1.0-alpha')
	assert semver.from('1.2.3-beta.2')!.satisfies('^1.2.3-beta.1 >=1.2.3-beta.2')
}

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
