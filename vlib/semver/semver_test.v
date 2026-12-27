import semver

struct TestVersion {
	raw        string
	major      int
	minor      int
	patch      int
	prerelease string
	metadata   string
}

struct TestRange {
	raw_version       string
	range_satisfied   string
	range_unsatisfied string
}

struct TestCoerce {
	invalid string
	valid   string
}

const versions_to_test = [
	TestVersion{'1.2.4', 1, 2, 4, '', ''},
	TestVersion{'1.2.4-prerelease-1', 1, 2, 4, 'prerelease-1', ''},
	TestVersion{'1.2.4+20191231', 1, 2, 4, '', '20191231'},
	TestVersion{'1.2.4-prerelease-1+20191231', 1, 2, 4, 'prerelease-1', '20191231'},
	TestVersion{'1.2.4+20191231-prerelease-1', 1, 2, 4, '', '20191231-prerelease-1'},
]
const ranges_to_test = [
	TestRange{'1.1.0', '1.1.0', '1.1.1'},
	TestRange{'1.1.0', '=1.1.0', '=1.1.1'},
	TestRange{'1.1.0', '>=1.0.0', '<1.1.0'},
	TestRange{'1.1.0', '>=1.0.0 <=1.1.0', '>=1.0.0 <1.1.0'},
	TestRange{'2.3.1', '>=1.0.0 <=1.1.0 || >2.0.0 <2.3.4', '>=1.0.0 <1.1.0'},
	TestRange{'2.3.1', '>=1.0.0 <=1.1.0 || >2.0.0 <2.3.4', '>=1.0.0 <1.1.0 || >4.0.0 <5.0.0'},
	TestRange{'2.3.1', '~2.3.0', '~2.4.0'},
	TestRange{'3.0.0', '~3.0.0', '~4.0.0'},
	TestRange{'2.3.1', '^2.0.0', '^2.4.0'},
	TestRange{'0.3.1', '^0.3.0', '^2.4.0'},
	// The point of this row is that a caret works on a 0.0 version. It used to read
	// `0.0.4`, which asserted that `^0.0.1` admits the whole 0.0.x series; the
	// grammar says `^0.0.1 := >=0.0.1 <0.0.2-0`, so the version that belongs here is
	// the one at the floor.
	TestRange{'0.0.1', '^0.0.1', '^0.1.0'},
	TestRange{'2.3.4', '^0.0.1 || ^2.3.0', '^3.1.0 || ^4.2.0'},
	TestRange{'2.3.4', '>2 || <3', '>3 || >4'},
	TestRange{'2.3.4', '2.3.4 - 2.3.5', '2.5.1 - 2.8.3'},
	TestRange{'2.3.4', '2.2 - 2.3', '2.4 - 2.8'},
	TestRange{'2.3.4', '2.3.x', '2.4.x'},
	TestRange{'2.3.4', '2.x', '3.x'},
	TestRange{'2.3.4', '*', '3.x'},
]
const coerce_to_test = [
	TestCoerce{'1.2.0.4', '1.2.0'},
	TestCoerce{'1.2.0', '1.2.0'},
	TestCoerce{'1.2', '1.2.0'},
	TestCoerce{'1', '1.0.0'},
	TestCoerce{'1-alpha', '1.0.0-alpha'},
	TestCoerce{'1+meta', '1.0.0+meta'},
	TestCoerce{'1-alpha+meta', '1.0.0-alpha+meta'},
]
const invalid_versions_to_test = [
	'a.b.c',
	'1.2',
	'1.2.x',
	'1.2.3.4',
	'1.2.3-alpha@',
	'1.2.3+meta%',
	'1..2',
	'1.2.',
	'.1.2',
	'2147483648.0.0',
	'1.2147483648.0',
	'1.0.2147483648',
	'99999999999999999999.0.0',
]
const invalid_ranges_to_test = [
	'^a',
	'~b',
	'a - c',
	'>a',
	'a',
	'a.x',
]

fn test_from() {
	for item in versions_to_test {
		ver := semver.from(item.raw) or {
			assert false
			return
		}
		assert ver.major == item.major
		assert ver.minor == item.minor
		assert ver.patch == item.patch
		assert ver.metadata == item.metadata
		assert ver.prerelease == item.prerelease
		assert ver.str() == item.raw
	}
	for ver in invalid_versions_to_test {
		semver.from(ver) or {
			assert true
			continue
		}
		assert false
	}
}

fn test_increment() {
	version1 := semver.build(1, 2, 3)
	version1_inc := version1.increment(.major)
	assert version1_inc.major == 2
	assert version1_inc.minor == 0
	assert version1_inc.patch == 0
	version2_inc := version1.increment(.minor)
	assert version2_inc.major == 1
	assert version2_inc.minor == 3
	assert version2_inc.patch == 0
	version3_inc := version1.increment(.patch)
	assert version3_inc.major == 1
	assert version3_inc.minor == 2
	assert version3_inc.patch == 4

	prerelease := semver.from('1.2.3-beta+build')!
	assert prerelease.increment(.minor).str() == '1.3.0'
	assert prerelease.increment(.major).str() == '2.0.0'
	assert prerelease.increment(.patch).str() == '1.2.4'
}

fn test_oversized_version_numbers_are_rejected() {
	for input in ['2147483648.0.0', '99999999999999999999.0.0'] {
		assert !semver.is_valid(input), input
		if _ := semver.from(input) {
			assert false, '${input} should be rejected'
		}
		if _ := semver.coerce(input) {
			assert false, '${input} should be rejected'
		}
	}
	assert semver.is_valid('2147483647.0.0')
}

fn test_compare() {
	first := semver.build(1, 0, 0)
	patch := semver.build(1, 0, 1)
	minor := semver.build(1, 2, 3)
	major := semver.build(2, 0, 0)
	assert first <= first
	assert first >= first
	assert !(first < first)
	assert !(first > first)
	assert patch > first
	assert first <= patch
	assert !(first >= patch)
	assert !(patch <= first)
	assert patch > first
	assert first < patch
	assert !(first > patch)
	assert !(patch < first)
	assert minor > patch
	assert patch < minor
	assert !(patch > minor)
	assert !(minor < patch)
	assert major > minor
	assert minor < major
	assert !(minor > major)
	assert !(major < minor)
}

fn test_satisfies() {
	for item in ranges_to_test {
		ver := semver.from(item.raw_version) or {
			assert false
			return
		}
		assert ver.satisfies(item.range_satisfied)
		assert !ver.satisfies(item.range_unsatisfied)
	}
}

fn test_satisfies_invalid() {
	ver := semver.from('1.0.0') or {
		assert false
		return
	}
	for item in invalid_ranges_to_test {
		assert ver.satisfies(item) == false
	}
}

fn test_coerce() {
	for item in coerce_to_test {
		valid := semver.from(item.valid) or {
			assert false
			return
		}
		fixed := semver.coerce(item.invalid) or {
			assert false
			return
		}
		assert fixed == valid
	}
}

fn test_coerce_invalid() {
	semver.coerce('a') or {
		assert true
		return
	}
	assert false
}

fn test_is_valid() {
	for item in versions_to_test {
		assert semver.is_valid(item.raw)
	}
	for item in invalid_versions_to_test {
		assert semver.is_valid(item) == false
	}
}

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

const major_wildcards = ['*', 'x', 'X']!
const inclusive_operators = ['>=', '<=', '=']!
const strict_operators = ['>', '<']!

fn test_operator_ranges_with_a_wildcard_major() {
	minimum := semver.build(0, 0, 0)
	release := semver.build(1, 2, 3)
	later := semver.build(9, 9, 9)
	prerelease := semver.from('1.2.3-alpha')!
	for wildcard in major_wildcards {
		for operator in inclusive_operators {
			range := operator + wildcard
			assert minimum.satisfies(range)
			assert release.satisfies(range)
			assert later.satisfies(range)
			assert !prerelease.satisfies(range)
		}
		for operator in strict_operators {
			range := operator + wildcard
			assert !minimum.satisfies(range)
			assert !later.satisfies(range)
		}
	}
}

const partial_versions = ['1.2', '1.2.x', '1.2.X', '1.2.*']!

fn test_operator_ranges_with_a_partial_or_patch_wildcard() {
	before_minor := semver.build(1, 1, 9)
	start_of_minor := semver.build(1, 2, 0)
	first_patch := semver.build(1, 2, 1)
	later_patch := semver.build(1, 2, 9)
	next_minor := semver.build(1, 3, 0)
	for partial in partial_versions {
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

const hyphenated_prereleases = ['1.2.3-a-.b', '1.2.3-a.-b', '1.2.3-a.-', '1.2.3--']!
const wildcard_metadata_versions = ['1.2.3+x', '1.2.3+build.X', '1.2.3-alpha+x']!
const malformed_versions = ['1.2.3-a..b', '1.2.3-.a', '1.2.3-a.', '1.2-a', '1.2.']!

fn test_prerelease_hyphens_and_metadata_wildcard_characters_are_identifiers() {
	for version in hyphenated_prereleases {
		parsed := semver.from(version)!
		assert parsed.satisfies(version)
		assert parsed.satisfies('>=' + version)
	}
	for version in wildcard_metadata_versions {
		parsed := semver.from(version)!
		assert parsed.satisfies('>=' + version)
		assert parsed.satisfies('<=' + version)
	}
	release := semver.build(1, 2, 3)
	for malformed in malformed_versions {
		assert !release.satisfies(malformed)
	}
}

const next_minor_ranges = ['1.2.x >=1.3.0-alpha', '~1.2.3 >=1.3.0-alpha']!

fn test_composed_ranges_exclude_the_next_series_prerelease() {
	for range in next_minor_ranges {
		assert !semver.from('1.3.0-alpha')!.satisfies(range)
	}
	assert !semver.from('2.0.0-alpha')!.satisfies('^1.2.3 >=2.0.0-alpha')
	assert !semver.from('1.0.0-alpha')!.satisfies('0.x >=1.0.0-alpha')
	assert !semver.from('0.2.0-alpha')!.satisfies('0.1.x >=0.2.0-alpha')
	assert !semver.from('0.1.0-alpha')!.satisfies('^0.0 >=0.1.0-alpha')
	assert semver.from('1.2.3-beta.2')!.satisfies('^1.2.3-beta.1 >=1.2.3-beta.2')
}

const invalid_leading_zero_versions = ['01.0.0', '1.01.0', '1.0.01', '00.0.0', '1.0.0-01',
	'1.0.0-alpha.01', '1.0.0-00', '01.0.0+build']!

// SemVer 2.0.0 items 2 and 9: numeric identifiers must not include leading zeros.
fn test_leading_zeros_are_invalid() {
	for input in invalid_leading_zero_versions {
		assert !semver.is_valid(input), input
		if v := semver.from(input) {
			assert false, '${input} parsed as ${v}'
		}
	}
}

const valid_identifier_versions = ['0.0.0', '10.20.30', '1.0.0-0', '1.0.0-0.0', '1.0.0-0a',
	'1.0.0-alpha.0', '1.0.0-01a', '1.0.0-0-1', '1.0.0+01', '1.0.0+build.007', '1.0.0-rc.1+001']!

fn test_zero_and_alphanumeric_identifiers_stay_valid() {
	for input in valid_identifier_versions {
		assert semver.is_valid(input), input
		semver.from(input) or { assert false, '${input}: ${err}' }
	}
}
