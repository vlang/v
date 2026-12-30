// Edge cases for `vlib/semver` that the corpus does not exercise: the error
// messages `from` reports, the ordering of prerelease tags with different
// identifier counts, and range shapes that are bounded or refused in a way no
// existing case pins.

import semver

fn test_from_reports_empty_input() {
	mut msg := ''
	semver.from('') or { msg = err.msg() }
	assert msg == 'Empty input', msg
}

fn test_from_reports_invalid_version_format() {
	mut msg := ''
	semver.from('1.2') or { msg = err.msg() }
	assert msg == 'Invalid version format for input "1.2"', msg
}

// A prerelease with more identifiers outranks the prefix it extends, so the
// comparison must not stop at the shorter tag's last identifier.
fn test_a_longer_prerelease_sorts_above_its_prefix() {
	prefix := semver.from('1.0.0-alpha') or { panic(err) }
	longer := semver.from('1.0.0-alpha.1') or { panic(err) }
	assert prefix < longer
	assert !(longer < prefix)
	assert longer != prefix
}

// The upper end of a hyphen range that names a wildcard minor runs to the end
// of that major, the same reading `2` gets, rather than stopping at `2.0.0`.
fn test_hyphen_range_with_a_wildcard_upper_minor() {
	inside := semver.from('2.9.9') or { panic(err) }
	outside := semver.from('3.0.0') or { panic(err) }
	assert inside.satisfies('1.2.3 - 2.x')
	assert !outside.satisfies('1.2.3 - 2.x')
}

// ` - ` occurs once in a hyphen range; a second separator is not a range.
fn test_hyphen_range_with_two_separators_is_rejected() {
	rng := '1.0.0 - 2.0.0 - 3.0.0'
	ver := semver.from('1.5.0') or { panic(err) }
	assert !semver.is_valid_range(rng)
	assert !ver.satisfies(rng)
}

const malformed_hyphen_operands = ['2.0.0<3.0.0', '2.0.0 <3.0.0', '2.0.0\t<3.0.0', '2.0.0\n<3.0.0',
	'<3.0.0', '2.0.0.0', '2.0.0abc', '2.y.3', '2.y', '2x', '2.x.3', '2.', '2..3', '.2', '02', '02.2.3',
	'2.0.0-', '2.0.0-a..b', '2.0.0-01', '2-beta', '2.0.0+', '2.0.0+a..b']!

// Both ends of a hyphen range are whole versions, so trailing text makes the range
// invalid instead of being dropped.
fn test_hyphen_range_with_a_malformed_end_is_rejected() {
	inside := semver.from('2.5.0') or { panic(err) }
	for operand in malformed_hyphen_operands {
		for rng in ['1.0.0 - ${operand}', '${operand} - 3.0.0', '1.0.0 - ${operand} || 2.5.0'] {
			assert !semver.is_valid_range(rng), rng
			assert !inside.satisfies(rng), rng
		}
	}
	ver := semver.from('1.8.0') or { panic(err) }
	for rng in ['1.0.0 - 2.0.0 <1.5.0', '1.0.0 - 2.0.0\t<1.5.0', '1.0.0 - 2.0.0\n<1.5.0',
		'1.0.0 - 2.0.0<1.5.0', '<1.5.0 1.0.0 - 2.0.0', '1.0.0 - * <1.5.0'] {
		assert !semver.is_valid_range(rng), rng
		assert !ver.satisfies(rng), rng
	}
}

struct HyphenRangeCase {
	rng     string
	inside  []string
	outside []string
}

// Extra whitespace around the separator does not change what the range means, and a
// wildcard major as the lower end leaves the range without a floor.
fn test_hyphen_range_accepts_padded_and_wildcard_ends() {
	cases := [
		HyphenRangeCase{'1.2.3  - 2.0.0', ['1.2.3', '2.0.0'], ['1.2.2', '2.0.1']},
		HyphenRangeCase{'1.2.3 -  2.0.0', ['1.2.3', '2.0.0'], ['1.2.2', '2.0.1']},
		HyphenRangeCase{'1.2.3  -  2.0.0', ['1.2.3', '2.0.0'], ['1.2.2', '2.0.1']},
		HyphenRangeCase{'1.2.3\t - \t2.0.0', ['1.2.3', '2.0.0'], ['1.2.2', '2.0.1']},
		HyphenRangeCase{'1.2  - 2.3', ['1.2.0', '2.3.9'], ['1.1.9', '2.4.0']},
		HyphenRangeCase{'1.x  - 2', ['1.0.0', '2.9.9'], ['0.9.9', '3.0.0']},
		HyphenRangeCase{'* - 1.2.3', ['0.0.0', '1.2.3'], ['1.2.4']},
		HyphenRangeCase{'1.0.0-alpha  - 2.0.0', ['1.0.0-alpha', '2.0.0'], ['0.9.9', '2.0.1']},
		HyphenRangeCase{'1.0.0  - 1.2.3 || 3.0.0', ['1.0.0', '1.2.3', '3.0.0'], ['1.2.4', '3.0.1']},
	]
	for c in cases {
		assert semver.is_valid_range(c.rng), c.rng
		for raw in c.inside {
			ver := semver.from(raw) or { panic(err) }
			assert ver.satisfies(c.rng), '${raw} in ${c.rng}'
		}
		for raw in c.outside {
			ver := semver.from(raw) or { panic(err) }
			assert !ver.satisfies(c.rng), '${raw} not in ${c.rng}'
		}
	}
}

// A tag on a wildcard lower end does not lower its release floor, as in `>=1.2.x-beta`.
fn test_hyphen_range_ignores_a_prerelease_tag_on_a_wildcard_lower_end() {
	release := semver.from('1.2.0') or { panic(err) }
	prerelease := semver.from('1.2.0-beta') or { panic(err) }
	assert release.satisfies('1.2.x-beta - 2.0.0')
	assert !prerelease.satisfies('1.2.x-beta - 2.0.0')
}

// A version has at most three components. A fourth one is refused even when a
// wildcard makes the operand look expandable, and even with a prerelease tag.
fn test_ranges_with_more_than_three_components_are_rejected() {
	ver := semver.from('1.2.3') or { panic(err) }
	for rng in ['1.2.3.4.x', '>=1.2.3.4.x', '1.2.3.x-a'] {
		assert !semver.is_valid_range(rng), rng
		assert !ver.satisfies(rng), rng
	}
}

fn test_core_numbers_must_fit_int() ! {
	maximum := '${max_int}.${max_int}.${max_int}'
	assert semver.from(maximum)!.str() == maximum
	large := (u64(max_int) + 1).str()
	for input in ['${large}.0.0', '0.${large}.0', '0.0.${large}', '99999999999999999999.0.0'] {
		assert !semver.is_valid(input)
		if _ := semver.from(input) {
			assert false, 'accepted oversized version ${input}'
		}
		if _ := semver.coerce(input) {
			assert false, 'coerced oversized version ${input}'
		}
		assert !semver.is_valid_range(input)
	}
	assert !semver.is_valid_range('1.0.0 - ${large}')
	assert !semver.is_valid_range('^${large}.0.0')
	assert semver.is_valid('1.0.0-${large}+${large}')
}

fn test_coerce_checks_only_numeric_prefix_for_overflow() ! {
	assert semver.coerce('1.2.3abcdefghijklmnopqrst')!.str() == '1.2.3'
	if _ := semver.coerce('1.2.99999999999999999999abc') {
		assert false, 'overflow before trailing text should fail'
	}
}

fn test_hyphen_range_with_a_wildcard_upper_patch() ! {
	inside := semver.from('2.3.5')!
	outside := semver.from('2.4.0')!
	for upper in ['2.3.x', '2.3.X', '2.3.*'] {
		assert inside.satisfies('1.2.3 - ${upper}')
		assert !outside.satisfies('1.2.3 - ${upper}')
	}
	assert !inside.satisfies('1.2.3 - 2.3.0')
	assert !inside.satisfies('1.2.3 - 2.3.0-beta')
}

fn test_hyphen_range_with_maximum_upper_minor() ! {
	last := semver.from('2.${max_int}.${max_int}')!
	next := semver.from('3.0.0')!
	for upper in ['2.${max_int}.x', '2.${max_int}'] {
		assert last.satisfies('1.2.3 - ${upper}')
		assert !next.satisfies('1.2.3 - ${upper}')
	}
}
