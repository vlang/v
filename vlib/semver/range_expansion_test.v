import semver

fn test_tilde_with_an_explicit_zero_minor() {
	for major in 0 .. 3 {
		floor := semver.build(major, 0, 0)
		patch := semver.build(major, 0, 9)
		ceiling := semver.build(major, 1, 0)
		for suffix in ['.0', '.0.0', '.0.0-beta.1'] {
			range := '~${major}${suffix}'
			assert floor.satisfies(range), '${floor} ${range}'
			assert patch.satisfies(range), '${patch} ${range}'
			assert !ceiling.satisfies(range), range
		}
		bare_major := semver.build(major, 9, 9)
		assert bare_major.satisfies('~${major}')
		prerelease := semver.from('${major}.0.0-beta.2') or { panic(err) }
		assert prerelease.satisfies('~${major}.0.0-beta.1')
	}
}

struct ComparatorRangeCase {
	version string
	range   string
	match   bool
}

fn test_comparators_with_wildcard_or_missing_components() {
	// Boundaries from node-semver's comparator x-range expansion grammar.
	cases := [
		ComparatorRangeCase{'1.0.0', '>=1.x', true},
		ComparatorRangeCase{'99.0.0', '>=1.x', true},
		ComparatorRangeCase{'0.9.9', '>=1.x', false},
		ComparatorRangeCase{'0.0.0', '>=0.x', true},
		ComparatorRangeCase{'0.0.1', '<=0.x', true},
		ComparatorRangeCase{'1.0.0', '<=0.x', false},
		ComparatorRangeCase{'1.9.9', '>1.x', false},
		ComparatorRangeCase{'2.0.0', '>1.x', true},
		ComparatorRangeCase{'0.9.9', '<1.x', true},
		ComparatorRangeCase{'1.0.0', '<1.x', false},
		ComparatorRangeCase{'1.2.9', '=1.2.x', true},
		ComparatorRangeCase{'1.3.0', '=1.2.x', false},
		ComparatorRangeCase{'1.3.0', '>1.2.x', true},
		ComparatorRangeCase{'1.2.9', '>1.2.x', false},
		ComparatorRangeCase{'1.2.9', '<=1.2.x', true},
		ComparatorRangeCase{'1.3.0', '<=1.2.x', false},
		ComparatorRangeCase{'1.3.0', '>1.2', true},
		ComparatorRangeCase{'1.9.9', '<=1', true},
		ComparatorRangeCase{'1.0.0', '=1', true},
		ComparatorRangeCase{'2.0.0', '=1', false},
		ComparatorRangeCase{'1.5.0', '>=1.x <2.0.0', true},
		ComparatorRangeCase{'2.0.0', '>=1.x <2.0.0', false},
		ComparatorRangeCase{'2.0.0-beta.1', '>=2.0.0-beta.1 <=1.x', false},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.2.0-beta.1 <1.2.x', false},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.2.x', false},
		ComparatorRangeCase{'2.0.0-beta.1', '=1.x >=2.0.0-beta.1', false},
		ComparatorRangeCase{'1.1.0-beta.1', '~1.0.0 >=1.1.0-beta.1', false},
	]
	for c in cases {
		ver := semver.from(c.version) or { panic(err) }
		assert ver.satisfies(c.range) == c.match, '${c.version} ${c.range}'
	}
	versions := [semver.build(0, 0, 0), semver.build(1, 2, 3), semver.build(99, 0, 0)]!
	for wildcard in ['x', 'X', '*'] {
		for operator in ['>=', '<=', '='] {
			range := operator + wildcard
			for version in versions {
				assert version.satisfies(range)
			}
		}
		for operator in ['>', '<'] {
			range := operator + wildcard
			for version in versions {
				assert !version.satisfies(range)
			}
		}
	}
}

fn test_partial_comparators_in_each_position() {
	cases := [
		ComparatorRangeCase{'1.2.9', '>=0.0.0 >1.2', false},
		ComparatorRangeCase{'1.3.0', '>=0.0.0 >1.2', true},
		ComparatorRangeCase{'1.2.9', '>=0.0.0 =1.2', true},
		ComparatorRangeCase{'1.3.0', '>=0.0.0 =1.2', false},
		ComparatorRangeCase{'1.2.9', '>0.0.0 <=1', true},
		ComparatorRangeCase{'2.0.0', '>0.0.0 <=1', false},
		ComparatorRangeCase{'1.2.9', '>=0.0.0 1.2', true},
		ComparatorRangeCase{'1.3.0', '>=0.0.0 1.2', false},
		ComparatorRangeCase{'1.1.9', '>=0.0.0 <1.2', true},
		ComparatorRangeCase{'1.2.0', '>=0.0.0 <1.2', false},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.2.0-beta.1 <1.2', false},
		ComparatorRangeCase{'2.0.0-beta.1', '>=2.0.0-beta.1 <=1', false},
		ComparatorRangeCase{'1.2.9', '>=0.0.0 >1.2 <=99.0.0', false},
		ComparatorRangeCase{'1.3.0', '>=0.0.0 >1.2 <=99.0.0', true},
	]
	for c in cases {
		ver := semver.from(c.version) or { panic(err) }
		for range in [c.range, c.range.split(' ').reverse().join(' ')] {
			assert ver.satisfies(range) == c.match, '${c.version} ${range}'
		}
	}
}

fn test_malformed_partial_comparator_sets_remain_invalid() {
	ver := semver.from('1.2.9') or { panic(err) }
	for range in ['>=0.0.0 >1.2 garbage', '>=0.0.0  >1.2', '>=0.0.0 =1..2', '>=0.0.0 >'] {
		assert !ver.satisfies(range), range
	}
}

fn test_wildcard_comparator_components_are_whole_tokens() {
	prerelease := semver.from('1.2.0-beta.1') or { panic(err) }
	versions := [semver.build(1, 0, 0), semver.build(1, 2, 0), prerelease]!
	for range in ['>=1.ax', '>1.ax', '<=1.ax', '=1.ax', '>=1.x.foo', '>=1.2.xfoo', '>=1.x-beta.1',
		'<=1.x-beta.1', '=1.x-beta.1', '>=1.x-beta.1+build', '>=1.2.x-beta..1', '>=1.2.x-.beta',
		'>=1.2.x-beta.', '>=1.2.x-', '>=1.2.x-01', '>=1.2.x+', '>=1.2.x-beta+build..1',
		'>=1.2.x-beta+foo_bar', '>=1.2.x-beta+build+extra'] {
		combined := '>=0.0.0 ${range}'
		for version in versions {
			assert !version.satisfies(range), '${version} ${range}'
			assert !version.satisfies(combined), '${version} ${combined}'
		}
	}
}

fn test_wildcard_prerelease_tags_do_not_change_the_release_floor() {
	cases := [
		ComparatorRangeCase{'1.2.0', '>=1.2.x-beta.1', true},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.2.x-beta.1', false},
		ComparatorRangeCase{'1.2.0-beta.2', '>=1.2.x-beta.1', false},
		ComparatorRangeCase{'1.2.9', '=1.2.x-beta.1', true},
		ComparatorRangeCase{'1.2.0-beta.1', '=1.2.x-beta.1', false},
		ComparatorRangeCase{'1.3.0', '=1.2.x-beta.1', false},
		ComparatorRangeCase{'1.2.0', '>=1.2.x-beta.1+build', true},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.2.x-beta.1+build', false},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.2.x-beta.1 >=1.2.0-beta.1', false},
		ComparatorRangeCase{'1.2.1-beta.1', '>=1.2.x-beta.1 >=1.2.1-beta.1', true},
		ComparatorRangeCase{'1.0.0', '>=1.x+build', true},
		ComparatorRangeCase{'1.2.0-beta.1', '>=1.x+build', false},
		ComparatorRangeCase{'1.2.9', '<=1.x+build', true},
		ComparatorRangeCase{'1.2.9', '=1.x+build', true},
	]
	for c in cases {
		ver := semver.from(c.version) or { panic(err) }
		assert ver.satisfies(c.range) == c.match, '${c.version} ${c.range}'
	}
}

fn test_numeric_components_cannot_follow_wildcards() {
	versions := [semver.build(0, 0, 0), semver.build(1, 0, 0), semver.build(1, 2, 0),
		semver.build(2, 0, 0)]!
	for core in ['1.x.2', '1.X.2', '1.*.2', '*.1.2', 'x.1', 'X.1.x'] {
		for operator in ['>=', '<=', '>', '<', '='] {
			range := operator + core
			combined := '>=0.0.0 ${range}'
			for version in versions {
				assert !version.satisfies(range), '${version} ${range}'
				assert !version.satisfies(combined), '${version} ${combined}'
			}
		}
	}
	ver := semver.build(1, 2, 9)
	assert ver.satisfies('>=1.x.x')
	assert ver.satisfies('=x.x.x')
	assert ver.satisfies('>=1.X.*')
}
