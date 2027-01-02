// A corpus for `vlib/semver`, measured against the ranges grammar in
// https://github.com/npm/node-semver (the canonical implementation of
// https://semver.org). `semver_test.v` covers the happy path; this file covers the
// shape of the grammar and records where this implementation parts ways with it.
//
// Every expectation here was produced by running the case, not by reading the
// source, and every divergence is annotated with node-semver's documented answer
// so that fixing one is a deliberate act rather than an accident.
//
// Nothing in this file should be read as an endorsement of the divergent answers.
// They are pinned so that they are visible, reviewable, and hard to change
// silently.

import semver

struct Case {
	ver       string
	rng       string
	satisfies bool
	note      string
}

// where this implementation agrees with node-semver. These are the behaviours a
// resolver may rely on.
const conforming = [
	// caret, the >= 1.x family
	Case{'1.2.3', '^1.2.3', true, ''},
	Case{'1.9.9', '^1.2.3', true, 'minor growth is inside a caret'},
	Case{'1.2.2', '^1.2.3', false, 'below the floor'},
	Case{'2.0.0', '^1.2.3', false, 'major excluded'},
	Case{'1.0.0', '^1.0', true, ''},
	Case{'1.9.0', '^1.0', true, ''},
	Case{'2.0.0', '^1.0', false, ''},
	Case{'1.5.0', '^1', true, ''},
	Case{'2.0.0', '^1', false, ''},
	// caret, the 0.x family
	Case{'0.2.3', '^0.2.3', true, ''},
	Case{'0.2.9', '^0.2.3', true, ''},
	Case{'0.3.0', '^0.2.3', false, 'minor is the breaking axis under 0.x'},
	Case{'0.2.2', '^0.2.3', false, ''},
	Case{'0.0.3', '^0.0.3', true, ''},
	Case{'0.1.0', '^0.0.3', false, ''},
	Case{'0.0.1', '^0.0.1', true, ''},
	Case{'0.0.1', '^0.0.x', true, 'node-semver: ^0.0.x := >=0.0.0 <0.1.0-0'},
	Case{'0.0.9', '^0.0.x', true, ''},
	Case{'0.1.0', '^0.0.x', false, ''},
	Case{'0.0.1', '^0.0', true, 'node-semver: ^0.0 := >=0.0.0 <0.1.0-0'},
	Case{'0.0.9', '^0.0', true, ''},
	Case{'0.9.9', '^0.0', false, ''},
	Case{'0.0.1', '^0.x', true, 'node-semver: ^0.x := >=0.0.0 <1.0.0-0'},
	Case{'0.9.9', '^0.x', true, ''},
	Case{'1.0.0', '^0.x', false, ''},
	Case{'0.0.4', '^0.0.3', false, 'node-semver: ^0.0.3 := >=0.0.3 <0.0.4-0'},
	Case{'0.0.9', '^0.0.3', false, ''},
	// tilde
	Case{'1.2.3', '~1.2.3', true, ''},
	Case{'1.2.9', '~1.2.3', true, ''},
	Case{'1.3.0', '~1.2.3', false, ''},
	Case{'1.2.0', '~1.2', true, ''},
	Case{'1.3.0', '~1.2', false, ''},
	Case{'1.9.9', '~1', true, ''},
	Case{'2.0.0', '~1', false, ''},
	Case{'0.2.9', '~0.2.3', true, ''},
	Case{'0.3.0', '~0.2.3', false, ''},
	Case{'0.9.9', '~0', true, 'node-semver: ~0 := >=0.0.0 <1.0.0-0'},
	Case{'1.0.0', '~0', false, ''},
	// x-ranges
	Case{'1.2.3', '1.2.x', true, ''},
	Case{'1.3.0', '1.2.x', false, ''},
	Case{'1.2.9', '1.2', true, 'node-semver: a partial version is an x-range'},
	Case{'1.3.0', '1.2', false, ''},
	Case{'1.2.0', '1.2', true, ''},
	Case{'1.9.9', '1', true, 'node-semver: 1 := 1.x.x := >=1.0.0 <2.0.0-0'},
	Case{'1.0.0', '1', true, ''},
	Case{'2.0.0', '1', false, ''},
	Case{'0.9.9', '0', true, 'node-semver: 0 := 0.x.x := >=0.0.0 <1.0.0-0'},
	Case{'1.0.0', '0', false, ''},
	Case{'0.0.4', '0.0', true, 'node-semver: 0.0 := 0.0.x := >=0.0.0 <0.1.0-0'},
	Case{'0.1.0', '0.0', false, ''},
	Case{'1.9.9', '1.x', true, ''},
	Case{'2.0.0', '1.x', false, ''},
	Case{'0.2.5', '0.x', true, ''},
	Case{'0.9.9', '0.x', true, ''},
	Case{'1.0.0', '0.x', false, 'node-semver: 0.x := >=0.0.0 <1.0.0-0'},
	Case{'0.1.9', '0.1.x', true, ''},
	Case{'0.2.0', '0.1.x', false, 'node-semver: 0.1.x := >=0.1.0 <0.2.0-0'},
	Case{'5.0.0', '0.1.x', false, ''},
	Case{'0.0.9', '0.0.x', true, ''},
	Case{'0.1.0', '0.0.x', false, ''},
	Case{'9.9.9', '*', true, ''},
	Case{'0.0.1', '*', true, 'a non-prerelease is always inside *'},
	// hyphen ranges
	Case{'2.3.4', '2.3.4 - 2.3.5', true, ''},
	Case{'2.3.5', '2.3.4 - 2.3.5', true, 'the upper end is inclusive'},
	Case{'2.3.6', '2.3.4 - 2.3.5', false, ''},
	Case{'2.3.3', '2.3.4 - 2.3.5', false, ''},
	Case{'2.3.4', '2.2 - 2.3', true, ''},
	Case{'2.4.0', '2.2 - 2.3', false, ''},
	Case{'2.9.9', '2.2 - 2', true, 'node-semver: 1.2.3 - 2 := >=1.2.3 <3.0.0-0'},
	Case{'3.0.0', '2.2 - 2', false, ''},
	Case{'2.9.9', '2 - 3', true, 'node-semver: 2 - 3 := >=2.0.0 <4.0.0-0'},
	Case{'3.0.0', '2 - 3', true, 'inside major 3, because the upper bound is major 4'},
	Case{'4.0.0', '2 - 3', false, ''},
	Case{'1.9.9', '1.2.3 - 2', true, ''},
	Case{'3.0.0', '1.2.3 - 2', false, ''},
	Case{'1.5.0', '1.0.0 - *', true, 'an open ended upper bound'},
	// disjunctions
	Case{'1.5.0', '^1.0.0 || ^3.0.0', true, ''},
	Case{'3.1.0', '^1.0.0 || ^3.0.0', true, ''},
	Case{'2.0.0', '^1.0.0 || ^3.0.0', false, ''},
	Case{'3.5.0', '^1 || ^3', true, ''},
	Case{'1.0.0', '^1||^3', true, 'the spaces around || are optional'},
	Case{'3.5.0', '^1||^3', true, ''},
	Case{'2.0.0', '^1||^3', false, ''},
	Case{'1.5.0', '>=1.0.0 <2.0.0 || >=3.0.0', true, 'arms of unequal length'},
	Case{'5.0.0', '^1.0.0 ||', true, 'node-semver: an empty arm is the empty range, *'},
	Case{'5.0.0', '|| ^1.0.0', true, ''},
	Case{'1.2.3', '||', true, ''},
	// primitive comparators
	Case{'1.5.0', '>=1.0.0 <2.0.0', true, ''},
	Case{'2.0.0', '>=1.0.0 <2.0.0', false, ''},
	Case{'0.9.0', '>=1.0.0 <2.0.0', false, ''},
	Case{'1.5.0', '>=1.0.0 <2.0.0 <=3.0.0', true, 'no limit on the comparator count'},
	Case{'2.5.0', '>=1.0.0 <2.0.0 <=3.0.0', false, ''},
	// the empty range is `*`
	Case{'1.2.3', '', true, 'node-semver: "" := * := >=0.0.0'},
	Case{'0.0.1', '', true, ''},
	Case{'1.2.3', '   ', true, 'whitespace only trims to the empty range'},
	Case{'1.2.3', ' 1.2.3 ', true, 'surrounding spaces are trimmed'},
	// white space after an operator, and between comparators
	Case{'1.4.9', '^  1.2 <  1.5', true, ''},
	Case{'1.5.0', '^  1.2 <  1.5', false, ''},
	Case{'3.0.0', '~ 1.4.0 || = 3.0.0', true, ''},
	Case{'1.2.5', '>=1.2.0\r\n<1.3.0', true, ''},
	Case{'1.5.0', '>=1.2.0\r\n<1.3.0', false, ''},
	Case{'1.2.5', '>=1.2.0\f<1.3.0', true, ''},
	Case{'1.5.0', '>=1.2.0\f<1.3.0', false, ''},
	Case{'1.5.0', '>=\v1.2.0', true, ''},
	Case{'1.2.5', '>=\v1.2.0', true, ''},
	Case{'1.1.9', '>=\v1.2.0', false, ''},
	Case{'5.0.0', '^1.0.0 ||\v\f', true, 'an arm of white space is the empty range'},
	// any white space around the `-` of a hyphen range
	Case{'1.5.0', '1.2.3\t-\t2.0.0', true, ''},
	Case{'2.0.1', '1.2.3\t-\t2.0.0', false, ''},
	Case{'1.5.0', '1.2.3\n- 2.0.0', true, ''},
	Case{'1.2.2', '1.2.3\n- 2.0.0', false, ''},
	Case{'1.5.0', '1.2.3 -\n2.0.0', true, ''},
	Case{'2.0.1', '1.2.3 -\n2.0.0', false, ''},
	Case{'1.5.0', '1.2.3 \r\n-\v\f2.0.0', true, ''},
	Case{'2.0.1', '1.2.3 \r\n-\v\f2.0.0', false, ''},
	Case{'2.9.9', '1.2\t- 2', true, ''},
	Case{'3.0.0', '1.2\t- 2', false, ''},
	Case{'1.2.3-beta', '1.2.3-beta\t-\t2.0.0', true, ''},
	Case{'1.2.3-alpha', '1.2.3-beta\t-\t2.0.0', false, ''},
	Case{'1.2.3', '>=1.2.3', true, ''},
	Case{'1.2.3', '<=1.2.3', true, ''},
	Case{'1.2.3', '>1.2.3', false, ''},
	Case{'1.2.3', '<1.2.3', false, ''},
	Case{'1.2.3', '=1.2.3', true, ''},
	Case{'1.2.3', '>=1.2.4', false, ''},
	Case{'1.2.3', '1.2.3', true, 'a bare version is an exact pin'},
	Case{'1.2.4', '1.2.3', false, ''},
	// build metadata takes no part in precedence
	Case{'1.0.0+build.1', '1.0.0', true, ''},
	Case{'1.0.0', '>=1.0.0', true, ''},
	// a prerelease is admitted when the range names one on the same tuple
	Case{'1.0.0-alpha', '^1.0.0-alpha', true, ''},
	Case{'1.0.0-alpha', '>=1.0.0-alpha <2.0.0', true, ''},
	Case{'1.0.0-alpha', '>=1.0.0-alpha', true, ''},
	Case{'2.0.0-beta.4', '^1.2.3-beta.2', false, 'a different tuple, so excluded'},
	Case{'1.2.3-beta.4', '^1.2.3-beta.2', true, ''},
	Case{'1.0.0', '<1.0.0-alpha', false, ''},
	// prerelease ordering
	Case{'1.0.0-alpha', '>=1.0.0-alpha <1.0.0', true, 'the comparator names a prerelease ' +
		'of 1.0.0, which admits it, and a prerelease sorts below its release'},
	Case{'1.0.0-beta', '>1.0.0-alpha', true, 'alpha sorts below beta'},
	Case{'1.0.0-alpha.2', '>1.0.0-alpha.1', true, 'numeric identifiers compare as numbers'},
	Case{'1.0.0-alpha.10', '>1.0.0-alpha.9', true, 'numerically, not as text'},
	Case{'1.0.0', '>1.0.0-alpha', true, 'a release outranks the prerelease before it'},
	Case{'1.0.0-1', '<1.0.0-beta', true, 'a numeric identifier sorts below alphanumeric'},
	Case{'1.0.0-1710000000000', '>=1.0.0-1710000000001', false, 'numbers too large ' +
		'for an int still compare as numbers'},
	// prerelease admission
	Case{'1.0.0-alpha', '^1.0.0', false, 'no comparator in the set carries a prerelease'},
	Case{'1.0.0-alpha', '>=0.9.0', false, 'same rule'},
	Case{'1.0.0-alpha', '*', false, '* := >=0.0.0, which names no prerelease'},
	Case{'1.2.4-beta.2', '^1.2.3-beta.2', false, 'the prerelease is named on 1.2.3, and ' +
		'1.2.4-beta.2 is a different tuple'},
	Case{'1.2.3-beta.2', '^1.2.3-beta.2', true, 'the same tuple, so admitted'},
	Case{'1.2.3-beta.3', '~1.2.3-beta.2', true, ''},
	Case{'1.2.9', '~1.2.3-beta.2', true, ''},
	Case{'1.3.0-alpha', '~1.2.3-beta.2', false, 'the ceiling is <1.3.0-0, which carries ' +
		'no prerelease of its own'},
	Case{'1.3.0-0', '~1.2.3-beta.2', false, ''},
	Case{'1.3.0-beta.1', '~1.2.3-beta.2', false, ''},
	Case{'0.3.0-alpha', '~0.2.3-rc.1', false, ''},
	Case{'1.0.0-alpha', '^1.0.0 || ^2.0.0-alpha', false, 'the other arm names a ' +
		'prerelease of 2.0.0, which does not admit a prerelease of 1.0.0, and neither ' +
		'arm satisfies the comparator either'},
	// shapes taken from real usage in the V ecosystem
	Case{'0.1.47', '^0.1.47', true, ''},
	Case{'0.1.47', '^0.1.0', true, ''},
	Case{'0.5.2', '>=0.4.0 <0.6.0', true, ''},
	Case{'0.5.2', '~0.2', false, ''},
	Case{'0.4.3', '~0.4', true, ''},
]

// where this implementation parts ways with node-semver. `satisfies` is what this
// module does today; the note says what node-semver documents, and why.
//
// These are pinned rather than asserted as correct. A resolver built on top of
// this has to know about every row here.
const divergent = []Case{}

// ranges outside the grammar, which must not match anything.
const rejected = [
	Case{'1.0.0', '^a', false, 'a non-numeric version'},
	Case{'1.0.0', '~b', false, ''},
	Case{'1.0.0', 'a - c', false, ''},
	Case{'1.0.0', '>a', false, ''},
	Case{'1.0.0', 'a', false, ''},
	Case{'1.0.0', 'a.x', false, ''},
	Case{'1.0.0', 'not-a-range', false, ''},
	Case{'1.0.0', '>= < 2.0.0', false, 'an operator without a version'},
	Case{'1.5.0', '1.2.3\t-', false, ''},
	Case{'1.5.0', '-\t2.0.0', false, ''},
	Case{'1.5.0', '1.0.0\t-\t2.0.0\t<1.6.0', false, 'a hyphen range stands alone'},
	Case{'1.0.0', '1.2.3 - ', false, 'the grammar needs a partial on both sides'},
	Case{'1.2.5', '1.2-beta', false, 'a prerelease needs all three components'},
	Case{'2.5.0', '1.2.3 - 2-beta', false, ''},
	Case{'1.2.3', '1.2.3', true, 'sanity: a valid range in this table still matches'},
]

fn satisfies(ver string, rng string) bool {
	return semver.from(ver) or { panic('cannot parse version "${ver}"') }.satisfies(rng)
}

fn corpus_version(mut versions map[string]semver.Version, raw string) semver.Version {
	return versions[raw] or {
		version := semver.from(raw) or { panic('cannot parse version "${raw}"') }
		versions[raw] = version
		version
	}
}

fn test_corpus_agrees_with_the_ranges_grammar() {
	mut versions := map[string]semver.Version{}
	for c in conforming {
		actual := corpus_version(mut versions, c.ver).satisfies(c.rng)
		assert actual == c.satisfies, '${c.ver} vs "${c.rng}": want ${c.satisfies}, got ${actual}. ${c.note}'
	}
}

fn test_corpus_records_known_divergences() {
	for c in divergent {
		actual := satisfies(c.ver, c.rng)
		assert actual == c.satisfies, '${c.ver} against "${c.rng}": the answer recorded here is ' +
			'${c.satisfies} but it is now ${actual}. If this changed, someone fixed ' +
			'range.v or compare.v, and the note below is now out of date: ${c.note}'
	}
}

fn test_corpus_rejects_out_of_grammar_ranges() {
	mut versions := map[string]semver.Version{}
	for c in rejected {
		actual := corpus_version(mut versions, c.ver).satisfies(c.rng)
		assert actual == c.satisfies, '${c.ver} vs "${c.rng}": want ${c.satisfies}, got ${actual}. ${c.note}'
	}
}

const unreadable_ranges = ['>=', '>=1.0.0 <', 'not-a-range', '^a', '1.2.3 - ']!

// Version.satisfies answers with a bool and has no way to report a range it could
// not read, so a malformed constraint and a genuine miss look identical to the
// caller. That limitation is a property of the signature, so it is pinned here.
fn test_an_unreadable_range_is_reported_as_no_match() {
	version := semver.build(1, 2, 3)
	// each of these is outside the grammar, and each reports the same way
	for bad in unreadable_ranges {
		assert !version.satisfies(bad), bad
	}
	// a well formed range beside them still answers
	assert version.satisfies('>=1.0.0 <2.0.0')
}

// node-semver reads a space between an operator and its version, and treats any
// white space as a comparator separator.
fn test_operators_and_comparators_separated_by_white_space() {
	assert satisfies('1.5.0', '>= 1.2.0 < 2.0.0')
	assert satisfies('1.5.0', '>= 1.2.0')
	assert satisfies('1.5.0', '>= 1.2.0\t<2.0.0')
	assert !satisfies('1.5.0', '>=1.2.0\t<1.3.0')
	assert semver.is_valid_range('>= 1.2.0')
	assert semver.is_valid_range('>=1.2.0\t<1.3.0')
	assert semver.is_valid_range('>=1.2.0\n<1.3.0')
	assert !satisfies('1.5.0', '>=1.2.0\n<1.3.0')
	assert satisfies('1.4.9', '~ 1.4.0')
	assert satisfies('1.5.0', '^ 1.4.0')
	assert !satisfies('1.5.0', '> 2.0.0')
	assert !satisfies('1.5.0', '>= 1.2.0 < 1.4.0 || > 2.0.0')
	assert satisfies('3.0.0', '>= 1.2.0 < 1.4.0 || > 2.0.0')
}

// A prerelease sorts below the release it precedes, and every ordering operator
// agrees with that in both directions.
//
// This used to assert the opposite. `Version` overloads only `==` and `<`, and
// `compare_lt` never read the prerelease, so two versions differing only in
// their tag came out as neither `<` nor `>` while both `<=` and `>=` held — an
// inconsistent relation, which is why the prerelease rows above could not be
// fixed in the range layer alone.
fn test_prereleases_sort_below_their_release() {
	alpha := semver.from('1.0.0-alpha') or { panic('bad alpha') }
	release := semver.from('1.0.0') or { panic('bad release') }
	assert alpha < release
	assert !(release < alpha)
	assert alpha <= release
	assert !(release <= alpha)
	assert !(alpha >= release)
	assert release >= alpha
	assert alpha != release
}

// Numeric identifiers too large for an `int`, such as a timestamp, are ordered
// by their value rather than coming out equal, and the operators agree.
fn test_large_numeric_prerelease_identifiers_are_ordered() {
	older := semver.from('1.0.0-nightly.20240315123045') or { panic('bad older') }
	newer := semver.from('1.0.0-nightly.20240316000000') or { panic('bad newer') }
	assert older < newer
	assert !(newer < older)
	assert older <= newer
	assert !(newer <= older)
	assert newer >= older
	assert older != newer
	max_int := semver.from('1.0.0-2147483647') or { panic('bad max_int') }
	past_max_int := semver.from('1.0.0-2147483648') or { panic('bad past_max_int') }
	assert max_int < past_max_int
	assert !(past_max_int < max_int)
}

fn test_is_valid_range_accepts_a_real_range() {
	assert semver.is_valid_range('^0.1.47')
	assert semver.is_valid_range('>=0.4.0 <0.6.0')
	assert semver.is_valid_range('*')
	assert semver.is_valid_range('0.1.47')
	assert semver.is_valid_range('~2.0.0')
}

fn test_is_valid_range_rejects_garbage() {
	// These are the shapes a typo produces, and they are exactly the ones
	// version_satisfies answers false for today.
	assert !semver.is_valid_range('not-a-version')
	assert !semver.is_valid_range('>= ')
	assert !semver.is_valid_range('>>=1.0.0')
}

fn test_satisfies_or_error_agrees_with_satisfies_on_good_input() {
	v := semver.from('0.1.50') or { panic(err) }
	assert v.satisfies('^0.1.47') == true
	assert v.satisfies_or_error('^0.1.47') or { panic(err) } == true
	assert v.satisfies('^0.2.0') == false
	assert v.satisfies_or_error('^0.2.0') or { panic(err) } == false
}

fn test_satisfies_or_error_reports_an_unparseable_range() {
	v := semver.from('0.1.50') or { panic(err) }
	// satisfies says false, which is why a caller cannot tell this from a miss.
	assert v.satisfies('not-a-version') == false
	// satisfies_or_error says what actually happened.
	mut msg := ''
	v.satisfies_or_error('not-a-version') or { msg = err.msg() }
	assert msg.contains('not-a-version'), msg
}

fn test_satisfies_or_error_names_the_offending_input() {
	v := semver.from('0.1.50') or { panic(err) }
	mut msg := ''
	v.satisfies_or_error('>= ') or { msg = err.msg() }
	assert msg.contains('>= '), msg
}

fn test_the_empty_range_is_valid_and_matches_releases() {
	// Empty ranges are valid and follow the usual release/prerelease matching rules.
	v := semver.from('0.1.50') or { panic(err) }
	assert semver.is_valid_range('')
	assert v.satisfies('') == true
	assert v.satisfies_or_error('') or { panic(err) } == true
	prerelease := semver.from('1.0.0-alpha') or { panic(err) }
	assert !prerelease.satisfies('')
	assert !prerelease.satisfies_or_error('') or { panic(err) }
}

const zero_minor_suffixes = ['.0', '.0.0', '.0.0-beta.1']!

fn test_tilde_with_an_explicit_zero_minor() {
	for major in 0 .. 3 {
		floor := semver.build(major, 0, 0)
		patch := semver.build(major, 0, 9)
		ceiling := semver.build(major, 1, 0)
		for suffix in zero_minor_suffixes {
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

const major_wildcards = ['x', 'X', '*']!
const inclusive_operators = ['>=', '<=', '=']!
const strict_operators = ['>', '<']!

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
	for wildcard in major_wildcards {
		for operator in inclusive_operators {
			range := operator + wildcard
			for version in versions {
				assert version.satisfies(range)
			}
		}
		for operator in strict_operators {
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
		assert ver.satisfies(c.range) == c.match, '${c.version} ${c.range}'
		reversed_range := c.range.split(' ').reverse().join(' ')
		assert ver.satisfies(reversed_range) == c.match, '${c.version} ${reversed_range}'
	}
}

const malformed_partial_ranges = ['>=0.0.0 >1.2 garbage', '>=0.0.0  >1.2', '>=0.0.0 =1..2', '>=0.0.0 >']!

fn test_malformed_partial_comparator_sets_remain_invalid() {
	ver := semver.from('1.2.9') or { panic(err) }
	for range in malformed_partial_ranges {
		assert !ver.satisfies(range), range
	}
}

const invalid_wildcard_ranges = ['>=1.ax', '>1.ax', '<=1.ax', '=1.ax', '>=1.x.foo', '>=1.2.xfoo',
	'>=1.x-beta.1', '<=1.x-beta.1', '=1.x-beta.1', '>=1.x-beta.1+build', '>=1.2.x-beta..1',
	'>=1.2.x-.beta', '>=1.2.x-beta.', '>=1.2.x-', '>=1.2.x-01', '>=1.2.x+', '>=1.2.x-beta+build..1',
	'>=1.2.x-beta+foo_bar', '>=1.2.x-beta+build+extra']!

fn test_wildcard_comparator_components_are_whole_tokens() {
	prerelease := semver.from('1.2.0-beta.1') or { panic(err) }
	versions := [semver.build(1, 0, 0), semver.build(1, 2, 0), prerelease]!
	for range in invalid_wildcard_ranges {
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

const nonterminal_wildcards = ['1.x.2', '1.X.2', '1.*.2', '*.1.2', 'x.1', 'X.1.x']!
const comparator_operators = ['>=', '<=', '>', '<', '=']!

fn test_numeric_components_cannot_follow_wildcards() {
	versions := [semver.build(0, 0, 0), semver.build(1, 0, 0), semver.build(1, 2, 0),
		semver.build(2, 0, 0)]!
	for core in nonterminal_wildcards {
		for operator in comparator_operators {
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
