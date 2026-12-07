module driver

import os
import rand
import time

// reference_missing_include_candidates is v3_missing_include_candidates as it was
// before the paths of the candidates were put together without
// os.join_path_single: what it returns is what the function has to return.
fn reference_missing_include_candidates(search V3IncludeSearch, given []string, read []string, units []string, before i64) ?[]string {
	roots := search.dirs.map(os.norm_path(it))
	frameworks := search.frameworks.map(os.norm_path(it))
	headers := read.map(os.norm_path(it))
	quote_dirs := v3_include_quote_dirs(search, given, read, units)
	mut missing := map[string]bool{}
	for dir in search.absent {
		missing[os.norm_path(dir)] = true
	}
	mut there := map[string]bool{}
	for header in headers {
		mut found := -1
		for i, root in roots {
			if v3_path_is_below(header, root) {
				found = i
				break
			}
		}
		if found < 0 {
			continue
		}
		root := roots[found]
		name := v3_include_name_below(header[root.len + 1..], root in frameworks) or { continue }
		mut earlier := quote_dirs.clone()
		earlier << roots[..found]
		for dir in earlier {
			below := v3_include_path_below(name, dir in frameworks) or { continue }
			if os.join_path_single(dir, below) == header {
				continue
			}
			if !reference_note_missing_below(dir, below, before, mut there, mut missing) {
				return none
			}
		}
	}
	mut result := missing.keys()
	result.sort()
	return result
}

fn reference_note_missing_below(dir string, below string, before i64, mut there map[string]bool, mut missing map[string]bool) bool {
	mut current := dir
	for part in below.split(os.path_separator) {
		current = os.join_path_single(current, part)
		exists := there[current] or {
			found := os.exists(current)
			there[current] = found
			found
		}
		if !exists {
			missing[current] = true
			return true
		}
	}
	return v3_path_is_older_than(dir, below, before)
}

fn aged_candidate_file(path string) ! {
	os.mkdir_all(os.dir(path))!
	os.write_file(path, '')!
	os.utime(path, 1_700_000_000, 1_700_000_000)!
}

fn test_missing_include_candidates_are_the_ones_of_join_path_single() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_candidates_same_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first')
	second := os.join_path(root, 'second')
	system := os.join_path(root, 'system')
	frameworks := os.join_path(root, 'frameworks')
	later_frameworks := os.join_path(root, 'later_frameworks')
	project := os.join_path(root, 'project')
	native := os.join_path(root, 'native')
	never := os.join_path(root, 'never')
	os.mkdir_all(os.join_path(first, 'deep'))!
	os.mkdir_all(native)!
	aged_candidate_file(os.join_path(second, 'sub', 'found.h'))!
	aged_candidate_file(os.join_path(second, 'deep', 'er', 'nested.h'))!
	aged_candidate_file(os.join_path(system, 'plain.h'))!
	aged_candidate_file(os.join_path(system, 'x'))!
	aged_candidate_file(os.join_path(frameworks, 'Kit.framework', 'Headers', 'kit.h'))!
	aged_candidate_file(os.join_path(later_frameworks, 'Late.framework', 'Headers', 'late.h'))!
	// Beside the files that name them: in no directory of the search.
	aged_candidate_file(os.join_path(project, 'own.h'))!
	aged_candidate_file(os.join_path(project, 'inner', 'beside.h'))!
	search := V3IncludeSearch{
		// Not all of them are written as os.norm_path writes them.
		dirs:       [first, second + os.path_separator, os.join_path(root, 'never', '..', 'system'),
			frameworks, later_frameworks]
		frameworks: [frameworks, later_frameworks]
		absent:     [never]
	}
	read := [
		os.join_path(second, 'sub', 'found.h'),
		os.join_path(second, 'deep', 'er', 'nested.h'),
		os.join_path(system, 'plain.h'),
		os.join_path(system, 'x'),
		os.join_path(frameworks, 'Kit.framework', 'Headers', 'kit.h'),
		os.join_path(later_frameworks, 'Late.framework', 'Headers', 'late.h'),
		os.join_path(project, 'own.h'),
		os.join_path(project, 'inner', 'beside.h'),
	]
	units := [os.join_path(native, 'native.c')]
	given := [first, second]
	now := time.utc().unix()
	missing := v3_missing_include_candidates(search, given, read, units, now)?
	reference := reference_missing_include_candidates(search, given, read, units, now)?
	assert missing == reference
	mut expected := [
		never,
		// Of the directories of the search, before the one where each was found.
		os.join_path(first, 'sub'),
		os.join_path(first, 'deep', 'er'),
		os.join_path(first, 'plain.h'),
		os.join_path(second, 'plain.h'),
		os.join_path(first, 'x'),
		os.join_path(second, 'x'),
	]
	mut names := ['sub', 'deep', 'plain.h', 'x']
	// The name of a framework header is written with `/`. Where that does not
	// separate the parts of a path, a header below a directory of frameworks has
	// no such name, and neither function lists a candidate for it.
	if os.path_separator == '/' {
		expected << [
			os.join_path(first, 'Kit'),
			os.join_path(second, 'Kit'),
			os.join_path(system, 'Kit'),
			os.join_path(first, 'Late'),
			os.join_path(second, 'Late'),
			os.join_path(system, 'Late'),
			os.join_path(frameworks, 'Late.framework'),
		]
		names << ['Kit', 'Late']
	}
	// Of the directory of the unit and of those of the program's own headers,
	// which are the ones that are not below a directory of the compiler's own.
	for dir in [native, project, os.join_path(project, 'inner'), os.join_path(second, 'sub'),
		os.join_path(second, 'deep', 'er')] {
		for name in names {
			expected << os.join_path(dir, name)
		}
	}
	expected.sort()
	assert missing == expected
	// A header of the name of one that was read, in a directory that is searched
	// earlier, and there from before the compiler started: it was passed over.
	// The time of change of a file cannot be set, so the compiler starts later.
	os.write_file(os.join_path(first, 'plain.h'), '')!
	later := now + 100
	passed_over := v3_missing_include_candidates(search, given, read, units, later)?
	assert passed_over == reference_missing_include_candidates(search, given, read, units, later)?
	assert os.join_path(first, 'plain.h') !in passed_over
	assert passed_over.len == missing.len - 1
	// The same header, when it may have come during the compilation.
	if _ := v3_missing_include_candidates(search, given, read, units, now - 5) {
		assert false, 'a header that came during the compilation was accepted'
	}
	if _ := reference_missing_include_candidates(search, given, read, units, now - 5) {
		assert false, 'the reference accepted a header that came during the compilation'
	}
}

// candidate_path_part is a short text of the bytes that os.join_path_single
// treats in a way of their own, and of two letters.
fn candidate_path_part() string {
	alphabet := 'ab./\\:'
	mut bytes := []u8{}
	for _ in 0 .. rand.intn(7) or { 0 } {
		bytes << alphabet[rand.intn(alphabet.len) or { 0 }]
	}
	return bytes.bytestr()
}

fn test_a_plain_join_is_what_join_path_single_returns() {
	seed := [u32(26), 1]
	rand.seed(seed)
	mut plain := 0
	mut parts := 0
	for _ in 0 .. 200_000 {
		// One directory in five starts as a drive does.
		drive := if rand.intn(5) or { 0 } == 0 { 'C:' } else { '' }
		dir := drive + candidate_path_part()
		below := candidate_path_part()
		joined := os.join_path_single(dir, below)
		// For any pair, v3_is_plain_join tells whether a path is the two with one separator.
		assert v3_is_plain_join(joined, dir, below) == (joined == dir + os.path_separator + below), 'dir: `${dir}`, below: `${below}`'
		assert !v3_is_plain_join(joined + 'a', dir, below)
		if !v3_dir_joins_plainly(dir) || !v3_below_joins_plainly(below) {
			continue
		}
		plain++
		assert joined == dir + os.path_separator + below, 'dir: `${dir}`, below: `${below}`'
		// One part after the other gives the prefixes of that path.
		mut current := dir
		mut end := dir.len
		for part in below.split(os.path_separator) {
			current = os.join_path_single(current, part)
			end += 1 + part.len
			assert current == joined[..end], 'dir: `${dir}`, below: `${below}`'
			parts++
		}
		assert end == joined.len
	}
	// The count shows that the generated pairs reach the plain form.
	assert plain > 10_000, 'plain pairs: ${plain}'
	assert parts > plain
}

fn test_what_does_not_join_plainly() {
	sep := os.path_separator
	assert v3_dir_joins_plainly('a')
	assert v3_dir_joins_plainly('.')
	assert v3_dir_joins_plainly('${sep}a${sep}b.c')
	assert !v3_dir_joins_plainly('')
	assert !v3_dir_joins_plainly(sep)
	assert !v3_dir_joins_plainly('a${sep}')
	assert !v3_dir_joins_plainly('a${sep}.')
	assert !v3_dir_joins_plainly('a${sep}${sep}b')
	assert !v3_dir_joins_plainly('${sep}${sep}server${sep}share')
	assert !v3_dir_joins_plainly('a${sep}.${sep}b')
	assert v3_below_joins_plainly('a')
	assert v3_below_joins_plainly('.')
	assert v3_below_joins_plainly('a${sep}..${sep}b.h')
	assert !v3_below_joins_plainly('')
	assert !v3_below_joins_plainly('${sep}a')
	assert !v3_below_joins_plainly('a${sep}')
	assert !v3_below_joins_plainly('.${sep}a')
	assert !v3_below_joins_plainly('a${sep}${sep}b')
	assert !v3_below_joins_plainly('a${sep}.${sep}b')
	$if windows {
		assert !v3_dir_joins_plainly('a/b')
		assert !v3_below_joins_plainly('a/b')
	} $else {
		assert !v3_dir_joins_plainly('a\\b')
		assert !v3_below_joins_plainly('a\\b')
	}
}
