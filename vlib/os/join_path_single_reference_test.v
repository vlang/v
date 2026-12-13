import os
import rand
import strings

// reference_join_path_single is os.join_path_single as it was before it got a
// short way for two parts that join unchanged, with the three functions that it
// calls: what it returns for a pair is what os.join_path_single has to return.
@[manualfree]
fn reference_join_path_single(base string, elem string) string {
	mut sb := strings.new_builder(base.len + elem.len + 1)
	defer {
		unsafe { sb.free() }
	}
	reference_write_path_base(mut sb, base)
	reference_append_path_component(mut sb, elem)
	reference_normalize_path_in_builder(mut sb)
	mut res := sb.str()
	if base == '' && res.starts_with('.${os.path_separator}') {
		res = if res.len == 2 { '.' } else { res[2..] }
	}
	return res
}

@[manualfree]
fn reference_write_path_base(mut sb strings.Builder, base string) {
	sbase := base.trim_right('\\/')
	defer {
		unsafe { sbase.free() }
	}
	sb.write_string(sbase)
	if sbase == '' && base != '' {
		sb.write_string(os.path_separator)
		$if windows {
			if base.len == 2 {
				sb.write_string(os.path_separator)
			}
		}
	}
	$if windows {
		// A drive root, including a device-prefixed drive, needs its separator.
		if sbase.ends_with(':') && sbase.len < base.len {
			sb.write_string(os.path_separator)
		}
	}
}

@[manualfree]
fn reference_append_path_component(mut sb strings.Builder, component string) {
	if component == '' {
		return
	}
	if sb.len > 0 {
		if sb[sb.len - 1] !in [`/`, `\\`] {
			sb.write_string(os.path_separator)
		}
		trimmed := component.trim_left('\\/')
		defer {
			unsafe { trimmed.free() }
		}
		sb.write_string(trimmed)
		return
	}
	sb.write_string(component)
}

@[direct_array_access]
fn reference_normalize_path_in_builder(mut sb strings.Builder) {
	mut fs := `\\`
	mut rs := `/`
	$if windows {
		fs = `/`
		rs = `\\`
	}
	for idx in 0 .. sb.len {
		unsafe {
			if sb[idx] == fs {
				sb[idx] = rs
			}
		}
	}
	mut idx := 0
	$if windows {
		// Preserve the two separators introducing a UNC or device path.
		if sb.len >= 2 && sb[0] == rs && sb[1] == rs && (sb.len == 2 || sb[2] != rs) {
			idx = 2
		}
	}
	for idx < sb.len {
		if idx + 2 < sb.len && sb[idx] == rs && sb[idx + 1] == `.` && sb[idx + 2] == rs {
			unsafe {
				// let `/foo/./bar.txt` become `/foo/bar.txt` in place
				for j := idx + 1; j < sb.len - 2; j++ {
					sb[j] = sb[j + 2]
				}
				sb.len -= 2
			}
			continue
		}
		if idx + 1 < sb.len && sb[idx] == rs && sb[idx + 1] == rs {
			unsafe {
				// let `/foo//bar.txt` become `/foo/bar.txt` in place
				for j := idx + 1; j < sb.len - 1; j++ {
					sb[j] = sb[j + 1]
				}
				sb.len -= 1
			}
			continue
		}
		idx++
	}
}

// path_of_special_bytes is a text of up to `max` of the bytes that
// os.join_path_single treats in a way of their own, and of two letters.
fn path_of_special_bytes(max int) string {
	alphabet := 'ab../\\:'
	mut bytes := []u8{}
	for _ in 0 .. rand.intn(max + 1) or { 0 } {
		bytes << alphabet[rand.intn(alphabet.len) or { 0 }]
	}
	return bytes.bytestr()
}

// path_of_names is a path as programs write them: names with a separator
// between them, and now and then a part or a separator of another kind.
fn path_of_names(max_names int) string {
	names := ['usr', 'include', 'x86_64-linux-gnu', 'v', 'thirdparty', 'mbedtls', 'ssl.h', '.',
		'..', '.git', 'a b', 'C:', '']
	separators := ['/', '/', '/', '/', '/', '/', '\\', '//', '/./', '\\\\']
	mut sb := strings.new_builder(80)
	if rand.intn(3) or { 0 } == 0 {
		sb.write_string(separators[rand.intn(separators.len) or { 0 }])
	}
	for i in 0 .. rand.intn(max_names + 1) or { 0 } {
		if i > 0 {
			sb.write_string(separators[rand.intn(separators.len) or { 0 }])
		}
		sb.write_string(names[rand.intn(names.len) or { 0 }])
	}
	if rand.intn(4) or { 0 } == 0 {
		sb.write_string(separators[rand.intn(separators.len) or { 0 }])
	}
	return sb.str()
}

const reference_seed = [u32(26), 3]

const pairs_of_special_bytes = 60_000

const pairs_of_names = 40_000

fn test_join_path_single_returns_what_it_returned_for_generated_pairs() {
	rand.seed(reference_seed)
	mut joined_unchanged := 0
	mut changed := 0
	for i in 0 .. pairs_of_special_bytes + pairs_of_names {
		base, elem := if i < pairs_of_special_bytes {
			path_of_special_bytes(8), path_of_special_bytes(8)
		} else {
			path_of_names(8), path_of_names(4)
		}
		expected := reference_join_path_single(base, elem)
		assert os.join_path_single(base, elem) == expected, 'pair ${i}, base: `${base}`, elem: `${elem}`'
		// Both kinds of results have to be among the generated ones: the two parts
		// with one separator between them, and anything else.
		if expected == base.trim_right('\\/') + os.path_separator + elem.trim_left('\\/') {
			joined_unchanged++
		} else {
			changed++
		}
	}
	assert joined_unchanged > 10_000, 'pairs that join unchanged: ${joined_unchanged}'
	assert changed > 10_000, 'pairs that do not: ${changed}'
}

fn test_join_path_single_returns_what_it_returned_for_chosen_pairs() {
	parts := ['', '.', '..', '/', '\\', '//', './', '.\\', '/.', '/./', 'a', 'a/', 'a\\', '/a',
		'\\a', 'a/.', './a', 'a/./b', 'a//b', 'a\\b', 'a/b', '/a/b/', 'C:', 'C:\\', 'C:/', 'C:a',
		'\\\\server\\share', '//server/share', '\\\\.\\C:', '\\\\?\\C:\\', 'a.', '.a', 'a/..',
		'../a', 'a/.b', 'a./b', '/.a', 'a./', ' ', 'a b/c d']
	for base in parts {
		for elem in parts {
			assert os.join_path_single(base, elem) == reference_join_path_single(base, elem), 'base: `${base}`, elem: `${elem}`'
		}
	}
}

fn test_join_path_single_returns_a_string_of_its_own() {
	// Written with the separator of the platform, so that the two parts join unchanged.
	expected_base := '${os.path_separator}usr${os.path_separator}include'
	base := expected_base.clone()
	elem := 'ssl.h'.clone()
	mut joined := os.join_path_single(base, elem)
	assert joined == '${expected_base}${os.path_separator}ssl.h'
	assert joined.len == base.len + 1 + elem.len
	assert unsafe { joined.str[joined.len] } == 0
	assert unsafe { joined.str != base.str }
	unsafe {
		joined.str[0] = `X`
	}
	assert base == expected_base
}
