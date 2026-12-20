import os
import math.bits
import rand.wyrand
import strings

// reference_join_path_single is os.join_path_single as it was before it got a
// short way for two parts that join unchanged, with the three functions that it
// calls: what it returns for a pair is what os.join_path_single has to return.
@[manualfree]
fn reference_join_path_single(mut sb strings.Builder, base string, elem string) string {
	// The result borrows the builder until the next pair.
	sb.clear()
	reference_write_path_base(mut sb, base)
	reference_append_path_component(mut sb, elem)
	reference_normalize_path_in_builder(mut sb)
	mut res := path_view(mut sb)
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

struct PathGenerator {
mut:
	rng wyrand.WyRandRNG
}

// Keep rand.u32n's mask and rejection order for these small positive bounds
// so the local generator reproduces the same seeded path pairs.
@[inline]
fn (mut gen PathGenerator) draw(bound int) int {
	mask := (u32(1) << (bits.len_32(u32(bound)) + 1)) - 1
	for {
		value := int(gen.rng.u32() & mask)
		if value < bound {
			return value
		}
	}
}

// path_of_special_bytes is a text of up to `max` of the bytes that
// os.join_path_single treats in a way of their own, and of two letters.
fn (mut gen PathGenerator) path_of_special_bytes(mut sb strings.Builder, max int) {
	alphabet := 'ab../\\:'
	sb.clear()
	for _ in 0 .. gen.draw(max + 1) {
		sb.write_u8(alphabet[gen.draw(alphabet.len)])
	}
}

const path_names = ['usr', 'include', 'x86_64-linux-gnu', 'v', 'thirdparty', 'mbedtls', 'ssl.h',
	'.', '..', '.git', 'a b', 'C:', '']

const path_separators = ['/', '/', '/', '/', '/', '/', '\\', '//', '/./', '\\\\']

// path_of_names is a path as programs write them: names with a separator
// between them, and now and then a part or a separator of another kind.
fn (mut gen PathGenerator) path_of_names(mut sb strings.Builder, max_names int) {
	sb.clear()
	if gen.draw(3) == 0 {
		sb.write_string(path_separators[gen.draw(path_separators.len)])
	}
	for i in 0 .. gen.draw(max_names + 1) {
		if i > 0 {
			sb.write_string(path_separators[gen.draw(path_separators.len)])
		}
		sb.write_string(path_names[gen.draw(path_names.len)])
	}
	if gen.draw(4) == 0 {
		sb.write_string(path_separators[gen.draw(path_separators.len)])
	}
}

// The caller consumes the view before the next pair reuses the builder.
fn path_view(mut sb strings.Builder) string {
	sb.write_u8(0)
	return unsafe { tos(sb.data, sb.len - 1) }
}

// Compare the trimmed parts and separator without building a second path.
fn joined_unchanged_path(base string, elem string, expected string) bool {
	mut end := base.len
	for end > 0 && base[end - 1] in [`/`, `\\`] {
		end--
	}
	mut start := 0
	for start < elem.len && elem[start] in [`/`, `\\`] {
		start++
	}
	return expected.len == end + 1 + elem.len - start && expected[end] == os.path_separator[0]
		&& expected.starts_with(base.substr_unsafe(0, end))
		&& expected.ends_with(elem.substr_unsafe(start, elem.len))
}

const reference_seed = [u32(26), 3]

const pairs_of_special_bytes = 60_000

const pairs_of_names = 40_000

fn test_join_path_single_returns_what_it_returned_for_generated_pairs() {
	mut gen := PathGenerator{}
	gen.rng.seed(reference_seed)
	mut joined_unchanged := 0
	mut changed := 0
	mut base_buf := strings.new_builder(160)
	mut elem_buf := strings.new_builder(80)
	mut reference := strings.new_builder(240)
	for i in 0 .. pairs_of_special_bytes + pairs_of_names {
		if i < pairs_of_special_bytes {
			gen.path_of_special_bytes(mut base_buf, 8)
			gen.path_of_special_bytes(mut elem_buf, 8)
		} else {
			gen.path_of_names(mut base_buf, 8)
			gen.path_of_names(mut elem_buf, 4)
		}
		base := path_view(mut base_buf)
		elem := path_view(mut elem_buf)
		expected := reference_join_path_single(mut reference, base, elem)
		assert os.join_path_single(base, elem) == expected, 'pair ${i}, base: `${base}`, elem: `${elem}`'
		// Both kinds of results have to be among the generated ones: the two parts
		// with one separator between them, and anything else.
		if joined_unchanged_path(base, elem, expected) {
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
	mut reference := strings.new_builder(64)
	for base in parts {
		for elem in parts {
			assert os.join_path_single(base, elem) == reference_join_path_single(mut reference, base, elem), 'base: `${base}`, elem: `${elem}`'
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

fn test_join_path() {
	assert os.join_path('', '', '') == ''
	assert os.join_path('', '') == ''
	assert os.join_path('') == ''
	assert os.join_path('b', '', '') == 'b'
	assert os.join_path('b', '') == 'b'
	assert os.join_path('b') == 'b'
	assert os.join_path('', '', './b') == 'b'
	assert os.join_path('', '', '/b') == os.path_separator + 'b'
	assert os.join_path('', '', 'b') == 'b'
	assert os.join_path('', './b') == 'b'
	assert os.join_path('', '/b') == os.path_separator + 'b'
	assert os.join_path('', 'b') == 'b'
	assert os.join_path('b', '') == 'b'
	$if windows {
		assert os.join_path('./b', '') == r'.\b'
		assert os.join_path('/b', '') == r'\b'
		assert os.join_path('./a', './b') == r'.\a\b'
		assert os.join_path('/', 'test') == r'\test'
		assert os.join_path('v', 'vlib', 'os') == r'v\vlib\os'
		assert os.join_path('', 'f1', 'f2') == r'f1\f2'
		assert os.join_path('v', '', 'dir') == r'v\dir'
		assert os.join_path(r'foo\bar', r'.\file.txt') == r'foo\bar\file.txt'
		assert os.join_path('foo/bar', './file.txt') == r'foo\bar\file.txt'
		assert os.join_path('/opt/v', './x') == r'\opt\v\x'
		assert os.join_path('v', 'foo/bar', 'dir') == r'v\foo\bar\dir'
		assert os.join_path('v', 'foo/bar\\baz', '/dir') == r'v\foo\bar\baz\dir'
		assert os.join_path('C:', 'f1\\..', 'f2') == r'C:\f1\..\f2'
	} $else {
		assert os.join_path('./b', '') == './b'
		assert os.join_path('/b', '') == '/b'
		assert os.join_path('./a', './b') == './a/b'
		assert os.join_path('/', 'test') == '/test'
		assert os.join_path('v', 'vlib', 'os') == 'v/vlib/os'
		assert os.join_path('', 'f1', 'f2') == 'f1/f2'
		assert os.join_path('v', '', 'dir') == 'v/dir'
		assert os.join_path('/foo/bar', './file.txt') == '/foo/bar/file.txt'
		assert os.join_path('foo/bar', './file.txt') == 'foo/bar/file.txt'
		assert os.join_path('/opt/v', './x') == '/opt/v/x'
		assert os.join_path('/foo/bar', './.././file.txt') == '/foo/bar/../file.txt'
		assert os.join_path('v', 'foo/bar\\baz', '/dir') == r'v/foo/bar/baz/dir'
	}
}

fn test_join_path_single() {
	assert os.join_path_single('', '') == ''
	assert os.join_path_single('', './b') == 'b'
	assert os.join_path_single('', '/b') == os.path_separator + 'b'
	assert os.join_path_single('', 'b') == 'b'
	assert os.join_path_single('b', '') == 'b'
	$if windows {
		assert os.join_path_single('./b', '') == r'.\b'
		assert os.join_path_single('/b', '') == r'\b'
		assert os.join_path_single('/foo/bar', './file.txt') == r'\foo\bar\file.txt'
		assert os.join_path_single('/', 'test') == r'\test'
		assert os.join_path_single('foo\\bar', '.\\file.txt') == r'foo\bar\file.txt'
		assert os.join_path_single('/opt/v', './x') == r'\opt\v\x'
	} $else {
		assert os.join_path_single('./b', '') == r'./b'
		assert os.join_path_single('/b', '') == r'/b'
		assert os.join_path_single('/foo/bar', './file.txt') == '/foo/bar/file.txt'
		assert os.join_path_single('/', 'test') == '/test'
		assert os.join_path_single('foo/bar', './file.txt') == 'foo/bar/file.txt'
		assert os.join_path_single('/opt/v', './x') == '/opt/v/x'
		assert os.join_path_single('./a', './b') == './a/b'
		assert os.join_path_single('a', './b') == 'a/b'
	}
}

fn test_join_path_preserves_current_directory() {
	for component in ['./', '././', './/', '.\\', '.\\.\\'] {
		assert os.join_path('', component) == '.'
		assert os.join_path('', '', component) == '.'
		dirs := ['', component]
		assert os.join_path('', ...dirs) == '.'
		assert os.join_path_single('', component) == '.'
		assert os.is_dir(os.join_path('', component))
		assert os.is_dir(os.join_path_single('', component))
	}
}

fn test_join_path_separators_and_roots() {
	sep := os.path_separator
	empty_dirs := []string{}
	for base in ['a', 'a/', 'a\\'] {
		for elem in ['/b', '//b', '///b', '\\b', '\\\\b', './b', './/b'] {
			dirs := [elem]
			assert os.join_path(base, elem) == 'a${sep}b', '${base} ${elem}'
			assert os.join_path(base, ...dirs) == 'a${sep}b', '${base} ${elem}'
			assert os.join_path_single(base, elem) == 'a${sep}b', '${base} ${elem}'
		}
	}
	for root in ['/', '\\'] {
		assert os.join_path(root, ...empty_dirs) == sep
		assert os.join_path(root, '') == sep
		assert os.join_path('', root) == sep
		assert os.join_path('', '', root, 'b') == '${sep}b'
		assert os.join_path_single(root, '') == sep
		assert os.join_path_single('', root) == sep
		for elem in ['/b', '\\b', '//b', '\\\\b'] {
			assert os.join_path(root, elem) == '${sep}b'
			assert os.join_path('', root, elem) == '${sep}b'
			assert os.join_path_single(root, elem) == '${sep}b'
		}
	}
	assert os.join_path('a', '/./b') == 'a${sep}b'
	assert os.join_path('a', 'b///') == 'a${sep}b${sep}'
	assert os.join_path('', '././b') == 'b'
	assert os.join_path('', 'a', '/b', '//c') == 'a${sep}b${sep}c'
	dirs := ['', '/b']
	assert os.join_path('', ...dirs) == '${sep}b'
	$if windows {
		for root in [r'\\', '//'] {
			assert os.join_path(root, ...empty_dirs) == r'\\'
			assert os.join_path('', root) == r'\\'
			assert os.join_path(root, 'server', 'share') == r'\\server\share'
			assert os.join_path('', root, 'server', 'share') == r'\\server\share'
			assert os.join_path_single(root, 'server') == r'\\server'
			assert os.join_path_single('', root) == r'\\'
		}
		for base in [r'C:\', r'C:/'] {
			assert os.join_path(base, ...empty_dirs) == r'C:\'
			assert os.join_path_single(base, '') == r'C:\'
			assert os.join_path(base, 'x') == r'C:\x'
			assert os.join_path_single(base, 'x') == r'C:\x'
		}
		assert os.join_path(r'\\?\C:\', ...empty_dirs) == r'\\?\C:\'
		assert os.join_path_single(r'\\?\C:\', '') == r'\\?\C:\'
		for root in [r'\\server\share', r'\\?\C:', r'\\.\device'] {
			assert os.join_path(root, 'x') == root + r'\x'
			assert os.join_path('', root, 'x') == root + r'\x'
			assert os.join_path_single(root, 'x') == root + r'\x'
			assert os.join_path_single('', root) == root
		}
	}
}

fn test_dir_removes_every_separator_before_the_last_element() {
	assert os.dir('a//b') == 'a'
	assert os.dir('/a//b') == '/a'
	assert os.dir('a/b///c') == 'a/b'
	assert os.dir('a\\\\b') == 'a'
}

fn test_dir_returns_one_separator_for_the_root() {
	assert os.dir('//a') == '/'
	assert os.dir('///a') == '/'
	assert os.dir('\\\\\\a') == '\\'
}

fn test_dir_keeps_its_other_results() {
	assert os.dir('') == '.'
	assert os.dir('a') == '.'
	assert os.dir('/a') == '/'
	assert os.dir('a/b') == 'a'
	assert os.dir('a/b/') == 'a/b'
	assert os.dir('/usr/lib/test.so') == '/usr/lib'
}

fn test_file_ext() {
	assert os.file_ext('file.v') == '.v'
	assert os.file_ext('a/b/c.tar.gz') == '.gz'
	assert os.file_ext('dir.d/name') == ''
	assert os.file_ext('x/.hidden') == ''
	assert os.file_ext('.ignore_me') == ''
	assert os.file_ext('trailing.') == ''
	assert os.file_ext('dir/') == ''
	// Anything shorter than 3 characters can not carry a name and an extension.
	assert os.file_ext('') == ''
	assert os.file_ext('a') == ''
	assert os.file_ext('ab') == ''
	assert os.file_ext('a.b') == '.b'
}

fn test_file_name() {
	assert os.file_name('') == ''
	assert os.file_name('plain') == 'plain'
	assert os.file_name('a/b/c.tar.gz') == 'c.tar.gz'
	assert os.file_name('a\\b\\c.tar.gz') == 'c.tar.gz'
	assert os.file_name('a/b/') == ''
}

fn test_split_path_splits_directory_name_and_extension() {
	d1, n1, e1 := os.split_path('/usr/lib/test.so')
	assert d1 == '/usr/lib'
	assert n1 == 'test'
	assert e1 == '.so'

	d2, n2, e2 := os.split_path('C:\\dir\\file.txt')
	assert d2 == 'C:\\dir'
	assert n2 == 'file'
	assert e2 == '.txt'

	d3, n3, e3 := os.split_path('a/b/c')
	assert [d3, n3, e3] == ['a/b', 'c', '']

	d4, n4, e4 := os.split_path('a/b/')
	assert [d4, n4, e4] == ['a/b', '', '']

	d5, n5, e5 := os.split_path('name')
	assert [d5, n5, e5] == ['.', 'name', '']

	d6, n6, e6 := os.split_path('.hidden')
	assert [d6, n6, e6] == ['.', '.hidden', '']

	d7, n7, e7 := os.split_path('trailing.')
	assert [d7, n7, e7] == ['.', 'trailing.', '']

	for dot in ['', '.', '..', '/'] {
		d, n, e := os.split_path(dot)
		assert n == ''
		assert e == ''
		assert d != ''
	}
}

fn test_resource_abs_path_builds_an_absolute_nested_path() {
	// The base directory is the folder of the running executable, unless
	// V_RESOURCE_PATH is set, so only assert the parts that are stable.
	res := os.resource_abs_path(os.join_path('one', 'two'))
	assert os.is_abs_path(res)
	assert os.file_name(res) == 'two'
	assert os.dir(res).ends_with('one')
}

fn test_page_size_and_is_main_thread() {
	ps := os.page_size()
	assert ps >= 1024
	assert ps <= 1024 * 1024
	assert os.is_main_thread()
}

fn test_path_predicates_on_a_blank_directory() {
	root := os.join_path(os.vtmp_dir(), 'os_path_helpers_tests_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	empty := os.join_path(root, 'empty')
	os.mkdir(empty) or { panic(err) }
	missing := os.join_path(root, 'missing')
	file := os.join_path(root, 'file.txt')
	os.write_file(file, 'x')!

	assert os.is_dir_empty(empty)
	// Documented as returning true for a path that does not exist.
	assert os.is_dir_empty(missing)
	assert !os.is_dir_empty(root)

	assert os.is_file(file)
	assert !os.is_file(empty)
	assert !os.is_file(missing)
	assert os.is_dir(empty)
	assert !os.is_dir(file)
	assert !os.is_link(file)
	assert os.exists(file)
	assert !os.exists(missing)

	assert os.is_readable(file)
	assert os.is_writable(file)
	assert os.file_size(file) == 1
	assert os.read_lines(file)! == ['x']
}
