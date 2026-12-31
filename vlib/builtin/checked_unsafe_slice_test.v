module builtin

import os

fn run_checked_slice_with(source string, tag string, flags []string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'checked_slice_${tag}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	exe := os.join_path(dir, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	compile := os.exec([@VEXE, ...flags, '-o', exe, path])
	assert compile.exit_code == 0, compile.output
	return os.exec([exe])
}

fn run_checked_slice(source string, tag string) !os.Result {
	return run_checked_slice_with(source, tag, ['-gc', 'none', '-checked-unsafe'])
}

fn run_checked_native_slice(source string, tag string) !os.Result {
	return run_checked_slice_with(source, tag,
		['-gc', 'none', '-checked-unsafe', '-b', 'amd64'])
}

const slice_torn_last_source = '
fn main() {
	mut a := [1, 2, 3]
	unsafe { a.len = 1_000_000 }
	println(a.last())
}
'

const slice_torn_slice_source = '
fn main() {
	mut a := [1, 2, 3]
	unsafe { a.len = 1_000_000 }
	b := a[999_998..999_999]
	println(b[0])
}
'

const slice_valid_source = '
fn main() {
	a := [1, 2, 3, 4]
	b := a[1..3]
	println(b)
	end := a[4..]
	assert end.len == 0
	println(a.last())
	text := "abcdef"
	println(text.substr(1, 3))
	println(text[1..3])
}
'

const slice_torn_substr_source = '
fn main() {
	s := "abc".clone()
	torn := string{
		str: s.str
		len: 1_000_000
	}
	println(torn.substr(999_998, 999_999))
}
'

fn assert_torn_slice_rejected(source string, tag string) ! {
	res := run_checked_slice(source, tag)!
	assert res.exit_code != 0, res.output
	assert res.output.contains('checked-unsafe: out of bounds pointer access'), res.output
	$if linux && amd64 {
		native := run_checked_native_slice(source, '${tag}_native')!
		assert native.exit_code != 0, native.output
		assert native.output.contains('checked-unsafe: out of bounds pointer access'), native.output
	}
}

fn test_checked_substr_rejects_a_torn_length() {
	assert_torn_slice_rejected(slice_torn_substr_source, 'substr')!
}

fn test_checked_last_rejects_a_torn_length() {
	assert_torn_slice_rejected(slice_torn_last_source, 'last')!
}

fn test_checked_slice_rejects_a_torn_length() {
	assert_torn_slice_rejected(slice_torn_slice_source, 'slice')!
}

fn test_checked_slice_and_last_accept_valid_views() {
	res := run_checked_slice(slice_valid_source, 'valid')!
	assert res.exit_code == 0, res.output
	$if linux && amd64 {
		native := run_checked_native_slice(slice_valid_source, 'valid_native')!
		assert native.exit_code == 0, native.output
	}
}
