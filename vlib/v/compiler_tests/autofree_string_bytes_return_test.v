import os
import v.tempname

// A local from a builtin number `.str()` owns its text, and `string.bytes()` returns a copy,
// so returning `local.bytes()` releases the local and the caller owns the returned array.
// A `__global` or a `static` local that receives such a string keeps it past the function.
const autofree_string_bytes_return_source = "struct Holder {
	name string
}

__global g_text string

fn id(i int) []u8 {
	number := i.str()
	return number.bytes()
}

fn local_bytes(i int) int {
	number := i.str()
	bytes := number.bytes()
	return bytes.len
}

fn stored(i int) Holder {
	number := i.str()
	return Holder{
		name: number
	}
}

fn set_direct(i int) {
	g_text = i.str()
}

fn set_from_local(i int) {
	text := i.str()
	g_text = text
}

fn set_repeat(i int) {
	g_text = 'x'.repeat(i)
}

@[unsafe]
fn remember(i int) int {
	mut static last := ''
	n := last.len
	last = i.str()
	return n
}

fn use_globals() {
	for i in 0 .. 3 {
		set_direct(i + 10)
		assert g_text == (i + 10).str()
		set_from_local(i + 20)
		assert g_text == (i + 20).str()
		set_repeat(i + 1)
		assert g_text.len == i + 1
	}
}

fn use_static() {
	for i in 0 .. 3 {
		n := unsafe { remember(i + 100) }
		assert n == if i == 0 { 0 } else { 3 }
	}
}

fn use_id() {
	for i in 0 .. 3 {
		b := id(i + 10)
		assert b == [u8(`1`), u8(`0`) + u8(i)]
	}
}

fn use_stored() {
	h := stored(56)
	assert h.name == '56'
}

fn main() {
	eprintln('BEGIN id')
	use_id()
	eprintln('END id')
	eprintln('BEGIN local')
	assert local_bytes(789) == 3
	eprintln('END local')
	eprintln('BEGIN stored')
	use_stored()
	eprintln('END stored')
	eprintln('BEGIN global')
	use_globals()
	eprintln('END global')
	assert g_text == 'xxx'
	eprintln('BEGIN static')
	use_static()
	eprintln('END static')
}
"

fn test_autofree_releases_a_string_whose_bytes_are_returned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_bytes_return_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_bytes_return_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-b', 'c', '-nocache', '-enable-globals', '-autofree', '-gc',
			'none', '-d', 'trace_free', '-no-retry-compilation', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert !result.output.contains('double string.free'), '${mode}: ${result.output}'
		for region, expected in {
			// The string and the returned array, in each of the three iterations.
			'id':     6
			'local':  2
			// The string moves into the returned struct, which frees it once.
			'stored': 1
			// Each assignment to the global frees only the value it replaces: 9 stores, 8 frees.
			'global': 8
			// The static local is replaced twice after its literal initializer.
			'static': 2
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
