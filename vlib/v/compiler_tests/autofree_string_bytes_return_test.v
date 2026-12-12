import os
import v.tempname

// A local from a builtin number `.str()` owns its text, and `string.bytes()` returns a copy,
// so returning `local.bytes()` releases the local and the caller owns the returned array.
const autofree_string_bytes_return_source = "struct Holder {
	name string
}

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
}
"

fn test_autofree_releases_a_string_whose_bytes_are_returned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_bytes_return_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_bytes_return_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-b', 'c', '-nocache', '-autofree', '-gc', 'none', '-d', 'trace_free',
			'-no-retry-compilation', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		for region, expected in {
			// The string and the returned array, in each of the three iterations.
			'id':     6
			'local':  2
			// The string moves into the returned struct, which frees it once.
			'stored': 1
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
