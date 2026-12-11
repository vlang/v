module main

import os
import v.cmdexec

// Bulk operations share a const reference between their lowered `.data` and
// `.len` selectors. The length use must not hide the array header that data needs.
fn test_const_array_bulk_operations_keep_dynamic_storage() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_const_array_header_storage_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, 'module main

const append_names = ["append_a", "append_b"]
const prepend_names = ["prepend_a", "prepend_b"]
const insert_names = ["insert_a", "insert_b"]
const index_only_names = ["fixed_a", "fixed_b"]

fn main() {
	assert append_names[0] == "append_a"
	mut appended := ["before"]
	appended << append_names
	assert appended == ["before", "append_a", "append_b"]

	assert prepend_names[0] == "prepend_a"
	mut prepended := ["after"]
	prepended.prepend(prepend_names)
	assert prepended == ["prepend_a", "prepend_b", "after"]

	assert insert_names[0] == "insert_a"
	mut inserted := ["before", "after"]
	inserted.insert(1, insert_names)
	assert inserted == ["before", "insert_a", "insert_b", "after"]

	assert index_only_names[0] == "fixed_a"
	assert index_only_names.len == 2
}
') or { panic(err) }
	for jobs in ['1', '8'] {
		binary := os.join_path(test_dir, 'main_${jobs}')
		c_file := '${binary}.c'
		mut args := ['-nocache', '-gc', 'none']
		if jobs == '8' {
			$if linux && glibc ? {
				if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
					args << '-glibc'
				}
			}
			// Selecting the backend retains the C used by the executable build.
			args << ['-b', 'c', '-o', binary, 'run', v_file]
		} else {
			args << ['-o', c_file, v_file]
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, args, test_dir, {
			'VJOBS': jobs
		})
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		code := os.read_file(c_file) or { panic(err) }
		for name in ['append_names', 'prepend_names', 'insert_names'] {
			assert code.contains('Array main__${name};'), 'VJOBS=${jobs}: `${name}` lost its array header'
			assert !code.contains('const string main__${name}[2]'), 'VJOBS=${jobs}: `${name}` has fixed storage'
		}
		assert code.contains('const string main__index_only_names[2] = '), 'VJOBS=${jobs}: index-only const lost its fixed storage'
	}
}
