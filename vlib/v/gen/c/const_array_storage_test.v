module main

import os
import strings
import v.cmdexec

// The transform lowers `for name in names` to `names[i]` and appends that index
// node after the declarations it generated last: here the closure lifted from
// `helper.run`, whose markers put the module `helper` in front of it. The const
// reference must still resolve in main.v, where it was written, and that must
// not depend on how many threads scan the AST.
fn test_const_array_iterated_after_generated_module_decls_gets_fixed_storage() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_const_fixed_storage_ctx_${os.getpid()}')
	helper_dir := os.join_path(test_dir, 'helper')
	os.mkdir_all(helper_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	os.write_file(os.join_path(test_dir, 'v.mod'), "Module { name: 'const_fixed_storage_ctx' }") or {
		panic(err)
	}
	os.write_file(os.join_path(helper_dir, 'helper.v'), 'module helper

pub fn run() int {
	f := fn (x int) int {
		return x + 1
	}
	return f(1)
}
') or { panic(err) }
	// Enough lowered bodies after the closure that a scan thread starts inside them.
	fn_count := 120
	mut source := strings.new_builder(40_000)
	source.writeln("module main\n\nimport helper\n\nconst names = ['a', 'bb', 'ccc']\n")
	for i in 0 .. fn_count {
		source.writeln('fn count_${i}(k int) string {
	mut n := ${i}
	for name in names {
		n += name.len * k
	}
	s := "v\${n} \${k} \${n + k} \${n * 2} \${k - 1}"
	return s + "\${s.len}" + "\${n}x\${k}"
}
')
	}
	source.writeln('fn main() {\n\tprintln(helper.run())\n\tmut total := 0')
	for i in 0 .. fn_count {
		source.writeln('\ttotal += count_${i}(${i}).len')
	}
	source.writeln('\tprintln(total)\n}')
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, source.str()) or { panic(err) }
	for jobs in ['1', '2', '8'] {
		binary := os.join_path(test_dir, 'main_${jobs}')
		c_file := '${binary}.c'
		// The executable build retains C for the eight-worker storage check.
		mut args := ['-nocache']
		if jobs == '8' {
			$if linux {
				if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc',
					'sanitize-memory-clang'] {
					args << ['-gc', 'none']
					$if glibc ? {
						args << '-glibc'
					}
				}
			}
			args << ['-b', 'c', '-o', binary, 'run', v_file]
		} else {
			args << ['-o', c_file, v_file]
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, args, test_dir, {
			'VJOBS': jobs
		})
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		if jobs == '8' {
			assert built.output.trim_space().split_into_lines() == ['2', '3139'], built.output
		}
		code := os.read_file(c_file) or { panic(err) }
		assert code.contains('const string main__names[3] = '), 'VJOBS=${jobs}: `names` lost its fixed storage'
		assert !code.contains('Array main__names;'), 'VJOBS=${jobs}'
		assert code.contains('main__names[v_fixed_index('), 'VJOBS=${jobs}'
	}
}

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
