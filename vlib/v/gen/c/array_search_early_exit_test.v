module main

import os
import time
import v.cmdexec

const array_search_root = os.join_path(os.vtmp_dir(),
	'array_search_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(array_search_root) or {}
}

const search_probe_source = '
@[direct_array_access; noinline]
fn contains_direct(arr []u32, x u32) bool {
	return x in arr
}

@[noinline]
fn contains_plain(arr []u32, x u32) bool {
	return x !in arr
}

@[noinline]
fn contains_method(arr []u32, x u32) bool {
	return arr.contains(x)
}

@[noinline]
fn index_u32(arr []u32, x u32) int {
	return arr.index(x)
}

@[noinline]
fn last_index_u32(arr []u32, x u32) int {
	return arr.last_index(x)
}

fn main() {
	mut arr := []u32{len: 8}
	for i in 0 .. 8 {
		arr[i] = u32(i + 1)
	}
	assert contains_direct(arr, 3)
	assert !contains_direct(arr, 99)
	assert !contains_plain(arr, 3)
	assert contains_plain(arr, 99)
	assert contains_method(arr, 3)
	assert !contains_method(arr, 99)
	assert index_u32(arr, 3) == 2
	assert index_u32(arr, 99) == -1
	assert last_index_u32(arr, 3) == 2
	assert last_index_u32(arr, 99) == -1
	empty := []u32{}
	assert !contains_direct(empty, 1)
	assert index_u32(empty, 1) == -1
	assert last_index_u32(empty, 1) == -1
	println("ok")
}
'

fn search_probe_compiler_env() map[string]string {
	// Keep the probe's codegen flags deterministic across test runners, which may
	// set `-cc msvc`, `-checked-unsafe` or `-force-bounds-checking` in VFLAGS.
	return {
		'VFLAGS': ''
	}
}

fn search_probe_compiler() string {
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	return if shared_v3 != '' { shared_v3 } else { @VEXE }
}

fn search_probe_generate(flags []string, name string) !string {
	os.mkdir_all(array_search_root)!
	input := os.join_path(array_search_root, '${name}.v')
	c_path := os.join_path(array_search_root, '${name}.c')
	os.write_file(input, search_probe_source)!
	compiled := cmdexec.run_in_merged_with_env(search_probe_compiler(), ['-gc', 'none', ...flags,
		'-o', c_path, input], '', search_probe_compiler_env())
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(c_path)!
}

fn search_probe_body(generated string, name string) string {
	lines := generated.split_into_lines()
	for i, line in lines {
		// The definition ends with `{`; the prototype ends with `;`.
		if line.contains(' ${name}(') && line.ends_with('{') {
			mut body := []string{}
			for j := i + 1; j < lines.len; j++ {
				if lines[j] == '}' {
					break
				}
				body << lines[j]
			}
			return body.join('\n').trim_space()
		}
	}
	assert false, 'missing generated function ${name}'
	return ''
}

fn assert_search_early_exit_and_direct_access(flags []string, name string) ! {
	generated := search_probe_generate(flags, name)!
	for fn_name in ['contains_direct', 'contains_plain', 'contains_method', 'index_u32',
		'last_index_u32'] {
		body := search_probe_body(generated, fn_name)
		assert body.contains('break;'), '${fn_name} did not break on match:\n${body}'
		assert !body.contains('array_get('), '${fn_name} did not index directly:\n${body}'
		assert body.contains('.data'), '${fn_name} did not use the data pointer:\n${body}'
	}
}

fn test_array_search_breaks_and_indexes_directly() ! {
	assert_search_early_exit_and_direct_access([]string{}, 'checked')!
	assert_search_early_exit_and_direct_access(['-d', 'no_bounds_checking'], 'unchecked')!
}

fn search_probe_run(flags []string, name string) !string {
	os.mkdir_all(array_search_root)!
	input := os.join_path(array_search_root, '${name}.v')
	os.write_file(input, search_probe_source)!
	exe := os.join_path(array_search_root, '${name}.exe')
	env := search_probe_compiler_env()
	compiled := cmdexec.run_in_merged_with_env(search_probe_compiler(), [...flags, '-o', exe, input], '', env)
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run_in_merged_with_env(exe, [], '', env)
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_array_search_results_match_checked_and_unchecked() ! {
	checked := search_probe_run([]string{}, 'run_checked')!
	unchecked := search_probe_run(['-d', 'no_bounds_checking'], 'run_unchecked')!
	assert checked == 'ok', checked
	assert unchecked == checked, '${unchecked} != ${checked}'
}
