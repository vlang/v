module main

import os
import time
import v.cmdexec

const unchecked_read_root = os.join_path(os.vtmp_dir(),
	'unchecked_array_read_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(unchecked_read_root) or {}
}

const read_probe_source = '
fn read_value(a []f64, i int) f64 {
	return a[i]
}

fn read_string(a []string, i int) string {
	return a[i]
}

struct SearchItem {
	value int
}

fn (a SearchItem) == (b SearchItem) bool {
	assert a.value >= 0 && b.value >= 0
	return a.value == b.value
}

fn search_values(a []SearchItem, x SearchItem) {
	assert x in a
	assert a.contains(x)
	assert a.index(x) == 0
	assert a.last_index(x) == 2
}

fn main() {
	x := SearchItem{7}
	// No search should compare the middle item.
	search_values([x, SearchItem{-1}, x], x)
	mut a := []f64{len: 4, init: 1.5}
	a[2] = 7.25
	println(read_value(a, 2))
	mut words := []string{len: 2, init: "x"}
	words[1] = "y"
	println(read_string(words, 1))
}
'

fn read_probe_c(unchecked bool) !string {
	name := if unchecked { 'unchecked' } else { 'checked' }
	output := os.join_path(unchecked_read_root, '${name}.c')
	if !os.is_file(output) {
		os.mkdir_all(unchecked_read_root)!
		input := os.join_path(unchecked_read_root, 'read_probe.v')
		os.write_file(input, read_probe_source)!
		flags := if unchecked { ['-d', 'no_bounds_checking'] } else { []string{} }
		read_probe_generate(input, output, flags)
	}
	return os.read_file(output)!
}

fn read_probe_generate(input string, output string, flags []string) {
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	compiler := if shared_v3 != '' { shared_v3 } else { @VEXE }
	// MSVC cannot generate the Linux C requested by these probes.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	compiled := cmdexec.run_in_merged_with_env(compiler, ['-gc', 'none', '-os', 'linux', '-arch',
		'amd64', ...flags, '-o', output, input], '', environment)
	if compiled.exit_code != 0 {
		os.rm(output) or {}
	}
	assert compiled.exit_code == 0, compiled.output
}

fn read_probe_body(generated string, name string) string {
	lines := generated.split_into_lines()
	for i, line in lines {
		// The definition ends with `{`; the prototype ends with `;` and calls do not end with `{`.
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

fn test_unchecked_array_read_uses_the_typed_data_pointer() {
	generated := read_probe_c(true)!
	value := read_probe_body(generated, 'read_value')
	assert !value.contains('array_get('), value
	assert value.contains('double*'), value
	assert value.contains('.data'), value
	// The element type still drives the access, so non-scalar reads stay typed too.
	str := read_probe_body(generated, 'read_string')
	assert !str.contains('array_get('), str
	assert str.contains('string*'), str
}

fn test_checked_array_read_keeps_the_bounds_check() {
	generated := read_probe_c(false)!
	value := read_probe_body(generated, 'read_value')
	assert value.contains('array_get('), value
}

fn test_checked_array_search_exits_on_match_and_reads_in_range() {
	body := read_probe_body(read_probe_c(false)!, 'search_values')
	assert body.count('break;') == 4, body
	assert !body.contains('array_get('), body
	assert body.contains('.data'), body
}

fn read_probe_run(exe string, environment map[string]string) string {
	run := cmdexec.run_in_merged_with_env(exe, [], '', environment)
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_unchecked_array_read_results_are_unchanged() {
	os.mkdir_all(unchecked_read_root)!
	input := os.join_path(unchecked_read_root, 'read_run.v')
	os.write_file(input, read_probe_source)!
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	compiler := if shared_v3 != '' { shared_v3 } else { @VEXE }
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	checked_exe := os.join_path(unchecked_read_root, 'read_run_checked.exe')
	unchecked_exe := os.join_path(unchecked_read_root, 'read_run_unchecked.exe')
	checked_job := spawn cmdexec.run_in_merged_with_env(compiler, ['-o', checked_exe, input],
		'', environment)
	unchecked_build := cmdexec.run_in_merged_with_env(compiler, ['-d', 'no_bounds_checking', '-o',
		unchecked_exe, input], '', environment)
	checked_build := checked_job.wait()
	assert checked_build.exit_code == 0, checked_build.output
	assert unchecked_build.exit_code == 0, unchecked_build.output
	checked := read_probe_run(checked_exe, environment)
	unchecked := read_probe_run(unchecked_exe, environment)
	assert checked == '7.25\ny', checked
	assert unchecked == checked, '${unchecked} != ${checked}'
}
