// vtest ownership
import os

const map_call_container_fixture = r"@[has_globals]
module main

__global (
	calls      = 0
	global_map = {
		'a': 1
		'b': 2
	}
)

fn make_map() map[string]int {
	calls++
	return {
		'a': 1
		'b': 2
	}
}

fn borrowed_map() map[string]int {
	calls++
	return global_map
}

fn make_string_map() map[string]string {
	calls++
	return {
		'a': 'x'
		'b': 'y'
	}
}

fn main() {
	mut sum := 0
	for _, v in make_map() {
		sum += v
	}
	assert calls == 1
	assert sum == 3
	for k, v in borrowed_map() {
		sum += v + k.len
	}
	assert calls == 2
	assert sum == 8
	assert global_map.len == 2
	mut joined := ''
	for k, v in make_string_map() {
		joined += k + v
	}
	assert calls == 3
	assert joined.len == 4
	println('ok')
}
"

fn test_for_in_map_call_container_is_evaluated_once() {
	root := os.join_path(os.vtmp_dir(), 'for_in_map_call_container_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, map_call_container_fixture) or { panic(err) }
	for flags in [[]string{}, ['-ownership'], ['-autofree']] {
		tag := if flags.len == 0 { 'default' } else { flags.join('_').replace('-', '') }
		program := os.join_path(root, 'main_${tag}')
		compiled := os.exec([@VEXE, '-nocache', ...flags, '-o', program, source])
		assert compiled.exit_code == 0, '${flags}: ${compiled.output}'
		run := os.exec([program])
		assert run.exit_code == 0, '${flags}: ${run.output}'
		assert run.output.trim_space() == 'ok', '${flags}: ${run.output}'
	}
}
