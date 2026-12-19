import os

// A callee that keeps only a clone of an array parameter of scalars does not
// keep the argument, so the argument is freed after the call. `dup` frees both
// arrays: the argument and the clone it returns.
const autofree_array_param_clone_source = 'struct Obj {
	key   []u8
	names []string
}

fn dup(key []u8) []u8 {
	return key.clone()
}

fn new_obj(key []u8, names []string) Obj {
	return Obj{key.clone(), names.clone()}
}

fn make(n int) []u8 {
	return []u8{len: n}
}

fn dup_len(n int) int {
	d := dup(make(n))
	return d.len
}

fn main() {
	eprintln("BEGIN dup")
	assert dup_len(3) == 3
	eprintln("END dup")
	obj := new_obj(make(4), ["a".repeat(2), "b".repeat(3)])
	assert obj.key.len == 4
	assert obj.names == ["aa", "bbb"]
}
'

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_array_arg_kept_as_clone() {
	for output in run_traced('autofree_array_param_clone', autofree_array_param_clone_source) {
		assert frees_in(output, 'dup') == 2, output
	}
}
