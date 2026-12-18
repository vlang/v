import os

// The array from `make(n)!` or `make(n)?` is an argument that the callee only
// reads, so it is freed after the call, like the argument `make_plain(n)`.
const autofree_bang_call_arg_source = 'fn size(value []u8) int {
	return value.len
}

fn make(n int) ![]u8 {
	return []u8{len: n}
}

fn make_plain(n int) []u8 {
	return []u8{len: n}
}

fn make_opt(n int) ?[]u8 {
	return []u8{len: n}
}

fn bad(n int) ![]u8 {
	if n < 0 {
		return error("negative")
	}
	return []u8{len: n}
}

fn try_size(n int) !int {
	return size(bad(n)!)
}

fn opt_size(n int) ?int {
	return size(make_opt(n)?)
}

fn main() {
	eprintln("BEGIN plain")
	assert size(make_plain(5)) == 5
	eprintln("END plain")
	eprintln("BEGIN bang")
	assert size(make(5)!) == 5
	eprintln("END bang")
	eprintln("BEGIN option")
	assert opt_size(4)? == 4
	eprintln("END option")
	eprintln("BEGIN propagated")
	assert try_size(3)! == 3
	eprintln("END propagated")
	if _ := try_size(-1) {
		assert false
	}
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

fn test_autofree_frees_unwrapped_call_arg() {
	for output in run_traced('autofree_bang_call_arg', autofree_bang_call_arg_source) {
		plain := frees_in(output, 'plain')
		assert plain > 0, output
		for name in ['bang', 'option', 'propagated'] {
			assert frees_in(output, name) == plain, '${name}: ${output}'
		}
	}
}
