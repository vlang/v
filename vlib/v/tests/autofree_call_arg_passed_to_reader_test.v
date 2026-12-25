import os

// With -autofree, a call result that is an argument of another call is freed
// after that call, when the callee only reads its parameter. A callee that
// passes its parameter on to println, or to strings.Builder.write_string, only
// reads it too.
const autofree_call_arg_passed_to_reader_source = "module main

import strings

fn tag(n int) string {
	return 'x'.repeat(n)
}

fn show(s string) int {
	println(s)
	return s.len
}

fn show_result(s string) !int {
	println(s)
	return s.len
}

fn write(mut sb strings.Builder, s string) {
	sb.write_string(s)
}

fn main() {
	eprintln('BEGIN print')
	for _ in 0 .. 3 {
		a := show(tag(3))
		assert a == 3
		show(tag(4))
	}
	eprintln('END print')
	eprintln('BEGIN result')
	for _ in 0 .. 3 {
		b := show_result(tag(5)) or { 0 }
		assert b == 5
	}
	eprintln('END result')
	mut sb := strings.new_builder(100)
	eprintln('BEGIN builder')
	for _ in 0 .. 3 {
		write(mut sb, tag(2))
	}
	eprintln('END builder')
	assert sb.len == 6
	unsafe { sb.free() }
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_call_arg_passed_to_reader() {
	root := os.join_path(os.vtmp_dir(), 'autofree_call_arg_passed_to_reader_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_call_arg_passed_to_reader_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['print', 'result', 'builder'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
