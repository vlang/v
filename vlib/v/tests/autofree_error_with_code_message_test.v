import os

// With -autofree, the message of `error_with_code(message, code)` is moved into the
// error, as it is for `error(message)`. It must not be freed after the call.
// The program does not free the errors, so the test checks only that there are no more
// frees than allocations.
const autofree_error_with_code_message_source = "module main

fn ierror(code int) IError {
	a := 'a'.repeat(3)
	if code > 0 {
		return error_with_code('\${a}!', code)
	}
	return error('none')
}

fn result(code int) !int {
	b := 'b'.repeat(3)
	if code > 0 {
		return error_with_code('\${b}?', code)
	}
	return 0
}

fn main() {
	eprintln('BEGIN ierror')
	for i in 1 .. 4 {
		e := ierror(i)
		assert e.msg() == 'aaa!' && e.code() == i
	}
	eprintln('END ierror')
	eprintln('BEGIN result')
	for i in 1 .. 4 {
		result(i) or {
			assert err.msg() == 'bbb?' && err.code() == i
			continue
		}
		assert false
	}
	eprintln('END result')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_error_with_code_keeps_message() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_with_code_message_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_error_with_code_message_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['ierror', 'result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') <= allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
