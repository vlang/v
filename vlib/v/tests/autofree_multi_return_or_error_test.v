import os

// An or block that gives several values frees the error of the call.
const autofree_multi_return_or_error_source = "fn pair(count int) !(int, int) {
	if count > 0 {
		return error('failed')
	}
	return 1, 2
}

fn use_values() {
	first, second := pair(1) or { -1, 0 }
	assert first == -1 && second == 0
	third, fourth := pair(0) or { -1, 0 }
	assert third == 1 && fourth == 2
}

fn use_err() {
	mut length := 0
	first, second := pair(1) or {
		length = err.msg().len
		length, 4
	}
	assert first == 6 && second == 4 && length == 6
}

fn use_loop() {
	mut total := 0
	for i in 0 .. 3 {
		first, second := pair(i) or {
			if i == 1 {
				continue
			}
			5, 6
		}
		total += first + second
	}
	assert total == 14
}

fn main() {
	eprintln('BEGIN values')
	use_values()
	eprintln('END values')
	eprintln('BEGIN err')
	use_err()
	eprintln('END err')
	eprintln('BEGIN loop')
	use_loop()
	eprintln('END loop')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_multi_return_or_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_return_or_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_multi_return_or_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['values', 'err', 'loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
