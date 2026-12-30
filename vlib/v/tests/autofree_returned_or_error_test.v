import os

// A function can also read or copy the `err` that it returns from an `or` block.
const autofree_returned_or_error_source = "struct Failure {
	Error
	text string
}

fn (f Failure) msg() string {
	return f.text
}

struct Reader {
mut:
	last IError = none
	all  []IError
}

fn fail(n int) !int {
	return Failure{
		text: 'failure \${n}'
	}
}

fn printed(n int) !int {
	return fail(n) or {
		if n > 90 {
			println(err)
		}
		return err
	}
}

fn formatted(n int) !int {
	return fail(n) or {
		eprintln('failed: \${err}')
		return err
	}
}

fn size(err IError) int {
	return if err is Failure { 9 } else { 0 }
}

fn passed(n int) !int {
	return fail(n) or {
		assert size(err) == 9
		return err
	}
}

fn (mut r Reader) stored(n int) !int {
	return fail(n) or {
		r.last = err
		return err
	}
}

fn run(n int) {
	eprintln('BEGIN printed')
	printed(n) or { eprintln('x') }
	eprintln('END printed')
	eprintln('BEGIN formatted')
	formatted(n) or { eprintln('x') }
	eprintln('END formatted')
	eprintln('BEGIN passed')
	passed(n) or { eprintln('x') }
	eprintln('END passed')
}

fn main() {
	run(3)
	mut r := Reader{}
	for n in 0 .. 3 {
		r.stored(n) or {
			assert err.msg() == 'failure \${n}'
		}
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(9), 'y'.repeat(9)]
		assert other.len == 2 && r.last.msg() == 'failure \${n}'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_or_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_or_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_or_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['printed', 'passed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
