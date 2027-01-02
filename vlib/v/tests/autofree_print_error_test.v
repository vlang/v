import os

// `println(err)` frees the text of the error.
const autofree_print_error_source = "struct Failure {
	Error
	text string
}

fn (f Failure) msg() string {
	return f.text
}

struct Line {
	Error
	n int
}

fn (l Line) msg() string {
	return 'line \${l.n}'
}

struct Coded {
	Error
	text string
}

fn (c Coded) msg() string {
	return c.text
}

fn (c Coded) code() int {
	return 7
}

fn fail(kind int, n int) !int {
	match kind {
		0 { return Failure{ text: 'failure \${n}' } }
		1 { return Line{ n: n } }
		2 { return Coded{ text: 'coded \${n}' } }
		else { return error_with_code('code \${n}', 4) }
	}
}

fn run(n int) {
	eprintln('BEGIN field')
	fail(0, n) or { println(err) }
	eprintln('END field')
	eprintln('BEGIN built')
	fail(1, n) or { println(err) }
	eprintln('END built')
	eprintln('BEGIN coded')
	fail(2, n) or { println(err) }
	eprintln('END coded')
	eprintln('BEGIN builtin')
	fail(3, n) or { println(err) }
	eprintln('END builtin')
}

fn main() {
	run(3)
	err := IError(Failure{ text: 'kept' })
	assert err.str() == 'kept' && err.str() == 'kept'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_print_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_print_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_print_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field', 'built', 'coded', 'builtin'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
