import os

// An `or` block frees an error that a function made for it, also if the call that makes the error has
// no arguments, or if a local holds the error before the return.
const autofree_new_error_source = "struct TextError {
	text string
}

fn (e TextError) msg() string {
	return e.text
}

fn (e TextError) code() int {
	return 7
}

struct Keep {
mut:
	last IError = none
}

@[params]
struct Config {
	code int = 5
}

fn make(c Config) IError {
	return error_with_code('a'.repeat(c.code), c.code)
}

fn plain() IError {
	return error('b'.repeat(3))
}

fn typed(n int) IError {
	return TextError{'t'.repeat(n)}
}

fn omitted(n int) !int {
	if n > 0 {
		return make()
	}
	return 0
}

fn no_params(n int) !int {
	if n > 0 {
		return plain()
	}
	return 0
}

fn local(n int) !int {
	if n > 0 {
		e := make(code: n)
		return e
	}
	return 0
}

fn local_typed(n int) !int {
	e := typed(n)
	return e
}

fn kept(n int, mut k Keep) !int {
	e := make(code: n)
	k.last = e
	return e
}

fn returns_kept(k Keep) !int {
	e := k.last
	return e
}

fn last(k Keep) IError {
	return k.last
}

fn forwards_kept(k Keep) !int {
	return last(k)
}

fn run(n int) int {
	mut t := omitted(n) or { err.code() }
	t += no_params(n) or { 2 }
	t += local(n) or { err.code() }
	t += local_typed(n) or { err.code() }
	return t
}

fn main() {
	mut k := Keep{}
	eprintln('BEGIN')
	mut total := 0
	for i in 1 .. 4 {
		total += run(i)
	}
	eprintln('END')
	assert kept(3, mut k) or { err.code() } == 3
	assert omitted(1) or { err.msg().len } == 5 && local_typed(4) or { err.msg().len } == 4
	for _ in 0 .. 2 {
		assert returns_kept(k) or { err.code() } == 3
		assert forwards_kept(k) or { err.code() } == 3
	}
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4 && k.last.msg() == 'aaa'
	assert total == 48
	println('ok')
}
"

fn test_autofree_frees_an_error_from_a_call_without_arguments() {
	root := os.join_path(os.vtmp_dir(), 'autofree_new_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_new_error_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
