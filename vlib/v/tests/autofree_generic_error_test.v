import os

// An error of a generic function is freed by `f() or { ... }`, if all of its errors are new.
const autofree_generic_error_source = "import os

struct Checker {
	limit int
}

fn check(i int) !int {
	if i > 0 {
		return error('failed at \${i}')
	}
	return i
}

fn convert[T](value T, i int) !int {
	return check(i + int(value))!
}

fn forward[T](value T, i int) !int {
	convert(value, i) or { return err }
	return 0
}

fn (c Checker) test[T](value T, i int) !int {
	if i > c.limit {
		return error('limit \${i}')
	}
	return int(value)
}

fn apply(f fn (int) !int, i int) !int {
	return f(i)!
}

fn fail_with(text string) !int {
	return error(text)
}

fn fail_generic[T](value T, text string) !int {
	fail_with(text)!
	return int(value)
}

// The parameter has the name of a function that only returns new errors.
fn call_check[T](value T, check fn (string) !int, text string) !int {
	check(text)!
	return int(value)
}

fn error_param[T](_ T, text string) !int {
	return error(text)
}

fn error_text[T](value T, _ int) !int {
	return error('\${value}')
}

fn return_error[T](value T, _ string) !int {
	return value
}

fn run(n int) int {
	mut sum := convert(2, n) or { 1 }
	sum += forward(3, n) or { 2 }
	sum += Checker{1}.test(4, n) or { 3 }
	sum += apply(check, n) or { 4 }
	return sum
}

// These errors have the text of another value, so nothing frees them.
fn check_shared(n int) {
	assert run(n) == 10
	text := 't'.repeat(n)
	stored := error('s'.repeat(n))
	for _ in 0 .. 3 {
		a := fail_generic(1, text) or {
			eprintln(err)
			2
		}
		b := call_check(1, fail_with, text) or {
			eprintln(err)
			3
		}
		c := return_error(stored, text) or {
			eprintln(err)
			4
		}
		d := error_param(1, text) or {
			eprintln(err)
			5
		}
		e := error_text(text, 1) or {
			eprintln(err)
			6
		}
		assert d + e == 11
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert a + b + c == 9 && other.len == 3
		assert text == 't'.repeat(n)
		assert stored.msg() == 's'.repeat(n)
	}
}

fn main() {
	n := os.args.len + 3
	run(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += run(n)
	}
	eprintln('END')
	assert sum == 3 * run(n)
	check_shared(n)
	println('ok')
}
"

fn test_autofree_generic_error() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_error_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_error_source) or { panic(err) }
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
