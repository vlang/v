import os

// A function that returns an error literal, such as `return RowError{...}`, can still return a new
// value, and the caller frees that value.
const autofree_error_literal_result_source = "import os

struct RowError {
	Error
	text string
}

fn (e RowError) msg() string {
	return e.text
}

struct Row {
	name string
}

fn (r Row) title() string {
	return 'row ' + r.name
}

fn row(n int) !Row {
	if n > 90 {
		return RowError{ text: 'row \${n}' }
	}
	return Row{'a'.repeat(n)}
}

fn rows(n int) ![]Row {
	if n > 90 {
		return RowError{ text: 'rows \${n}' }
	}
	return [Row{'b'.repeat(n)}, Row{'c'.repeat(n)}]
}

fn title_length(n int) !int {
	return row(n)!.title().len
}

fn stored_row(stored Row, n int) !Row {
	if n > 90 {
		return RowError{ text: 'stored' }
	}
	return stored
}

fn stored_error(stored RowError, n int) !RowError {
	if n > 90 {
		return error('too big')
	}
	return stored
}

fn text_error(text string) !Row {
	return RowError{ text: text }
}

fn run(n int) int {
	row(n) or {}
	mut sum := title_length(n) or { 0 }
	sum += (row(n) or { return 0 }).name.len
	for r in rows(n) or { return 0 } {
		sum += r.name.len
	}
	return sum
}

fn check_shared(n int) {
	assert run(n) == 4 * n + 4
	stored := Row{'s'.repeat(n)}
	failure := RowError{ text: 'f'.repeat(n) }
	for _ in 0 .. 3 {
		stored_row(stored, n) or {}
		stored_error(failure, n) or {}
		text_error(stored.name) or { eprintln(err) }
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert other.len == 3
		assert stored.name == 's'.repeat(n)
		assert failure.text == 'f'.repeat(n)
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

fn test_autofree_error_literal_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_error_literal_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_error_literal_result_source) or { panic(err) }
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
