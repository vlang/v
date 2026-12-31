import os

// `row(n).count` frees the row, because the caller only gets a copy of the number.
const autofree_temporary_number_field_source = "import os

enum Color {
	red
	blue
}

type Count = int

struct Size {
	width f64
	depth i64
}

struct Row {
	name  string
	count int
	alias Count
	color Color
	size  Size
}

fn row(n int) Row {
	return Row{'a'.repeat(n), n, n, .blue, Size{1.5, n}}
}

fn try_row(n int) !Row {
	if n > 90 {
		return error('too big')
	}
	return row(n)
}

fn count(n int) int {
	return row(n).count
}

fn width(n int) f64 {
	return row(n).size.width
}

fn try_count(n int) !int {
	return try_row(n)!.count
}

fn add(a int, b int) int {
	return a + b
}

fn run(n int) int {
	depth := row(n).size.depth
	mut sum := count(n) + int(width(n) * 2) + int(depth)
	sum += try_count(n) or { return 0 }
	sum += add(row(n).count, row(n + 1).alias)
	if row(n).color == .blue && row(n).count > 1 {
		sum++
	}
	return sum
}

fn check(n int) {
	assert run(n) == 5 * n + 5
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
	check(n)
	println('ok')
}
"

fn test_autofree_temporary_number_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_number_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_number_field_source) or { panic(err) }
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
