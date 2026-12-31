import os

// A slice of a fixed array has its own buffer, but the elements still belong to the fixed array.
// With -autofree, the caller frees the buffer of a slice that is an argument.
const autofree_fixed_array_slice_argument_source = "const prefix = [u8(1), 2, 3, 4]!
const words = [`a`, `b`, `c`]!

struct Writer {
mut:
	n    int
	kept []string
}

fn (mut w Writer) put(data []u8) {
	w.n += data.len
}

fn (mut w Writer) keep(names []string) {
	w.kept = names
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn letters(names []string) int {
	mut n := 0
	for name in names {
		n += name.len
	}
	return n
}

fn small(data []u8) !int {
	if data.len > 2 {
		return error('too long')
	}
	return data.len
}

fn count[T](list []T) int {
	return list.len
}

fn run() int {
	mut names := [3]string{}
	for i in 0 .. 3 {
		names[i] = text(words[i], i + 2)
	}
	mut w := Writer{}
	w.put(prefix[..])
	w.put(prefix[1..3])
	w.keep(names[1..])
	mut n := w.n + letters(names[..]) + letters(names[..2]) + count(names[..]) + count(prefix[2..])
	n += small(prefix[..]) or { 7 }
	n += small(prefix[..2]) or { 7 }
	assert names[1] == 'bbb' && w.kept == ['bbb', 'cccc']
	return n
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 102
	println('ok')
}
"

fn test_autofree_frees_a_fixed_array_slice_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fixed_array_slice_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fixed_array_slice_argument_source) or { panic(err) }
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
