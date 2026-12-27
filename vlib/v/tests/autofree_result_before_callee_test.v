import os

// `joined` is declared before `parts`, which gives it a new array. The caller of `joined` frees
// the whole array, not only the elements that `joined` adds, in each order of the declarations.
const autofree_result_before_callee_source = "fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

struct Box {
	kept []string
}

fn (b &Box) shared() []string {
	return b.kept
}

fn joined(s string) []string {
	mut list, n := parts(s)
	list << text(`j`, n)
	return list
}

// Only one of these results is new.
fn mixed(b &Box, s string, new bool) []string {
	if new {
		return joined(s)
	}
	return b.shared()
}

fn parts(s string) ([]string, int) {
	mut list := []string{}
	list << s + '!'
	return list, s.len
}

fn run() int {
	s := text(`s`, 3)
	list := joined(s)
	return list.len + list[1].len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 15
	b := Box{
		kept: [text(`k`, 3)]
	}
	{
		first := mixed(b, 'x', false)
		second := mixed(b, 'x', true)
		assert first.len == 1 && second.len == 2
	}
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 5)]
	assert more == ['zzz', 'yy', 'xxx', 'wwwww']
	assert b.kept == ['kkk']
	println('ok')
}
"

fn test_autofree_frees_the_result_of_a_function_before_its_callee() {
	root := os.join_path(os.vtmp_dir(), 'autofree_result_before_callee_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_result_before_callee_source) or { panic(err) }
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
