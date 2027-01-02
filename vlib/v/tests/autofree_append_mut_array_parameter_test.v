import os

// `dst << src` of a `mut src []string` appends copies of the elements, and frees the whole array
// that held the copies.
const autofree_append_mut_param_source = "struct Row {
	id   string
	tags []string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn append_all(mut dst []Row, mut src []Row) {
	dst << src
}

fn append_guarded(mut dst []string, mut src []string, ok bool) {
	if ok {
		dst << src
	}
}

fn append_self(mut list []string) {
	list << list
}

fn append_to_item(mut groups map[string][]string, mut src []string) {
	groups['a'] << src
	groups['a'] << src
}

fn append_and_return(mut src []Row) []Row {
	mut out := []Row{}
	out << src
	src << out
	return out
}

fn append_numbers(mut dst []int, mut src []int) {
	dst << src
}

fn run() int {
	mut src := [Row{text(`a`, 3), [text(`t`, 2)]}, Row{text(`b`, 2), []}]
	mut dst := [Row{text(`c`, 1), []}]
	append_all(mut dst, mut src)
	out := append_and_return(mut src)
	mut names := [text(`n`, 2), text(`m`, 3)]
	mut all := []string{}
	append_guarded(mut all, mut names, true)
	append_guarded(mut all, mut names, false)
	append_self(mut all)
	mut groups := map[string][]string{}
	append_to_item(mut groups, mut names)
	mut numbers := [1, 2]
	mut sum := [3]
	append_numbers(mut sum, mut numbers)
	return dst.len + out.len + src.len + all.len + groups['a'].len + sum.len + dst[1].tags[0].len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 66
	mut src := [Row{text(`a`, 3), [text(`t`, 2)]}]
	mut dst := []Row{}
	append_all(mut dst, mut src)
	src.clear()
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 2)]
	assert more == ['zzz', 'yy', 'xxx', 'ww']
	assert src.len == 0 && dst[0].id == 'aaa' && dst[0].tags == ['tt']
	mut list := [text(`p`, 2), text(`q`, 1)]
	append_self(mut list)
	assert list == ['pp', 'q', 'pp', 'q']
	println('ok')
}
"

fn test_autofree_frees_the_copy_of_an_appended_mut_parameter() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_mut_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_mut_param_source) or { panic(err) }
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
