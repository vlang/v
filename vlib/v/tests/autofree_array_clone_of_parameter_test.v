import os

// `args[0].names.clone()` copies the array and each string in it, so the call does not keep the
// array of `first([b])`. The caller frees it.
const autofree_array_clone_source = "struct Bound {
	text string
	kids []string
	deep [][]string
}

struct Tree {
	parts []Bound
}

struct Keep {
mut:
	kids []string
	all  [][]string
}

fn make(names []string) Bound {
	return Bound{names[0].clone(), names.clone(), [names.clone(), ['q'.repeat(2)]]}
}

fn first(args []Bound) Bound {
	return Bound{args[0].text.clone(), args[0].kids.clone(), args[0].deep.clone()}
}

fn parts(args []Tree) []Bound {
	return args[0].parts.clone()
}

fn (mut k Keep) add(args []Bound) {
	k.kids = args[0].kids.clone()
	k.all << args[0].kids.clone()
	k.all << args[0].kids
}

fn raw(args []Bound) []string {
	return args[0].kids
}

fn mixed(args []Bound, n int) []string {
	if n > 0 {
		return args[0].kids.clone()
	}
	return args[0].kids
}

fn deep(names []string) int {
	b := make(names)
	c := first([b])
	return c.text.len + c.deep[1][0].len + b.kids[1].len
}

fn trees(names []string) int {
	t := Tree{[make(names)]}
	c := parts([t])
	return c[0].text.len + t.parts[0].kids[1].len
}

fn kept(names []string) int {
	b := make(names)
	mut k := Keep{}
	k.add([b])
	k.add([b])
	return k.kids[1].len + k.all[3][1].len + b.kids[0].len
}

fn returned(names []string) int {
	b := make(names)
	x := raw([b])
	y := mixed([b], 1)
	z := mixed([b], 0)
	return x[0].len + y[1].len + z[1].len + b.kids[0].len
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(4)]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += deep(names)
		total += trees(names)
		total += kept(names)
		total += returned(names)
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4
	assert names == ['aaa', 'bbbb']
	assert total == 123
	println('ok')
}
"

fn test_autofree_frees_an_array_literal_argument_whose_elements_are_cloned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_clone_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_clone_source) or { panic(err) }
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
