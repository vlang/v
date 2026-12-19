import os

// A struct literal argument with a borrowed field still frees its new fields
// after a call that does not keep it: as many as the same literal with a string
// literal in place of the borrowed value. The borrowed values keep theirs.
const autofree_partial_struct_arg_source = "struct Func {
	name     string
	features []string
	ids      []int
}

struct Conn {
mut:
	total int
}

fn (mut c Conn) count(f Func) {
	c.total += f.name.len + f.features.len + f.ids.len
}

fn main() {
	mut c := Conn{}
	name := 'n'.repeat(3)
	shared_features := ['s'.repeat(2)]
	eprintln('BEGIN fresh')
	for i in 0 .. 3 {
		c.count(Func{'nnn', ['x'.repeat(i + 1)], [i, i]})
	}
	eprintln('END fresh')
	eprintln('BEGIN partial')
	for i in 0 .. 3 {
		c.count(Func{name, ['x'.repeat(i + 1)], [i, i]})
	}
	eprintln('END partial')
	eprintln('BEGIN ids')
	for i in 0 .. 3 {
		c.count(Func{'aa', []string{}, [i]})
	}
	eprintln('END ids')
	eprintln('BEGIN borrowed')
	for i in 0 .. 3 {
		c.count(Func{'a'.repeat(2), shared_features, [i]})
	}
	eprintln('END borrowed')
	assert name == 'nnn'
	assert shared_features == ['ss']
	assert c.total == 2 * 3 * (3 + 1 + 2) + 3 * (2 + 0 + 1) + 3 * (2 + 1 + 1)
}
"

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_new_fields_of_partly_borrowed_argument() {
	for output in run_traced('autofree_partial_struct_arg', autofree_partial_struct_arg_source) {
		fresh := frees_in(output, 'fresh')
		assert fresh > 0, output
		assert frees_in(output, 'partial') == fresh, output
		ids := frees_in(output, 'ids')
		assert ids > 0, output
		assert frees_in(output, 'borrowed') == ids, output
	}
}
