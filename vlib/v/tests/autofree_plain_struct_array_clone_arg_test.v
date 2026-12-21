import os

// A temporary argument is freed after the call when the callee keeps only a
// clone of its array field, and the array holds structs that own nothing, as
// it is for an array of ints.
const autofree_plain_struct_array_clone_arg_source = "struct T {
	n int
}

struct F {
	name string
	args []T
}

struct G {
	name string
	args []int
}

struct Conn {
mut:
	fs []F
	gs []G
}

fn (mut c Conn) reg(f F) {
	c.fs << F{f.name.clone(), f.args.clone()}
}

fn (mut c Conn) reg_ints(g G) {
	c.gs << G{g.name.clone(), g.args.clone()}
}

fn main() {
	mut c := Conn{}
	eprintln('BEGIN ints')
	for i in 0 .. 3 {
		c.reg_ints(G{'w'.repeat(2), [i, i + 1]})
	}
	eprintln('END ints')
	eprintln('BEGIN structs')
	for i in 0 .. 3 {
		c.reg(F{'w'.repeat(2), [T{i}, T{i + 1}]})
	}
	eprintln('END structs')
	assert c.fs.len == 3
	assert c.fs[2].args[1].n == 3
	assert c.gs[2].args[1] == 3
	assert c.fs[0].name == 'ww'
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

fn test_autofree_frees_argument_kept_as_clone_of_plain_struct_array() {
	for output in run_traced('autofree_plain_struct_array_clone_arg', autofree_plain_struct_array_clone_arg_source) {
		ints := frees_in(output, 'ints')
		assert ints > 0, output
		assert frees_in(output, 'structs') == ints, output
	}
}
