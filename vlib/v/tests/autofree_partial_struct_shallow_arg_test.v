import os

// A struct literal argument whose array fields are new arrays of borrowed
// strings frees those arrays (but not the strings) after a call that does not
// keep it: as much as the same literal with arrays of string literals.
const autofree_partial_struct_shallow_arg_source = "struct Func {
	name     string
	features []string
	names    []string
	count    int
}

struct Registry {
mut:
	names []string
	total int
}

// add keeps only a clone of the name.
fn (mut r Registry) add(f Func) {
	r.names << f.name.clone()
	r.total += f.features.len + f.names.len
}

fn main() {
	mut r := Registry{
		names: []string{cap: 20}
	}
	other := 'o'.repeat(2)
	eprintln('BEGIN literal')
	for i in 0 .. 3 {
		name := 'n'.repeat(i + 1)
		feature := 'F\${i}'
		r.add(Func{name, ['F', 'G'], ['H'], feature.len})
	}
	eprintln('END literal')
	eprintln('BEGIN shallow')
	for i in 0 .. 3 {
		name := 'n'.repeat(i + 1)
		feature := 'F\${i}'
		r.add(Func{name, [feature, other], [name], 1})
	}
	eprintln('END shallow')
	assert other == 'oo'
	assert r.names.len == 6
	assert r.names[5] == 'nnn'
	assert r.total == 6 * 3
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

fn test_autofree_frees_arrays_of_borrowed_strings_in_argument() {
	for output in run_traced('autofree_partial_struct_shallow_arg', autofree_partial_struct_shallow_arg_source) {
		literal := frees_in(output, 'literal')
		assert literal > 0, output
		assert frees_in(output, 'shallow') == literal, output
	}
}
