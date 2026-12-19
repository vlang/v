import os

// A method that returns a concatenation of a field of its by-value receiver
// returns a new string. A local holding it is freed, as when the method
// concatenates a literal, and storing it in a map does not clone it: it
// allocates and frees as much as storing a concatenation made in place. Each
// store region uses its own map, so they grow the same way.
const autofree_method_result_fresh_source = "struct Names {
	prefix string
mut:
	names map[string]string
	lits  map[string]string
	locs  map[string]string
	one   string
}

// make returns a new string: a concatenation of a field of the receiver.
fn (f Names) make(i int) string {
	return f.prefix + i.str()
}

fn (f Names) make_lit(i int) string {
	return 'qq' + i.str()
}

fn (f Names) local_lit(i int) int {
	s := f.make_lit(i)
	return s.len
}

fn (f Names) local(i int) int {
	s := f.make(i)
	return s.len
}

fn (mut f Names) store(i int) {
	f.names['m\${i}'] = f.make(i)
}

fn (mut f Names) store_lit(i int) {
	f.lits['m\${i}'] = f.make_lit(i)
}

// store_local stores a concatenation made in place, with no call.
fn (mut f Names) store_local(i int) {
	s := f.prefix + i.str()
	f.locs['m\${i}'] = s
}

fn (mut f Names) set_one(i int) {
	f.one = f.make(i)
}

fn main() {
	mut f := Names{
		prefix: 'q'.repeat(2)
	}
	mut n := 0
	eprintln('BEGIN local_lit')
	for i in 0 .. 3 {
		n += f.local_lit(i)
	}
	eprintln('END local_lit')
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		n += f.local(i)
	}
	eprintln('END local')
	eprintln('BEGIN store_lit')
	for i in 0 .. 3 {
		f.store_lit(i)
	}
	eprintln('END store_lit')
	eprintln('BEGIN store_local')
	for i in 0 .. 3 {
		f.store_local(i)
	}
	eprintln('END store_local')
	eprintln('BEGIN store')
	for i in 0 .. 3 {
		f.store(i)
	}
	eprintln('END store')
	f.set_one(7)
	assert n == 18
	assert f.names['m2'] == 'qq2'
	assert f.lits['m1'] == 'qq1'
	assert f.locs['m0'] == 'qq0'
	assert f.one == 'qq7'
	assert f.prefix == 'qq'
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn allocs_in(output string, name string) int {
	return region(output, name).split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan')).len
}

fn frees_in(output string, name string) int {
	return region(output, name).count('free ptr:')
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
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_method_result_is_fresh() {
	for output in run_traced('autofree_method_result_fresh', autofree_method_result_fresh_source) {
		local_lit := frees_in(output, 'local_lit')
		assert local_lit > 0, output
		assert frees_in(output, 'local') == local_lit, output
		store_local := allocs_in(output, 'store_local')
		assert store_local > 0, output
		for name in ['store', 'store_lit'] {
			assert allocs_in(output, name) == store_local, '${name}: ${output}'
			assert frees_in(output, name) == frees_in(output, 'store_local'), '${name}: ${output}'
		}
	}
}
