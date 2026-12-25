import os

// With -autofree, an array parameter still belongs to the caller. A function that appends it
// to another array stores copies of its elements.
const autofree_append_array_param_source = "module main

struct Val {
	s string
}

struct Row {
	names []string
}

struct Store {
mut:
	names []string
}

fn returned(held []string) []string {
	mut out := ['a'.repeat(2)]
	out << held
	return out
}

fn from_field(r Row) []string {
	mut out := []string{}
	out << r.names
	return out
}

fn from_slice(vals []Val) []Val {
	mut out := []Val{}
	out << vals[1..]
	return out
}

fn (mut s Store) add(held []string) {
	s.names << held
}

fn run(n int) ! {
	eprintln('BEGIN returned')
	for _ in 0 .. 2 {
		held := ['h\${n}']
		r := returned(held)
		assert r == ['aa', 'h3'] && held == ['h3']
	}
	eprintln('END returned')
	eprintln('BEGIN field')
	for _ in 0 .. 2 {
		row := Row{['h\${n}']}
		r := from_field(row)
		assert r == ['h3'] && row.names == ['h3']
	}
	eprintln('END field')
	eprintln('BEGIN slice')
	for _ in 0 .. 2 {
		vals := [Val{'h\${n}'}, Val{'i\${n}'}]
		r := from_slice(vals)
		assert r[0].s == 'i3' && vals[1].s == 'i3'
	}
	eprintln('END slice')
	eprintln('BEGIN stored')
	for _ in 0 .. 2 {
		held := ['h\${n}']
		mut s := Store{}
		s.add(held)
		assert s.names == ['h3'] && held == ['h3']
	}
	eprintln('END stored')
}

fn main() {
	run(3)!
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_append_array_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_array_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_array_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field', 'stored'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
