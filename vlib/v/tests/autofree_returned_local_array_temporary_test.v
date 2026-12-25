import os

// With -autofree, a function can build an array of strings or structs in a local variable and
// return it. If the caller uses the result without a variable, such as `src.copies().len`, the
// array and its elements are freed.
const autofree_returned_local_array_temporary_source = "module main

struct Id {
	name string
}

struct Src {
	ids   []Id
	names []string
}

struct Keep {
mut:
	names []string
}

fn (s Src) copies() []Id {
	mut out := []Id{}
	for id in s.ids {
		out << Id{id.name.clone()}
	}
	return out
}

fn (s Src) clones() []string {
	mut out := []string{}
	for name in s.names {
		if name.len > 1 {
			out << name.clone()
		}
	}
	return out
}

fn (s Src) plain() []string {
	mut out := []string{}
	for name in s.names {
		out << name
	}
	return out
}

fn (s Src) view() []string {
	mut out := []string{}
	out << s.names
	return out
}

fn (mut k Keep) build(l string) []string {
	mut out := []string{}
	out << l.repeat(2)
	k.names = out
	return out
}

fn run(l string) {
	src := Src{[Id{l.repeat(2)}, Id{l.repeat(3)}], [l.repeat(2), l.repeat(3)]}
	eprintln('BEGIN structs')
	for _ in 0 .. 2 {
		n := src.copies().len
		assert n == 2
	}
	eprintln('END structs')
	eprintln('BEGIN strings')
	for _ in 0 .. 2 {
		n := src.clones().len
		assert n == 2
	}
	eprintln('END strings')
	// These results can share strings with another owner.
	mut k := Keep{}
	for _ in 0 .. 2 {
		n := src.plain().len + src.view().len + k.build(l).len
		assert n == 5
	}
	churn := ['q'.repeat(6), 'r'.repeat(6), 's'.repeat(9), 't'.repeat(9)]
	assert src.names == ['abcabc', 'abcabcabc'] && k.names == ['abcabc']
	assert src.ids[0].name == 'abcabc' && src.ids[1].name == 'abcabcabc' && churn.len == 4
	assert src.copies()[1].name == 'abcabcabc' && src.clones()[0] == 'abcabc'
}

fn main() {
	run('abc')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_local_array_temporary() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_local_array_temporary_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_local_array_temporary_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['structs', 'strings'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
