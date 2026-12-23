import os

// With -autofree, a loop over an array or a map of a struct with its own free() (that only
// frees its own fields) copies each value before the body uses it, and frees the copy after
// each pass. The value in the container is not freed.
const autofree_loop_value_with_free_source = "module main

struct Val {
	s string
}

@[unsafe]
fn (v &Val) free() {
	unsafe { v.s.free() }
}

struct Data {
mut:
	keys   []string
	values []Val
}

fn from_map(m map[string]Val) Data {
	mut d := Data{}
	for k, v in m {
		d.keys << k
		d.values << v
	}
	return d
}

fn from_array(a []Val) []Val {
	mut out := []Val{}
	for v in a {
		out << v
	}
	return out
}

fn total(a []Val, m map[string]Val) int {
	mut n := 0
	for v in a {
		n += v.s.len
	}
	for _, v in m {
		n += v.s.len
	}
	return n
}

fn run(l string) {
	list := [Val{l.repeat(2)}, Val{l.repeat(3)}]
	m := {
		'a': Val{l.repeat(4)}
	}
	eprintln('BEGIN loop')
	for _ in 0 .. 2 {
		d := from_map(m)
		copies := from_array(list)
		assert d.values.len == 1 && copies.len == 2 && total(list, m) == 18
	}
	eprintln('END loop')
	d := from_map(m)
	copies := from_array(list)
	churn := ['q'.repeat(6), 'r'.repeat(9), 's'.repeat(12)]
	assert d.values[0].s == 'abababab' && copies[1].s == 'ababab' && churn.len == 3
	assert list[0].s == 'abab' && list[1].s == 'ababab' && m['a'].s == 'abababab'
}

fn main() {
	run('ab'.repeat(1))
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_loop_value_with_free() {
	root := os.join_path(os.vtmp_dir(), 'autofree_loop_value_with_free_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_loop_value_with_free_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
