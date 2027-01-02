import os

// A failure return frees the locals of its own scope, also after `load()!.names().map(..)`.
const autofree_propagation_before_map_source = "struct List {
	items []string
}

fn load(name string, fails bool) !List {
	if fails {
		return error('load failed')
	}
	return List{[name]}
}

fn (l List) names() []string {
	return l.items
}

fn count(n int) !int {
	if n == 2 {
		return error('count failed')
	}
	return n
}

fn run(name string, n int) !int {
	mut found := []string{}
	if name != 'zz' {
		derived := name + '!'
		found = load(derived, n == 1)!.names().map(it + 'x')
	}
	last := name + '?'
	return found[0].len + last.len + count(n)!
}

fn stop(n int) !int {
	first := 'a'.repeat(n)
	if n > 90 {
		lengths := load(first, false)!.names().map(it.len)
		return lengths[0]
	}
	last := first + '?'
	return count(n)! + last.len
}

fn main() {
	for _ in 0 .. 3 {
		assert run('name', 0)! == 11
		run('name', 1) or { assert err.msg() == 'load failed' }
		run('name', 2) or { assert err.msg() == 'count failed' }
		assert run('name', 3)! == 14
	}
	eprintln('BEGIN stop')
	assert stop(3) or { 0 } == 7
	eprintln('END stop')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_propagation_before_map() {
	root := os.join_path(os.vtmp_dir(), 'autofree_propagation_before_map_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_propagation_before_map_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['stop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
