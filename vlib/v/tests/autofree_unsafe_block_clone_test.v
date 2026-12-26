import os

// With -autofree, `unsafe { m[key] }.clone()` is a clone of the array or map in the map.
// The clone must not free that value, as `m[key].clone()` does not.
const autofree_unsafe_block_clone_source = "module main

const features = {
	'a': ['x'.repeat(2), 'y'.repeat(2)]
}

fn get_const(key string) []string {
	if key in features {
		return unsafe { features[key] }.clone()
	}
	return []
}

fn get_param(m map[string][]string, key string) []string {
	return unsafe { m[key] }.clone()
}

fn main() {
	assert features['a'].len == 2
	eprintln('BEGIN const')
	for _ in 0 .. 3 {
		a := get_const('a')
		assert a.len == 2 && a[0] == 'xx' && a[1] == 'yy'
		unsafe { a.free() }
	}
	eprintln('END const')
	mut m := map[string][]string{}
	m['b'] = ['p'.repeat(2), 'q'.repeat(2)]
	eprintln('BEGIN param')
	for _ in 0 .. 3 {
		b := get_param(m, 'b')
		assert b.len == 2 && b[0] == 'pp' && b[1] == 'qq'
		unsafe { b.free() }
	}
	eprintln('END param')
	assert m['b'][1] == 'qq'
	mut n := map[string]map[string]string{}
	n['c'] = {
		'k': 'r'.repeat(2)
	}
	eprintln('BEGIN nested')
	for _ in 0 .. 3 {
		c := unsafe { n['c'] }.clone()
		assert c.len == 1 && c['k'] == 'rr'
		unsafe { c.free() }
	}
	eprintln('END nested')
	assert n['c']['k'] == 'rr'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_unsafe_block_clone_keeps_map_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_unsafe_block_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_unsafe_block_clone_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['const', 'param', 'nested'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
