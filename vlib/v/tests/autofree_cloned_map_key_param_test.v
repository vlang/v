import os

// With -autofree, a new argument is freed when the callee only stores a clone of it as a
// map key (`m[key.clone()] = x`).
const autofree_cloned_map_key_param_source = "module main

@[heap]
struct Cache {
mut:
	seen map[string]int
}

fn (mut c Cache) remember(key string) int {
	if n := c.seen[key] {
		return n
	}
	c.seen[key.clone()] = key.len
	return key.len
}

fn main() {
	mut c := &Cache{}
	for i in 0 .. 3 {
		c.remember('k'.repeat(i + 20))
	}
	eprintln('BEGIN key')
	for i in 0 .. 3 {
		n := c.remember('k'.repeat(i + 20))
		assert n == i + 20
	}
	eprintln('END key')
	assert c.seen.len == 3
	println('ok')
}
"

// The `or` block of the map read gives the parameter itself. The caller frees its new
// argument, so the result, or the map that stores it, needs its own copy.
const autofree_map_or_param_source = "module main

struct Cache {
mut:
	vals map[string]string
}

fn (c &Cache) get_plain(key string) string {
	return c.vals[key] or { key }
}

fn (c &Cache) get_cloned(key string) string {
	return c.vals[key.clone()] or { key }
}

fn (mut c Cache) add_plain(key string) {
	c.vals[key] = c.vals[key + 'x'] or { key }
}

fn (mut c Cache) add_cloned(key string) {
	c.vals[key.clone()] = c.vals[key + 'x'] or { key }
}

// reuse takes the memory of strings that were just freed, and overwrites it.
fn reuse(n int) {
	mut kept := []string{}
	for _ in 0 .. 8 {
		kept << 'z'.repeat(n)
	}
	assert kept.len == 8
}

fn check_vals(vals map[string]string) {
	assert vals.len == 3
	for i in 0 .. 3 {
		expected := 's'.repeat(i + 20)
		assert vals[expected] == expected
	}
}

fn main() {
	c := Cache{}
	for i in 0 .. 3 {
		value := c.get_plain('s'.repeat(i + 20))
		reuse(i + 20)
		assert value == 's'.repeat(i + 20)
	}
	for i in 0 .. 3 {
		value := c.get_cloned('s'.repeat(i + 20))
		reuse(i + 20)
		assert value == 's'.repeat(i + 20)
	}
	mut plain := Cache{}
	mut cloned := Cache{}
	for i in 0 .. 3 {
		plain.add_plain('s'.repeat(i + 20))
		reuse(i + 20)
		cloned.add_cloned('s'.repeat(i + 20))
		reuse(i + 20)
	}
	check_vals(plain.vals)
	check_vals(cloned.vals)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_cloned_map_key_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_cloned_map_key_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_cloned_map_key_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['key'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_map_or_block_yields_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_or_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_or_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
