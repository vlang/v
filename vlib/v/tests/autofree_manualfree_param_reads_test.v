import os

// With -autofree, a new argument is freed when the `@[manualfree]` callee only reads it:
// as a map key, and to store a clone of it.
const autofree_manualfree_param_reads_source = "module main

@[heap]
struct Cache {
mut:
	seen map[string]int
}

@[manualfree]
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

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_manualfree_param_reads() {
	root := os.join_path(os.vtmp_dir(), 'autofree_manualfree_param_reads_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_manualfree_param_reads_source) or { panic(err) }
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
