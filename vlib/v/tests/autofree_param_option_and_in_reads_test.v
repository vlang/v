import os

// With -autofree, an argument is freed after the call when the callee only checks an
// option field of its parameter with `== none`, checks whether a string is in an array
// field of it with `in`, or names the value of an option field with `or` and only reads
// that value. A callee that returns that value keeps it.
const autofree_param_option_and_in_reads_source = "module main

struct Col {
	name string
	keys []string
	dflt ?string
}

fn (c &Col) free() {
	unsafe {
		c.name.free()
		c.keys.free()
		if d := c.dflt {
			d.free()
		}
	}
}

fn new_col(s string) Col {
	return Col{
		name: s.clone()
		keys: ['k']
		dflt: none
	}
}

fn new_col_default(s string) Col {
	return Col{
		name: s.clone()
		keys: ['k']
		dflt: s.clone()
	}
}

fn has_default(c Col) int {
	if c.dflt == none {
		return 1
	}
	return 2
}

fn has_key(c Col) int {
	if 'k' in c.keys {
		return 1
	}
	return 2
}

fn default_len(c Col) int {
	d := c.dflt or { return 1 }
	return d.len
}

fn default_of(c Col) string {
	d := c.dflt or { return '' }
	return d
}

fn main() {
	mut total := 0
	eprintln('BEGIN none')
	for i in 0 .. 3 {
		total += has_default(new_col('ab'.repeat(i + 1)))
	}
	eprintln('END none')
	eprintln('BEGIN in')
	for i in 0 .. 3 {
		total += has_key(new_col('ab'.repeat(i + 1)))
	}
	eprintln('END in')
	eprintln('BEGIN or')
	for i in 0 .. 3 {
		total += default_len(new_col_default('ab'.repeat(i + 1)))
	}
	eprintln('END or')
	eprintln('BEGIN returned')
	for i in 0 .. 3 {
		d := default_of(new_col_default('ab'.repeat(i + 1)))
		assert d == 'ab'.repeat(i + 1)
		total += d.len
	}
	eprintln('END returned')
	assert total == 30
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_param_option_and_in_reads() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_option_and_in_reads_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_option_and_in_reads_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['none', 'in', 'or'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
