import os

// With -autofree, a map key that is the result of `bytestr()`, as in
// `m[msg[..end].bytestr()] = value`, is freed after `map__set` copies it.
const autofree_map_key_bytestr_source = "module main

struct Client {
mut:
	params map[string]string
}

fn (mut c Client) read(msg []u8) {
	end := 3
	c.params[msg[..end].bytestr()] = msg[end + 1..msg.len - 1].bytestr()
}

fn main() {
	mut c := Client{}
	m1 := 'abc=def!'.bytes()
	m2 := 'xyz=uvw!'.bytes()
	eprintln('BEGIN key')
	c.read(m1)
	c.read(m2)
	n := c.params.len
	unsafe { c.params.free() }
	eprintln('END key')
	assert n == 2
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_map_key_bytestr() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_key_bytestr_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_key_bytestr_source) or { panic(err) }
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
