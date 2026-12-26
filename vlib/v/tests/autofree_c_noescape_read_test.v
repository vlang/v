import os

// With -autofree, a temporary argument was not freed after the call when the
// callee passed its buffer to C.memcmp, C.strlen or C.strcmp. Their declarations
// promise `@[noescape]`, so they only read the buffer.
const autofree_c_noescape_read_source = "fn compare(data []u8, key []u8) int {
	n := if data.len < key.len { data.len } else { key.len }
	cmp := unsafe { C.memcmp(data.data, key.data, u32(n)) }
	if cmp != 0 {
		return cmp
	}
	return data.len - key.len
}

fn length(s string) int {
	return int(unsafe { C.strlen(&char(s.str)) })
}

fn same(a string, b string) bool {
	return unsafe { C.strcmp(&char(a.str), &char(b.str)) } == 0
}

fn make_key(i int) []u8 {
	return [u8(i), 1, 2]
}

fn main() {
	data := [u8(1), 1, 2]
	mut total := 0
	eprintln('BEGIN memcmp')
	for i in 0 .. 3 {
		if compare(data, make_key(i)) == 0 {
			total++
		}
	}
	eprintln('END memcmp')
	eprintln('BEGIN strlen')
	for i in 0 .. 3 {
		total += length('ab'.repeat(i + 1))
	}
	eprintln('END strlen')
	eprintln('BEGIN strcmp')
	for i in 0 .. 3 {
		if same('ab'.repeat(i + 1), 'abab') {
			total++
		}
	}
	eprintln('END strcmp')
	assert total == 14
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_c_noescape_read() {
	root := os.join_path(os.vtmp_dir(), 'autofree_c_noescape_read_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_c_noescape_read_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['memcmp', 'strlen', 'strcmp'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
