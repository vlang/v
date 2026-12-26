import os

// With -autofree, `vmemcpy`, `vmemmove` and `vmemcmp` only read the buffer of a parameter
// that they get as their source, so the caller can free a temporary argument.
const autofree_memory_function_argument_source = "import os

struct Key {
	data []u8
	name string
}

fn hash_text(s string) u64 {
	mut h := u64(17)
	mut i := 0
	for i + 8 <= s.len {
		mut word := u64(0)
		unsafe { vmemcpy(&word, s.str + i, 8) }
		h = h * 31 + word
		i += 8
	}
	for i < s.len {
		h = h * 31 + s[i]
		i++
	}
	return h
}

fn first_word(b []u8) u32 {
	mut word := u32(0)
	unsafe { vmemmove(&word, b.data, 4) }
	return word
}

fn same_start(key Key, b []u8, n int) bool {
	return unsafe { vmemcmp(key.data.data, &u8(b.data) + 1, n) == 0 }
}

fn copy_names(names []string) []string {
	mut out := []string{len: names.len}
	unsafe { vmemcpy(out.data, names.data, names.len * int(sizeof(string))) }
	return out.map(it + '.')
}

fn main() {
	n := os.args.len + 20
	mut sum := u64(0)
	eprintln('BEGIN text')
	for _ in 0 .. 3 {
		sum += hash_text('x'.repeat(n))
	}
	eprintln('END text')
	eprintln('BEGIN bytes')
	for _ in 0 .. 3 {
		sum += first_word([]u8{len: n, init: 7})
		assert same_start(Key{[]u8{len: n, init: 7}, 'k'.repeat(n)}, []u8{len: n + 1, init: 7}, n)
	}
	eprintln('END bytes')
	names := copy_names(['a'.repeat(n), 'b'.repeat(n)])
	assert names[0].len == n + 1 && names[1][n - 1] == `b`
	assert sum > 0
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_memory_function_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_memory_function_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_memory_function_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['text', 'bytes'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
