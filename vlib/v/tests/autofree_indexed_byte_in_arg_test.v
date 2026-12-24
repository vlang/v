import os

// With -autofree, the caller frees a string argument when the function only compares its bytes
// with `in`.
const autofree_indexed_byte_in_arg_source = "import os

struct L {
	text string
}

fn is_hex(s string) bool {
	return s.len > 1 && s[0] == `0` && s[1] in [`x`, `X`]
}

fn (l &L) a(i int) bool {
	return i + 1 < l.text.len && is_hex(l.text[i..i + 2])
}

fn c(n int) bool {
	return is_hex('0x'.repeat(n))
}

fn main() {
	l := L{'0x1'.repeat(os.args.len + 3)}
	mut t := 0
	eprintln('BEGIN hexslice')
	for i in 0 .. 3 { if l.a(i) { t++ } }
	eprintln('END hexslice')
	eprintln('BEGIN hexcall')
	for i in 0 .. 3 { if c(i + 1) { t++ } }
	eprintln('END hexcall')
	assert t == 4
	assert l.text.starts_with('0x1')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_indexed_byte_in_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_indexed_byte_in_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_indexed_byte_in_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['hexslice', 'hexcall'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
