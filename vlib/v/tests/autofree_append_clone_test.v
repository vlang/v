import os

// With -autofree, `out << b.clone()` frees the buffer of the copy after the append. So does an
// append of the result of a function that returns a `clone()`.
const autofree_append_clone_source = "import os

fn lit(n int) []u8 {
	return [u8(n), 2, 3]
}

fn cl(b []u8) []u8 {
	return b[1..].clone()
}

fn cl2(b []u8) []u8 {
	return b.clone()
}

fn clr(b []u8) ![]u8 {
	return b.clone()
}

fn clr2(b []u8) ![]u8 {
	if b.len == 0 {
		return error('empty')
	}
	return b[1..].clone()
}

fn loc(b []u8) []u8 {
	mut o := []u8{cap: b.len}
	for x in b {
		o << x
	}
	return o
}

// The strings move to the destination, so only the buffer of the copy is freed.
fn print_names(b []u8) {
	names := ['a'.repeat(b.len), 'b'.repeat(b.len)]
	mut out := []string{cap: 4}
	out << names.clone()
	out << names.clone()
	assert out.len == 4 && out[3] == names[1] && out[0] == names[0]
}

fn run(name string, b []u8) ! {
	mut out := []u8{cap: 400}
	eprintln('BEGIN \${name}')
	match name {
		'lit' { out << lit(3) }
		'cl' { out << cl(b) }
		'cl2' { out << cl2(b) }
		'clr' { out << clr(b)! }
		'clr2' { out << clr2(b)! }
		'loc' { out << loc(b) }
		'direct' { out << b.clone() }
		'slice' { out << b[1..].clone() }
		'names' { print_names(b) }
		else {}
	}
	eprintln('END \${name}')
	assert name in ['names', 'lit'] || out.len + 1 >= b.len
}

fn main() {
	b := []u8{len: os.args.len + 20}
	for n in ['lit', 'cl', 'cl2', 'clr', 'clr2', 'loc', 'direct', 'slice', 'names'] {
		run(n, b)!
	}
	assert b.len == os.args.len + 20
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_append_clone() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_clone_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['lit', 'cl', 'cl2', 'clr', 'clr2', 'loc', 'direct', 'slice', 'names'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
