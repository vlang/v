import os

// With -autofree, an array literal with a cast element, such as `[u8(n)]`, is freed after the
// call that it is an argument of.
const autofree_cast_array_literal_arg_source = "import os

enum Color {
	red
	green
}

struct Page {
	key []u8
}

fn new_page(k []u8) Page {
	return Page{
		key: k.clone()
	}
}

fn total(k []u8) int {
	return k.len
}

fn runes(k []rune) int {
	return k.len
}

fn colors(k []Color) int {
	return k.len
}

fn keep(k []u8) []u8 {
	return k
}

fn main() {
	n := os.args.len
	mut sum := 0
	eprintln('BEGIN casts')
	for _ in 0 .. 3 {
		sum += total([u8(n), 2])
		sum += runes([rune(n)])
		sum += unsafe { colors([Color(n)]) }
		pages := [new_page([u8(n)])]
		sum += pages.len
		page := new_page([u8(n), u8(2)])
		sum += page.key.len
		kept := keep([u8(n)])
		sum += kept.len
	}
	eprintln('END casts')
	assert sum == 24
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_cast_array_literal_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_cast_array_literal_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_cast_array_literal_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['casts'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
