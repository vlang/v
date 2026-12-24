import os

// With -autofree, `names.last() == 'x'` reads the string in the array. It must not make a copy
// that nothing frees.
const autofree_array_last_read_in_place_source = "import os

struct Typ {
	name string
}

fn compare(names []string) int {
	mut n := 0
	if names.last() == 'xx' {
		n++
	}
	if 'w' == names.first() {
		n++
	}
	if names.first() != names.last() {
		n++
	}
	if names.last() in ['xx', 'y'] {
		n++
	}
	return n
}

fn lengths(names []string) int {
	return names.first().len + names.last().len + int(names.last()[0]) - int(`x`)
}

fn fields(types []Typ) int {
	return types.first().name.len + types.last().name.len
}

fn count(names []string) int {
	return names.last().count('x')
}

fn replace_last(mut names []string) bool {
	names[names.len - 1] = 'zz'.repeat(names.len)
	return true
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len
	mut total := 0
	eprintln('BEGIN reads')
	for _ in 0 .. 3 {
		names := ['w'.repeat(n), 'x'.repeat(n + 1)]
		total += compare(names)
		total += lengths(names)
		total += count(names)
		types := [Typ{'a'.repeat(n)}, Typ{'b'.repeat(n + 1)}]
		total += fields(types)
	}
	eprintln('END reads')
	assert total == 36
	// The array changes between the two reads, so the first one must be a copy.
	mut names := ['w'.repeat(n), 'x'.repeat(n + 1)]
	text := names.last() + replace_last(mut names).str() + names.last()
	assert text == 'xxtruezzzz'
	kept := names.last()
	names.clear()
	assert kept == 'zzzz'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_last_read_in_place() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_last_read_in_place_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_last_read_in_place_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['reads'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
