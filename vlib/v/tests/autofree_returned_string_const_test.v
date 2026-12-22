import os

// With -autofree, a function that returns a string constant returns a clone of it, which
// its callers own and free. The constants themselves stay intact.
const autofree_returned_string_const_source = "module main

const opt_a = 'alpha'
const computed = 'be'.repeat(3)

struct Conn {}

fn (c &Conn) enabled(name string) bool {
	return name.len > 2
}

fn kind(i int) string {
	if i < 0 {
		return 'neg'
	}
	return opt_a
}

fn kind2(i int) string {
	if i < 0 {
		return 'neg'
	}
	return computed
}

fn only() string {
	return opt_a
}

fn folds(c &Conn, constant bool, i int) bool {
	return constant && c.enabled(kind(i))
}

fn plain(c &Conn, i int) bool {
	return c.enabled(kind2(i))
}

fn main() {
	c := Conn{}
	mut total := 0
	eprintln('BEGIN and')
	for i in 0 .. 3 {
		if folds(&c, true, i) {
			total++
		}
	}
	eprintln('END and')
	eprintln('BEGIN computed')
	for i in 0 .. 3 {
		if plain(&c, i) {
			total++
		}
		k := kind2(i)
		total += k.len
	}
	eprintln('END computed')
	eprintln('BEGIN only')
	for _ in 0 .. 3 {
		if c.enabled(only()) {
			total++
		}
	}
	eprintln('END only')
	assert computed == 'bebebe'
	assert opt_a == 'alpha'
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_string_const() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_string_const_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_string_const_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['and', 'computed', 'only'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
