import os

// An `or` block that returns a local does not give the storage of the local to another value.
const autofree_return_in_or_block_source = "fn half(n int) ?int {
	if n < 1 {
		return none
	}
	return n / 2
}

fn values(n int) map[string]string {
	mut m := {
		'a': 'x'.repeat(2)
	}
	h := half(n) or { return m }
	m['b'] = 'y'.repeat(h)
	k := half(h) or {
		println('none')
		return m
	}
	m['c'] = 'z'.repeat(k)
	return m
}

struct Box {
mut:
	names map[string]string
}

// The box keeps the map that the function returns too, so the result is not only its own.
fn (mut b Box) keep(m map[string]string) ?int {
	b.names = m
	return none
}

fn stored(mut b Box, n int) map[string]string {
	m := {
		'a': 'x'.repeat(n)
	}
	_ := b.keep(m) or { return m }
	return m
}

fn run() int {
	mut t := values(4).len * 100 + values(0).len * 10
	for _, value in values(8) {
		t += value.len
	}
	return t
}

fn main() {
	eprintln('BEGIN')
	mut t := 0
	for _ in 0 .. 3 {
		t += run()
	}
	eprintln('END')
	assert t == 954, t.str()
	mut b := Box{}
	assert stored(mut b, 3).len == 1
	assert b.names['a'] == 'xxx'
	println('ok')
}
"

fn test_autofree_frees_a_result_that_an_or_block_also_returns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_in_or_block_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_return_in_or_block_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
