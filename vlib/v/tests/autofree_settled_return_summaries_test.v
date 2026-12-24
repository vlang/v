import os

// With -autofree, a caller frees an owned result of a function whichever of the two is
// checked first, and whether or not the check is parallel (see
// ownership_settle_return_summaries). Here each caller is declared before its callee. A
// result that is also freed by hand, or stored elsewhere, must not be freed twice.
const autofree_settled_return_summaries_source = "struct Keep {
mut:
	last string
}

fn main() {
	mut n := 0
	eprintln('BEGIN pair')
	for i in 0 .. 4 {
		size, name := pair(i)
		n += size + name.len
	}
	eprintln('END pair')
	eprintln('BEGIN chained')
	for i in 0 .. 4 {
		name := outer(i)
		n += name.len
	}
	eprintln('END chained')
	eprintln('BEGIN list')
	for i in 0 .. 4 {
		items, more := list(i)
		n += items.len + int(more)
	}
	eprintln('END list')
	eprintln('BEGIN released')
	for i in 0 .. 4 {
		_, name := pair(i)
		n += name.len
		unsafe { name.free() }
	}
	eprintln('END released')
	eprintln('BEGIN kept')
	for i in 0 .. 4 {
		mut k := Keep{}
		_, name := kept(mut k, i)
		n += name.len
		assert k.last == 'k\${i}'
	}
	eprintln('END kept')
	assert n == 38
	println('ok')
}

fn pair(n int) (int, string) {
	mut name := ''
	for i in 0 .. n {
		name += '\${i}'
		if i == 2 {
			return i, name
		}
	}
	return n, name
}

fn outer(n int) string {
	_, name := middle(n)
	return name
}

fn middle(n int) (bool, string) {
	size, name := pair(n)
	return size > 1, name
}

fn list(n int) ([]string, bool) {
	mut items := []string{}
	for i in 0 .. n {
		items << 'i\${i}'
	}
	return items, n > 2
}

fn kept(mut k Keep, n int) (int, string) {
	name := 'k\${n}'
	k.last = name
	return n, name
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_settled_return_summaries() {
	root := os.join_path(os.vtmp_dir(), 'autofree_settled_return_summaries_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_settled_return_summaries_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['pair', 'chained', 'list', 'released'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
		r := region(out.output, 'kept')
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		assert r.count('free ptr:') <= allocs, '${jobs} kept: ${out.output}'
	}
}
