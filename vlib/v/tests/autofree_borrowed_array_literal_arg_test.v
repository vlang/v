import os

// With -autofree, an array literal of borrowed values, such as `keep([l, r])`,
// owns only its buffer. The callee stores a clone of the array, so the caller
// frees the buffer after the call. This is also true when the elements have a
// pointer field, which the clone shares, and when the callee passes the array
// on to another function.
const autofree_borrowed_array_literal_arg_source = "module main

struct Slot {
	v int
}

struct Expr {
	op   string
	slot &Slot = unsafe { nil }
}

struct Holder {
	args []Expr
}

fn keep(args []Expr) Holder {
	return Holder{
		args: args
	}
}

fn forward(name string, args []Expr) Holder {
	if name.len == 0 {
		return Holder{}
	}
	return keep(args)
}

fn store(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := keep([l, r])
	return h.args[1].op.len + l.op.len
}

fn forwarded(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := forward('||', [l, r])
	return h.args[0].op.len + r.op.len
}

fn main() {
	mut total := 0
	eprintln('BEGIN store')
	for i in 0 .. 3 {
		total += store(i)
	}
	eprintln('END store')
	eprintln('BEGIN forward')
	for i in 0 .. 3 {
		total += forwarded(i)
	}
	eprintln('END forward')
	println(if total == 24 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_borrowed_array_literal_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_borrowed_array_literal_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_borrowed_array_literal_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['store', 'forward'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
