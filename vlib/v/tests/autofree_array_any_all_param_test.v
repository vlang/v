import os

// With -autofree, `args.any(...)` and `args.all(...)` only read the elements of
// the parameter, so a function that also stores a clone of `args` still borrows
// it, and the caller frees the array literal that it passes.
const autofree_array_any_all_param_source = "module main

struct Expr {
	op string
}

struct Holder {
	args []Expr
	flag bool
}

fn keep_any(args []Expr) Holder {
	return Holder{
		args: args
		flag: args.any(it.op.len > 2)
	}
}

fn keep_all(args []Expr) Holder {
	return Holder{
		args: args
		flag: args.all(it.op.len > 0)
	}
}

fn with_any(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := keep_any([l, r])
	return h.args[1].op.len + l.op.len + int(h.flag)
}

fn with_all(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := keep_all([l, r])
	return h.args[0].op.len + r.op.len + int(h.flag)
}

fn main() {
	mut total := 0
	eprintln('BEGIN any')
	for i in 0 .. 3 {
		total += with_any(i)
	}
	eprintln('END any')
	eprintln('BEGIN all')
	for i in 0 .. 3 {
		total += with_all(i)
	}
	eprintln('END all')
	println(if total == 28 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_any_all_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_any_all_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_any_all_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['any', 'all'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
