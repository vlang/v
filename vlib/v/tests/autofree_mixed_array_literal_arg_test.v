import os

// An array literal argument of existing and new values frees only the new values.
const autofree_mixed_array_literal_arg_source = "struct Expr {
	op   string
	args []string
}

struct Holder {
mut:
	args []Expr
}

fn expr(s string, n int) Expr {
	return Expr{
		op:   s.repeat(n)
		args: [s.repeat(n + 1)]
	}
}

fn try_expr(s string, n int) !Expr {
	if n > 2 {
		return error('too many')
	}
	return expr(s, n)
}

fn keep(args []Expr) Holder {
	return Holder{
		args: args
	}
}

fn second(args []Expr) Expr {
	return args[1]
}

fn (mut h Holder) add(args []Expr) {
	h.args << args
}

fn joined(parts []string) string {
	return parts.join('-')
}

fn use_keep(n int) {
	left := expr('l', n)
	holder := keep([left, expr('r', n)])
	assert holder.args[0].op == 'lll' && holder.args[1].args[0] == 'rrrr'
	assert left.op == 'lll' && left.args[0] == 'llll'
}

fn use_second(n int) {
	left := expr('l', n)
	right := second([left, Expr{
		op: 'r'.repeat(n)
	}])
	assert right.op == 'rrr' && left.op == 'lll'
}

fn use_fallback(n int) {
	left := expr('l', n)
	right := second([left, try_expr('r', n) or { expr('o', n) }])
	assert right.op == 'ooo' && left.op == 'lll'
}

fn use_join(n int) {
	left := 'l'.repeat(n)
	text := joined([left, 'r'.repeat(n), 'x'])
	assert text == 'lll-rrr-x' && left == 'lll'
}

fn use_add(n int) {
	left := expr('l', n)
	mut holder := Holder{}
	holder.add([expr('r', n), left])
	holder.add([left, expr('s', n)])
	assert holder.args[0].op == 'rrr' && holder.args[1].op == 'lll'
	assert holder.args[2].op == 'lll' && holder.args[3].args[0] == 'ssss'
	assert left.args[0] == 'llll'
}

fn main() {
	eprintln('BEGIN keep')
	use_keep(3)
	eprintln('END keep')
	eprintln('BEGIN second')
	use_second(3)
	eprintln('END second')
	eprintln('BEGIN fallback')
	use_fallback(3)
	eprintln('END fallback')
	eprintln('BEGIN join')
	use_join(3)
	eprintln('END join')
	eprintln('BEGIN add')
	use_add(3)
	eprintln('END add')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_mixed_array_literal_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_array_literal_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_array_literal_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['keep', 'second', 'fallback', 'join', 'add'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
