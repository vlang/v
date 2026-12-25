import os

// With -autofree, a fresh value in a struct literal argument must still be freed
// after the call when the literal also has a pointer field. The callee clones the
// by-value parameter into its result: the clone gets its own string buffer, while
// the pointer field is copied by value and the drop does not release its pointee.
const autofree_struct_literal_pointer_field_arg_source = "module main

@[heap]
struct Plan {
	n int
}

struct Match {
	name string
	plan &Plan
}

struct Expr {
	op   string
	data Match
}

fn new_expr(op string, data Match) Expr {
	return Expr{
		op:   op
		data: data
	}
}

fn run(n int, plan &Plan) int {
	name := 'x'.repeat(n)
	e := new_expr('match', Match{ name: name + '!', plan: plan })
	return e.data.name.len + e.data.plan.n
}

fn main() {
	plan := &Plan{3}
	mut total := 0
	eprintln('BEGIN run')
	for i in 0 .. 5 {
		total += run(i + 10, plan)
	}
	eprintln('END run')
	println(if total == 80 { 'ok' } else { total.str() })
}
"

fn test_autofree_struct_literal_pointer_field_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_literal_pointer_field_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_literal_pointer_field_arg_source) or { panic(err) }
	os.setenv('VJOBS', '1', true)
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
	output := out.output.replace('\r\n', '\n')
	assert output.contains('BEGIN run\n') && output.contains('END run\n'), output
	r := output.all_after('BEGIN run\n').all_before('END run\n')
	allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	assert allocs > 0, output
	assert r.count('free ptr:') == allocs, output
}
