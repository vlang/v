import os

// These functions return their parameter or fail. If they fail, no result contains the argument, so
// the caller must free it.
const autofree_failing_param_return_source = "struct Num {
	digits []int
}

fn validate(n Num) ! {
	if n.digits.len > 2 {
		return error('too long')
	}
}

fn passed(n Num) !Num {
	validate(n)!
	return n
}

fn maybe(n Num) ?Num {
	if n.digits.len > 2 {
		return none
	}
	return n
}

fn list(a []int) ![]int {
	if a.len > 2 {
		return error('list')
	}
	return a
}

fn make(len int) Num {
	return Num{[]int{len: len}}
}

fn nested(len int) !Num {
	return passed(passed(make(len))!)!
}

fn run() int {
	mut total := 0
	for i in 0 .. 5 {
		local := make(i)
		a := passed(make(i)) or { Num{} }
		b := maybe(make(i)) or { Num{} }
		c := list([]int{len: i}) or { [] }
		d := nested(i) or { Num{} }
		e := passed(local) or { Num{} }
		f := passed(Num{[]int{len: i}}) or { Num{} }
		total += a.digits.len + b.digits.len + c.len + d.digits.len + e.digits.len + f.digits.len
		total += local.digits.len
		if n := maybe(make(i)) {
			total += n.digits.len
		}
	}
	return total
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 93
	println('ok')
}
"

fn test_autofree_frees_the_argument_of_a_function_that_fails() {
	root := os.join_path(os.vtmp_dir(), 'autofree_failing_param_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_failing_param_return_source) or { panic(err) }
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
