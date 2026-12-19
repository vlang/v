import os

// An array literal argument of structs that hold a sum type field or a fn field
// is freed after a call that stores a copy of it, as one of structs with only
// strings and arrays is. A copy of a sum type clones its variant, and a copy of a
// fn value shares only code.
const autofree_sum_fn_field_literal_arg_source = 'struct NoData {}

struct CmpData {
	op int
}

type Data = CmpData | NoData

type EvalFn = fn (e Expr) int

struct Expr {
	op   string
	args []Expr
	data Data
}

struct FnExpr {
	op      string
	args    []FnExpr
	eval_fn EvalFn = unsafe { nil }
}

struct Plain {
	op   string
	args []Plain
}

fn bound(op string, args []Expr, data Data) Expr {
	return Expr{
		op:   op
		args: args
		data: data
	}
}

fn bound_fn(op string, args []FnExpr, eval_fn EvalFn) FnExpr {
	return FnExpr{
		op:      op
		args:    args
		eval_fn: eval_fn
	}
}

fn bound_plain(op string, args []Plain) Plain {
	return Plain{
		op:   op
		args: args
	}
}

fn eval_cmp(e Expr) int {
	return e.args.len
}

fn sum_len(n int) int {
	left := Expr{
		op: n.str()
	}
	right := Expr{
		op: "x"
	}
	e := bound("=", [left, right], CmpData{n})
	return e.args.len
}

fn fn_len(n int) int {
	left := FnExpr{
		op: n.str()
	}
	right := FnExpr{
		op: "x"
	}
	e := bound_fn("=", [left, right], eval_cmp)
	return e.args.len
}

fn plain_len(n int) int {
	left := Plain{
		op: n.str()
	}
	right := Plain{
		op: "x"
	}
	e := bound_plain("=", [left, right])
	return e.args.len
}

fn main() {
	eprintln("BEGIN sum")
	assert sum_len(12) == 2
	eprintln("END sum")
	eprintln("BEGIN fn")
	assert fn_len(12) == 2
	eprintln("END fn")
	eprintln("BEGIN plain")
	assert plain_len(12) == 2
	eprintln("END plain")
}
'

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_sum_fn_field_literal_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_fn_field_literal_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_fn_field_literal_arg_source)!
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		plain_frees := region(out.output, 'plain').count('free ptr:')
		assert plain_frees > 0, '${jobs}: ${out.output}'
		assert region(out.output, 'sum').count('free ptr:') == plain_frees, '${jobs}: ${out.output}'
		assert region(out.output, 'fn').count('free ptr:') == plain_frees, '${jobs}: ${out.output}'
	}
}
