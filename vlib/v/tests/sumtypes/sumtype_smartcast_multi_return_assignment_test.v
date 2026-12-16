struct MultiBin {
	op string
}

struct MultiNeg {
	x int
}

type MultiExpr = MultiBin | MultiNeg

struct MultiHolder {
mut:
	expr MultiExpr
}

fn lower_multi_bin() (MultiBin, int) {
	return MultiBin{'+'}, 1
}

fn lower_multi_neg() (MultiNeg, int) {
	return MultiNeg{7}, 2
}

fn lower_multi_sum() (MultiExpr, int) {
	return MultiExpr(MultiBin{'*'}), 3
}

fn lower_multi_result() !(MultiBin, int) {
	return lower_multi_bin()
}

fn test_multi_return_assignment_replaces_narrowed_sum_variable() {
	mut expr := MultiExpr(MultiNeg{1})
	mut n := 0
	if expr is MultiNeg {
		expr, n = lower_multi_bin()
		assert expr is MultiBin
	}
	assert n == 1
	assert (expr as MultiBin).op == '+'
}

fn test_multi_return_assignment_to_same_variant_keeps_narrowing() {
	mut expr := MultiExpr(MultiNeg{1})
	mut n := 0
	if mut expr is MultiNeg {
		expr, n = lower_multi_neg()
		assert expr.x == 7
	}
	assert n == 2
	assert (expr as MultiNeg).x == 7
}

fn test_multi_return_assignment_of_sum_and_result() ! {
	mut expr := MultiExpr(MultiNeg{1})
	mut n := 0
	if expr is MultiNeg {
		expr, n = lower_multi_sum()
	}
	assert n == 3
	assert (expr as MultiBin).op == '*'
	expr = MultiNeg{2}
	if expr is MultiNeg {
		expr, n = lower_multi_result()!
	}
	assert n == 1
	assert (expr as MultiBin).op == '+'
}

fn replace_mut_sum(mut expr MultiExpr) int {
	mut n := 0
	if expr is MultiNeg {
		expr, n = lower_multi_bin()
	}
	return n
}

fn test_multi_return_assignment_replaces_mut_parameter_and_field() {
	mut expr := MultiExpr(MultiNeg{1})
	assert replace_mut_sum(mut expr) == 1
	assert (expr as MultiBin).op == '+'
	mut holder := MultiHolder{ expr: MultiNeg{2} }
	mut n := 0
	if holder.expr is MultiNeg {
		holder.expr, n = lower_multi_bin()
	}
	assert n == 1
	assert (holder.expr as MultiBin).op == '+'
	mut items := [MultiExpr(MultiNeg{3})]
	n = 0
	items[0], n = lower_multi_bin()
	assert n == 1
	assert (items[0] as MultiBin).op == '+'
}
