module verify

import v.flat

const closer_claim = 'every iteration gets closer to the end of the loop'

// loop_measure finds the comparison in the condition of a loop that can show that it ends:
// for `lo < hi` the distance `hi - lo` is positive in every iteration, so the loop ends if
// each one makes it smaller. `check_measure` proves that.
fn (g &Generator) loop_measure(loop ArbitraryLoop) ?flat.NodeId {
	if loop.form != .conditional || g.a.node(loop.condition).kind == .empty { return none }
	for test in g.conjuncts(loop.condition) {
		node := g.a.node(test)
		if node.kind == .infix && node.op in [.lt, .le, .gt, .ge] && node.children_count == 2
			&& g.is_plain_operand(g.a.child(node, 0)) && g.is_plain_operand(g.a.child(node, 1)) {
			return test
		}
	}
	return none
}

// is_plain_operand reports whether an operand only reads locals, fields and literals, so
// that evaluating it again changes nothing.
fn (g &Generator) is_plain_operand(id flat.NodeId) bool {
	node := g.a.node(id)
	return match node.kind {
		.int_literal { true }
		.ident { node.children_count == 0 && g.global_kind(node, node.value) == '' }
		.paren { node.children_count == 1 && g.is_plain_operand(g.a.child(node, 0)) }
		.selector { node.children_count == 1 && g.is_plain_operand(g.a.child(node, 0)) }
		.infix {
			node.children_count == 2 && node.op in [.plus, .minus]
				&& g.is_plain_operand(g.a.child(node, 0)) && g.is_plain_operand(g.a.child(node, 1))
		}
		else { false }
	}
}

// LoopDistance has the smaller and the larger operand of the comparison of a loop.
struct LoopDistance {
	low  Value
	high Value
}

// loop_distance evaluates the operands of a comparison. The guard of the loop has their goals.
fn (mut g Generator) loop_distance(measure flat.NodeId, state State) ?LoopDistance {
	node := g.a.node(measure)
	obligations := g.obligations.len
	mut probe := State{
		bindings: state.bindings.clone()
		path:     state.path
	}
	left := g.expression(g.a.child(node, 0), mut probe) or { return none }
	right := g.expression(g.a.child(node, 1), mut probe) or { return none }
	g.obligations = g.obligations[..obligations].clone()
	if !left.typ.is_integer() || !right.typ.is_integer() { return none }
	return if node.op in [.lt, .le] {
		LoopDistance{ low: left, high: right }
	} else {
		LoopDistance{ low: right, high: left }
	}
}

// closer_condition says that the distance shrinks. Where one operand does not change, or
// both only move towards each other, it needs no subtraction, which is hard for solvers.
fn (g &Generator) closer_condition(next LoopDistance, first LoopDistance, narrows bool) string {
	low_up := g.less(first.low, next.low)
	high_down := g.less(next.high, first.high)
	if next.high.term == first.high.term { return low_up }
	if next.low.term == first.low.term { return high_down }
	if narrows {
		return '(and ${negate(g.less(next.low, first.low))} ${negate(g.less(first.high, next.high))} (or ${low_up} ${high_down}))'
	}
	// With two more bits than an `i64` or a `u64` has, the difference cannot wrap.
	later := '(bvsub ${g.wide_term(next.high)} ${g.wide_term(next.low)})'
	return '(bvslt ${later} (bvsub ${g.wide_term(first.high)} ${g.wide_term(first.low)}))'
}

fn (g &Generator) less(left Value, right Value) string {
	relation := if left.typ.is_unsigned() { 'bvult' } else { 'bvslt' }
	return '(${relation} ${left.term} ${right.term})'
}

fn (g &Generator) wide_term(value Value) string {
	typ := g.actual_type(value)
	extension := if typ.is_unsigned() { 'zero_extend' } else { 'sign_extend' }
	return '((_ ${extension} ${66 - g.width(typ)}) ${value.term})'
}

// wide_literal writes a small number for the width of `wide_term`.
fn wide_literal(number int) string {
	return if number < 0 { '(bvneg (_ bv${-number} 66))' } else { '(_ bv${number} 66)' }
}

// Narrowing names the two ends of a range that a loop makes smaller, as a binary search
// does with `for lo < hi { mid := (lo + hi) / 2 ... lo = mid + 1 ... hi = mid }`.
struct Narrowing {
	low  string
	high string
	// How far `low` can end up above `high`: by one for `lo <= hi`.
	gap int
}

// narrowing finds such a loop by its shape. The head then assumes that the range is a part
// of the first one. This is a guess, which `check_narrowing` proves for every iteration.
fn (g &Generator) narrowing(loop ArbitraryLoop, changes LoopChanges, entry State) ?Narrowing {
	test := g.a.node(g.loop_measure(loop)?)
	mut low := g.a.child_node(test, 0)
	mut high := g.a.child_node(test, 1)
	if test.op in [.gt, .ge] { low, high = high, low }
	for end in [low, high] {
		if end.kind != .ident || end.children_count != 0 { return none }
		typ := (entry.bindings[end.value] or { return none }).value.typ
		if !typ.is_integer() || typ.is_unsigned() { return none }
	}
	if low.value == high.value || !(changes.keys[low.value] || changes.keys[high.value])
		|| !loop.body.all(g.narrows(it, low.value, .plus, loop)
			&& g.narrows(it, high.value, .minus, loop))
		|| !loop.body.any(g.assigns(it, low.value) || g.assigns(it, high.value)) {
		return none
	}
	return Narrowing{
		low:  low.value
		high: high.value
		gap:  if test.op in [.le, .ge] { 1 } else { 0 }
	}
}

// assigns reports whether a statement has an assignment `name = ...`.
fn (g &Generator) assigns(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .assign && node.op == .assign && node.children_count == 2
		&& g.names(g.a.child(node, 0), name) {
		return true
	}
	return g.a.children_of(node).any(g.assigns(it, name))
}

// narrows reports whether a statement only writes `name` as in `name = mid` or, for `.plus`,
// `name = mid + 1`, with a local `mid` that the body of the loop declares.
fn (g &Generator) narrows(id flat.NodeId, name string, op flat.Op, loop ArbitraryLoop) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len || !g.may_change_local(id, name) { return true }
	node := g.a.node(id)
	if node.kind == .postfix { return node.op == if op == .plus { flat.Op.inc } else { .dec } }
	if node.kind == .assign {
		if node.children_count != 2 { return false }
		// `x = name` only reads it.
		if !g.names(g.a.child(node, 0), name) { return true }
		if node.op != .assign { return false }
		mut source := g.a.child_node(node, 1)
		if source.kind == .infix && source.op == op && source.children_count == 2
			&& g.a.child_node(source, 1).kind == .int_literal {
			source = g.a.child_node(source, 0)
		}
		if source.kind != .ident { return false }
		for statement_id in loop.body {
			statement := g.a.node(statement_id)
			if statement.kind == .decl_assign && statement.children_count == 2
				&& g.names(g.a.child(statement, 0), source.value) {
				return true
			}
		}
		return false
	}
	return node.kind in [.expr_stmt, .if_expr, .block, .match_stmt, .match_branch]
		&& g.a.children_of(node).all(g.narrows(it, name, op, loop))
}

// midpoint_ends finds `lo` and `hi` in `(lo + hi) / 2` and in `lo + (hi - lo) / 2`.
fn (g &Generator) midpoint_ends(node &flat.Node) ?(string, string) {
	if node.children_count != 2 { return none }
	if node.op == .plus {
		low := g.a.child_node(node, 0)
		high, subtracted := g.halved_locals(g.without_parens(g.a.child(node, 1)), .minus)?
		if low.kind != .ident || low.value != subtracted { return none }
		return low.value, high
	}
	return g.halved_locals(node, .plus)
}

// halved_locals finds the locals in `(a + b) / 2` or `(a + b) >> 1`.
fn (g &Generator) halved_locals(node &flat.Node, op flat.Op) ?(string, string) {
	if node.kind != .infix || node.children_count != 2 { return none }
	by := g.a.child_node(node, 1)
	if by.kind != .int_literal || !((node.op == .div && by.value == '2')
		|| (node.op == .right_shift && by.value == '1')) {
		return none
	}
	pair := g.without_parens(g.a.child(node, 0))
	if pair.kind != .infix || pair.op != op || pair.children_count != 2 { return none }
	left := g.a.child_node(pair, 0)
	right := g.a.child_node(pair, 1)
	if left.kind != .ident || right.kind != .ident { return none }
	return left.value, right.value
}

fn (g &Generator) without_parens(id flat.NodeId) &flat.Node {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 {
		return g.without_parens(g.a.child(node, 0))
	}
	return node
}

// midpoint makes the middle of the range that a loop narrows an unknown number between its
// ends, if `0 <= lo <= hi` holds and nothing overflows. Solvers need long to find that out
// from the division. A test has one prove it at full width.
fn (mut g Generator) midpoint(node &flat.Node, result Value, mut state State) Value {
	if g.narrowed.low == '' || node.op !in [.plus, .div, .right_shift] { return result }
	low_name, high_name := g.midpoint_ends(node) or { return result }
	if low_name !in [g.narrowed.low, g.narrowed.high]
		|| high_name !in [g.narrowed.low, g.narrowed.high] {
		return result
	}
	low := (state.bindings[g.narrowed.low] or { return result }).value
	high := (state.bindings[g.narrowed.high] or { return result }).value
	if !result.typ.is_integer() || result.typ.is_unsigned() || low.typ != result.typ
		|| high.typ != result.typ || (node.op == .plus && low_name != g.narrowed.low) {
		return result
	}
	middle := g.fresh_scalar(g.source_text(node), result.typ)
	known := midpoint_applies(low.term, high.term, g.width(result.typ), node.op != .plus)
	between := midpoint_fact(low.term, high.term, middle.term)
	state.path = g.path_and(state.path,
		'(ite ${known} ${between} (= ${middle.term} ${result.term}))')
	return Value{ ...result, term: middle.term }
}

// midpoint_applies says when `midpoint_fact` is true for `(low + high) / 2`, if `summed`,
// and for `low + (high - low) / 2`.
fn midpoint_applies(low string, high string, width int, summed bool) string {
	zero := '(_ bv0 ${width})'
	no_wrap := if summed { ' (bvsge (bvadd ${low} ${high}) ${zero})' } else { '' }
	return '(and (bvsge ${low} ${zero}) (bvsle ${low} ${high})${no_wrap})'
}

fn midpoint_fact(low string, high string, middle string) string {
	return '(and (bvsle ${low} ${middle}) (bvsle ${middle} ${high}) (or (= ${low} ${high}) (bvslt ${middle} ${high})))'
}

// narrowing_conditions says that the ends stay inside the first range, and then that they
// are in order unless they are still the first ones.
fn (g &Generator) narrowing_conditions(range Narrowing, entry State, state State) ?(string, string) {
	first_low := (entry.bindings[range.low] or { return none }).value
	first_high := (entry.bindings[range.high] or { return none }).value
	low := (state.bindings[range.low] or { return none }).value
	high := (state.bindings[range.high] or { return none }).value
	inside := '(and (bvsge ${low.term} ${first_low.term}) (bvsle ${high.term} ${first_high.term}))'
	unchanged := '(and (= ${low.term} ${first_low.term}) (= ${high.term} ${first_high.term}))'
	mut ordered := '(bvsle ${low.term} ${high.term})'
	if range.gap == 1 {
		// Where `high + 1` wraps around, `low <= high` holds already.
		ordered = '(or ${ordered} (= ${low.term} (bvadd ${high.term} (_ bv1 ${g.width(high.typ)}))))'
	}
	return inside, '(or ${unchanged} ${ordered})'
}

fn (mut g Generator) check_narrowing(node &flat.Node, loop ArbitraryLoop, changes LoopChanges, entry State, backs []State) {
	range := g.narrowing(loop, changes, entry) or { return }
	for back in backs {
		if back.path == 'false' { continue }
		inside, ordered := g.narrowing_conditions(range, entry, back) or { 'false', 'false' }
		g.obligation(node, 'the loop keeps `${range.low}` and `${range.high}` inside their first range',
			inside, back.path)
		g.obligation(node, 'the loop keeps `${range.low}` and `${range.high}` in order', ordered,
			back.path)
	}
}

fn (mut g Generator) check_measure(node &flat.Node, loop ArbitraryLoop, changes LoopChanges, entry State, outcome LoopOutcome) {
	if loop.measure == flat.empty_node { return }
	first := outcome.distance or { return }
	narrows := if _ := g.narrowing(loop, changes, entry) { true } else { false }
	for back in outcome.backs {
		if back.path == 'false' { continue }
		mut closer := 'false'
		if next := g.loop_distance(loop.measure, back) {
			closer = g.closer_condition(next, first, narrows)
		}
		g.obligation(node, '${closer_claim}: ${g.source_text(g.a.node(loop.measure))}',
			closer, back.path)
	}
}

// may_need_more reports whether an expansion can be too short although no values were found
// that show it. They are found for the loop itself, and what is missing are values for the code
// before it or for the calls in its body. An iteration that counts can stop the loop early.
fn (g &Generator) may_need_more(loop ArbitraryLoop, before string, unfinished string) bool {
	if loop.body.any(g.leaves_by_count(it, loop)) || !has_witness(g.definitions, unfinished) {
		return false
	}
	return !has_witness(g.definitions, before)
		|| has_witness(g.definitions, g.path_and(before, unfinished))
}

// leaves_by_count reports whether a comparison of a counter, as in `if i == 3 { break }`,
// can end the loop.
fn (g &Generator) leaves_by_count(id flat.NodeId, loop ArbitraryLoop) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .if_expr && node.children_count > 1 && g.can_leave_loop(id, 0)
		&& g.compares_counter(g.a.child(node, 0), loop) {
		return true
	}
	return g.a.children_of(node).any(g.leaves_by_count(it, loop))
}

fn (g &Generator) compares_counter(id flat.NodeId, loop ArbitraryLoop) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .infix && node.op in [.eq, .ne, .lt, .le, .gt, .ge] {
		for operand in g.a.children_of(node) {
			name := g.a.node(operand)
			if name.kind == .ident && (name.value == loop.key
				|| loop.body.any(g.may_change_local(it, name.value))) {
				return true
			}
		}
	}
	return g.a.children_of(node).any(g.compares_counter(it, loop))
}
