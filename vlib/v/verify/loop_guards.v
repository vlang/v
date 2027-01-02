module verify

import v.flat

// The bytes for which the predicates of `u8` in builtin return true, as inclusive ranges.
// Calls of them are exact. A test compares this table with the functions.
const byte_class_ranges = {
	'is_space':     [[u8(9), 13], [u8(32), 32], [u8(0x85), 0x85], [u8(0xa0), 0xa0]]
	'is_digit':     [[u8(`0`), `9`]]
	'is_hex_digit': [[u8(`0`), `9`], [u8(`a`), `f`], [u8(`A`), `F`]]
	'is_oct_digit': [[u8(`0`), `7`]]
	'is_bin_digit': [[u8(`0`), `1`]]
	'is_letter':    [[u8(`a`), `z`], [u8(`A`), `Z`]]
	'is_alnum':     [[u8(`a`), `z`], [u8(`A`), `Z`], [u8(`0`), `9`]]
	'is_capital':   [[u8(`A`), `Z`]]
}

fn byte_in_ranges(term string, ranges [][]u8) string {
	mut parts := []string{}
	for range in ranges {
		parts << '(and (bvuge ${term} (_ bv${range[0]} 8)) (bvule ${term} (_ bv${range[1]} 8)))'
	}
	return if parts.len == 1 { parts[0] } else { '(or ${parts.join(' ')})' }
}

// ExitGuard is a comparison such as `n > max_i32` in `if n > max_i32 { return }`. An
// iteration that goes on found it false, if nothing writes `n` after it.
struct ExitGuard {
	name string
	test flat.NodeId
	// The test is a part of the loop's own condition, such as `i < s.len`. One step past it
	// takes `i` to the bound at most.
	reaches_bound bool
	// How far one iteration can take `name` past the bound of `i + 1 < n` or of a loop with
	// larger steps. It is negative if it stays below it.
	slack    int
	is_loose bool
}

// exit_guards finds the comparisons that every iteration finds false before the next one
// starts. The head assumes that a changed local either has its first value or passed them.
// Like the direction of a counter this is a guess, which `check_exit_guards` proves.
fn (g &Generator) exit_guards(loop ArbitraryLoop, changes LoopChanges, entry State) []ExitGuard {
	if loop.form == .elements { return [] }
	mut guards := g.bounded_counters(loop, changes, entry)
	if loop.body.any(g.contains_continue(it)) { return guards }
	for position, id in loop.body {
		mut node := g.a.node(id)
		if node.kind == .expr_stmt && node.children_count == 1 { node = g.a.child_node(node, 0) }
		if node.kind != .if_expr || node.children_count != 2 || !g.leaves_loop(g.a.child(node, 1)) {
			continue
		}
		mut later := loop.body[position + 1..].clone()
		if loop.post != flat.empty_node { later << loop.post }
		for test in g.disjuncts(g.a.child(node, 0)) {
			comparison := g.a.node(test)
			if comparison.kind != .infix || comparison.op !in [.lt, .le, .gt, .ge]
				|| comparison.children_count != 2 {
				continue
			}
			left := g.a.child_node(comparison, 0)
			right := g.a.child_node(comparison, 1)
			if left.kind != .ident || left.value in [loop.key, loop.element]
				|| !changes.keys[left.value] || !g.is_steady(right, changes, entry) {
				continue
			}
			binding := entry.bindings[left.value] or { continue }
			if !binding.value.typ.is_integer() || later.any(g.may_change_local(it, left.value)) {
				continue
			}
			guards << ExitGuard{ name: left.value, test: test }
		}
	}
	return guards
}

// bounded_counters finds the parts `i < bound` of the condition of a loop that only adds one
// to `i`, at most once in an iteration. After any number of iterations `i <= bound` holds,
// unless `i` still has its first value.
fn (g &Generator) bounded_counters(loop ArbitraryLoop, changes LoopChanges, entry State) []ExitGuard {
	mut guards := []ExitGuard{}
	if loop.form != .conditional || g.a.node(loop.condition).kind == .empty { return guards }
	mut ids := loop.body.clone()
	if loop.post != flat.empty_node { ids << loop.post }
	for test in g.conjuncts(loop.condition) {
		comparison := g.a.node(test)
		if comparison.kind != .infix || comparison.op !in [.lt, .le]
			|| comparison.children_count != 2 {
			continue
		}
		name, offset := g.counter_and_offset(g.a.child(comparison, 0)) or { continue }
		if !changes.keys[name] || !g.is_steady(g.a.child_node(comparison, 1), changes, entry) {
			continue
		}
		first := g.place_value(entry, name) or { continue }
		if !g.counts_up(loop, name, first.typ) { continue }
		most := g.most_added_by(ids, name) or { continue }
		slack := most - 1 - offset + if comparison.op == .le { 1 } else { 0 }
		guards << ExitGuard{
			name:          name
			test:          test
			reaches_bound: true
			slack:         slack
			is_loose:      most != 1 || offset != 0 || comparison.op == .le
		}
	}
	return guards
}

// counter_and_offset splits `i` and `i + 2` into the local and the literal added to it.
fn (g &Generator) counter_and_offset(id flat.NodeId) ?(string, int) {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 {
		return g.counter_and_offset(g.a.child(node, 0))
	}
	if path := g.place_name(id) { return path, 0 }
	if node.kind != .infix || node.op != .plus || node.children_count != 2 { return none }
	left := g.place_name(g.a.child(node, 0))?
	return left, g.small_literal(g.a.child_node(node, 1)) or { return none }
}

fn (g &Generator) small_literal(node &flat.Node) ?int {
	if node.kind != .int_literal || node.value.len == 0 || node.value.len > 4
		|| !node.value.bytes().all(it.is_digit()) {
		return none
	}
	return node.value.int()
}

// most_added is the most that a statement adds to `name` in one iteration. It is none when
// a statement that adds to it can run more than once.
fn (g &Generator) most_added(id flat.NodeId, name string) ?int {
	if int(id) < 0 || int(id) >= g.a.nodes.len || !g.adds_to(id, name) { return 0 }
	node := g.a.node(id)
	if node.kind == .postfix { return 1 }
	if node.kind in [.assign, .selector_assign] { return g.small_literal(g.a.child_node(node, 1)) }
	if node.kind !in [.expr_stmt, .if_expr, .block, .match_stmt, .match_branch] { return none }
	mut most := 0
	for child in g.a.children_of(node) { most += g.most_added(child, name)? }
	return most
}

fn (g &Generator) most_added_by(ids []flat.NodeId, name string) ?int {
	mut most := 0
	for id in ids { most += g.most_added(id, name)? }
	return most
}

fn (g &Generator) conjuncts(id flat.NodeId) []flat.NodeId {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 { return g.conjuncts(g.a.child(node, 0)) }
	if node.kind == .infix && node.op == .logical_and && node.children_count == 2 {
		mut tests := g.conjuncts(g.a.child(node, 0))
		tests << g.conjuncts(g.a.child(node, 1))
		return tests
	}
	return [id]
}

fn (g &Generator) disjuncts(id flat.NodeId) []flat.NodeId {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 { return g.disjuncts(g.a.child(node, 0)) }
	if node.kind == .infix && node.op == .logical_or && node.children_count == 2 {
		mut tests := g.disjuncts(g.a.child(node, 0))
		tests << g.disjuncts(g.a.child(node, 1))
		return tests
	}
	return [id]
}

// leaves_loop reports whether a block ends with a `return` or with a `break` of this loop.
fn (g &Generator) leaves_loop(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind == .return_stmt { return true }
	if node.kind == .break_stmt { return node.value == '' }
	return node.kind == .block && node.children_count > 0
		&& g.leaves_loop(g.a.child(node, node.children_count - 1))
}

// is_steady reports whether an operand is a literal, a constant or a local integer that no
// iteration changes.
fn (g &Generator) is_steady(node &flat.Node, changes LoopChanges, entry State) bool {
	if node.kind == .int_literal { return true }
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		owner := g.a.child_node(node, 0)
		if owner.kind == .selector {
			path := g.place_name(g.a.child(node, 0)) or { return false }
			sequence := g.place_value(entry, path) or { return false }
			return sequence.typ in [.text, .array] && !changes.keys['${path}#len']
				&& !changes.keys[path]
		}
		if owner.kind != .ident || owner.children_count != 0 { return false }
		sequence := (entry.bindings[owner.value] or { return false }).value
		return sequence.typ in [.text, .array] && !changes.keys['${owner.value}#len']
	}
	if node.kind != .ident || node.children_count != 0 { return false }
	if binding := entry.bindings[node.value] {
		return binding.value.typ.is_integer() && !changes.keys[node.value]
	}
	return g.global_kind(node, node.value) == ''
}

// may_change_local reports whether a statement can change the local `name`.
fn (g &Generator) may_change_local(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && node.value == name && node.is_mut { return true }
	if node.kind == .assign && g.a.children_of(node).any(g.names(it, name)) { return true }
	if (node.kind == .postfix || (node.kind == .prefix && node.op == .amp))
		&& g.a.children_of(node).any(g.names(it, name)) {
		return true
	}
	return g.a.children_of(node).any(g.may_change_local(it, name))
}

// names reports whether an expression is the local `name`, or the field for a path `s.pos`.
fn (g &Generator) names(id flat.NodeId, name string) bool {
	node := g.a.node(id)
	if node.kind == .ident { return node.value == name }
	return node.kind == .selector && node.children_count == 1 && name.ends_with('.${node.value}')
		&& g.names(g.a.child(node, 0), name.all_before_last('.'))
}

// exit_guard_condition says that the local of `guard` has its first value or that the
// comparison is false. It is none when the comparison has no fixed meaning here.
fn (mut g Generator) exit_guard_condition(guard ExitGuard, entry State, state State) ?string {
	first := g.place_value(entry, guard.name)?
	current := g.place_value(state, guard.name)?
	inputs := g.inputs.len
	obligations := g.obligations.len
	if guard.is_loose {
		mut bound_state := State{ bindings: state.bindings.clone(), path: state.path }
		bound := g.expression(g.a.child(g.a.node(guard.test), 1), mut bound_state) or {
			return none
		}
		if g.inputs.len != inputs || g.obligations.len != obligations || !bound.typ.is_integer() {
			g.inputs = g.inputs[..inputs].clone()
			g.obligations = g.obligations[..obligations].clone()
			return none
		}
		limit := '(bvadd ${g.wide_term(bound)} ${wide_literal(guard.slack)})'
		return '(or (= ${current.term} ${first.term}) (bvsle ${g.wide_term(current)} ${limit}))'
	}
	mut probe := State{ bindings: state.bindings.clone(), path: state.path }
	test := g.expression(guard.test, mut probe) or { return none }
	if g.inputs.len != inputs || g.obligations.len != obligations || test.typ != .boolean
		|| probe.path != state.path {
		// A constant without a known value would be another one at every use.
		g.inputs = g.inputs[..inputs].clone()
		g.obligations = g.obligations[..obligations].clone()
		return none
	}
	if guard.reaches_bound {
		// `i <= bound` is `i < bound` or `i == bound`.
		bound := g.expression(g.a.child(g.a.node(guard.test), 1), mut probe) or { return none }
		if g.width(bound.typ) != g.width(current.typ) || g.inputs.len != inputs { return none }
		return '(or (= ${current.term} ${first.term}) ${test.term} (= ${current.term} ${bound.term}))'
	}
	return '(or (= ${current.term} ${first.term}) ${negate(test.term)})'
}

// check_exit_guards proves what the head of the loop assumed for its exit guards.
fn (mut g Generator) check_exit_guards(node &flat.Node, entry State, outcome LoopOutcome) {
	for guard in outcome.guards {
		for back in outcome.backs {
			if back.path == 'false' { continue }
			condition := g.exit_guard_condition(guard, entry, back) or { 'false' }
			text := g.source_text(g.a.node(guard.test))
			claim := if guard.is_loose {
				'no iteration takes `${guard.name}` more than one step past `${text}`'
			} else if guard.reaches_bound {
				'no iteration takes `${guard.name}` past the bound of `${text}`'
			} else {
				'an iteration only goes on without `${text}`'
			}
			g.obligation(node, claim,
				condition, back.path)
		}
	}
}

// accumulates reports whether a loop only writes values to the signed integer `name` that
// are not negative if it is not, as `n = n * 10 + int(c - `0`)` does. The head then assumes
// that `name` is not negative if its first value is not, and `check_counters` proves it.
fn (g &Generator) accumulates(loop ArbitraryLoop, name string, first Value, entry State) bool {
	if !first.typ.is_integer() || first.typ.is_unsigned() || name in [loop.key, loop.element] {
		return false
	}
	mut ids := loop.body.clone()
	if loop.post != flat.empty_node { ids << loop.post }
	return ids.any(g.may_change_local(it, name)) && ids.all(g.keeps_sign(it, name, loop, entry))
}

// multiplies_itself reports whether a statement assigns a product of a local to that local.
fn (g &Generator) multiplies_itself(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .assign && node.children_count == 2 && g.a.child_node(node, 0).kind == .ident {
		return node.op == .mul_assign || (node.op == .assign
			&& g.has_product(g.a.child(node, 1), g.a.child_node(node, 0).value))
	}
	return g.a.children_of(node).any(g.multiplies_itself(it))
}

fn (g &Generator) has_product(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .infix && node.op == .mul && g.mentions_ident(id, name) { return true }
	return g.a.children_of(node).any(g.has_product(it, name))
}

// sign_condition says that `later` is not negative if `first` is not.
fn (g &Generator) sign_condition(later Value, first Value) string {
	zero := g.zero_term(first.typ)
	return '(or (bvslt ${first.term} ${zero}) (bvsge ${later.term} ${zero}))'
}

fn (g &Generator) keeps_sign(id flat.NodeId, name string, loop ArbitraryLoop, entry State) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return true }
	node := g.a.node(id)
	if node.kind == .ident && node.value == name && node.is_mut { return false }
	if node.kind == .prefix && node.op == .amp && g.a.children_of(node).any(g.names(it, name)) {
		return false
	}
	if node.kind == .postfix && g.a.children_of(node).any(g.names(it, name)) {
		return node.op == .inc
	}
	if node.kind == .assign && g.a.children_of(node).any(g.names(it, name)) {
		// `x = name` only reads it.
		return node.children_count == 2 && (!g.names(g.a.child(node, 0), name)
			|| (node.op in [.assign, .plus_assign]
				&& g.is_nonnegative(g.a.child(node, 1), name, loop, entry)))
	}
	return g.a.children_of(node).all(g.keeps_sign(it, name, loop, entry))
}

fn (g &Generator) is_nonnegative(id flat.NodeId, name string, loop ArbitraryLoop, entry State) bool {
	node := g.a.node(id)
	return match node.kind {
		.int_literal { true }
		.ident { node.value == name }
		.paren {
			node.children_count == 1 && g.is_nonnegative(g.a.child(node, 0), name, loop, entry)
		}
		.infix {
			node.children_count == 2 && node.op in [.plus, .mul, .div]
				&& g.is_nonnegative(g.a.child(node, 0), name, loop, entry)
				&& g.is_nonnegative(g.a.child(node, 1), name, loop, entry)
		}
		.cast_expr {
			node.children_count == 1 && node.value_text() in ['int', 'i16', 'i32', 'i64', 'isize']
				&& (g.is_byte(g.a.child(node, 0), loop, entry, 0)
					|| g.is_nonnegative(g.a.child(node, 0), name, loop, entry))
		}
		else { false }
	}
}

// is_byte reports whether an expression has type `u8`, which no cast to a wider type makes
// negative.
fn (g &Generator) is_byte(id flat.NodeId, loop ArbitraryLoop, entry State, depth int) bool {
	if depth > 4 { return false }
	node := g.a.node(id)
	match node.kind {
		.paren {
			return node.children_count == 1 && g.is_byte(g.a.child(node, 0), loop, entry, depth + 1)
		}
		.infix {
			return node.op == .minus && node.children_count == 2
				&& g.is_byte(g.a.child(node, 0), loop, entry, depth + 1)
				&& g.a.child_node(node, 1).kind == .char_literal
		}
		.ident {
			if node.value == loop.element { return g.holds_bytes(g.looped_value(loop, entry)) }
			if binding := entry.bindings[node.value] { return binding.value.typ == .unsigned8 }
			for statement_id in loop.body {
				statement := g.a.node(statement_id)
				if statement.kind == .decl_assign && statement.children_count == 2
					&& g.names(g.a.child(statement, 0), node.value) {
					return g.is_byte(g.a.child(statement, 1), loop, entry, depth + 1)
				}
			}
			return false
		}
		.index {
			if node.children_count != 2 || node.value != '' { return false }
			base := g.a.child_node(node, 0)
			if base.kind != .ident { return false }
			return g.holds_bytes((entry.bindings[base.value] or { return false }).value)
		}
		else { return false }
	}
}

fn (g &Generator) holds_bytes(value Value) bool {
	return value.typ == .text || (value.typ == .array && value.element_type == .unsigned8)
}

// looped_value returns the string or array whose elements a loop visits.
fn (g &Generator) looped_value(loop ArbitraryLoop, entry State) Value {
	if loop.form != .snapshot { return loop.array }
	source := g.a.node(loop.source)
	if source.kind != .ident { return Value{} }
	return (entry.bindings[source.value] or { return Value{} }).value
}
