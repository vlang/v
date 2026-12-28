module types

import v.flat

// fastdfa_state is what the opt-in lint knows about a local's value.
enum FastdfaState {
	unknown
	uninitialized
	none
	null
	value
}

struct FastdfaFlow {
mut:
	states map[string]FastdfaState
	poison map[string]bool // locals whose address was taken or passed to a call
}

struct FastdfaGuard {
	name        string
	true_state  FastdfaState
	false_state FastdfaState
}

fn new_fastdfa_flow() FastdfaFlow {
	return FastdfaFlow{
		states: map[string]FastdfaState{}
		poison: map[string]bool{}
	}
}

fn (f &FastdfaFlow) clone() FastdfaFlow {
	return FastdfaFlow{
		states: f.states.clone()
		poison: f.poison.clone()
	}
}

fn (mut f FastdfaFlow) set(name string, state FastdfaState) {
	if name == '' || name == '_' || f.poison[name] {
		f.states[name] = .unknown
		return
	}
	f.states[name] = state
}

fn fastdfa_join(a FastdfaFlow, b FastdfaFlow, a_exits bool, b_exits bool) FastdfaFlow {
	if a_exits && b_exits {
		return a
	}
	if a_exits {
		return b
	}
	if b_exits {
		return a
	}
	mut joined := a.clone()
	for name, state in b.states {
		if joined.states[name] != state {
			joined.states[name] = .unknown
		}
	}
	for name in b.poison.keys() {
		joined.poison[name] = true
	}
	return joined
}

// check_fastdfa_fn runs the cheap, conservative data flow lint on one checked
// function body. It deliberately gives up on loops, gotos, closures, defer,
// select, comptime control flow, inline assembly, address-taken locals and
// non-straight-line statements rather than risk false positives, matching D's
// variable-centric fastdfa philosophy.
fn (mut tc TypeChecker) check_fastdfa_fn(fn_id flat.NodeId, node flat.Node) {
	if !tc.fastdfa || !tc.should_diagnose(fn_id) || !tc.valid_node_id(fn_id) {
		return
	}
	mut flow := new_fastdfa_flow()
	if !tc.fastdfa_prepare_fn(&node, mut flow) {
		return
	}
	tc.fastdfa_walk_sequence(&node, 0, mut flow)
}

// fastdfa_prepare_fn rejects functions whose control flow is too complex to
// track cheaply, and poison-marks locals whose address escapes.
fn (mut tc TypeChecker) fastdfa_prepare_fn(node &flat.Node, mut flow FastdfaFlow) bool {
	mut stack := []flat.NodeId{cap: 64}
	for child in tc.a.children_of(node) {
		stack << child
	}
	for stack.len > 0 {
		id := stack.pop()
		if !tc.valid_node_id(id) {
			continue
		}
		n := tc.a.node(id)
		if n.kind in [.for_stmt, .for_in_stmt, .match_stmt, .goto_stmt, .label_stmt, .defer_stmt,
			.select_stmt, .comptime_if, .comptime_for, .asm_stmt, .lambda_expr, .fn_literal,
			.spawn_expr, .lock_expr, .selector_assign, .index_assign] {
			return false
		}
		if n.kind == .prefix && n.op == .amp && n.children_count == 1 {
			inner := tc.a.node(tc.a.child(n, 0))
			if inner.kind == .ident {
				flow.poison[inner.value] = true
			}
		}
		for child in tc.a.children_of(n) {
			stack << child
		}
	}
	return true
}

// fastdfa_walk_sequence audits one block, returning true when every path exits.
fn (mut tc TypeChecker) fastdfa_walk_sequence(parent &flat.Node, body_start int, mut flow FastdfaFlow) bool {
	mut exits := false
	for i in body_start .. parent.children_count {
		id := tc.a.child(parent, i)
		if !tc.valid_node_id(id) {
			continue
		}
		stmt := tc.a.node(id)
		if stmt.kind in [.param, .fn_contract, .module_decl, .import_decl, .directive] {
			continue
		}
		if exits {
			break
		}
		exits = tc.fastdfa_walk_stmt(stmt, mut flow)
	}
	return exits
}

fn (mut tc TypeChecker) fastdfa_walk_stmt(node &flat.Node, mut flow FastdfaFlow) bool {
	match node.kind {
		.decl_assign, .assign {
			// Only the RHS is read; the LHS is handled by apply_assign.
			for i in 1 .. node.children_count {
				tc.fastdfa_visit_expr_id(tc.a.child(node, i), mut flow)
			}
			tc.fastdfa_apply_assign(node, mut flow)
			return false
		}
		.expr_stmt, .assert_stmt {
			tc.fastdfa_visit_expr(node, mut flow)
			return false
		}
		.return_stmt, .break_stmt, .continue_stmt {
			tc.fastdfa_visit_expr(node, mut flow)
			return true
		}
		.if_expr {
			return tc.fastdfa_walk_if(node, mut flow)
		}
		.block {
			return tc.fastdfa_walk_sequence(node, 0, mut flow)
		}
		.debugger_stmt {
			return false
		}
		else {
			// fastdfa_prepare_fn already ruled out the other statement kinds.
			return false
		}
	}
}

fn (mut tc TypeChecker) fastdfa_walk_if(node &flat.Node, mut flow FastdfaFlow) bool {
	if node.children_count < 2 {
		return false
	}
	cond_id := tc.a.child(node, 0)
	tc.fastdfa_visit_expr(tc.a.node(cond_id), mut flow)

	guard := tc.fastdfa_guard_fact(cond_id)
	mut then_flow := flow.clone()
	mut else_flow := flow.clone()
	if guard.name != '' {
		then_flow.set(guard.name, guard.true_state)
		else_flow.set(guard.name, guard.false_state)
	}
	then_id := tc.a.child(node, 1)
	then_exits := tc.fastdfa_walk_branch_stmt(then_id, mut then_flow)
	mut else_exits := false
	if node.children_count >= 3 {
		else_exits = tc.fastdfa_walk_branch_stmt(tc.a.child(node, 2), mut else_flow)
	}
	flow = fastdfa_join(then_flow, else_flow, then_exits, else_exits)
	return then_exits && else_exits
}

fn (mut tc TypeChecker) fastdfa_walk_branch_stmt(id flat.NodeId, mut flow FastdfaFlow) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .block {
		return tc.fastdfa_walk_sequence(node, 0, mut flow)
	}
	return tc.fastdfa_walk_stmt(node, mut flow)
}

// fastdfa_guard_fact recognizes only a direct `x == none` or `x != none` test.
fn (mut tc TypeChecker) fastdfa_guard_fact(cond_id flat.NodeId) FastdfaGuard {
	if !tc.valid_node_id(cond_id) {
		return FastdfaGuard{}
	}
	cond := tc.a.node(cond_id)
	if cond.kind != .infix || cond.op !in [.eq, .ne] || cond.children_count != 2 {
		return FastdfaGuard{}
	}
	left := tc.a.node(tc.a.child(cond, 0))
	right := tc.a.node(tc.a.child(cond, 1))
	mut name := ''
	if left.kind == .ident && right.kind == .none_expr {
		name = left.value
	} else if right.kind == .ident && left.kind == .none_expr {
		name = right.value
	}
	if name == '' {
		return FastdfaGuard{}
	}
	if cond.op == .ne {
		return FastdfaGuard{ name: name, true_state: .value, false_state: .none }
	}
	return FastdfaGuard{ name: name, true_state: .none, false_state: .value }
}

fn (mut tc TypeChecker) fastdfa_apply_assign(node &flat.Node, mut flow FastdfaFlow) {
	if node.children_count == 0 {
		return
	}
	lhs := tc.a.node(tc.a.child(node, 0))
	if node.kind == .decl_assign && node.children_count < 2 {
		if lhs.kind == .ident {
			flow.set(lhs.value, .uninitialized)
		}
		return
	}
	if node.children_count < 2 || node.op != .assign || lhs.kind != .ident {
		// Destructuring, compound assignment or a non-local target: forget names.
		tc.fastdfa_forget_children(node, mut flow)
		return
	}
	state := tc.fastdfa_rhs_state(tc.a.child(node, 1))
	flow.set(lhs.value, state)
}

fn (mut tc TypeChecker) fastdfa_rhs_state(rhs_id flat.NodeId) FastdfaState {
	if !tc.valid_node_id(rhs_id) {
		return .unknown
	}
	rhs := tc.a.node(rhs_id)
	if rhs.kind == .none_expr {
		return .none
	}
	if rhs.kind == .cast_expr && rhs.children_count == 1 {
		src := rhs.value_text()
		inner := tc.a.node(tc.a.child(rhs, 0))
		if src.starts_with('?') && inner.kind == .none_expr {
			return .none
		}
		if src.starts_with('&') && tc.fastdfa_is_unsafe_nil_block(inner) {
			return .null
		}
	}
	return .unknown
}

fn (mut tc TypeChecker) fastdfa_is_unsafe_nil_block(node &flat.Node) bool {
	if node.kind != .block || node.value != 'unsafe' || node.children_count != 1 {
		return false
	}
	inner := tc.a.node(tc.a.child(node, 0))
	if inner.kind == .nil_literal {
		return true
	}
	if inner.kind == .expr_stmt && inner.children_count == 1 {
		return tc.a.node(tc.a.child(inner, 0)).kind == .nil_literal
	}
	return false
}

fn (mut tc TypeChecker) fastdfa_visit_expr(node &flat.Node, mut flow FastdfaFlow) {
	for child in tc.a.children_of(node) {
		tc.fastdfa_visit_expr_id(child, mut flow)
	}
}

fn (mut tc TypeChecker) fastdfa_visit_expr_id(id flat.NodeId, mut flow FastdfaFlow) {
	if !tc.valid_node_id(id) {
		return
	}
	n := tc.a.node(id)
	tc.fastdfa_check_read(id, n, &flow)
	for child in tc.a.children_of(n) {
		tc.fastdfa_visit_expr_id(child, mut flow)
	}
	if n.kind == .call {
		// A call may mutate locals through a mutable argument or pointer.
		tc.fastdfa_forget_children(n, mut flow)
	}
}

fn (mut tc TypeChecker) fastdfa_check_read(id flat.NodeId, node &flat.Node, flow &FastdfaFlow) {
	// A plain read of a local with no initializer is definite even without a deref.
	if node.kind == .ident && flow.states[node.value] == .uninitialized {
		tc.record_warning_at(.compile_error,
			'fastdfa: definite uninitialized read of local `${node.value}`', id, node.pos)
		return
	}
	mut target_id := flat.empty_node
	mut read_kind := ''
	if node.kind == .or_expr && node.value in ['?', ''] && node.children_count >= 1 {
		target_id = tc.a.child(node, 0)
		read_kind = 'none'
	} else if node.kind == .prefix && node.op == .mul && node.children_count == 1 {
		target_id = tc.a.child(node, 0)
		read_kind = 'null'
	}
	if read_kind == '' || !tc.valid_node_id(target_id) {
		return
	}
	target := tc.a.node(target_id)
	if target.kind != .ident {
		return
	}
	// An absent key has the zero value .unknown.
	state := flow.states[target.value]
	msg := match state {
		.uninitialized {
			'fastdfa: definite uninitialized read of local `${target.value}`'
		}
		.none {
			if read_kind == 'none' {
				'fastdfa: definite none dereference of `${target.value}`'
			} else {
				''
			}
		}
		.null {
			if read_kind == 'null' {
				'fastdfa: definite null dereference of `${target.value}`'
			} else {
				''
			}
		}
		else {
			''
		}
	}
	if msg.len > 0 {
		tc.record_warning_at(.compile_error, msg, target_id, target.pos)
	}
}

fn (mut tc TypeChecker) fastdfa_forget_children(node &flat.Node, mut flow FastdfaFlow) {
	for child in tc.a.children_of(node) {
		tc.fastdfa_forget_subtree(child, mut flow)
	}
}

fn (mut tc TypeChecker) fastdfa_forget_subtree(id flat.NodeId, mut flow FastdfaFlow) {
	if !tc.valid_node_id(id) {
		return
	}
	n := tc.a.node(id)
	if n.kind == .ident {
		flow.states[n.value] = .unknown
	}
	for child in tc.a.children_of(n) {
		tc.fastdfa_forget_subtree(child, mut flow)
	}
}
