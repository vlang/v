// Partial evaluation over the flat AST: constant propagation, constant
// folding and removal of branches whose condition is known at compile time.
//
// The pass is deliberately small and conservative. It rewrites only what it
// can justify from literals and `const` declarations, never reassociates
// floating point, and leaves a branch in place whenever the enclosing context
// expects an expression instead of a statement.
module transform

import v.flat

// ConstValue is a literal known at compile time, stored the way the flat AST
// stores it: `kind` is the literal node kind and `value` is its raw text (a
// string literal keeps its content without quotes).
pub struct ConstValue {
pub:
	kind  flat.NodeKind
	value string
}

// PartialEvalConfig holds the constants and constant functions the pass may
// substitute. Use collect_partial_eval_config to build it from a file.
pub struct PartialEvalConfig {
pub:
	consts    map[string]ConstValue
	fn_consts map[string]ConstValue
}

// PartialEvalResult reports what one pass changed.
pub struct PartialEvalResult {
pub mut:
	folded_idents      int
	folded_calls       int
	folded_expressions int
	pruned_branches    int
}

// partial_eval runs the pass over every file root of `a`.
pub fn partial_eval(mut a flat.FlatAst, config PartialEvalConfig) PartialEvalResult {
	mut result := PartialEvalResult{}
	for raw_id in a.file_node_ids {
		root := flat.NodeId(raw_id)
		partial_eval_node(mut a, root, config, mut result)
	}
	return result
}

// collect_partial_eval_config gathers scalar `const` declarations and
// zero-argument functions whose body is a single constant return.
//
// The function scan is one level deep on purpose: a later pass can iterate it
// to a fixed point, but one level is enough to remove the common
// `default_x()` accessors without risking unbounded unfolding.
pub fn collect_partial_eval_config(a &flat.FlatAst) PartialEvalConfig {
	mut consts := map[string]ConstValue{}
	for raw_id in a.file_node_ids {
		collect_const_values(a, flat.NodeId(raw_id), mut consts)
	}
	mut fn_consts := map[string]ConstValue{}
	for raw_id in a.file_node_ids {
		collect_fn_constants(a, flat.NodeId(raw_id), consts, mut fn_consts)
	}
	return PartialEvalConfig{
		consts:    consts
		fn_consts: fn_consts
	}
}

// collect_const_values records every const field whose value is a scalar literal.
fn collect_const_values(a &flat.FlatAst, id flat.NodeId, mut consts map[string]ConstValue) {
	node := a.node(id)
	if node.kind == .const_field {
		kids := a.children_of(node)
		if kids.len > 0 {
			if value := literal_value(a, kids[0]) {
				consts[node.value_text()] = value
			}
		}
	}
	for child in a.children_of(node) {
		collect_const_values(a, child, mut consts)
	}
}

// collect_fn_constants records parameterless functions that just return a constant.
fn collect_fn_constants(a &flat.FlatAst, id flat.NodeId, consts map[string]ConstValue, mut fn_consts map[string]ConstValue) {
	node := a.node(id)
	if node.kind == .fn_decl {
		kids := a.children_of(node)
		mut has_params := false
		for kid in kids {
			if a.node(kid).kind == .param {
				has_params = true
			}
		}
		if !has_params && kids.len == 1 && a.node(kids[0]).kind == .return_stmt {
			ret_kids := a.children_of(a.node(kids[0]))
			if ret_kids.len == 1 {
				if value := eval_const_expr(a, ret_kids[0], consts) {
					fn_consts[node.value_text()] = value
				}
			}
		}
	}
	for child in a.children_of(node) {
		collect_fn_constants(a, child, consts, mut fn_consts)
	}
}

// literal_value reads a literal node as a ConstValue.
fn literal_value(a &flat.FlatAst, id flat.NodeId) ?ConstValue {
	node := a.node(id)
	match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal {
			return ConstValue{
				kind:  node.kind
				value: node.value_text()
			}
		}
		else {
			return none
		}
	}
}

// eval_const_expr evaluates the constant subset used by the pass.
fn eval_const_expr(a &flat.FlatAst, id flat.NodeId, consts map[string]ConstValue) ?ConstValue {
	node := a.node(id)
	if value := literal_value(a, id) {
		return value
	}
	match node.kind {
		.ident {
			return consts[node.value_text()] or { none }
		}
		.paren {
			kids := a.children_of(node)
			if kids.len == 1 {
				return eval_const_expr(a, kids[0], consts)
			}
		}
		.infix {
			kids := a.children_of(node)
			if kids.len == 2 {
				left := eval_const_expr(a, kids[0], consts) or { return none }
				right := eval_const_expr(a, kids[1], consts) or { return none }
				return fold_binary(left, node.op, right)
			}
		}
		else {}
	}
	return none
}

// partial_eval_node rewrites one node and its children, returning the node
// that should replace `id` in its parent.
fn partial_eval_node(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	match node.kind {
		.ident {
			if value := config.consts[node.value_text()] {
				result.folded_idents++
				return const_node(mut a, value)
			}
		}
		.infix {
			return fold_infix(mut a, id, config, mut result)
		}
		.call {
			return fold_call(mut a, id, config, mut result)
		}
		.if_expr {
			return fold_if(mut a, id, config, mut result)
		}
		else {}
	}
	kids := a.children_of(node)
	for i, kid in kids {
		new_kid := partial_eval_node(mut a, kid, config, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
	}
	return id
}

// fold_infix folds constant operands and short-circuits logical operators.
fn fold_infix(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	kids := a.children_of(node)
	mut new_kids := []flat.NodeId{cap: kids.len}
	for i, kid in kids {
		new_kid := partial_eval_node(mut a, kid, config, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
		new_kids << new_kid
	}
	if new_kids.len != 2 {
		return id
	}
	left := a.node(new_kids[0])
	if left.kind == .bool_literal {
		left_value := left.value_text() == 'true'
		if node.op == .logical_and {
			result.folded_expressions++
			return if left_value { new_kids[1] } else { new_kids[0] }
		}
		if node.op == .logical_or {
			result.folded_expressions++
			return if left_value { new_kids[0] } else { new_kids[1] }
		}
	}
	if left_value := literal_value(a, new_kids[0]) {
		if right_value := literal_value(a, new_kids[1]) {
			if folded := fold_binary(left_value, node.op, right_value) {
				result.folded_expressions++
				return const_node(mut a, folded)
			}
		}
	}
	return id
}

// fold_call replaces a call to a parameterless constant function with its value.
fn fold_call(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	kids := a.children_of(node)
	if kids.len == 1 {
		callee := a.node(kids[0])
		if callee.kind == .ident {
			if value := config.fn_consts[callee.value_text()] {
				result.folded_calls++
				return const_node(mut a, value)
			}
		}
	}
	for i, kid in kids {
		new_kid := partial_eval_node(mut a, kid, config, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
	}
	return id
}

// fold_if keeps exactly one branch when the condition is a known boolean and
// the if is a statement. In expression position the if is left intact.
fn fold_if(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	kids := a.children_of(node)
	if kids.len < 2 {
		return id
	}
	cond_id := partial_eval_node(mut a, kids[0], config, mut result)
	if cond_id != kids[0] {
		a.set_child_slot(id, int(node.children_start), cond_id)
	}
	cond := a.node(cond_id)
	if cond.kind != .bool_literal {
		for i in 1 .. kids.len {
			new_branch := partial_eval_node(mut a, kids[i], config, mut result)
			if new_branch != kids[i] {
				a.set_child_slot(id, int(node.children_start) + i, new_branch)
			}
		}
		return id
	}
	parent := a.parent(id)
	if parent != flat.empty_node && a.node(parent).kind !in [.block, .fn_decl] {
		return id
	}
	want_true := cond.value_text() == 'true'
	chosen := if want_true {
		if kids.len > 1 { kids[1] } else { a.add(.block) }
	} else {
		if kids.len > 2 { kids[2] } else { a.add(.block) }
	}
	result.pruned_branches++
	return partial_eval_node(mut a, chosen, config, mut result)
}

// const_node appends a literal node for `value`.
fn const_node(mut a flat.FlatAst, value ConstValue) flat.NodeId {
	return a.add_val(value.kind, value.value)
}

// fold_binary computes a literal operation, or returns none when the result
// is not exactly representable or the operation is not supported.
fn fold_binary(left ConstValue, op flat.Op, right ConstValue) ?ConstValue {
	if left.kind == .int_literal && right.kind == .int_literal {
		l := left.value.i64()
		r := right.value.i64()
		if (op == .div || op == .mod) && r == 0 {
			return none
		}
		if op in [.left_shift, .right_shift] && (r < 0 || r >= 64) {
			return none
		}
		value := match op {
			.plus { l + r }
			.minus { l - r }
			.mul { l * r }
			.div { l / r }
			.mod { l % r }
			.eq { i64(bool_to_int(l == r)) }
			.ne { i64(bool_to_int(l != r)) }
			.lt { i64(bool_to_int(l < r)) }
			.gt { i64(bool_to_int(l > r)) }
			.le { i64(bool_to_int(l <= r)) }
			.ge { i64(bool_to_int(l >= r)) }
			.amp { l & r }
			.pipe { l | r }
			.xor { l ^ r }
			.left_shift { l << u64(r) }
			.right_shift { l >> u64(r) }
			else { return none }
		}
		if op in [.eq, .ne, .lt, .gt, .le, .ge] {
			return ConstValue{
				kind:  .bool_literal
				value: if value != 0 { 'true' } else { 'false' }
			}
		}
		// Keep the value in the 32-bit range so the fold is valid for both
		// 32-bit and 64-bit `int` targets.
		if value < i64(-2147483648) || value > i64(2147483647) {
			return none
		}
		return ConstValue{
			kind:  .int_literal
			value: value.str()
		}
	}
	if left.kind == .string_literal && right.kind == .string_literal && op == .plus {
		return ConstValue{
			kind:  .string_literal
			value: left.value + right.value
		}
	}
	if left.kind == .bool_literal && right.kind == .bool_literal {
		l := left.value == 'true'
		r := right.value == 'true'
		value := match op {
			.eq { l == r }
			.ne { l != r }
			.logical_and { l && r }
			.logical_or { l || r }
			else { return none }
		}
		return ConstValue{
			kind:  .bool_literal
			value: if value { 'true' } else { 'false' }
		}
	}
	return none
}

fn bool_to_int(value bool) int {
	return if value { 1 } else { 0 }
}
