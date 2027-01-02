module c

import v.gen.c.naming { sum_field_name }
import v.flat
import v.types

struct MultiReturnTailParts {
	prefix_count int
	values       []flat.NodeId
}

// Longer `else if` chains are emitted as a sequence of `if` statements that jump past
// the rest of the chain. Each `else if` nests the remaining chain in the C grammar, and
// MSVC fails with C1026 (parser stack overflow) after a few hundred nested arms, which
// a dense lowered `match` reaches easily.
const max_nested_else_if_arms = 128

// if_chain_is_long reports whether the `else if` chain starting at node has more than
// max_nested_else_if_arms links.
fn (g &FlatGen) if_chain_is_long(node &flat.Node) bool {
	mut cur := unsafe { node }
	for _ in 0 .. max_nested_else_if_arms {
		if cur.children_count <= 2 {
			return false
		}
		cur = g.a.child_node(cur, 2)
		if cur.kind != .if_expr {
			return false
		}
	}
	return cur.children_count > 2 && g.a.child_node(cur, 2).kind == .if_expr
}

// gen_if emits if output for c.
@[direct_array_access]
fn (mut g FlatGen) gen_if(node flat.Node) {
	// Iterate the `else if` chain rather than recursing through gen_if/gen_if_else for
	// each link. A lowered match can produce hundreds of chained `if_expr` nodes (one
	// per arm); recursing once per arm overflows the stack on big matches.
	mut cur := node
	// A chain longer than max_nested_else_if_arms ends every taken arm with
	// `goto chain_end;`, so the following arms are plain `if` statements, not `else if`.
	mut chain_end := ''
	if g.if_chain_is_long(&cur) && g.a.child_node(&cur, 0).kind != .decl_assign {
		chain_end = '__v_if_chain_end_${g.tmp_count}'
		g.tmp_count++
	}
	for {
		if cur.children_count < 2 {
			break
		}
		cond_id := g.a.child(&cur, 0)
		if !g.valid_node_id(cond_id) {
			break
		}
		cond := g.a.nodes[int(cond_id)]
		if cond.kind == .decl_assign {
			// Only the first arm reaches here: guard `else if` arms recurse below.
			g.gen_if_guard(cur, cond)
			return
		}
		if cond.kind != .empty {
			hint := g.if_cond_branch_hint(cond, cur)
			g.write('if (')
			if hint.len > 0 {
				g.write('${hint}(')
			}
			g.gen_expr(cond_id)
			if hint.len > 0 {
				g.write(')')
			}
			g.writeln(') {')
		} else {
			g.writeln('{')
		}
		g.push_scope()
		defer_start := g.defers.len
		g.indent++
		g.enter_conditional_branch(true)
		if cond.kind == .is_expr {
			g.smartcast_is_expr(&cond)
		}
		then_id := g.a.child(&cur, 1)
		mut then_scope_drops_consumed := false
		mut then_scope_drop_prefix_count := 0
		if g.valid_node_id(then_id) {
			then_block := g.a.nodes[int(then_id)]
			then_scope_drop_prefix_count = g.block_scope_drop_prefix_count(then_block)
			then_scope_drops_consumed = g.gen_branch_block_children(then_block, 1 + then_scope_drop_prefix_count)
			if !g.block_consumes_scope_ownership_drops(then_block) {
				then_scope_drops_consumed = true
			}
		}
		then_exits := g.stmt_tail_exits(then_id)
		if !then_exits {
			g.gen_defers_from(defer_start)
			if !cur.skip_ownership_drops() && !then_scope_drops_consumed {
				g.gen_scope_ownership_drop_count(then_scope_drop_prefix_count)
				g.gen_scope_ownership_drops()
			}
		} else {
			g.skip_unreachable_scope_defers(defer_start)
			if !cur.skip_ownership_drops() && !then_scope_drops_consumed {
				// Keep checker cleanup-site indices aligned without emitting unreachable code.
				g.take_scope_ownership_drop_count(1 + then_scope_drop_prefix_count)
			}
		}
		g.trim_defers(defer_start)
		g.leave_conditional_branch()
		if chain_end.len > 0 && !then_exits {
			g.writeln('goto ${chain_end};')
		}
		g.indent--
		g.pop_scope()
		// else handling — continue the loop for a plain `else if`, recurse only for the
		// rare guard-else (`else if x := ...`).
		if cur.children_count <= 2 {
			g.writeln('}')
			break
		}
		else_id := g.a.child(&cur, 2)
		if !g.valid_node_id(else_id) {
			g.writeln('}')
			break
		}
		else_node := g.a.nodes[int(else_id)]
		if else_node.kind == .if_expr {
			else_cond_id := g.a.child(&else_node, 0)
			else_cond_is_guard := if g.valid_node_id(else_cond_id) {
				g.a.nodes[int(else_cond_id)].kind == .decl_assign
			} else {
				false
			}
			if else_cond_is_guard {
				g.writeln('} else {')
				g.push_scope()
				g.indent++
				g.gen_if(else_node)
				g.indent--
				g.pop_scope()
				g.writeln('}')
				break
			}
			if chain_end.len > 0 {
				g.writeln('}')
			} else {
				g.write('} else ')
			}
			cur = else_node
			continue
		} else if else_node.kind == .block {
			g.writeln('} else {')
			g.push_scope()
			else_defer_start := g.defers.len
			g.indent++
			g.enter_conditional_branch(true)
			mut else_scope_drops_consumed := false
			else_scope_drop_prefix_count := g.block_scope_drop_prefix_count(else_node)
			else_scope_drops_consumed = g.gen_branch_block_children(else_node, 1 + else_scope_drop_prefix_count)
			if !g.block_consumes_scope_ownership_drops(else_node) {
				else_scope_drops_consumed = true
			}
			if !g.stmt_tail_exits(else_id) {
				g.gen_defers_from(else_defer_start)
				if !cur.skip_ownership_drops() && !else_scope_drops_consumed {
					g.gen_scope_ownership_drop_count(else_scope_drop_prefix_count)
					g.gen_scope_ownership_drops()
				}
			} else {
				g.skip_unreachable_scope_defers(else_defer_start)
				if !cur.skip_ownership_drops() && !else_scope_drops_consumed {
					g.take_scope_ownership_drop_count(1 + else_scope_drop_prefix_count)
				}
			}
			g.trim_defers(else_defer_start)
			g.leave_conditional_branch()
			g.indent--
			g.pop_scope()
			g.writeln('}')
			break
		} else {
			g.writeln('}')
			break
		}
	}
	if chain_end.len > 0 {
		g.writeln('${chain_end}: {}')
	}
}

fn (g &FlatGen) if_cond_branch_hint(cond flat.Node, cur flat.Node) string {
	if cond.kind == .prefix && cond.op == .not && cond.children_count == 1 {
		inner := g.a.nodes[int(g.a.child(&cond, 0))]
		if inner.kind == .selector && inner.value == 'ok' && inner.children_count == 1 {
			base := g.a.nodes[int(g.a.child(&inner, 0))]
			if base.kind == .ident && base.value.starts_with('__Oo_') && cur.children_count >= 2
				&& g.stmt_tail_exits(g.a.child(&cur, 1)) {
				return '_unlikely_'
			}
		}
		return ''
	}
	if cond.kind == .selector && cond.value == 'ok' && cond.children_count == 1 {
		base := g.a.nodes[int(g.a.child(&cond, 0))]
		if base.kind == .ident && base.value.starts_with('__Oo_') && cur.children_count > 2
			&& g.stmt_tail_exits(g.a.child(&cur, 2)) {
			return '_likely_'
		}
	}
	return ''
}

fn (g &FlatGen) is_transformed_return_stmt(id flat.NodeId) bool {
	if !g.valid_node_id(id) {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind != .return_stmt {
		return false
	}
	if _ := transformed_return_source_id(node.value) {
		return true
	}
	return false
}

fn (mut g FlatGen) gen_branch_block_children(block flat.Node, tail_scope_drop_count int) bool {
	for i in 0 .. block.children_count {
		child_id := g.a.child(&block, i)
		if !g.valid_node_id(child_id) {
			continue
		}
		if i == block.children_count - 1
			&& g.gen_transformed_tail_return_with_scope_drop_count(child_id, tail_scope_drop_count) {
			return true
		}
		g.gen_node(child_id)
	}
	return false
}

fn (mut g FlatGen) gen_transformed_tail_return_with_scope_drop_count(id flat.NodeId, count int) bool {
	if !g.is_transformed_return_stmt(id) {
		return false
	}
	if g.defers.len > 0 || g.fn_defers.len > 0 {
		if _ := transformed_return_source_id(g.a.nodes[int(id)].value) {
			// The checker records the nested blocks of the defers that run at this return
			// before the scopes of the branch, so the caller takes the branch scopes after
			// the return. The record of the return already lists the locals of the branch.
			return false
		}
	}
	old_pending := g.pending_return_scope_drops.clone()
	g.pending_return_scope_drops = g.take_scope_ownership_drop_count(count)
	g.gen_node(id)
	g.pending_return_scope_drops = old_pending
	return true
}

// skip_unreachable_scope_defers keeps the ownership records in step at the end of a
// branch that always exits. The checker runs the defers of the branch at the end of its
// scope and records the cleanup of their nested blocks, so they are generated here and
// then removed, as no code after the exit can run.
fn (mut g FlatGen) skip_unreachable_scope_defers(defer_start int) {
	if defer_start >= g.defers.len {
		return
	}
	start := g.sb.len
	line_start := g.line_start
	g.gen_defers_from(defer_start)
	g.sb.go_back_to(start)
	g.line_start = line_start
}

fn (mut g FlatGen) take_scope_ownership_drop_count(count int) []types.OwnershipDropEntry {
	mut entries := []types.OwnershipDropEntry{}
	for _ in 0 .. count {
		for entry in g.take_scope_ownership_drops() {
			entries << entry
		}
	}
	return entries
}

// smartcast_is_expr supports smartcast is expr handling for FlatGen.
fn (mut g FlatGen) smartcast_is_expr(cond &flat.Node) {
	expr_id := g.a.child(cond, 0)
	expr_node := g.a.nodes[int(expr_id)]
	if expr_node.kind == .ident {
		sum_type := g.tc.resolve_type(expr_id)
		clean_sum0 := types.unwrap_pointer(sum_type)
		mut clean_sum := clean_sum0
		if clean_sum0 is types.Alias {
			clean_sum = clean_sum0.base_type
		}
		if clean_sum is types.SumType {
			variant_name_id := g.resolve_variant(clean_sum.source_type_id(), cond.source_value_id())
			variant_name := flat.source_type_name(variant_name_id)
			variant_type := g.tc.parse_type(variant_name_id)
			if variant_type is types.Void {
				return
			}
			variant_ct := g.tc.c_type(variant_type)
			field_name := sum_field_name(variant_name)
			var_name := g.local_cname(expr_node.value)
			tmp := g.tmp_name()
			payload := g.sum_pointer_payload_expr(variant_type, '${var_name}.${field_name}')
			g.writeln('${variant_ct} ${tmp} = ${payload};')
			g.writeln('${variant_ct} ${var_name} = ${tmp};')
			g.tc.cur_scope.insert_id(expr_node.name_id(), expr_node.value, variant_type)
		}
	}
}

// expr_key supports expr key handling for FlatGen.
fn (g &FlatGen) expr_key(id flat.NodeId) string {
	node := g.a.nodes[int(id)]
	if node.kind == .ident {
		return node.value
	}
	if node.kind == .selector && node.children_count > 0 {
		base_key := g.expr_key(g.a.child(&node, 0))
		if base_key.len > 0 {
			return '${base_key}.${node.value}'
		}
	}
	return ''
}

// gen_if_guard emits if guard output for c.
fn (mut g FlatGen) gen_if_guard(node flat.Node, cond flat.Node) {
	if cond.children_count < 2 {
		return
	}
	lhs_id := g.a.child(&cond, 0)
	rhs_id := g.a.child(&cond, 1)
	if !g.valid_node_id(lhs_id) || !g.valid_node_id(rhs_id) {
		return
	}
	lhs := g.a.nodes[int(lhs_id)]
	lhs_ids := g.if_guard_lhs_ids(cond)
	rhs := g.a.nodes[int(rhs_id)]
	mut rhs_type := g.optional_source_type_for_expr(rhs_id, g.tc.resolve_type(rhs_id))
	mut rhs_needs_deref := false
	if rhs.kind == .ident && g.current_param_is_mut(rhs.value) {
		if param_type := g.current_param_type(rhs.value) {
			if param_type is types.Pointer {
				base_type := optional_result_unalias_type(param_type.base_type)
				if base_type is types.OptionType || base_type is types.ResultType {
					rhs_type = param_type.base_type
					rhs_needs_deref = true
				}
			}
		}
	}
	var_name := g.local_decl_cname(lhs.value)
	tmp := g.tmp_name()
	defer_start := g.defers.len
	if rhs.kind == .index {
		base_id := g.a.child(rhs, 0)
		base_type := g.usable_expr_type(base_id)
		if base_type is types.Map {
			c_val_type := g.tc.c_type(base_type.value_type)
			c_key_type := g.map_key_temp_c_type(base_type.key_type)
			g.write('void* ${tmp} = map__get_check(&')
			g.gen_map_value_expr(base_id)
			g.write(', &(${c_key_type}[]){')
			g.gen_expr(g.a.child(rhs, 1))
			g.writeln('});')
			g.writeln('if (${tmp} != NULL) {')
			g.push_scope()
			g.indent++
			g.writeln('${c_val_type} ${var_name} = *(${c_val_type}*)${tmp};')
			g.tc.cur_scope.insert_id(lhs.name_id(), lhs.value, base_type.value_type)
		} else {
			opt_ct := g.optional_type_name_for_expr(rhs_id, rhs_type)
			val_ct, val_type := g.optional_value_info(rhs_type, opt_ct)
			g.write('${opt_ct} ${tmp} = ')
			if rhs_needs_deref {
				g.write('*(')
				g.gen_expr(rhs_id)
				g.write(')')
			} else {
				g.gen_expr(rhs_id)
			}
			g.writeln(';')
			g.writeln('if (${tmp}.ok) {')
			g.push_scope()
			g.indent++
			g.gen_if_guard_value_bindings(lhs_ids, val_type, val_ct, tmp)
		}
	} else {
		opt_ct := g.optional_type_name_for_expr(rhs_id, rhs_type)
		val_ct, val_type := g.optional_value_info(rhs_type, opt_ct)
		g.write('${opt_ct} ${tmp} = ')
		if rhs_needs_deref {
			g.write('*(')
			g.gen_expr(rhs_id)
			g.write(')')
		} else {
			g.gen_expr(rhs_id)
		}
		g.writeln(';')
		g.writeln('if (${tmp}.ok) {')
		g.push_scope()
		g.indent++
		g.gen_if_guard_value_bindings(lhs_ids, val_type, val_ct, tmp)
	}
	then_id := g.a.child(&node, 1)
	mut then_scope_drops_consumed := false
	mut then_scope_drop_prefix_count := 0
	if g.valid_node_id(then_id) {
		then_block := g.a.nodes[int(then_id)]
		then_scope_drop_prefix_count = g.block_scope_drop_prefix_count(then_block)
		g.enter_conditional_branch(true)
		then_scope_drops_consumed = g.gen_branch_block_children(then_block, 2 + then_scope_drop_prefix_count)
		g.leave_conditional_branch()
		if !g.block_consumes_scope_ownership_drops(then_block) {
			then_scope_drops_consumed = true
		}
	}
	g.gen_defers_from(defer_start)
	// The checker records the then block scope, then the outer guard-binding scope.
	if !then_scope_drops_consumed {
		g.gen_scope_ownership_drop_count(then_scope_drop_prefix_count)
		g.gen_scope_ownership_drops()
		g.gen_scope_ownership_drops()
	}
	g.trim_defers(defer_start)
	g.indent--
	g.pop_scope()
	g.gen_if_else(node)
}

fn (g &FlatGen) if_guard_lhs_ids(cond flat.Node) []flat.NodeId {
	if cond.children_count < 2 {
		return []flat.NodeId{}
	}
	mut lhs_ids := []flat.NodeId{cap: int(cond.children_count) - 1}
	lhs_ids << g.a.child(&cond, 0)
	for i in 2 .. cond.children_count {
		lhs_ids << g.a.child(&cond, i)
	}
	return lhs_ids
}

fn (mut g FlatGen) gen_if_guard_value_bindings(lhs_ids []flat.NodeId, val_type types.Type, val_ct string, tmp string) {
	if val_type is types.MultiReturn && lhs_ids.len > 1 {
		for i, lhs_id in lhs_ids {
			if i >= val_type.types.len || !g.valid_node_id(lhs_id) {
				break
			}
			lhs := g.a.nodes[int(lhs_id)]
			if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
				continue
			}
			field_type := val_type.types[i]
			lhs_name := g.local_decl_cname(lhs.value)
			if fixed := array_fixed_type(field_type) {
				c_elem, dims := g.fixed_array_decl_parts(fixed)
				g.writeln('${c_elem} ${lhs_name}${dims};')
				g.writeln('memmove(${lhs_name}, ${tmp}.value.arg${i}, sizeof(${lhs_name}));')
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, field_type)
				g.track_local_pointer_storage_decl(lhs, owner, field_type, '')
				continue
			}
			field_ct := g.value_c_type(field_type)
			g.writeln('${field_ct} ${lhs_name} = ${tmp}.value.arg${i};')
			owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, field_type)
			g.track_local_pointer_storage_decl(lhs, owner, field_type, field_ct)
		}
		return
	}
	if lhs_ids.len == 0 || !g.valid_node_id(lhs_ids[0]) {
		return
	}
	lhs := g.a.nodes[int(lhs_ids[0])]
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	lhs_name := g.local_decl_cname(lhs.value)
	if fixed := array_fixed_type(val_type) {
		c_elem, dims := g.fixed_array_decl_parts(fixed)
		g.writeln('${c_elem} ${lhs_name}${dims};')
		g.writeln('memmove(${lhs_name}, ${tmp}.value, sizeof(${lhs_name}));')
		owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, val_type)
		g.track_local_pointer_storage_decl(lhs, owner, val_type, '')
		return
	}
	g.writeln('${val_ct} ${lhs_name} = ${tmp}.value;')
	owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, val_type)
	g.track_local_pointer_storage_decl(lhs, owner, val_type, val_ct)
}

// gen_if_else emits if else output for c.
fn (mut g FlatGen) gen_if_else(node flat.Node) {
	if node.children_count > 2 {
		else_id := g.a.child(&node, 2)
		if !g.valid_node_id(else_id) {
			g.writeln('}')
			return
		}
		else_node := g.a.nodes[int(else_id)]
		if else_node.kind == .if_expr {
			else_cond_id := g.a.child(&else_node, 0)
			else_cond_is_guard := if g.valid_node_id(else_cond_id) {
				g.a.nodes[int(else_cond_id)].kind == .decl_assign
			} else {
				false
			}
			// A long chain is emitted as separate `if` statements, so it needs a block.
			if else_cond_is_guard || g.if_chain_is_long(&else_node) {
				g.writeln('} else {')
				g.push_scope()
				g.indent++
				g.gen_if(else_node)
				g.indent--
				g.pop_scope()
				g.writeln('}')
			} else {
				g.write('} else ')
				g.gen_if(else_node)
			}
		} else if else_node.kind == .block {
			g.writeln('} else {')
			g.push_scope()
			defer_start := g.defers.len
			g.indent++
			g.enter_conditional_branch(true)
			mut else_scope_drops_consumed := false
			else_scope_drop_prefix_count := g.block_scope_drop_prefix_count(else_node)
			else_scope_drops_consumed = g.gen_branch_block_children(else_node, 1 + else_scope_drop_prefix_count)
			if !g.block_consumes_scope_ownership_drops(else_node) {
				else_scope_drops_consumed = true
			}
			g.gen_defers_from(defer_start)
			if !else_scope_drops_consumed {
				g.gen_scope_ownership_drop_count(else_scope_drop_prefix_count)
				g.gen_scope_ownership_drops()
			}
			g.trim_defers(defer_start)
			g.leave_conditional_branch()
			g.indent--
			g.pop_scope()
			g.writeln('}')
		} else {
			g.writeln('}')
		}
	} else {
		g.writeln('}')
	}
}

// gen_if_expr emits if expr output for c.
fn (mut g FlatGen) gen_if_expr(id flat.NodeId, node flat.Node) {
	mut current := node
	mut current_id := id
	mut closing_parens := 0
	for {
		then_block := g.a.child_node(&current, 1)
		mut needs_stmt_expr := g.expected_expr_type is types.MultiReturn
			|| then_block.children_count > 1
		if !needs_stmt_expr && current.children_count > 2 {
			else_node := g.a.child_node(&current, 2)
			if else_node.kind == .block && else_node.children_count > 1 {
				needs_stmt_expr = true
			} else if else_node.kind == .if_expr {
				needs_stmt_expr = true
			}
		}
		if needs_stmt_expr {
			g.gen_if_expr_stmt(current_id, current)
			break
		}
		g.write('(')
		closing_parens++
		g.gen_expr(g.a.child(&current, 0))
		g.write(' ? ')
		if then_block.children_count > 0 {
			last := g.a.child_node(then_block, then_block.children_count - 1)
			if last.kind == .expr_stmt {
				g.gen_expr(g.a.child(last, 0))
			} else {
				g.gen_expr(g.a.child(then_block, then_block.children_count - 1))
			}
		}
		g.write(' : ')
		if current.children_count > 2 {
			else_node := g.a.child_node(&current, 2)
			if else_node.kind == .block {
				if else_node.children_count > 0 {
					last := g.a.child_node(else_node, else_node.children_count - 1)
					mut value_id := g.a.child(else_node, else_node.children_count - 1)
					if last.kind == .expr_stmt {
						value_id = g.a.child(last, 0)
					}
					// Type-name dispatch can have thousands of nested conditional tails.
					if int(value_id) >= 0 && g.a.nodes[int(value_id)].kind == .if_expr
						&& int(value_id) !in g.assert_expr_overrides
						&& int(value_id) !in g.callback_target_overrides {
						current = g.a.nodes[int(value_id)]
						current_id = value_id
						continue
					}
					g.gen_expr(value_id)
				} else {
					g.write('0')
				}
			}
		} else {
			g.write('0')
		}
		break
	}
	for _ in 0 .. closing_parens {
		g.write(')')
	}
}

// gen_if_expr_block emits if expr block output for c.
fn (mut g FlatGen) gen_if_expr_block(block &flat.Node, ret_type types.Type) {
	g.enter_conditional_branch(false)
	if ret_type is types.MultiReturn {
		if g.gen_if_expr_multi_return_block(block, ret_type) {
			if !g.tc.autofree_mode || g.block_consumes_scope_ownership_drops(*block) {
				g.gen_scope_ownership_drops()
			}
			g.leave_conditional_branch()
			return
		}
	}
	for i in 0 .. block.children_count {
		child_id := g.a.child(block, i)
		child := g.a.nodes[int(child_id)]
		if i == block.children_count - 1 {
			if child.kind == .expr_stmt {
				inner_id := g.a.child(child, 0)
				if g.if_expr_tail_has_no_value(inner_id) {
					g.gen_node(child_id)
				} else {
					g.gen_if_expr_tail_assignment(inner_id, ret_type)
				}
			} else if child.kind == .if_expr {
				g.gen_if_expr_tail_assignment(child_id, ret_type)
			} else if g.is_expr_kind(child.kind) {
				if g.if_expr_tail_has_no_value(child_id) {
					g.gen_node(child_id)
				} else {
					g.gen_if_expr_tail_assignment(child_id, ret_type)
				}
			} else {
				g.gen_node(child_id)
			}
		} else {
			g.gen_node(child_id)
		}
	}
	// A block that the compiler makes has no drops of its own. Plain -ownership still takes them
	// here, because its output must not change.
	if !g.tc.autofree_mode || g.block_consumes_scope_ownership_drops(*block) {
		g.gen_scope_ownership_drops()
	}
	g.leave_conditional_branch()
}

fn (mut g FlatGen) gen_if_expr_tail_assignment(value_id flat.NodeId, ret_type types.Type) {
	if array_fixed_type(ret_type) != none {
		g.write('memmove(_ifexpr.ret_arr, ')
		g.gen_fixed_array_copy_source(value_id, ret_type)
		g.writeln(', sizeof(_ifexpr.ret_arr));')
		return
	}
	g.write('_ifexpr = ')
	g.gen_expr(value_id)
	g.writeln(';')
}

fn (mut g FlatGen) if_expr_tail_has_no_value(id flat.NodeId) bool {
	if !g.valid_node_id(id) {
		return false
	}
	if g.is_noreturn_call(id) {
		return true
	}
	return g.tc.resolve_type(id) is types.Void
}

fn (g &FlatGen) multi_return_tail_parts(block &flat.Node, count int) ?MultiReturnTailParts {
	if block.kind != .block || count <= 0 || block.children_count == 0 {
		return none
	}
	last_id := g.a.child(block, block.children_count - 1)
	last := g.a.nodes[int(last_id)]
	if last.kind == .block {
		if nested := g.multi_return_tail_parts(&last, count) {
			if nested.prefix_count == 0 {
				return MultiReturnTailParts{
					prefix_count: int(block.children_count) - 1
					values:       nested.values.clone()
				}
			}
		}
	}
	mut values := []flat.NodeId{}
	for i := int(block.children_count) - 1; i >= 0; i-- {
		child_id := g.a.child(block, i)
		child := g.a.nodes[int(child_id)]
		if child.kind != .expr_stmt || child.children_count == 0 {
			break
		}
		for j := int(child.children_count) - 1; j >= 0; j-- {
			values.prepend(g.a.child(&child, j))
			if values.len == count {
				break
			}
		}
		if values.len == count {
			return MultiReturnTailParts{
				prefix_count: i
				values:       values.clone()
			}
		}
	}
	return none
}

fn (mut g FlatGen) gen_if_expr_multi_return_block(block &flat.Node, ret_type types.MultiReturn) bool {
	parts := g.multi_return_tail_parts(block, ret_type.types.len) or { return false }
	for i in 0 .. parts.prefix_count {
		g.gen_node(g.a.child(block, i))
	}
	ct := g.value_c_type(types.Type(ret_type))
	if g.multi_return_types_have_fixed_array(ret_type.types) {
		tmp := g.gen_multi_return_tail_temp(ct, ret_type.types, parts.values)
		g.writeln('_ifexpr = ${tmp};')
		return true
	}
	g.write('_ifexpr = (${ct}){')
	for i, value_id in parts.values {
		if i > 0 {
			g.write(', ')
		}
		g.write('.arg${i} = ')
		g.gen_expr_with_expected_type(value_id, ret_type.types[i])
	}
	g.writeln('};')
	return true
}

fn (mut g FlatGen) gen_multi_return_block_expr(block &flat.Node, ret_type types.MultiReturn) bool {
	parts := g.multi_return_tail_parts(block, ret_type.types.len) or { return false }
	ct := g.value_c_type(types.Type(ret_type))
	if g.multi_return_types_have_fixed_array(ret_type.types) {
		g.write('({')
		for i in 0 .. parts.prefix_count {
			g.gen_node(g.a.child(block, i))
		}
		tmp := g.gen_multi_return_tail_temp(ct, ret_type.types, parts.values)
		g.write('${tmp};})')
		return true
	}
	if parts.prefix_count == 0 {
		g.write('(${ct}){')
		for i, value_id in parts.values {
			if i > 0 {
				g.write(', ')
			}
			g.write('.arg${i} = ')
			g.gen_expr_with_expected_type(value_id, ret_type.types[i])
		}
		g.write('}')
		return true
	}
	g.write('({')
	for i in 0 .. parts.prefix_count {
		g.gen_node(g.a.child(block, i))
	}
	g.write('${ct} _multi_ret = (${ct}){')
	for i, value_id in parts.values {
		if i > 0 {
			g.write(', ')
		}
		g.write('.arg${i} = ')
		g.gen_expr_with_expected_type(value_id, ret_type.types[i])
	}
	g.write('}; _multi_ret;})')
	return true
}

fn (mut g FlatGen) gen_multi_return_tail_temp(ct string, ret_types []types.Type, values []flat.NodeId) string {
	tmp := g.tmp_name()
	g.writeln('${ct} ${tmp};')
	for i, value_id in values {
		field := '${tmp}.arg${i}'
		if i < ret_types.len {
			if fixed := array_fixed_type(ret_types[i]) {
				g.gen_fixed_array_copy_from_node(field, value_id, fixed)
				continue
			}
			g.write('${field} = ')
			g.gen_expr_with_expected_type(value_id, ret_types[i])
			g.writeln(';')
			continue
		}
		g.write('${field} = ')
		g.gen_expr(value_id)
		g.writeln(';')
	}
	return tmp
}

// is_expr_kind reports whether is expr kind applies in c.
fn (g &FlatGen) is_expr_kind(kind flat.NodeKind) bool {
	return match kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.string_interp, .ident, .infix, .prefix, .postfix, .paren, .call, .selector, .index,
		.if_expr, .struct_init, .field_init, .array_literal, .array_init, .map_init, .fn_literal,
		.or_expr, .cast_expr, .as_expr, .enum_val, .assoc, .range, .nil_literal, .none_expr,
		.spawn_expr, .lock_expr, .lambda_expr, .sizeof_expr, .typeof_expr, .dump_expr,
		.offsetof_expr, .is_expr, .in_expr {
			true
		}
		else {
			false
		}
	}
}

// seed_scope_from_decl converts seed scope from decl data for c.
fn (mut g FlatGen) seed_scope_from_decl(node flat.Node) {
	if node.kind != .decl_assign || node.children_count < 2 {
		return
	}
	lhs := g.a.child_node(&node, 0)
	if lhs.kind != .ident || lhs.value.len == 0 {
		return
	}
	// The declared type annotation is authoritative; resolving the RHS can
	// disagree for lowered temps (`__or_val := <zero []Val>` resolving to the
	// element sum type) and would poison every later use of the binding.
	if node.typ != 0 {
		typ := g.parse_node_type(&node)
		if !decl_annotation_is_unusable(typ, node.typ) {
			g.tc.cur_scope.insert_id(lhs.name_id(), lhs.value, typ)
			return
		}
	}
	rhs_id := g.a.child(&node, 1)
	g.tc.cur_scope.insert_id(lhs.name_id(), lhs.value, g.tc.resolve_type(rhs_id))
}

// if_expr_block_tail_type supports if expr block tail type handling for FlatGen.
fn (mut g FlatGen) if_expr_block_tail_type(block &flat.Node) types.Type {
	if block.children_count == 0 {
		return types.Type(types.void_)
	}
	g.push_scope()
	for i in 0 .. block.children_count - 1 {
		g.seed_scope_from_decl(*g.a.child_node(block, i))
	}
	last := g.a.child_node(block, block.children_count - 1)
	ret := if last.kind == .expr_stmt {
		g.if_expr_tail_value_type(g.a.child(last, 0))
	} else {
		g.if_expr_tail_value_type(g.a.child(block, block.children_count - 1))
	}
	g.pop_scope()
	return ret
}

fn (mut g FlatGen) if_expr_tail_value_type(id flat.NodeId) types.Type {
	t := g.usable_expr_type(id)
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return *t
	}
	node := g.a.nodes[int(id)]
	if node.kind != .or_expr || node.children_count == 0 {
		return *t
	}
	source_id := g.a.child(&node, 0)
	source_node := g.a.nodes[int(source_id)]
	source_type := g.optional_source_type_for_expr(source_id, g.or_expr_source_type(source_id, source_node))
	if source_type is types.OptionType {
		return *source_type.base_type
	}
	if source_type is types.ResultType {
		return *source_type.base_type
	}
	return *t
}

// if_expr_type supports if expr type handling for FlatGen.
fn (mut g FlatGen) if_expr_type(id flat.NodeId, node &flat.Node) types.Type {
	if node.children_count < 2 {
		return types.Type(types.void_)
	}
	then_block := g.a.child_node(node, 1)
	mut ret_type := g.if_expr_block_tail_type(then_block)
	if ret_type is types.Primitive && node.children_count > 2 {
		else_node := g.a.child_node(node, 2)
		if else_node.kind == .block && else_node.children_count > 0 {
			et := g.if_expr_block_tail_type(else_node)
			if et !is types.Primitive {
				ret_type = et
			}
		} else if else_node.kind == .if_expr && else_node.children_count > 2 {
			inner_else := g.a.child_node(else_node, 2)
			if inner_else.kind == .block && inner_else.children_count > 0 {
				et := g.if_expr_block_tail_type(inner_else)
				if et !is types.Primitive {
					ret_type = et
				}
			}
		}
	}
	if types.unalias_type(ret_type) is types.Rune {
		checked := g.tc.resolve_type(id)
		if types.unalias_type(checked).source_type_id() == flat.source_type_u8 {
			// Branch literals alone do not determine the enclosing expression type.
			return checked
		}
	}
	return ret_type
}

// gen_if_expr_stmt emits if expr stmt output for c.
fn (mut g FlatGen) gen_if_expr_stmt(id flat.NodeId, node flat.Node) {
	inferred_type := g.if_expr_type(id, &node)
	ret_type := if g.expected_expr_type is types.MultiReturn {
		types.Type(g.expected_expr_type)
	} else if node.typ != 0 {
		annotated_type := g.parse_node_type(&node)
		if annotated_type is types.Primitive && inferred_type !is types.Primitive {
			inferred_type
		} else {
			annotated_type
		}
	} else if g.expected_expr_type !is types.Void {
		g.expected_expr_type
	} else {
		g.if_expr_type(id, &node)
	}
	then_block := g.a.child_node(&node, 1)
	fixed := array_fixed_type(ret_type)
	ct := if fixed_type := fixed {
		'struct { ${g.fixed_array_c_type(fixed_type)} ret_arr; }'
	} else {
		g.value_c_type(ret_type)
	}
	if fixed != none {
		g.writeln('({${ct} _ifexpr = {0};')
	} else {
		g.writeln('({${ct} _ifexpr;')
	}
	g.write('if (')
	g.gen_expr(g.a.child(&node, 0))
	g.writeln(') {')
	g.gen_if_expr_block(then_block, ret_type)
	g.write('} else ')
	if node.children_count > 2 {
		else_node := g.a.child_node(&node, 2)
		if else_node.kind == .if_expr {
			g.gen_if_expr_else_if(*else_node, ret_type)
		} else if else_node.kind == .block {
			g.writeln('{')
			g.gen_if_expr_block(else_node, ret_type)
			g.writeln('}')
		}
	} else {
		g.gen_if_expr_default(ret_type)
	}
	g.write('_ifexpr;})')
	if fixed != none {
		// Return the wrapper by value so its array survives until the enclosing
		// expression copies it, including when the selected branch uses locals.
		g.write('.ret_arr')
	}
}

fn (mut g FlatGen) gen_if_expr_default(ret_type types.Type) {
	if array_fixed_type(ret_type) != none {
		g.writeln('{}')
	} else {
		g.writeln('{ _ifexpr = (${g.value_c_type(ret_type)}){0}; }')
	}
}

// gen_if_expr_else_if emits if expr else if output for c. The `else if` chain is
// iterated rather than recursed: a lowered match-expression can chain hundreds of
// `if_expr` nodes (one per arm), and recursing once per arm — each frame copying a
// `flat.Node` and a `Type` by value — overflows the stack. The emitted C is identical.
fn (mut g FlatGen) gen_if_expr_else_if(node flat.Node, ret_type types.Type) {
	mut cur := node
	for {
		then_block := g.a.child_node(&cur, 1)
		g.write('if (')
		g.gen_expr(g.a.child(&cur, 0))
		g.writeln(') {')
		g.gen_if_expr_block(then_block, ret_type)
		g.write('} else ')
		if cur.children_count > 2 {
			else_node := g.a.child_node(&cur, 2)
			if else_node.kind == .if_expr {
				cur = *else_node
				continue
			} else if else_node.kind == .block {
				g.writeln('{')
				g.gen_if_expr_block(else_node, ret_type)
				g.writeln('}')
			}
			return
		}
		g.gen_if_expr_default(ret_type)
		return
	}
}
