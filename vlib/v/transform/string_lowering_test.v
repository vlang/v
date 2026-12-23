module transform

import v.flat
import v.types

// string_lowering_test_node appends a node with the given children to a hand-built AST.
fn string_lowering_test_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	return string_lowering_test_op_node(mut a, kind, .none, value, children)
}

fn string_lowering_test_op_node(mut a flat.FlatAst, kind flat.NodeKind, op flat.Op, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		op:             op
		value:          value
		children_start: i32(start)
		children_count: flat.child_count(children.len)
	})
}

// string_lowering_test_bytes_call builds `base.bytes()`, the builtin conversion.
fn string_lowering_test_bytes_call(mut t Transformer, base flat.NodeId) flat.NodeId {
	selector := t.make_selector(base, 'bytes', flat.source_type_id('[]u8'))
	return t.make_call_expr_typed(selector, [], flat.source_type_id('[]u8'))
}

// string_lowering_test_needles walks the `false || (needle == b) || ...` chain that the
// small literal membership lowering builds and returns the compared bytes in order.
fn string_lowering_test_needles(t &Transformer, result flat.NodeId) []int {
	mut needles := []int{}
	mut current := result
	for {
		node := t.a.nodes[int(current)]
		if node.kind != .infix || node.op != .logical_or || node.children_count != 2 {
			break
		}
		comparison := t.a.nodes[int(t.a.child(&node, 1))]
		if comparison.kind == .infix && comparison.op == .eq && comparison.children_count == 2 {
			value := t.a.nodes[int(t.a.child(&comparison, 1))]
			if value.kind == .int_literal {
				needles << value.value.int()
			}
		}
		current = t.a.child(&node, 0)
	}
	return needles
}

fn test_immediate_string_slice_matches_only_plain_ranges() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	t.set_var_type('text', flat.source_type_string)
	text := t.make_ident('text')
	start := t.make_int_literal(1)
	end := t.make_int_literal(3)
	two := string_lowering_test_node(mut a, .index, 'range', [text, start])
	three := string_lowering_test_node(mut a, .index, 'range', [text, start, end])
	assert (t.immediate_string_slice(two) or { panic('expected a two part range') }) == a.nodes[int(two)]
	assert (t.immediate_string_slice(three) or { panic('expected a three part range') }) == a.nodes[int(three)]
	plain := string_lowering_test_node(mut a, .index, '', [text, start])
	assert t.immediate_string_slice(plain) == none
	gated := string_lowering_test_op_node(mut a, .index, .gated_index, 'range', [text, start])
	assert t.immediate_string_slice(gated) == none
	one := string_lowering_test_node(mut a, .index, 'range', [text])
	four := string_lowering_test_node(mut a, .index, 'range', [text, start, end, start])
	assert t.immediate_string_slice(one) == none
	assert t.immediate_string_slice(four) == none
	t.set_var_type('num', flat.source_type_int)
	num := t.make_ident('num')
	num_range := string_lowering_test_node(mut a, .index, 'range', [num, start])
	assert t.immediate_string_slice(num_range) == none
}

fn test_immediate_string_slice_context_requires_an_enclosing_function() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	text := t.make_ident('text')
	start := t.make_int_literal(0)
	range := string_lowering_test_node(mut a, .index, 'range', [text, start])
	fn_decl := a.add_node(flat.Node{ kind: .fn_decl, value: 'main' })
	block := string_lowering_test_node(mut a, .block, '', [])
	defer_stmt := string_lowering_test_node(mut a, .defer_stmt, '', [])
	spawn_expr := string_lowering_test_node(mut a, .spawn_expr, '', [])
	lambda := string_lowering_test_node(mut a, .lambda_expr, '', [])
	t.source_parent_ids = []i32{len: a.nodes.len, init: -1}
	assert !t.immediate_string_slice_context(range)
	t.source_parent_ids[int(range)] = fn_decl
	assert t.immediate_string_slice_context(range)
	t.source_parent_ids[int(range)] = block
	t.source_parent_ids[int(block)] = fn_decl
	assert t.immediate_string_slice_context(range)
	t.source_parent_ids[int(range)] = defer_stmt
	t.source_parent_ids[int(defer_stmt)] = fn_decl
	assert !t.immediate_string_slice_context(range)
	t.source_parent_ids[int(range)] = spawn_expr
	t.source_parent_ids[int(spawn_expr)] = fn_decl
	assert !t.immediate_string_slice_context(range)
	t.source_parent_ids[int(range)] = lambda
	assert t.immediate_string_slice_context(range)
	t.source_parent_ids[int(range)] = block
	t.source_parent_ids[int(block)] = -1
	assert !t.immediate_string_slice_context(range)
	t.in_spawn_expr = true
	assert !t.immediate_string_slice_context(range)
	t.in_spawn_expr = false
	tc.autofree_mode = true
	assert !t.immediate_string_slice_context(range)
	tc.autofree_mode = false
	tc.is_js_backend = true
	assert !t.immediate_string_slice_context(range)
}

fn test_lower_immediate_string_slice_snapshots_source_and_bounds() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	t.set_var_type('text', flat.source_type_string)
	text := t.make_ident('text')
	start := t.make_int_literal(1)
	end := t.make_int_literal(3)
	node := string_lowering_test_node(mut a, .index, 'range', [text, start, end])
	range := t.immediate_string_slice(node) or { panic('expected a string range') }
	result := t.lower_immediate_string_slice(range)
	assert t.pending_stmts.len == 1
	decl := a.nodes[int(t.pending_stmts[0])]
	assert decl.kind == .decl_assign
	source := a.child(&decl, 0)
	assert a.nodes[int(source)].kind == .ident
	assert a.nodes[int(source)].value.starts_with('__slice_source_')
	assert t.used_fns['string.substr_borrowed']
	call := a.nodes[int(result)]
	assert call.kind == .call
	assert a.child_node(&call, 0).value == 'string__substr_borrowed'
	assert a.nodes[int(a.child(&call, 1))].value == a.nodes[int(source)].value
	assert a.nodes[int(a.child(&call, 2))].value == '1'
	assert a.nodes[int(a.child(&call, 3))].value == '3'
	open := string_lowering_test_node(mut a, .index, 'range', [text, start])
	open_range := t.immediate_string_slice(open) or { panic('expected an open string range') }
	open_result := t.lower_immediate_string_slice(open_range)
	open_call := a.nodes[int(open_result)]
	open_end := a.nodes[int(a.child(&open_call, 3))]
	assert open_end.kind == .selector
	assert open_end.value == 'len'
	assert a.child(&open_end, 0) == a.child(&open_call, 1)
}

fn test_lower_immediate_string_slice_comparison_matches_literal_operand() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	t.set_var_type('text', flat.source_type_string)
	text := t.make_ident('text')
	start := t.make_int_literal(0)
	range := string_lowering_test_node(mut a, .index, 'range', [text, start])
	literal := t.make_string_literal('x')
	equal := t.make_infix(.eq, range, literal)
	different := t.make_infix(.ne, range, literal)
	less := t.make_infix(.lt, range, literal)
	fn_decl := a.add_node(flat.Node{ kind: .fn_decl, value: 'main' })
	t.source_parent_ids = []i32{len: a.nodes.len, init: -1}
	t.source_parent_ids[int(equal)] = fn_decl
	t.source_parent_ids[int(different)] = fn_decl
	t.source_parent_ids[int(less)] = fn_decl
	result := t.lower_immediate_string_slice_comparison(equal, a.nodes[int(equal)]) or {
		panic('expected an equality lowering')
	}
	call := a.nodes[int(result)]
	assert call.kind == .call
	assert a.child_node(&call, 0).value == 'string__eq'
	assert a.child_node(&call, 1).kind == .call
	assert a.child_node(&call, 2).value == 'x'
	ne_result := t.lower_immediate_string_slice_comparison(different, a.nodes[int(different)]) or {
		panic('expected an inequality lowering')
	}
	ne_node := a.nodes[int(ne_result)]
	assert ne_node.kind == .prefix
	assert ne_node.op == .not
	assert a.nodes[int(t.first_child(ne_node))].kind == .call
	assert t.lower_immediate_string_slice_comparison(less, a.nodes[int(less)]) == none
}

fn test_builtin_string_bytes_source_requires_builtin_conversion() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('text', flat.source_type_string)
	text := t.make_ident('text')
	call := string_lowering_test_bytes_call(mut t, text)
	assert t.builtin_string_bytes_source(call) == none
	tc.sparse_resolved_calls[int(call)] = flat.source_type_id('string.bytes')
	assert (t.builtin_string_bytes_source(call) or { flat.empty_node }) == text
	other := string_lowering_test_bytes_call(mut t, text)
	tc.sparse_resolved_calls[int(other)] = flat.source_type_id('string.str')
	assert t.builtin_string_bytes_source(other) == none
	t.set_var_type('num', flat.source_type_int)
	num := t.make_ident('num')
	num_call := string_lowering_test_bytes_call(mut t, num)
	tc.sparse_resolved_calls[int(num_call)] = flat.source_type_id('string.bytes')
	assert t.builtin_string_bytes_source(num_call) == none
	arg := t.make_int_literal(1)
	selector := t.make_selector(text, 'bytes', flat.source_type_id('[]u8'))
	two_arg := t.make_call_expr_typed(selector, [arg], flat.source_type_id('[]u8'))
	tc.sparse_resolved_calls[int(two_arg)] = flat.source_type_id('string.bytes')
	assert t.builtin_string_bytes_source(two_arg) == none
	assert t.builtin_string_bytes_source(text) == none
}

fn test_lower_literal_bytes_membership_expands_small_sets() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	literal := t.make_string_literal('aab')
	call := string_lowering_test_bytes_call(mut t, literal)
	tc.sparse_resolved_calls[int(call)] = flat.source_type_id('string.bytes')
	needle := t.make_int_literal(98)
	result := t.lower_literal_bytes_membership(call, needle) or {
		panic('expected a membership lowering')
	}
	// The chain is built outermost last, so the walk sees the last comparison first.
	assert string_lowering_test_needles(t, result) == [98, 97]
	empty := t.make_string_literal('')
	empty_call := string_lowering_test_bytes_call(mut t, empty)
	tc.sparse_resolved_calls[int(empty_call)] = flat.source_type_id('string.bytes')
	empty_result := t.lower_literal_bytes_membership(empty_call, needle) or {
		panic('expected an empty membership lowering')
	}
	assert a.nodes[int(empty_result)].kind == .bool_literal
	assert a.nodes[int(empty_result)].value == 'false'
	long := t.make_string_literal('abcdefghijklmnopq')
	long_call := string_lowering_test_bytes_call(mut t, long)
	tc.sparse_resolved_calls[int(long_call)] = flat.source_type_id('string.bytes')
	long_result := t.lower_literal_bytes_membership(long_call, needle) or {
		panic('expected a long membership lowering')
	}
	long_node := a.nodes[int(long_result)]
	assert long_node.kind == .call
	assert long_node.children_count == 3
	assert a.child_node(&long_node, 0).value == 'string__contains_u8'
	assert t.used_fns['string.contains_u8']
	t.set_var_type('text', flat.source_type_string)
	text := t.make_ident('text')
	text_call := string_lowering_test_bytes_call(mut t, text)
	tc.sparse_resolved_calls[int(text_call)] = flat.source_type_id('string.bytes')
	assert t.lower_literal_bytes_membership(text_call, needle) == none
}

fn test_bytes_loop_scalar_and_unsafe_scan() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.bytes_loop_scalar(flat.source_type_bool)
	assert t.bytes_loop_scalar(flat.source_type_int)
	assert t.bytes_loop_scalar(flat.source_type_id('u8'))
	assert t.bytes_loop_scalar(flat.source_type_id('f64'))
	assert !t.bytes_loop_scalar(flat.source_type_string)
	unsafe_block := string_lowering_test_node(mut a, .block, 'unsafe', [])
	outer := string_lowering_test_node(mut a, .block, '', [unsafe_block])
	plain := string_lowering_test_node(mut a, .block, '', [])
	assert t.bytes_loop_has_unsafe(outer)
	assert !t.bytes_loop_has_unsafe(plain)
	assert !t.bytes_loop_has_unsafe(flat.empty_node)
}

fn test_bytes_loop_body_is_readonly_admits_only_scalar_work() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('n', flat.source_type_int)
	t.set_var_type('text', flat.source_type_string)
	assert t.bytes_loop_body_is_readonly(flat.empty_node)
	literal := t.make_int_literal(1)
	assert t.bytes_loop_body_is_readonly(literal)
	scalar := t.make_ident('n')
	assert t.bytes_loop_body_is_readonly(scalar)
	text := t.make_ident('text')
	assert !t.bytes_loop_body_is_readonly(text)
	index := string_lowering_test_node(mut a, .index, '', [scalar, literal])
	assert !t.bytes_loop_body_is_readonly(index)
	conversion := t.make_call_typed('int', [literal], flat.source_type_int)
	assert t.bytes_loop_body_is_readonly(conversion)
	unknown_call := t.make_call_typed('foo', [literal], flat.source_type_int)
	assert !t.bytes_loop_body_is_readonly(unknown_call)
	assign := string_lowering_test_node(mut a, .assign, '', [scalar, literal])
	assert t.bytes_loop_body_is_readonly(assign)
	t.mut_param_values['n'] = true
	assert !t.bytes_loop_body_is_readonly(assign)
	t.mut_param_values['n'] = false
	amp := string_lowering_test_op_node(mut a, .prefix, .amp, '', [scalar])
	assert !t.bytes_loop_body_is_readonly(amp)
	unsafe_block := string_lowering_test_node(mut a, .block, 'unsafe', [])
	assert !t.bytes_loop_body_is_readonly(unsafe_block)
}

fn test_bytes_iteration_source_needs_a_provable_source() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('text', flat.source_type_string)
	loop := string_lowering_test_node(mut a, .for_in_stmt, '3', [])
	literal := t.make_string_literal('abc')
	literal_call := string_lowering_test_bytes_call(mut t, literal)
	tc.sparse_resolved_calls[int(literal_call)] = flat.source_type_id('string.bytes')
	result := t.bytes_iteration_source(loop, a.nodes[int(loop)], literal_call, []) or {
		panic('expected a literal iteration source')
	}
	assert result == literal
	text := t.make_ident('text')
	text_call := string_lowering_test_bytes_call(mut t, text)
	tc.sparse_resolved_calls[int(text_call)] = flat.source_type_id('string.bytes')
	assert t.bytes_iteration_source(loop, a.nodes[int(loop)], text_call, []) == none
	amp_loop := string_lowering_test_op_node(mut a, .for_in_stmt, .amp, '3', [])
	assert t.bytes_iteration_source(amp_loop, a.nodes[int(amp_loop)], literal_call, []) == none
}
