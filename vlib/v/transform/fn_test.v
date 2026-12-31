module transform

import v.flat
import v.token
import v.types

fn test_heap_channel_argument_validation_preserves_smartcasts() {
	for narrowed in [false, true] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		choice := flat.source_type_id('Choice')
		tc.sum_types.set_ids(choice, [flat.source_type_int, flat.source_type_string])
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		t.cur_module = 'main'
		t.validating_generic_spec = true
		t.set_var_type('ch', flat.source_type_composition_one(.channel, flat.source_type_int))
		storage := flat.source_type_composition_one(.pointer, choice)
		t.set_var_type_with_raw('value', storage, storage)
		index := t.var_type_index('value')
		t.var_types[index] = VarTypeBinding{
			...t.var_types[index]
			heap_value_typ: choice
		}
		t.heaped_amp_locals['value'] = true
		if narrowed {
			t.push_smartcast('value', flat.source_type_int, choice)
		}
		call := t.make_method_call(t.make_ident('ch'), 'try_push', [t.make_ident('value')])
		_ := t.try_lower_receiver_method_call(call, a.nodes[int(call)]) or { flat.empty_node }
		if narrowed {
			assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		} else {
			assert t.monomorph_errors.len == 1, t.monomorph_errors.str()
			assert t.monomorph_errors[0].contains('cannot use `Choice`'), t.monomorph_errors.str()
		}
	}
}

fn literal_binding_test_node(mut a flat.FlatAst, kind flat.NodeKind, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	for child in children {
		a.add_child(child)
	}
	return a.add_node(flat.Node{
		kind:           kind
		children_start: start
		children_count: flat.child_count(children.len)
	})
}

fn literal_string_test_call(mut a flat.FlatAst, receiver flat.NodeId, method string, args []flat.NodeId) flat.NodeId {
	selector_start := a.begin_children()
	a.add_child(receiver)
	selector := a.add_node(flat.Node{
		kind:           .selector
		value:          method
		typ:            flat.source_type_string
		children_start: selector_start
		children_count: 1
	})
	call_start := a.begin_children()
	a.add_child(selector)
	for arg in args {
		a.add_child(arg)
	}
	return a.add_node(flat.Node{
		kind:           .call
		typ:            flat.source_type_string
		children_start: call_start
		children_count: flat.child_count(args.len + 1)
	})
}

fn test_literal_string_call_retains_receiver_while_arguments_grow_ast() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	receiver := a.add_node(flat.Node{ kind: .string_literal, typ: flat.source_type_string, value: 'abc' })
	needle := a.add_node(flat.Node{ kind: .string_literal, typ: flat.source_type_string, value: 'A' })
	replacement := a.add_node(flat.Node{ kind: .string_literal, typ: flat.source_type_string, value: 'z' })
	lower := literal_string_test_call(mut a, needle, 'to_lower', [])
	upper := literal_string_test_call(mut a, replacement, 'to_upper', [])
	call := literal_string_test_call(mut a, receiver, 'replace', [lower, upper])
	node := a.nodes[int(call)]
	callee := *a.child_node(&node, 0)
	capacity := a.nodes.cap
	// The receiver is already a literal; folding its nested arguments must grow the array.
	for a.nodes.len < capacity {
		a.add_node(flat.Node{ kind: .empty })
	}
	result := t.try_fold_literal_string_call(node, callee) or {
		assert false, 'literal call should fold'
		return
	}
	assert a.nodes.cap > capacity
	assert a.node(result).kind == .string_literal
	assert a.node(result).value == 'Zbc'
	assert a.node(receiver).value == 'abc'
}

fn test_call_param_type_name_memo_preserves_composites_and_module_locks() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.structs[flat.source_type_id('Cell')] = StructInfo{ name: flat.source_type_id('Cell'), module: 'main' }
	t.structs[flat.source_type_id('dep.Cell')] = StructInfo{ name: flat.source_type_id('Cell'), module: 'dep' }
	cell := types.Type(types.Struct{ name_id: flat.source_type_id('Cell') })
	compound := types.Type(types.Map{
		key_type:   &types.Type(types.String{})
		value_type: &types.Type(types.Array{
			elem_type: &types.Type(types.Pointer{ base_type: &cell })
		})
	})
	callback := types.Type(types.FnType{
		params:      [types.FnParam{ typ: &compound, is_mut: true }]
		return_type: &types.Type(types.ResultType{ base_type: &cell })
	})
	params := [types.Type(types.int_), types.Type(types.String{}), cell, compound, callback]
	for module_name in ['main', 'dep', 'builtin', 'dep'] {
		t.cur_module = module_name
		t.memo_call_param_type_names = false
		expected := t.call_param_type_names(params)
		configure_transformer(mut t, false, false, false, false, false, unsafe { nil })
		assert !t.building_v
		assert t.memo_call_param_type_names
		assert t.call_param_type_names(params) == expected
		assert t.call_param_type_names(params) == expected
		if module_name == 'dep' {
			assert expected[3] == flat.source_type_id('map[string][]&main.Cell')
			assert flat.source_type_name(expected[4]).contains('main.Cell')
		}
	}
}

fn test_nested_fn_literal_restores_outer_binding_containers_after_growth() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_fn_name = 'outer'
	t.set_cur_fn_ret_type(flat.source_type_void)
	for i in 0 .. 128 {
		t.set_var_type_with_raw('outer_${i}', flat.source_type_int, flat.source_type_id('OuterInt'))
	}
	t.mark_var_as_ref_param('outer_0')
	t.var_types[0] = VarTypeBinding{
		...t.var_types[0]
		heap_value_typ: flat.source_type_int
	}
	t.fn_value_locals['outer_callback'] = 'known_callback'
	t.mut_param_values['outer_0'] = true
	t.fixed_array_param_values['outer_array'] = true
	t.escaping_amp_ptrs['outer_ptr'] = true
	t.escaping_amp_sources['outer_0'] = true
	t.escape_decl_depths['outer_0'] = 3
	t.escape_scope_depth = 4
	t.escaping_fixed_array_view_sources['outer_array'] = true
	t.escaping_interface_box_locals['outer_interface'] = true
	t.mut_fixed_array_capture_sources['outer_array'] = true
	t.heaped_amp_locals['outer_0'] = true
	t.pointer_value_lvalues['outer_0'] = true
	t.pointer_value_rvalues['outer_0'] = true
	t.fixed_array_value_rvalues['outer_array'] = true
	t.addr_lvalue_pointer_locals['outer_ptr'] = true
	t.local_closure_cleanup_decls[71] = 'outer_callback'
	t.local_closure_cleanup_assigns[72] = 'outer_callback'
	t.local_closure_field_cleanups[73] = true
	outer_bindings := t.var_types.clone()
	assert t.var_type_index('outer_0') == 0
	param := a.add_node(flat.Node{ kind: .param, value: 'outer_0', typ: flat.source_type_string })
	mut body := []flat.NodeId{}
	for i in 0 .. 256 {
		value := a.add_node(flat.Node{ kind: .int_literal, value: '${i}', typ: flat.source_type_int })
		lhs := a.add_node(flat.Node{ kind: .ident, value: 'inner_${i}', typ: flat.source_type_int })
		decl := literal_binding_test_node(mut a, .decl_assign, [lhs, value])
		t.set_node_typ(int(decl), flat.source_type_int)
		body << decl
	}
	inner_value := a.add_node(flat.Node{ kind: .int_literal, value: '7', typ: flat.source_type_int })
	nested_return := literal_binding_test_node(mut a, .return_stmt, [inner_value])
	nested := literal_binding_test_node(mut a, .fn_literal, [nested_return])
	t.set_node_typ(int(nested), flat.source_type_int)
	nested_lhs := a.add_node(flat.Node{
		kind:  .ident
		value: 'nested_callback'
		typ:   flat.source_type_id('fn () int')
	})
	nested_decl := literal_binding_test_node(mut a, .decl_assign, [nested_lhs, nested])
	t.set_node_typ(int(nested_decl), flat.source_type_id('fn () int'))
	body << nested_decl
	value := a.add_node(flat.Node{ kind: .int_literal, value: '1', typ: flat.source_type_int })
	body << literal_binding_test_node(mut a, .return_stmt, [value])
	block := literal_binding_test_node(mut a, .block, body)
	literal := literal_binding_test_node(mut a, .fn_literal, [param, block])
	t.set_node_typ(int(literal), flat.source_type_int)
	result := t.lift_fn_literal(literal, a.nodes[int(literal)])
	assert a.node(result).kind == .ident
	assert t.global_temp_counter == 2
	assert t.cur_fn_name == 'outer'
	assert t.cur_fn_ret_type_text() == 'void'
	assert t.var_types.len == outer_bindings.len
	assert t.var_types == outer_bindings
	assert t.var_type_indices.len == 128
	assert t.var_type_index('outer_0') == 0
	assert t.var_type_index('inner_255') == -1
	assert t.var_type_index('nested_callback') == -1
	assert t.fn_value_locals['outer_callback'] == 'known_callback'
	assert t.mut_param_values['outer_0']
	assert t.fixed_array_param_values['outer_array']
	assert t.escaping_amp_ptrs['outer_ptr']
	assert t.escaping_amp_sources['outer_0']
	assert t.escape_decl_depths['outer_0'] == 3
	assert t.escape_scope_depth == 4
	assert t.escaping_fixed_array_view_sources['outer_array']
	assert t.escaping_interface_box_locals['outer_interface']
	assert t.mut_fixed_array_capture_sources['outer_array']
	assert t.heaped_amp_locals['outer_0']
	assert t.pointer_value_lvalues['outer_0']
	assert t.pointer_value_rvalues['outer_0']
	assert t.fixed_array_value_rvalues['outer_array']
	assert t.addr_lvalue_pointer_locals['outer_ptr']
	assert t.local_closure_cleanup_decls[71] == 'outer_callback'
	assert t.local_closure_cleanup_assigns[72] == 'outer_callback'
	assert t.local_closure_field_cleanups[73]
}

fn test_callback_payload_checks_symbolic_fixed_array_lengths() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.const_exprs['two'] = a.add_node(flat.Node{ kind: .int_literal, value: '2' })
	tc.const_exprs['three'] = a.add_node(flat.Node{ kind: .int_literal, value: '3' })
	t := new_transformer(mut a, &tc, map[string]bool{})
	int_type := types.Type(types.int_)
	two := types.Type(types.Array{
		elem_type: &types.Type(types.ArrayFixed{ elem_type: types.new_type_reference(int_type), len_expr: 'two' })
	})
	three := types.Type(types.Array{
		elem_type: &types.Type(types.ArrayFixed{ elem_type: types.new_type_reference(int_type), len_expr: 'three' })
	})
	assert t.callback_payload_type_compatible(two, two, false)
	assert !t.callback_payload_type_compatible(two, three, false)
}

fn test_callback_payload_checks_channel_mutability() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	t := new_transformer(mut a, &tc, map[string]bool{})
	elem_type := types.Type(types.Pointer{ base_type: &types.Type(types.int_) })
	mutable := types.Type(types.Channel{ elem_type: types.new_type_reference(elem_type), is_mut: true })
	read_only := types.Type(types.Channel{ elem_type: types.new_type_reference(elem_type) })
	assert t.callback_payload_type_compatible(mutable, mutable, false)
	assert !t.callback_payload_type_compatible(mutable, read_only, false)
}

fn test_callback_payload_accepts_void_pointer_userdata() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	t := new_transformer(mut a, &tc, map[string]bool{})
	int_ptr := types.Type(types.Pointer{ base_type: &types.Type(types.int_) })
	void_ptr := types.Type(types.Pointer{ base_type: &types.Type(types.void_) })
	float_ptr := types.Type(types.Pointer{ base_type: &types.Type(types.f64_) })
	int_callback := types.Type(tc.fn_type([int_ptr], &types.Type(types.void_), []bool{}))
	void_callback := types.Type(tc.fn_type([void_ptr], &types.Type(types.void_), []bool{}))
	float_callback := types.Type(tc.fn_type([float_ptr], &types.Type(types.void_), []bool{}))
	assert t.callback_payload_type_compatible(int_callback, void_callback, false)
	assert t.callback_payload_type_compatible(void_callback, int_callback, false)
	assert !t.callback_payload_type_compatible(int_callback, float_callback, false)
}

fn test_zeroed_staging_values_keep_heap_structs_on_the_stack() {
	mut a := flat.FlatAst.new()
	decl := a.add_node(flat.Node{ kind: .struct_decl, value: 'HeapValue' })
	mut tc := types.TypeChecker.new(&a)
	// Type attributes are found through the checker's declaration index,
	// which collect builds from the declarations in the AST.
	tc.collect(&a)
	tc.structs[flat.source_type_id('HeapValue')] = []types.StructField{}
	tc.declaration_attributes[int(decl)] = ['heap']
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.heap_attr_struct_type(flat.source_type_id('HeapValue'))
	staging := t.make_staging_value_decl('staging', flat.source_type_id('HeapValue'))
	t.transform_decl_assign_stmt(staging, a.nodes[int(staging)])
	assert 'staging' !in t.heaped_amp_locals
	ordinary := t.make_decl_assign_typed('ordinary', t.zero_value_for_type(flat.source_type_id('HeapValue')), flat.source_type_id('HeapValue'))
	t.transform_decl_assign_stmt(ordinary, a.nodes[int(ordinary)])
	assert 'ordinary' in t.heaped_amp_locals
}

fn test_selfhost_return_alias_cache_preserves_module_and_worker_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('one.Value'), flat.source_type_int)
	tc.structs[flat.source_type_id('two.Value')] = []types.StructField{}
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.building_v = true
	t.skip_generics = true
	t.raw_return_alias_cache = &ContextBoolLookupCache{}
	t.build_generic_alias_name_index()
	for module_name in ['one', 'two', 'one', 'two'] {
		t.cur_module = module_name
		for typ in ['Value', '?Value', '[]Value', 'map[string]Value', ' int '] {
			expected := t.raw_return_type_contains_alias_uncached(flat.source_type_id(typ))
			assert t.raw_return_type_contains_alias(flat.source_type_id(typ)) == expected
			assert t.raw_return_type_contains_alias(flat.source_type_id(typ.clone())) == expected
		}
		assert t.raw_return_type_contains_alias(flat.source_type_id('?Value')) == (module_name == 'one')
	}
	assert t.raw_return_alias_cache.entries.len > 0
	mut worker := t.fork_scoped_batch_worker(&a, &tc)
	assert worker.raw_return_alias_cache != t.raw_return_alias_cache
	worker.cur_module = 'one'
	assert worker.raw_return_type_contains_alias(flat.source_type_id('?Value'))
	assert !t.raw_return_type_contains_alias(flat.source_type_id('?Value'))
	// General builds continue to observe declaration changes between queries.
	t.building_v = false
	t.cur_module = 'one'
	assert !t.raw_return_type_contains_alias(flat.source_type_id('Late'))
	tc.type_aliases.set_id(flat.source_type_id('one.Late'), flat.source_type_string)
	assert t.raw_return_type_contains_alias(flat.source_type_id('Late'))
}

fn test_enum_autostr_call_marks_synthesized_helper_used() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	expr := a.add_node(flat.Node{
		kind:  .enum_val
		value: 'ready'
		typ:   flat.source_type_id('state.Status')
	})
	call := t.enum_autostr_call(expr, flat.source_type_id('state.Status'))
	assert t.used_fns['state__Status__autostr']
	assert a.node(call).kind == .call
}

// With `import a as real_a` and `import b as a`, the checked type `a.Kind` is module a's
// enum, but the declaration spelling `a.Kind` names module b's. Helper naming takes the
// type as is; only a recorded declaration spelling goes through the file's imports.
fn test_enum_autostr_keeps_checked_types_and_resolves_declaration_spellings() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	file := '/tmp/main.v'
	tc.enum_names[flat.source_type_id('a.Kind')] = true
	tc.enum_names[flat.source_type_id('b.Kind')] = true
	tc.enum_names[flat.source_type_id('toml.token.Kind')] = true
	tc.cur_file = file
	tc.file_imports['${file}\nreal_a'] = 'a'
	tc.file_imports['${file}\na'] = 'b'
	tc.file_imports['${file}\ntoken'] = 'toml.token'
	tc.selective_import_files[file] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Kind'): [flat.source_type_id('b.Kind')]
		}
	}
	mut t := new_transformer(mut a, &tc, {
		'main': true
	})
	t.cur_file = file
	t.enum_types[flat.source_type_id('a.Kind')] = ['from_a']
	t.enum_types[flat.source_type_id('b.Kind')] = ['from_b']
	t.enum_types[flat.source_type_id('toml.token.Kind')] = ['eof']

	assert flat.source_type_name(t.enum_autostr_type_name(flat.source_type_id('a.Kind'))) == 'a.Kind'
	assert flat.source_type_name(t.enum_autostr_type_name(flat.source_type_id('b.Kind'))) == 'b.Kind'
	assert (flat.source_type_name(t.source_enum_type_name(file, flat.source_type_id('a.Kind')) or { u32(0) })) == 'b.Kind'
	assert (flat.source_type_name(t.source_enum_type_name(file, flat.source_type_id('real_a.Kind')) or { u32(0) })) == 'a.Kind'
	assert (flat.source_type_name(t.source_enum_type_name(file, flat.source_type_id('token.Kind')) or { u32(0) })) == 'toml.token.Kind'
	assert (flat.source_type_name(t.source_enum_type_name(file, flat.source_type_id('Kind')) or { u32(0) })) == 'b.Kind'
	assert flat.source_type_name(t.source_enum_elem_type(file, flat.source_type_id('[]token.Kind'))) == '[]toml.token.Kind'
	assert t.source_enum_elem_type(file, flat.source_type_string) == flat.source_type_string

	t.set_var_type_with_raw('declared', flat.source_type_id('[]b.Kind'), flat.source_type_id('[]a.Kind'))
	t.set_var_type('inferred', flat.source_type_id('[]a.Kind'))
	assert (t.declared_var_spelling('declared') or { '' }) == '[]a.Kind'
	assert (t.declared_var_spelling('inferred') or { '' }) == ''
}

fn test_cloned_worker_merge_replays_relocated_children_and_body_roots() {
	// 'plain' copies and relocates inside the serial merge, 'relocated' relocates
	// the worker region in parallel first, and 'absorbed' also writes it straight
	// into the master's pre-grown arrays. All three must merge identically.
	for mode in ['plain', 'relocated', 'absorbed'] {
		mut a := flat.FlatAst.new()
		leaf := a.add_node(flat.Node{ kind: .int_literal, value: '1' })
		base_slot := a.children.len
		a.add_child(leaf)
		fn_id := a.add_node(flat.Node{
			kind:           .fn_decl
			value:          'helper'
			children_start: base_slot
			children_count: 1
		})
		mut tc := types.TypeChecker.new(&a)
		mut master := new_transformer(mut a, &tc, map[string]bool{})
		base_nodes := a.nodes.len
		base_children := a.children.len
		clone_scope := transform_worker_scope_begin(true)
		mut worker_ast := master.clone_ast_base(base_nodes, base_children)
		transform_worker_scope_leave(clone_scope)
		worker_tc := tc.fork_for_parallel_transform(worker_ast)
		mut worker := master.fork_worker(worker_ast, worker_tc)
		new_leaf := worker_ast.add_node(flat.Node{ kind: .int_literal, value: '2' })
		worker_ast.add_child(leaf)
		worker_ast.add_child(new_leaf)
		body := worker_ast.add_node(flat.Node{
			kind:           .block
			children_start: base_children
			children_count: 2
		})
		worker_ast.add_child(body)
		worker_ast.nodes[int(fn_id)] = flat.Node{
			kind:           .fn_decl
			value:          'helper'
			children_start: base_children + 2
			children_count: 1
		}
		worker_ast.children[base_slot] = new_leaf
		worker.inplace_child_log << InplaceChildRewrite{ slot: i32(base_slot), child: new_leaf }
		a.add_node(flat.Node{ kind: .int_literal, value: '3' })
		a.add_child(leaf)
		merged_leaf := flat.NodeId(a.nodes.len)
		merged_body := flat.NodeId(a.nodes.len + 1)
		node_shift := i32(a.nodes.len - base_nodes)
		child_shift := i32(a.children.len - base_children)
		if mode == 'relocated' {
			worker.relocate_region_in_place(base_nodes, worker_ast.nodes.len, base_children, worker_ast.children.len, node_shift, child_shift)
			master.merge_regions_relocated = true
		} else if mode == 'absorbed' {
			nodes_dst := a.nodes.len
			children_dst := a.children.len
			unsafe {
				a.nodes.grow_len(worker_ast.nodes.len - base_nodes)
				a.children.grow_len(worker_ast.children.len - base_children)
			}
			worker.absorb_region_into(base_nodes, worker_ast.nodes.len, base_children, worker_ast.children.len, node_shift, child_shift, unsafe { voidptr(&a.nodes[nodes_dst]) }, unsafe { voidptr(&a.children[children_dst]) })
			master.merge_regions_relocated = true
			master.merge_regions_absorbed = true
			master.merge_absorbed_node_shift = node_shift
			master.merge_absorbed_child_shift = child_shift
		}
		master.merge_worker(worker, [FnWorkItem{ fn_idx: int(fn_id) }], base_nodes, base_children, false)
		master.merge_regions_absorbed = false
		transform_worker_scope_free(clone_scope)
		assert a.children[base_slot] == merged_leaf
		assert a.child(a.node(fn_id), 0) == merged_body
		assert a.child(a.node(merged_body), 0) == leaf
		assert a.child(a.node(merged_body), 1) == merged_leaf
	}
}

fn test_parallel_split_balances_equal_cost_functions() {
	mut items := []FnWorkItem{}
	for i in 0 .. 40 {
		items << FnWorkItem{
			fn_idx: i
			cost:   100
			rank:   100
		}
	}
	chunks := split_work_items(items, 4)
	mut seen := map[int]bool{}
	for chunk in chunks {
		assert chunk.len == 10
		mut previous := -1
		for item in chunk {
			assert item.fn_idx > previous
			assert item.fn_idx !in seen
			seen[item.fn_idx] = true
			previous = item.fn_idx
		}
	}
	assert seen.len == items.len
}

fn test_source_split_keeps_ranges_disjoint_with_uneven_costs() {
	mut items := []FnWorkItem{}
	for i in 0 .. 40 {
		items << FnWorkItem{
			fn_idx: 39 - i
			cost:   if i == 20 { 100 } else { 10 }
		}
	}
	for jobs in [1, 4, 40, 50] {
		chunks := split_work_items_by_source(items, jobs)
		assert chunks.len == if jobs < 40 { jobs } else { 40 }
		mut previous := -1
		mut count := 0
		for chunk in chunks {
			assert chunk.len > 0
			for item in chunk {
				assert item.fn_idx == previous + 1
				previous = item.fn_idx
				count++
			}
		}
		assert count == items.len
	}
}

fn test_alias_receiver_index_preserves_integer_fallback_order() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Count'), flat.source_type_i64)
	tc.type_aliases.set_id(flat.source_type_id('OtherCount'), flat.source_type_i32)
	tc.fn_param_types['Plain.show'] = [types.Type(types.i64_)]
	tc.fn_param_types['Count.show'] = [types.Type(types.i64_)]
	tc.fn_param_types['OtherCount.show'] = [types.Type(types.i32_)]
	tc.fn_param_types['Count.other'] = [types.Type(types.i64_)]
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.resolve_alias_receiver_method(flat.source_type_u8, 'show') or { '' } == 'Count.show'
	t.collect_alias_methods()
	t.skip_generics = true
	assert t.resolve_alias_receiver_method(flat.source_type_u16, 'show') or { '' } == 'Count.show'
	assert t.resolve_alias_receiver_method(flat.source_type_u16, 'missing') == none
	// Generic lowering can add signatures after preparation and uses the live table.
	t.skip_generics = false
	tc.type_aliases.set_id(flat.source_type_id('LateCount'), flat.source_type_u64)
	tc.fn_param_types['LateCount.late'] = [types.Type(types.u64_)]
	assert t.resolve_alias_receiver_method(flat.source_type_u8, 'late') or { '' } == 'LateCount.late'
}

fn test_generic_app_parts_distinguishes_postfix_fixed_arrays() {
	_, _, numeric_fixed := generic_app_parts('C.sg_color_attachment_action[4]')
	assert !numeric_fixed
	_, _, const_fixed := generic_app_parts('http.HeaderKV[max_headers]')
	assert !const_fixed
	base, args, generic := generic_app_parts('json2.StructKeyDecodeResult[Item]')
	assert generic
	assert base == 'json2.StructKeyDecodeResult'
	assert args == ['Item']
	c_base, c_args, c_generic := generic_app_parts('json2.StructKeyDecodeResult[C.sg_pass_action]')
	assert c_generic
	assert c_base == 'json2.StructKeyDecodeResult'
	assert c_args == ['C.sg_pass_action']
	_, _, tuple_array := generic_app_parts('(Item, []u8)')
	assert !tuple_array
	_, _, result_tuple_array := generic_app_parts('!(Item, []u8)')
	assert !result_tuple_array
}

fn test_normalize_function_type_preserves_mut_parameter() {
	t := Transformer{}
	assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('fn (mut Item)'), 'main')) == 'fn (&Item)'
	assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('fn (mut item Item) bool'), 'main')) == 'fn (&Item) bool'
}

fn test_or_payload_type_qualifies_imported_generic_base() {
	mut t := Transformer{
		cur_module: 'main'
	}
	info := StructInfo{
		name:   flat.source_type_id('QueryBuilder')
		module: 'orm'
	}
	t.structs[flat.source_type_id('QueryBuilder')] = info
	t.structs[flat.source_type_id('orm.QueryBuilder')] = info
	t.qualified_types.set_id(flat.source_type_id('QueryBuilder'), flat.source_type_id('orm.QueryBuilder'))
	assert flat.source_type_name(t.normalize_or_expr_value_type(flat.source_type_id('&QueryBuilder[AggregateEntry]'))) == '&orm.QueryBuilder[AggregateEntry]'
}

fn test_or_query_pairs_preserve_empty_and_void_payload_identities() {
	t := Transformer{}
	empty_expr, empty_payload := t.canonical_or_expr_types(0)
	assert empty_expr == 0
	assert empty_payload == 0
	for wrapper in ['?', '!'] {
		expr, payload := t.canonical_or_expr_types(flat.source_type_id(wrapper))
		assert expr == flat.source_type_id('${wrapper}void')
		assert payload == flat.source_type_void
	}
}

fn test_or_payload_type_qualifies_generic_base_in_own_module() {
	mut t := Transformer{
		cur_module: 'orm'
	}
	info := StructInfo{
		name:   flat.source_type_id('QueryBuilder')
		module: 'orm'
	}
	t.structs[flat.source_type_id('QueryBuilder')] = info
	t.structs[flat.source_type_id('orm.QueryBuilder')] = info
	assert flat.source_type_name(t.normalize_or_expr_value_type(flat.source_type_id('&QueryBuilder[AggregateEntry]'))) == '&orm.QueryBuilder[AggregateEntry]'
	expr_type_source_id, value_type_source_id := t.specialized_or_expr_types(flat.source_type_id('!QueryBuilder[sapp.Event]'))
	expr_type := flat.source_type_name(expr_type_source_id)
	value_type := flat.source_type_name(value_type_source_id)
	assert expr_type == '!orm.QueryBuilder[sapp.Event]'
	assert value_type == 'orm.QueryBuilder[sapp.Event]'
	tuple_expr_type_source_id, tuple_value_type_source_id := t.specialized_or_expr_types(flat.source_type_id('!(&ui.QNode, map[string]ui.VmlEvent)'))
	tuple_expr_type := flat.source_type_name(tuple_expr_type_source_id)
	tuple_value_type := flat.source_type_name(tuple_value_type_source_id)
	assert tuple_expr_type == '!(&ui.QNode, map[string]ui.VmlEvent)'
	assert tuple_value_type == '(&ui.QNode, map[string]ui.VmlEvent)'
}

fn test_specialized_receiver_method_qualifies_imported_generic_base() {
	mut t := Transformer{
		cur_module: 'main'
	}
	info := StructInfo{
		name:   flat.source_type_id('QueryBuilder')
		module: 'orm'
	}
	t.structs[flat.source_type_id('QueryBuilder')] = info
	t.structs[flat.source_type_id('orm.QueryBuilder')] = info
	t.qualified_types.set_id(flat.source_type_id('QueryBuilder'), flat.source_type_id('orm.QueryBuilder'))
	t.fn_ret_types.set_id('orm.QueryBuilder_Foo.v_sql_insert', flat.source_type_id('!int'))
	assert t.resolve_specialized_generic_receiver_method(flat.source_type_id('QueryBuilder[Foo]'), 'v_sql_insert') or {
		''
	} == 'orm.QueryBuilder_Foo.v_sql_insert'
	assert t.resolve_receiver_method_for_type(flat.source_type_id('QueryBuilder_Foo'), 'v_sql_insert') or { '' } == 'orm.QueryBuilder_Foo.v_sql_insert'
}

fn test_receiver_method_resolution_follows_main_locked_struct_alias() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('AliasApp'), flat.source_type_id('App'))
	tc.type_aliases.set_id(flat.source_type_id('AliasContext'), flat.source_type_id('Context'))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'veb'
	t.structs[flat.source_type_id('App')] = StructInfo{}
	t.structs[flat.source_type_id('Context')] = StructInfo{
		name:   flat.source_type_id('Context')
		fields: [
			FieldInfo{
				name:        'Context'
				typ:         flat.source_type_id('veb.Context')
				raw_typ:     flat.source_type_id('veb.Context')
				is_embedded: true
			},
		]
	}
	t.structs[flat.source_type_id('veb.Context')] = StructInfo{
		name:   flat.source_type_id('Context')
		module: 'veb'
		fields: [
			FieldInfo{
				name:    'req'
				typ:     flat.source_type_id('http.Request')
				raw_typ: flat.source_type_id('http.Request')
			},
		]
	}
	t.embedded_fields[flat.source_type_id('Context')] = [
		FieldInfo{
			name:    'Context'
			typ:     flat.source_type_id('veb.Context')
			raw_typ: flat.source_type_id('veb.Context')
		},
	]
	t.fn_ret_types.set_id('App.before_accept_loop', flat.source_type_void)
	t.fn_ret_types.set_id('veb.Context.before_request', flat.source_type_void)

	assert flat.source_type_name(t.alias_target_type_preserving_main_lock(flat.source_type_id('main.AliasApp')) or { u32(0) }) == 'main.App'
	assert t.resolve_receiver_method_for_type(flat.source_type_id('main.AliasApp'), 'before_accept_loop') or { '' } == 'App.before_accept_loop'
	assert t.resolve_embedded_receiver_method(flat.source_type_id('main.AliasContext'), 'before_request') or { '' } == 'veb.Context.before_request'
	assert t.receiver_method_matches_type_name('App.before_accept_loop', flat.source_type_id('main.AliasApp'))
	path := t.embedded_receiver_path(flat.source_type_id('main.AliasContext'), flat.source_type_id('veb.Context')) or {
		assert false, 'expected the embedded veb.Context path through AliasContext'
		return
	}
	assert path.len == 1
	assert path[0].name == 'Context'
	promoted_path := t.struct_field_path_for_field(flat.source_type_id('main.AliasContext'), 'req') or {
		assert false, 'expected the promoted req path through AliasContext'
		return
	}
	assert promoted_path.len == 1
	assert promoted_path[0].name == 'Context'
}

fn test_sql_table_name_substitutes_active_generic_parameter() {
	t := Transformer{
		active_generic_params:      ['T']
		active_specialization_args: flat.TypeTextList.from_names(['User'])
	}
	assert t.sql_resolved_table_name(flat.source_type_id('T')) == flat.source_type_id('User')
	assert t.sql_table_type_names_match(flat.source_type_id('main.User'), flat.source_type_id('User'))
}

fn test_embedded_field_path_specializes_each_owner() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	outer := StructInfo{
		fields: [FieldInfo{ name: 'Middle', typ: flat.source_type_id('Middle[T]'), is_embedded: true }]
	}
	middle := StructInfo{
		fields: [FieldInfo{ name: 'Leaf', typ: flat.source_type_id('Leaf[T]'), is_embedded: true }]
	}
	leaf := StructInfo{
		fields: [FieldInfo{ name: 'payload', typ: flat.source_type_id('T') }]
	}
	t.structs[flat.source_type_id('Outer')] = outer
	t.structs[flat.source_type_id('Outer[Choice]')] = outer
	t.structs[flat.source_type_id('Middle')] = middle
	t.structs[flat.source_type_id('Middle[T]')] = middle
	t.structs[flat.source_type_id('Middle[Choice]')] = middle
	t.structs[flat.source_type_id('Leaf')] = leaf
	t.structs[flat.source_type_id('Leaf[T]')] = leaf
	t.structs[flat.source_type_id('Leaf[Choice]')] = leaf
	path := t.struct_field_path_for_field(flat.source_type_id('Outer[Choice]'), 'payload') or { panic('missing embed path') }
	assert path.map(it.typ_text()) == ['Middle[Choice]', 'Leaf[Choice]']
	assert flat.source_type_name(t.lookup_struct_field_type(path.last().typ, 'payload') or { u32(0) }) == 'Choice'
}

fn test_embedded_field_path_uses_selected_struct_owner() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.selective_import_files['main.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Outer'): [flat.source_type_id('pkg.Outer')]
		}
	}
	tc.struct_generic_params[flat.source_type_id('pkg.Outer')] = types.generic_param_ids(['T'])
	tc.struct_generic_params[flat.source_type_id('pkg.Middle')] = types.generic_param_ids(['T'])
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_file = 'main.v'
	t.cur_module = 'main'
	t.structs[flat.source_type_id('Outer')] = StructInfo{
		name:   flat.source_type_id('Outer')
		module: 'main'
		fields: [FieldInfo{ name: 'Middle', typ: flat.source_type_id('other.Middle[int]'), is_embedded: true }]
	}
	t.structs[flat.source_type_id('pkg.Outer')] = StructInfo{
		name:   flat.source_type_id('Outer')
		module: 'pkg'
		fields: [FieldInfo{ name: 'Middle', typ: flat.source_type_id('pkg.Middle[T]'), is_embedded: true }]
	}
	t.structs[flat.source_type_id('pkg.Middle')] = StructInfo{
		name:   flat.source_type_id('Middle')
		module: 'pkg'
		fields: [FieldInfo{ name: 'payload', typ: flat.source_type_id('T') }]
	}
	path := t.struct_field_path_for_field(flat.source_type_id('Outer[Choice]'), 'payload') or { panic('missing selected embed path') }
	assert path.len == 1
	assert path[0].typ_text() == 'pkg.Middle[Choice]'
}

fn test_sql_table_name_keeps_main_lock_outside_main_module() {
	t := Transformer{
		cur_module: 'orm'
	}
	assert !t.sql_table_type_names_match(flat.source_type_id('main.User'), flat.source_type_id('User'))
}

fn test_normalize_type_in_module_cache_tracks_current_file() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.file_imports[file_import_key('first.v', 'dep')] = 'alpha'
	tc.file_imports[file_import_key('second.v', 'dep')] = 'beta'
	tc.structs[flat.source_type_id('alpha.Type')] = []
	tc.structs[flat.source_type_id('beta.Type')] = []
	mut t := Transformer{
		tc:                &tc
		cur_module:        'shared'
		module_type_cache: &ModuleTypeCache{}
	}

	t.cur_file = 'first.v'
	assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('dep.Type'.clone()), 'shared')) == 'alpha.Type'
	t.cur_file = 'second.v'
	assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('dep.Type'.clone()), 'shared')) == 'beta.Type'
}

fn test_normalize_type_in_module_cache_preserves_alternating_owners() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('alpha.Item')] = []
	tc.structs[flat.source_type_id('beta.Item')] = []
	mut t := Transformer{
		tc:                &tc
		cur_module:        'main'
		cur_file:          'main.v'
		module_type_cache: &ModuleTypeCache{}
	}
	for _ in 0 .. 3 {
		assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('Item'.clone()), 'alpha')) == 'alpha.Item'
		assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('Item'.clone()), 'beta')) == 'beta.Item'
		assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('[]&Item'), 'alpha')) == '[]&alpha.Item'
		assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('[]&Item'), 'beta')) == '[]&beta.Item'
		assert flat.source_type_name(t.normalize_type_in_module(flat.source_type_id('Item'), 'main')) == 'Item'
	}
}

fn test_module_qualified_generic_callee_is_not_treated_as_value_index() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.imports['json2'] = 'json2'
	mut t := new_transformer(mut a, &tc, map[string]bool{})

	module_id := t.a.add_val(.ident, 'json2')
	t.set_node_typ(int(module_id), flat.source_type_unknown)
	callee_id := t.make_selector_op(module_id, 'decode', flat.source_type_string, .dot)
	type_id := t.a.add_val(.ident, 'Payload')
	t.set_node_typ(int(type_id), flat.source_type_void)
	children_start := t.a.children.len
	t.a.children << callee_id
	t.a.children << type_id
	index_node := flat.Node{
		kind:           .index
		children_start: children_start
		children_count: 2
	}

	assert !t.index_callee_is_value_index(index_node)
	assert t.generic_call_type_args(index_node) == [flat.source_type_id('Payload')]
}

fn test_local_module_generic_call_keeps_explicit_type_args_when_normalized() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.fn_ret_types['sync.new_channel'] = types.Type(types.void_)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'sync'

	callee_id := t.a.add_val(.ident, 'new_channel')
	type_id := t.a.add_val(.ident, 'int')
	index_children_start := t.a.children.len
	t.a.children << callee_id
	t.a.children << type_id
	index_id := t.a.add_node(flat.Node{
		kind:           .index
		children_start: index_children_start
		children_count: 2
	})
	arg_id := t.a.add_val(.int_literal, '0')
	call_children_start := t.a.children.len
	t.a.children << index_id
	t.a.children << arg_id
	call_id := t.a.add_node(flat.Node{
		kind:           .call
		children_start: call_children_start
		children_count: 2
	})

	normalized_id := t.normalize_generic_call_expr(call_id, t.a.nodes[int(call_id)])
	assert normalized_id != call_id
	assert t.a.nodes[int(normalized_id)].call_type_args() == [flat.source_type_int]
}

fn test_flattened_generic_receiver_short_variants() {
	assert flattened_generic_receiver_short_variants(flat.source_type_id('foo__Bar_baz__Qux')) == [
		'Bar_Qux',
	]
	assert flattened_generic_receiver_short_variants(flat.source_type_id('mod.foo__Bar_baz__Qux')) == [
		'Bar_Qux',
		'mod.Bar_Qux',
	]
}

fn test_generic_specialized_type_matching_preserves_name_spellings() {
	for spelling in ['Box[int]', 'Box_int'] {
		assert generic_specialized_type_matches_flat_name(flat.source_type_id(spelling), 'Box', flat.TypeTextList.from_names(['int']).ids)
	}
	for spelling in ['Box[time.Time]', 'Box_time__Time', 'Box_time.Time'] {
		assert generic_specialized_type_matches_flat_name(flat.source_type_id(spelling), 'Box', flat.TypeTextList.from_names(['time.Time']).ids)
	}
	for spelling in ['pkg.Box[int]', 'pkg__Box_int'] {
		assert generic_specialized_type_matches_flat_name(flat.source_type_id(spelling), 'pkg.Box', flat.TypeTextList.from_names(['int']).ids)
	}
	for spelling in ['Box[int]', 'Box_int', 'main.Box_v_int', 'main__Box_v_int'] {
		assert generic_specialized_type_matches_flat_name(flat.source_type_id(spelling), 'main.Box', flat.TypeTextList.from_names(['int']).ids)
	}
	for base in ['Box_Name', 'pkg.Box__Name', 'C.Box', '__internal_symbol_Box'] {
		assert generic_specialized_type_matches_flat_name(flat.source_type_id('${base}[int]'), base, flat.TypeTextList.from_names(['int']).ids)
		assert generic_specialized_type_matches_flat_name(flat.source_type_id(c_name('${base}[int]')), base, flat.TypeTextList.from_names(['int']).ids)
		assert generic_specialized_type_matches_flat_name(flat.source_type_id(c_name('${base}[int]').replace('__', '.')), base, flat.TypeTextList.from_names(['int']).ids)
	}
	assert !generic_specialized_type_matches_flat_name(flat.source_type_id('Other_time__Time'), 'Box', flat.TypeTextList.from_names(['time.Time']).ids)
	assert !generic_specialized_type_matches_flat_name(flat.source_type_id('pkg__Other_int'), 'pkg.Box', flat.TypeTextList.from_names(['int']).ids)
	assert !generic_specialized_type_matches_flat_name(flat.source_type_id('Box_string'), 'Box', flat.TypeTextList.from_names(['int']).ids)
}

fn test_receiver_method_guard_accepts_short_name_for_qualified_type() {
	t := Transformer{}
	assert t.receiver_method_matches_type_name('Thing.str', flat.source_type_id('pkg.Thing'))
}

fn test_auto_str_helper_call_uses_type_owner_module() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.struct_modules[flat.source_type_id('v.token.Pos')] = 'token'
	mut t := Transformer{
		a:          &a
		tc:         &tc
		cur_module: 'main'
		cur_file:   'main.v'
	}
	value := t.make_ident('pos')
	t.stringify_stack << flat.source_type_id('Wrapper')
	call := t.request_auto_str_helper(value, flat.source_type_id('v.token.Pos'))
	callee := a.child_node(a.node(call), 0)

	assert callee.value == '__v_autostr_v__token__Pos'
	assert t.auto_str_types[flat.source_type_id('v.token.Pos')].helper_module == 'token'
	t.synthesize_auto_str_helpers()
	mut helper_idx := -1
	for i, node in a.nodes {
		if node.kind == .fn_decl && node.value == '__v_autostr_v__token__Pos' {
			helper_idx = i
			break
		}
	}
	assert helper_idx >= 3
	assert a.nodes[helper_idx - 3].kind == .file
	assert a.nodes[helper_idx - 3].value == 'main.v'
	assert a.nodes[helper_idx - 2].kind == .module_decl
	assert a.nodes[helper_idx - 2].value == 'main'
	assert a.nodes[helper_idx - 1].kind == .module_decl
	assert a.nodes[helper_idx - 1].value == 'token'
}

fn test_auto_str_helper_uses_interface_declaration_module() {
	for owner in ['main', 'builtin', 'view'] {
		mut a := flat.FlatAst.new()
		file := '${owner}.v'
		a.source_files[1] = token.File.unindexed(file, 1)
		name := if owner == 'view' { 'view.View' } else { 'View' }
		module_id := a.add_val(.module_decl, owner)
		decl_id := a.add_node(flat.Node{
			kind:  .interface_decl
			value: 'View'
			pos:   token.new_pos(1, 0)
		})
		file_children := a.children.len
		a.children << module_id
		a.children << decl_id
		a.add_node(flat.Node{
			kind:           .file
			value:          file
			children_start: i32(file_children)
			children_count: 2
		})
		mut tc := types.TypeChecker.new(&a)
		module_path := if owner == 'main' { a.real_source_path(file) } else { file }
		tc.file_modules[module_path] = 'datatypes'
		mut t := Transformer{
			a:          &a
			tc:         &tc
			cur_module: 'datatypes'
			cur_file:   'datatypes/linked_list.v'
		}
		value := t.make_ident('view')
		t.stringify_stack << flat.source_type_id('Wrapper')
		for suffix in ['', '[int]', '[pkg.Item]'] {
			application := name + suffix
			t.request_auto_str_helper(value, flat.source_type_id(application))
			assert t.auto_str_types[flat.source_type_id(application)].helper_module == owner, application
		}
	}
}

fn test_default_clone_helper_drops_owned_rvalue_after_saving_clone() {
	mut a := flat.FlatAst.new()
	mut t := Transformer{
		a: &a
	}
	source := t.make_call_typed('make_entry', []flat.NodeId{}, flat.source_type_id('Entry'))
	result := t.request_default_clone_helper(source, flat.source_type_id('Entry'))

	assert a.node(result).kind == .ident
	assert t.pending_stmts.len == 3

	source_decl := a.node(t.pending_stmts[0])
	assert source_decl.kind == .decl_assign
	assert a.child(source_decl, 1) == source

	clone_decl := a.node(t.pending_stmts[1])
	assert clone_decl.kind == .decl_assign
	clone_call := a.child_node(clone_decl, 1)
	assert clone_call.kind == .call
	assert a.child_node(clone_call, 0).value == '__v_default_clone_Entry'

	drop_stmt := a.node(t.pending_stmts[2])
	assert drop_stmt.kind == .expr_stmt
	drop_call := a.child_node(drop_stmt, 0)
	assert drop_call.kind == .call
	assert a.child_node(drop_call, 0).value == 'drop_owned'
}

fn test_borrowed_clone_stabilizes_nonaddressable_sources() {
	for typ in ['Payload', '[]Payload'] {
		mut a := flat.FlatAst.new()
		mut t := Transformer{
			a: &a
		}
		source := t.make_call_typed('borrowed_projection', []flat.NodeId{}, flat.source_type_id(typ))
		t.make_compiler_default_borrowed_clone_value(source, flat.source_type_id(typ), true)

		assert t.pending_stmts.len > 0
		source_decl := a.node(t.pending_stmts[0])
		assert source_decl.kind == .decl_assign
		assert a.child(source_decl, 1) == source
	}
}

fn test_program_sum_equality_helper_does_not_collide_with_cached_module_helper() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.sum_types.set(flat.source_type_id('orm.Primitive'), ['orm.Null', 'bool'])
	t.cur_module = 'orm'
	t.cur_file = 'orm.v'
	lhs := t.make_ident('lhs')
	rhs := t.make_ident('rhs')
	t.set_node_typ(int(lhs), flat.source_type_id('orm.Primitive'))
	t.set_node_typ(int(rhs), flat.source_type_id('orm.Primitive'))
	t.make_sum_semantic_eq_expr(lhs, rhs, flat.source_type_id('orm.Primitive'), []EqualityTypeVisit{})

	t.sum_eq_helper_module = 'main'
	t.make_sum_semantic_eq_expr(lhs, rhs, flat.source_type_id('orm.Primitive'), []EqualityTypeVisit{})

	module_helper := sum_eq_helper_name('orm.Primitive')
	program_helper := '${module_helper}__v_program'
	assert module_helper in t.sum_eq_types
	assert program_helper in t.sum_eq_types
	assert t.sum_eq_types[module_helper].helper_module == 'orm'
	assert t.sum_eq_types[program_helper].helper_module == 'main'
}

fn test_sum_equality_helper_keeps_requesting_file_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.sum_types.set(flat.source_type_id('xml.Contents'), ['string'])
	t.cur_module = 'xml'
	t.cur_file = 'parser_test.v'
	t.sum_eq_helper_module = 'xml'
	helper := sum_eq_helper_name('xml.Contents')
	t.build_sum_eq_helper_fn(flat.source_type_id('xml.Contents'), helper)

	mut helper_id := flat.empty_node
	for i, node in a.nodes {
		if node.kind == .fn_decl && node.value == helper {
			helper_id = flat.NodeId(i)
			break
		}
	}
	assert helper_id != flat.empty_node
	assert t.node_module_or(int(helper_id), '') == 'xml'
	assert t.node_file_or(int(helper_id), '') == 'parser_test.v'
	assert a.nodes.any(it.kind == .file && it.value == 'parser_test.v')
}

fn test_large_recursive_pointer_auto_str_stops_before_expanding_back_edge() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	mut large_fields := []FieldInfo{cap: 65}
	for i in 0 .. 64 {
		large_fields << FieldInfo{
			name: 'value_${i}'
			typ:  flat.source_type_int
		}
	}
	large_fields << FieldInfo{
		name:    'root'
		typ:     flat.source_type_id('&Root')
		raw_typ: flat.source_type_id('&Root')
	}
	t.structs[flat.source_type_id('Root')] = StructInfo{
		name:   flat.source_type_id('Root')
		fields: [
			FieldInfo{
				name:    'large'
				typ:     flat.source_type_id('&Large')
				raw_typ: flat.source_type_id('&Large')
			},
		]
	}
	t.structs[flat.source_type_id('Large')] = StructInfo{
		name:   flat.source_type_id('Large')
		fields: large_fields
	}
	t.structs[flat.source_type_id('Small')] = StructInfo{
		name:   flat.source_type_id('Small')
		fields: [
			FieldInfo{
				name:    'root'
				typ:     flat.source_type_id('&SmallRoot')
				raw_typ: flat.source_type_id('&SmallRoot')
			},
		]
	}
	t.structs[flat.source_type_id('SmallRoot')] = StructInfo{
		name:   flat.source_type_id('SmallRoot')
		fields: [
			FieldInfo{
				name:    'small'
				typ:     flat.source_type_id('&Small')
				raw_typ: flat.source_type_id('&Small')
			},
		]
	}
	t.stringify_stack << flat.source_type_id('Root')

	assert t.ref_value_str_reaches_large_circular_graph(flat.source_type_id('Large'))
	t.stringify_stack.clear()
	t.stringify_stack << flat.source_type_id('SmallRoot')
	assert !t.ref_value_str_reaches_large_circular_graph(flat.source_type_id('Small'))
}

fn test_if_type_merge_ignores_unresolved_branch_fallbacks() {
	t := Transformer{}
	assert t.merge_if_expr_types(flat.source_type_unknown, flat.source_type_int) == flat.source_type_int
	assert t.merge_if_expr_types(flat.source_type_int, flat.source_type_unknown) == flat.source_type_int
}

fn test_generic_inference_uses_seeded_mut_param_value_type_while_cloning() {
	mut a := flat.FlatAst.new()
	ident_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
		typ:   flat.source_type_id('&Concrete')
	})
	mut type_texts_1044 := &flat.TypeTextTable{}
	mut t := Transformer{
		var_type_texts:           type_texts_1044
		a:                        &a
		in_monomorphize_scan:     true
		cloning_generic_fn_depth: 1
		var_types:                [
			VarTypeBinding{
				name:    'value'
				typ:     type_texts_1044.intern('Concrete')
				raw_typ: type_texts_1044.intern('Concrete')
			},
		]
		mut_param_values:         {
			'value': true
		}
	}
	assert flat.source_type_name(t.generic_call_arg_type_for_inference(ident_id)) == 'Concrete'
}

fn test_lowered_generic_operator_call_records_operator_use() {
	decls := {
		'Box.+': GenericFnDecl{
			node:   flat.Node{
				kind:  .fn_decl
				value: 'Box[T].+'
			}
			module: 'main'
			key:    'Box.+'
		}
	}
	specs := {
		flat.source_type_id('Box[int]'): flat.source_type_id('Box')
	}
	mut indexer := Transformer{}
	lowered_operator_uses := indexer.lowered_generic_struct_operator_uses_for_specs(specs, decls)
	operator_c_name := '__internal_symbol_op_Box_int__plus'
	assert operator_c_name in lowered_operator_uses
	assert lowered_operator_uses[operator_c_name] == ['Box[int].+']
	// `Box_int__plus` is the C name of an ordinary method `plus`, not of the operator.
	assert 'Box_int__plus' !in lowered_operator_uses

	mut a := flat.FlatAst.new()
	callee_id := a.add_node(flat.Node{
		kind:  .ident
		value: operator_c_name
	})
	call_start := a.children.len
	a.children << callee_id
	call_id := a.add_node(flat.Node{
		kind:           .call
		children_start: i32(call_start)
		children_count: flat.child_count(1)
	})
	mut t := Transformer{
		a: &a
	}
	assert t.record_lowered_generic_struct_operator_call(a.nodes[int(call_id)], lowered_operator_uses)
	assert t.used_struct_operator_fns['Box[int].+']
	assert t.used_struct_operator_fns[operator_c_name]
	assert !t.used_struct_operator_fns['Box_int__plus']
}

fn test_specialized_zero_arg_method_is_not_lowered_as_generic_cast() {
	mut a := flat.FlatAst.new()
	callee_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'Tree_f64.min'
	})
	receiver_id := a.add_node(flat.Node{
		kind: .ident
		typ:  flat.source_type_id('Tree[f64]')
	})
	children_start := a.children.len
	a.children << callee_id
	a.children << receiver_id
	mut call := flat.Node{
		kind:           .call
		children_start: children_start
		children_count: 2
	}
	call.set_call_type_args([flat.source_type_f64])
	mut tc := types.TypeChecker.new(&a)
	tc.specialized_generic_fns['Tree_f64.min'] = true
	mut t := new_transformer(mut a, &tc, map[string]bool{})

	assert t.try_lower_generic_sum_constructor_call(call) == none
	assert t.try_lower_generic_named_type_cast_call(call) == none
}

fn test_typeof_display_canonicalizes_fixed_array_map_values() {
	assert typeof_display_type_text('map[string]int[3]') == 'map[string][3]int'
	assert typeof_display_type_text('int[n]') == '[n]int'
	assert typeof_display_type_text('map[string]int[config.size]') == 'map[string][config.size]int'
	assert typeof_display_type_text('int[n + 1]') == '[n + 1]int'
	assert typeof_display_type_text('int[0x10]') == '[0x10]int'
	assert typeof_display_type_text('Box[T]') == 'Box[T]'
	assert typeof_display_type_text('Box[int]') == 'Box[int]'
	assert typeof_display_type_text('Box[types.Node]') == 'Box[types.Node]'
	assert typeof_display_type_text('Box[fn () int]') == 'Box[fn () int]'
	assert typeof_display_type_text('Box[chan int]') == 'Box[chan int]'
	assert typeof_display_type_text('chan int[3]') == 'chan [3]int'
	assert typeof_display_type_text('Box[int[3]]') == 'Box[[3]int]'
	assert typeof_display_type_text('Pair[int[3], Box[string[2]]]') == 'Pair[[3]int, Box[[2]string]]'
	assert typeof_display_type_text('Box[int][3]') == '[3]Box[int]'
	fixed_maps := types.Type(types.ArrayFixed{
		elem_type: &types.Type(types.Map{
			key_type:   &types.Type(types.String{})
			value_type: &types.Type(types.int_)
		})
		len:       3
	})
	assert typeof_display_resolved_type_text(fixed_maps) == '[3]map[string]int'
}

fn test_parallel_worker_reuses_prebuilt_call_param_decl_index() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'signature_index_test.v')
	a.add_val(.module_decl, 'main')
	param_id := a.add_node(flat.Node{
		kind:  .param
		value: 'value'
		typ:   flat.source_type_string
	})
	children_start := a.children.len
	a.children << param_id
	a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'takes_string'
		children_start: children_start
		children_count: 1
	})
	mut tc := types.TypeChecker.new(a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.prepare_parallel_call_param_types()
	assert t.call_param_types_prepared
	mut worker := t.fork_worker(t.a, t.tc)
	mut sibling := t.fork_worker(t.a, t.tc)
	assert worker.call_param_types_index_ready
	assert worker.call_param_types_prepared
	assert worker.call_param_types_decl_index.len == t.call_param_types_decl_index.len
	assert worker.call_param_types_decl_cache.len == t.call_param_types_decl_cache.len
	params := worker.call_param_types_from_decl('takes_string') or {
		assert false
		return
	}
	assert params.len == 1
	assert params[0] is types.String
	assert worker.call_param_types_decl_shared
	// A name without a declaration is not recorded: looking it up again costs the
	// same single index probe, and recording it would detach the shared maps.
	assert worker.call_param_types_from_decl('worker_missing') == none
	assert worker.call_param_types_decl_shared
	assert t.call_param_types_from_decl('master_missing') == none
	assert t.call_param_types_decl_shared
	assert sibling.call_param_types_from_decl('sibling_missing') == none
	assert sibling.call_param_types_decl_shared
	late_param := a.add_node(flat.Node{ kind: .param, value: 'value', typ: flat.source_type_int })
	late_start := a.children.len
	a.children << late_param
	late_decl := a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'later'
		children_start: late_start
		children_count: 1
	})
	worker.call_param_types_decl_index = worker.call_param_types_decl_index.clone()
	worker.add_call_param_types_decl_key('later', int(late_decl), '', 'main')
	late := worker.call_param_types_from_decl('later') or { panic('missing signature') }
	assert late.len == 1
	assert late[0] == types.Type(types.int_)
	assert !worker.call_param_types_decl_shared
	assert int(late_decl) !in t.call_param_types_decl_cache
	assert int(late_decl) !in sibling.call_param_types_decl_cache

	t.add_call_param_types_decl_key('main.takes_string', a.nodes.len - 1, 'signature_index_test.v', 'main')
	assert !t.call_param_types_prepared
}

fn test_implicit_veb_call_aligns_ordinary_and_reflected_args_with_abi_params() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'implicit_veb_call_params_test.v')
	a.add_val(.module_decl, 'main')
	receiver_param := a.add_node(flat.Node{
		kind:  .param
		value: 'app'
		typ:   flat.source_type_id('App')
	})
	value_param := a.add_node(flat.Node{
		kind:  .param
		value: 'value'
		typ:   flat.source_type_string
	})
	decl_children := a.children.len
	a.children << receiver_param
	a.children << value_param
	a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'App.show'
		children_start: decl_children
		children_count: 2
	})
	receiver := a.add_node(flat.Node{
		kind:  .ident
		value: 'app'
		typ:   flat.source_type_id('App')
	})
	normal_selector_children := a.children.len
	a.children << receiver
	normal_selector := a.add_node(flat.Node{
		kind:           .selector
		value:          'show'
		children_start: normal_selector_children
		children_count: 1
	})
	normal_arg := a.add_node(flat.Node{
		kind:  .string_literal
		value: 'value'
		typ:   flat.source_type_string
	})
	normal_call_children := a.children.len
	a.children << normal_selector
	a.children << normal_arg
	normal_call := a.add_node(flat.Node{
		kind:           .call
		children_start: normal_call_children
		children_count: 2
	})
	reflected_selector_children := a.children.len
	a.children << receiver
	reflected_selector := a.add_node(flat.Node{
		kind:           .selector
		value:          'show'
		children_start: reflected_selector_children
		children_count: 1
		payload:        flat.node_payload([comptime_method_selector_marker])
	})
	ctx_arg := a.add_node(flat.Node{
		kind:  .ident
		value: 'ctx'
		typ:   flat.source_type_id('&Context')
	})
	reflected_arg := a.add_node(flat.Node{
		kind:  .string_literal
		value: 'value'
		typ:   flat.source_type_string
	})
	reflected_call_children := a.children.len
	a.children << reflected_selector
	a.children << ctx_arg
	a.children << reflected_arg
	reflected_call := a.add_node(flat.Node{
		kind:           .call
		children_start: reflected_call_children
		children_count: 3
	})
	main_ctx_arg := a.add_node(flat.Node{
		kind:   .ident
		value:  'ctx'
		typ:    flat.source_type_id('main.Context')
		is_mut: true
	})
	main_ctx_call_children := a.children.len
	a.children << reflected_selector
	a.children << main_ctx_arg
	main_ctx_call := a.add_node(flat.Node{
		kind:           .call
		children_start: main_ctx_call_children
		children_count: 2
	})
	mut_route_arg := a.add_node(flat.Node{
		kind:   .ident
		value:  'item'
		typ:    flat.source_type_id('main.Item')
		is_mut: true
	})
	reflected_route_call_children := a.children.len
	a.children << reflected_selector
	a.children << mut_route_arg
	reflected_route_call := a.add_node(flat.Node{
		kind:           .call
		children_start: reflected_route_call_children
		children_count: 2
	})
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('App')] = []types.StructField{}
	tc.structs[flat.source_type_id('Context')] = []types.StructField{}
	tc.interface_names[flat.source_type_id('RouteArg')] = true
	tc.fn_implicit_veb_ctx['App.show'] = true
	tc.fn_param_types['App.show'] = [
		types.Type(types.Struct{ name_id: flat.source_type_id('App') }),
		tc.parse_type(flat.source_type_id('mut Context')),
		types.Type(types.String{}),
	]
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	normal_params := t.call_param_types_for_node('App.show', a.node(normal_call))
	assert normal_params.len == 3
	assert normal_params[0] is types.Struct
	assert normal_params[1] is types.Pointer
	assert normal_params[2] is types.String
	assert t.call_param_offset_for_node('App.show', a.node(normal_call), normal_params) == 2
	reflected_params := t.call_param_types_for_node('App.show', a.node(reflected_call))
	assert reflected_params.len == 3
	assert reflected_params[1] is types.Pointer
	assert reflected_params[2] is types.String
	assert t.call_param_offset_for_node('App.show', a.node(reflected_call), reflected_params) == 1
	assert t.call_param_offset_for_node('App.show', a.node(main_ctx_call), reflected_params) == 2
	assert t.call_param_offset_for_node('App.show', a.node(reflected_route_call), reflected_params) == 2
	interface_params := [
		types.Type(types.Struct{ name_id: flat.source_type_id('App') }),
		tc.parse_type(flat.source_type_id('mut Context')),
		types.Type(types.Interface{ name_id: flat.source_type_id('RouteArg') }),
	]
	assert t.call_param_offset_for_node('App.show', a.node(main_ctx_call), interface_params) == 2
}

fn test_non_veb_reflected_call_keeps_receiver_param_offset() {
	mut a := flat.FlatAst.new()
	receiver := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
		typ:   flat.source_type_id('Value')
	})
	run_selector_start := a.children.len
	a.children << receiver
	run_selector := a.add_node(flat.Node{
		kind:           .selector
		value:          'run'
		children_start: run_selector_start
		children_count: 1
		payload:        flat.node_payload([comptime_method_selector_marker])
	})
	run_call_start := a.children.len
	a.children << run_selector
	run_call := a.add_node(flat.Node{
		kind:           .call
		children_start: run_call_start
		children_count: 1
	})
	configure_selector_start := a.children.len
	a.children << receiver
	configure_selector := a.add_node(flat.Node{
		kind:           .selector
		value:          'configure'
		children_start: configure_selector_start
		children_count: 1
		payload:        flat.node_payload([comptime_method_selector_marker])
	})
	configure_call_start := a.children.len
	a.children << configure_selector
	configure_call := a.add_node(flat.Node{
		kind:           .call
		children_start: configure_call_start
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Value')] = []types.StructField{}
	tc.structs[flat.source_type_id('Config')] = []types.StructField{}
	tc.params_structs[flat.source_type_id('Config')] = true
	tc.fn_param_types['Value.run'] = [
		types.Type(types.Struct{ name_id: flat.source_type_id('Value') }),
		tc.parse_type(flat.source_type_id('?string')),
	]
	tc.fn_param_types['Value.configure'] = [
		types.Type(types.Struct{ name_id: flat.source_type_id('Value') }),
		types.Type(types.Struct{ name_id: flat.source_type_id('Config') }),
	]
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.structs[flat.source_type_id('Config')] = StructInfo{
		name:      flat.source_type_id('Config')
		is_params: true
	}
	run_params := t.call_param_types_for_node('Value.run', a.node(run_call))
	run_offset := t.call_param_offset_for_node('Value.run', a.node(run_call), run_params)
	assert run_offset == 1
	mut run_args := [run_selector]
	t.append_missing_params_struct_args(mut run_args, run_params, run_offset)
	assert run_args.len == 2
	assert t.a.node(run_args[1]).kind == .none_expr
	configure_params := t.call_param_types_for_node('Value.configure', a.node(configure_call))
	configure_offset := t.call_param_offset_for_node('Value.configure', a.node(configure_call), configure_params)
	assert configure_offset == 1
	mut configure_args := [configure_selector]
	t.append_missing_params_struct_args(mut configure_args, configure_params, configure_offset)
	assert configure_args.len == 2
	assert t.a.node(configure_args[1]).kind == .struct_init
	assert t.a.node(configure_args[1]).source_value_id() == flat.source_type_id('Config')
}

fn test_pending_generic_specialization_keys_are_private_initialized_maps() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	master.pending_generic_fn_spec_keys.set(generic_fn_spec_key('master', []u32{}), true)
	assert master.pending_generic_fn_spec_keys.contains(generic_fn_spec_key('master', []u32{}))

	mut worker := master.fork_worker(&a, tc.fork_for_parallel_transform(&a))
	worker.pending_generic_fn_spec_keys.set(generic_fn_spec_key('worker', []u32{}), true)
	assert worker.pending_generic_fn_spec_keys.contains(generic_fn_spec_key('worker', []u32{}))
	assert !master.pending_generic_fn_spec_keys.contains(generic_fn_spec_key('worker', []u32{}))
}

fn test_absorb_scoped_batch_replays_overlay_into_master_checker() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.begin_sparse_transform_node_caches(0)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	mut batch_tc := tc.fork_for_parallel_transform(&a)
	batch_tc.fork_overlay.resolved_calls[10] = flat.source_type_id('main.resolved_call')
	batch_tc.fork_overlay.resolved_fn_values[11] = 'main.resolved_fn_value'
	batch_tc.ensure_private_transform_signatures()
	batch_tc.fn_ret_types['main.generated'] = types.Type(types.bool_)
	batch_tc.fn_param_types['main.generated'] = [types.Type(types.int_)]
	batch_tc.fn_variadic['main.generated'] = false
	mut batch := master.fork_scoped_batch_worker(&a, batch_tc)
	batch.set_fn_ret_type('main.generated', flat.source_type_bool)
	assert !master.fn_ret_types.contains('main.generated')
	assert 'main.generated' !in tc.fn_ret_types

	master.absorb_scoped_batch(batch, unsafe { nil }, batch.a.nodes.len)
	assert flat.source_type_name(tc.sparse_resolved_calls[10]) == 'main.resolved_call'
	assert tc.sparse_resolved_fn_values[11] == 'main.resolved_fn_value'
	assert master.fn_ret_types.value_id('main.generated') == flat.source_type_bool
	generated_ret := tc.fn_ret_types['main.generated'] or { types.Type(types.void_) }
	assert generated_ret == types.Type(types.bool_)
	assert tc.fn_param_types['main.generated'][0] == types.Type(types.int_)
}

// test_absorb_scoped_batch_adopts_batch_checker_errors verifies that an error the checker of a
// scoped batch records reaches the master's checker once.
fn test_absorb_scoped_batch_adopts_batch_checker_errors() {
	mut a := flat.FlatAst.new()
	node_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
	})
	mut tc := types.TypeChecker.new(&a)
	tc.record_transform_error(node_id, token.Pos{ offset: 1 }, 'reported by the master')
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	mut batch_tc := tc.fork_for_parallel_transform(&a)
	mut batch := master.fork_scoped_batch_worker(&a, batch_tc)
	batch_tc.record_transform_error(node_id, token.Pos{ offset: 2 }, 'reported by the batch')
	batch_tc.record_transform_error(node_id, token.Pos{ offset: 1 }, 'reported by the master')

	master.absorb_scoped_batch(batch, unsafe { nil }, batch.a.nodes.len)
	assert tc.errors.map(it.msg) == ['reported by the master', 'reported by the batch']
	assert tc.errors[1].node == node_id
}

fn test_frozen_interface_boxed_types_are_read_only_in_skip_generics_workers() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	master.skip_generics = true
	master.interface_boxed_types[interface_boxed_type_key(flat.source_type_id('main.Reader'), flat.source_type_id('main.Source'))] = true
	master.interface_boxed_types_done = true
	master.interface_boxed_types_frozen = true
	mut worker := master.fork_worker(&a, tc.fork_for_parallel_transform(&a))

	worker.mark_interface_boxed_type(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other'))
	assert interface_boxed_type_key(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other')) !in master.interface_boxed_types
	assert interface_boxed_type_key(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other')) !in worker.interface_boxed_types
	assert worker.interface_boxed_types_late[interface_boxed_type_key(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other'))]
	assert worker.interface_boxed_type_marked(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other'))

	master.interface_boxed_types_frozen = false
	master.mark_interface_boxed_type(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other'))
	assert master.interface_boxed_types[interface_boxed_type_key(flat.source_type_id('main.Reader'), flat.source_type_id('main.Other'))]
}

fn test_multi_return_selector_suffix_does_not_match_free_fn() {
	mut a := flat.FlatAst.new()
	receiver_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
	})
	selector_children_start := a.children.len
	a.children << receiver_id
	selector_id := a.add_node(flat.Node{
		kind:           .selector
		value:          'pair'
		children_start: i32(selector_children_start)
		children_count: 1
	})
	call_children_start := a.children.len
	a.children << selector_id
	call_id := a.add_node(flat.Node{
		kind:           .call
		children_start: i32(call_children_start)
		children_count: 1
	})
	multi_return := types.Type(types.MultiReturn{
		types: [types.Type(types.int_), types.Type(types.string_)]
	})
	mut tc := types.TypeChecker.new(a)
	tc.fn_ret_types['pair'] = multi_return
	mut t := Transformer{
		a:                            &a
		tc:                           &tc
		receiver_method_suffix_index: {
			'pair': 'pair'
		}
	}
	call := a.nodes[int(call_id)]
	if _ := t.find_multi_return_call_types(call, 2) {
		assert false, 'selector suffix lookup matched the free pair function'
	}

	tc.fn_ret_types['Container.pair'] = multi_return
	t.receiver_method_suffix_index['pair'] = 'Container.pair'
	items := t.find_multi_return_call_types(call, 2) or {
		assert false, 'selector suffix lookup did not match the receiver method'
		return
	}
	assert items.len == 2

	tc.fn_ret_types['pair'] = types.Type(types.MultiReturn{
		types: [types.Type(types.bool_), types.Type(types.bool_)]
	})
	tc.fn_ret_types['Other.pair'] = types.Type(types.MultiReturn{
		types: [types.Type(types.int_), types.Type(types.int_), types.Type(types.int_)]
	})
	t.receiver_method_suffix_index['pair'] = receiver_method_suffix_ambiguous
	t.collect_multi_return_fn_ret_types()
	ambiguous_pair := t.find_multi_return_call_types(call, 2) or { panic('missing pair') }
	assert ambiguous_pair == [types.Type(types.int_), types.Type(types.string_)]
	triple := t.find_multi_return_call_types(call, 3) or { panic('missing triple') }
	assert triple.len == 3
	assert t.find_multi_return_call_types(call, 4) == none
}

fn test_qualify_or_storage_type_resolves_imported_generic_base_only() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('orm.QueryBuilder')] = []types.StructField{}
	tc.struct_generic_params[flat.source_type_id('orm.QueryBuilder')] = types.generic_param_ids(['T'])
	tc.struct_generic_params[flat.source_type_id('QueryBuilder')] = types.generic_param_ids(['T'])
	tc.struct_modules[flat.source_type_id('orm.QueryBuilder')] = 'orm'
	t := new_transformer(mut a, &tc, map[string]bool{})

	assert flat.source_type_name(t.qualify_or_storage_type(flat.source_type_id('&QueryBuilder[main.User]'))) == '&orm.QueryBuilder[main.User]'
	assert flat.source_type_name(t.qualify_or_storage_type(flat.source_type_id('(string, []string)'))) == '(string, []string)'
}

fn test_immediate_closure_generic_sum_pointer_result_may_alias_capture() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.sum_types.set(flat.source_type_id('Maybe'), ['T', 'IError'])
	tc.sum_generic_params[flat.source_type_id('Maybe')] = types.generic_param_ids(['T'])
	t := new_transformer(mut a, &tc, map[string]bool{})

	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('Maybe[&int]'))
}

fn test_immediate_closure_generic_struct_pointer_result_may_alias_capture() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Box')] = [types.StructField{
		name: 'value'
		typ:  tc.parse_type(flat.source_type_id('T'))
	}]
	tc.struct_generic_params[flat.source_type_id('Box')] = types.generic_param_ids(['T'])
	t := new_transformer(mut a, &tc, map[string]bool{})

	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('Box[&int]'))
}

fn test_immediate_closure_result_error_may_alias_capture() {
	fallback := Transformer{}
	assert fallback.immediate_closure_result_may_alias_capture(flat.source_type_id('!int'))
	assert fallback.immediate_closure_result_may_alias_capture(flat.source_type_id('[]int'))
	assert fallback.immediate_closure_result_may_alias_capture(flat.source_type_id('map[string]int'))
	assert fallback.immediate_closure_result_may_alias_capture(flat.source_type_id('chan int'))
	assert fallback.immediate_closure_result_may_alias_capture(flat.source_type_string)
	assert fallback.immediate_closure_result_may_alias_capture(flat.source_type_id('?string'))

	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('TextBox')] = [
		types.StructField{
			name: 'text'
			typ:  types.Type(types.String{})
		},
	]
	t := new_transformer(mut a, &tc, map[string]bool{})

	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('!int'))
	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('[]int'))
	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('map[string]int'))
	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('chan int'))
	assert t.immediate_closure_result_may_alias_capture(flat.source_type_string)
	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('?string'))
	assert t.immediate_closure_result_may_alias_capture(flat.source_type_id('TextBox'))
}

fn test_immediate_closure_thread_result_may_alias_capture() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Worker')] = [
		types.StructField{
			name: 'handle'
			typ:  tc.parse_type(flat.source_type_id('thread int'))
		},
	]
	with_checker := Transformer{
		a:  &a
		tc: &tc
	}
	assert with_checker.immediate_closure_result_may_alias_capture(flat.source_type_id('thread int'))
	assert with_checker.immediate_closure_result_may_alias_capture(flat.source_type_id('Worker'))

	without_checker := Transformer{}
	assert without_checker.immediate_closure_result_may_alias_capture(flat.source_type_id('thread int'))
}

fn test_transform_lane_budget_bounds_base_ast_clones() {
	// A self-host sized base AST (~95 MiB per clone) keeps every runtime lane.
	assert transform_clone_budget_jobs(18, 100_000_000) == 18
	// Ten times that program size only affords two helper clones.
	assert transform_clone_budget_jobs(18, 1_000_000_000) == 3
	// Oversized inputs fall back to the master without a helper clone.
	assert transform_clone_budget_jobs(2, 9_000_000_000) == 1
	assert transform_clone_budget_jobs(8, 9_000_000_000) == 1
	assert transform_clone_budget_jobs(18, 1) == 18
	assert transform_clone_budget_jobs(1, 9_000_000_000) == 1
}

fn test_merged_resolution_cache_initializes_gaps_and_preserves_entries() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_resolved_call_entry(1, 'main.first')
	t.set_resolved_fn_value_entry(2, 'main.callback')
	t.set_resolved_call_entry(4096, 'main.last')
	t.set_resolved_fn_value_entry(8192, 'main.final_callback')
	assert flat.source_type_name(tc.resolved_calls[1]) == 'main.first'
	assert tc.resolved_call_set[1]
	assert flat.source_type_name(tc.resolved_calls[4096]) == 'main.last'
	assert tc.resolved_call_set[4096]
	assert tc.resolved_fn_value_name(2)? == 'main.callback'
	assert tc.resolved_fn_value_name(8192)? == 'main.final_callback'
	for i in 3 .. 4096 {
		assert tc.resolved_calls[i] == 0
		assert !tc.resolved_call_set[i]
		assert tc.resolved_fn_value_name(i) == none
	}
}

fn test_alias_cache_distinguishes_collisions_and_owned_spellings() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('abc.Def')] = []
	tc.structs[flat.source_type_id('axc.Dof')] = []
	t := Transformer{
		tc:          &tc
		alias_cache: &AliasCache{}
	}
	// These distinct spellings share the sampled bytes used for the cache slot.
	for _ in 0 .. 3 {
		for name in ['abc.Def', 'axc.Dof'] {
			assert flat.source_type_name(t.normalize_type_alias(flat.source_type_id(name.clone()))) == name
			assert flat.source_type_name(t.normalize_type_alias(flat.source_type_id(name.clone()))) == name
		}
	}
}

fn test_numeric_sum_and_variant_caches_preserve_collisions_and_module_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := Transformer{
		tc:                       &tc
		sum_cache:                &AliasCache{}
		variant_short_name_cache: &AliasCache{}
	}
	// Intern real spellings until two IDs share the direct-cache slot.
	mut slots := [1024]u32{}
	mut first := u32(0)
	mut second := u32(0)
	for i in 0 .. 1025 {
		id := flat.source_type_id('numeric_cache_${i}.Item${i}')
		slot := int(id & 1023)
		if slots[slot] != 0 {
			first = slots[slot]
			second = id
			break
		}
		slots[slot] = id
	}
	assert first != 0 && second != 0 && first != second
	for id in [first, second] {
		t.sum_types.set(id, ['int', 'string'])
	}
	for _ in 0 .. 3 {
		for id in [first, second] {
			assert t.resolve_sum_name(id) == id
			assert t.variant_short_name(id) == flat.source_type_id(flat.source_type_name(id).all_after_last('.'))
		}
	}
	t.sum_types.set(flat.source_type_id('one.Value'), ['int'])
	t.sum_types.set(flat.source_type_id('two.Value'), ['string'])
	t.structs[flat.source_type_id('one.Exact')] = StructInfo{ name: flat.source_type_id('one.Exact'), module: 'one' }
	value := flat.source_type_id('Value')
	exact := flat.source_type_id('one.Exact')
	for module_name in ['one', 'two', 'one'] {
		t.cur_module = module_name
		for _ in 0 .. 2 {
			assert t.resolve_sum_name(value) == flat.source_type_id('${module_name}.Value')
			assert t.resolve_sum_name(exact) == 0
		}
		assert exact in t.sum_cache.entries
	}
}

fn test_numeric_alias_equivalent_lists_preserve_ownership_and_module_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('one.Alias'), flat.source_type_int)
	tc.type_aliases.set_id(flat.source_type_id('two.Alias'), flat.source_type_string)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	name := flat.source_type_id('Alias')
	for module_name in ['one', 'two', 'one'] {
		t.cur_module = module_name
		mut names := t.interface_alias_equivalent_names(name)
		assert names[0] == name
		assert flat.source_type_id('${module_name}.Alias') in names
		names[0] = flat.source_type_bool
		cached := t.interface_alias_equivalent_names(name)
		assert cached[0] == name
		assert cached == t.interface_alias_equivalent_names_uncached(name)
	}
}

fn test_numeric_stringify_alias_cache_preserves_module_and_worker_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('one.Value'), flat.source_type_int)
	tc.type_aliases.set_id(flat.source_type_id('two.Value'), flat.source_type_string)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	name := flat.source_type_id('Value')
	missing := flat.source_type_id('Missing')
	for module_name in ['one', 'two', 'one'] {
		t.cur_module = module_name
		expected := if module_name == 'one' {
			flat.source_type_int
		} else {
			flat.source_type_string
		}
		for _ in 0 .. 2 {
			alias, target := t.lookup_str_alias(name) or { panic('missing alias') }
			assert alias == name
			assert target == expected
			if _, _ := t.lookup_str_alias(missing) {
				assert false, 'a missing alias must remain a miss'
			}
		}
	}
	mut worker := t.fork_scoped_batch_worker(&a, &tc)
	assert worker.str_alias_cache != t.str_alias_cache
	worker.cur_module = 'two'
	_, worker_target := worker.lookup_str_alias(name) or { panic('missing worker alias') }
	_, master_target := t.lookup_str_alias(name) or { panic('missing master alias') }
	assert worker_target == flat.source_type_string
	assert master_target == flat.source_type_int
}

fn test_numeric_type_specialization_preserves_nested_spelling_and_identity() {
	t := Transformer{}
	arg := flat.source_type_id('pkg.Item')
	assert t.specialize_generic_type_name(flat.source_type_id(' T '), arg) == arg
	assert t.specialize_generic_type_name(flat.source_type_id('[]?T'), arg) == flat.source_type_id('[]?pkg.Item')
	assert t.specialize_generic_type_name(flat.source_type_id('map[T]&T'), arg) == flat.source_type_id('map[pkg.Item]&pkg.Item')
	plain := flat.source_type_id(' Plain ')
	assert t.specialize_generic_type_name(plain, arg) == plain
	assert t.specialize_generic_type_name(flat.source_type_id('T'), u32(0)) == flat.source_type_id('T')
}

fn test_node_type_memo_reuses_capacity_when_function_range_grows() {
	mut t := Transformer{}
	t.begin_node_type_memo(0, 127)
	values := t.node_type_memo.values.data
	filled := t.node_type_memo.filled.data
	t.node_type_memo.filled[0] = 1
	t.begin_node_type_memo(200, 263)
	t.node_type_memo.filled[0] = 1
	t.begin_node_type_memo(400, 495)
	assert t.node_type_memo.values.len == 96
	assert t.node_type_memo.filled.len == 96
	assert t.node_type_memo.values.data == values
	assert t.node_type_memo.filled.data == filled
	for flag in t.node_type_memo.filled {
		assert flag != t.node_type_memo.generation
	}
}

fn test_unchanged_node_text_still_invalidates_semantic_memos() {
	mut a := flat.FlatAst.new()
	idx := int(a.add_node(flat.Node{ kind: .ident, value: 'value', typ: flat.source_type_int }))
	mut tc := types.TypeChecker.new(&a)
	tc.expr_type_set = []bool{len: a.nodes.len}
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.begin_node_type_memo(idx, idx)
	for change_type in [true, false] {
		tc.expr_type_set[idx] = true
		t.node_type_memo.filled[0] = t.node_type_memo.generation
		if change_type {
			t.set_node_typ(idx, flat.source_type_id('int'.clone()))
		} else {
			t.set_node_value(idx, 'value'.clone())
		}
		assert !tc.expr_type_set[idx]
		assert t.node_type_memo.filled[0] != t.node_type_memo.generation
		assert a.nodes[idx].typ_text() == 'int'
		assert a.nodes[idx].value == 'value'
	}
}

fn test_selfhost_transform_lane_count_is_memory_bounded() {
	// A self-host lane is a copy-on-write mapping of the base AST where the
	// target supports one, so the count follows the cores; where the base has to
	// be copied, every lane costs a clone and the old bound applies.
	selfhost_lanes := if ast_snapshots_supported() { 18 } else { 7 }
	assert transform_job_count(18, 10_000, true) == selfhost_lanes
	assert transform_job_count(18, 10_000, false) == 7
	assert transform_job_count(4, 10_000, true) == 4
	// Fewer items than lanes still gives one lane per item.
	assert transform_job_count(18, 3, true) == 3
}

struct ThreadClonePayload {
	values []string
}

fn thread_clone_payload_worker(value string) []ThreadClonePayload {
	return [ThreadClonePayload{
		values: [value]
	}]
}

fn test_thread_handle_array_append_does_not_clone_result_fields() {
	first := spawn thread_clone_payload_worker('first')
	mut workers := [first]
	second := spawn thread_clone_payload_worker('second')
	workers << second
	results := workers.wait()
	assert results[0][0].values == ['first']
	assert results[1][0].values == ['second']
}

fn test_sum_resolution_preserves_reference_and_container_types() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut t := new_transformer(mut ast, &tc, map[string]bool{})
	t.sum_types.set(flat.source_type_id('model.Value'), ['int', 'string'])
	assert t.is_sum_type_name(flat.source_type_id('model.Value'))
	wrapped := [
		'&model.Value',
		'?model.Value',
		'!model.Value',
		'[]model.Value',
		'[2]model.Value',
		'map[string]model.Value',
	]
	for name in wrapped {
		assert !t.is_sum_type_name(flat.source_type_id(name)), name
	}
}

fn test_builder_receiver_identity_includes_its_declaring_module() {
	assert is_builder_type_name(flat.source_type_id('strings.Builder'), 'main')
	assert is_builder_type_name(flat.source_type_id('&strings.Builder'), 'custom')
	assert is_builder_type_name(flat.source_type_id('Builder'), 'strings')
	assert is_builder_type_name(flat.source_type_id('&Builder'), 'strings')
	assert !is_builder_type_name(flat.source_type_id('Builder'), 'main')
	assert !is_builder_type_name(flat.source_type_id('&Builder'), 'custom')
	assert !is_builder_type_name(flat.source_type_id('custom.Builder'), 'strings')
}

fn test_scoped_workers_reuse_generic_declarations_with_private_indexes() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	master.generic_fn_decls_cache['sample.identity'] = GenericFnDecl{ key: 'sample.identity' }
	master.generic_receiver_methods_by_name['value'] = ['sample.Box.value']
	master.generic_fn_call_names['identity'] = true
	master.generic_fn_decls_ready = true
	mut worker := master.fork_scoped_batch_worker(&a, tc.fork_for_parallel_transform(&a))
	mut sibling := master.fork_worker(&a, tc.fork_for_parallel_transform(&a))
	mut scanner := master.fork_scan_worker(tc.fork_for_parallel_transform(&a))
	mut forks := [worker, sibling, scanner]
	for mut fork in forks {
		assert fork.generic_fn_decls_ready
		assert 'sample.identity' in fork.cached_generic_fn_decls()
		assert fork.generic_receiver_methods_by_name['value'] == ['sample.Box.value']
		assert fork.generic_fn_call_names['identity']
		fork.generic_fn_decls_cache.delete('sample.identity')
		fork.generic_receiver_methods_by_name.delete('value')
		fork.generic_fn_call_names.delete('identity')
	}
	assert 'sample.identity' in master.generic_fn_decls_cache
	assert master.generic_receiver_methods_by_name['value'] == ['sample.Box.value']
	assert master.generic_fn_call_names['identity']
}

fn test_enum_expected_cache_separates_type_and_both_module_contexts() {
	mut cache := EnumExpectedCache{}
	one := flat.source_type_id('First')
	two := flat.source_type_id('Second')
	key := cache.key(one, 'owner', 'caller')
	assert key == cache.key(one, 'owner', 'caller')
	assert key != cache.key(two, 'owner', 'caller')
	assert key != cache.key(one, 'other', 'caller')
	assert key != cache.key(one, 'owner', 'other')
	assert key != cache.key(one, 'caller', 'owner')
	cache.entries[key] = two
	missing := cache.key(two, 'owner', 'caller')
	cache.misses[missing] = true
	assert cache.entries[key] == two
	assert !cache.misses[key]
	assert cache.misses[missing]
	mut worker := EnumExpectedCache{}
	worker_key := worker.key(one, 'owner', 'caller')
	assert worker.entries.len == 0
	assert !worker.misses[worker_key]
	worker.entries[worker_key] = one
	assert cache.entries[key] == two
}

fn test_sum_variant_parent_ids_preserve_order_deduplication_and_owned_results() {
	mut t := Transformer{}
	variant := flat.source_type_id('pkg.Child')
	first := flat.source_type_id('pkg.FirstParent')
	second := flat.source_type_id('pkg.SecondParent')
	t.add_sum_variant_parent(variant, first)
	t.add_sum_variant_parent(variant, second)
	t.add_sum_variant_parent(variant, first)
	assert t.is_sum_variant(variant)
	assert t.is_sum_variant(flat.source_type_id('Child'))
	assert !t.is_sum_variant(flat.source_type_id('Unrelated'))
	mut parents := t.sum_type_parents_for_variant(variant)
	assert parents == [first, second]
	parents[0] = second
	assert t.sum_type_parents_for_variant(variant) == [first, second]
	assert t.sum_type_parents_for_variant(flat.source_type_id('Child')) == [first, second]
}

fn test_generic_cast_prescreen_keeps_selectively_imported_type_spellings() {
	mut a := flat.FlatAst.new()
	callee := a.add_val(.ident, 'Imported')
	value := a.add_val(.int_literal, '1')
	call := literal_binding_test_node(mut a, .call, [callee, value])
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('library.Box')] = []types.StructField{}
	tc.structs[flat.source_type_id('library.Box[int]')] = []types.StructField{}
	tc.selective_import_files['caller.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Imported'): [flat.source_type_id('library.Box[int]')]
		}
	}
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_file = 'caller.v'
	lowered := t.try_lower_generic_named_type_cast_call(a.nodes[int(call)]) or {
		panic('selectively imported generic cast was skipped')
	}
	assert a.nodes[int(lowered)].kind == .cast_expr
	assert a.nodes[int(lowered)].source_value_id() == flat.source_type_id('library.Box[int]')
}

fn test_pointer_storage_addresses_keep_literal_and_index_element_types() {
	mut a := flat.FlatAst.new()
	slot := a.add_val(.ident, 'slot')
	external := a.add_val(.ident, 'external')
	pointer := a.add_val(.ident, 'pointer')
	mut_pointer := a.add_val(.ident, 'mut_pointer')
	slot_address := literal_binding_test_node(mut a, .prefix, [slot])
	a.nodes[int(slot_address)].op = .amp
	external_address := literal_binding_test_node(mut a, .prefix, [external])
	a.nodes[int(external_address)].op = .amp
	pointer_address := literal_binding_test_node(mut a, .prefix, [pointer])
	a.nodes[int(pointer_address)].op = .amp
	mut_pointer_address := literal_binding_test_node(mut a, .prefix, [mut_pointer])
	a.nodes[int(mut_pointer_address)].op = .amp
	literal := literal_binding_test_node(mut a, .array_literal, [slot_address, external_address])
	one := a.add_val(.int_literal, '1')
	index := literal_binding_test_node(mut a, .index, [literal, one])
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Item')] = []types.StructField{}
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('slot', flat.source_type_id('&Item'))
	t.set_var_type('external', flat.source_type_id('Item'))
	t.set_var_type('pointer', flat.source_type_id('&Item'))
	t.set_var_type('mut_pointer', flat.source_type_id('&&Item'))
	t.pointer_value_lvalues['slot'] = true
	t.pointer_value_rvalues['slot'] = true
	t.mut_param_values['mut_pointer'] = true
	t.pointer_value_lvalues['mut_pointer'] = true
	t.pointer_value_rvalues['mut_pointer'] = true
	assert t.node_type(slot_address) == flat.source_type_id('&Item')
	assert t.node_type(external_address) == flat.source_type_id('&Item')
	assert t.node_type(pointer_address) == flat.source_type_id('&&Item')
	assert t.node_type(mut_pointer_address) == flat.source_type_id('&&Item')
	assert t.node_type(literal) == flat.source_type_id('[]&Item')
	assert t.node_type(index) == flat.source_type_id('&Item')
	lowered := t.transform_array_literal(literal, a.nodes[int(literal)])
	assert t.node_type(lowered) == flat.source_type_id('[]&Item')
	assert t.pointer_value_lvalues['slot']
	assert t.pointer_value_rvalues['slot']
	for node in a.nodes {
		assert node.kind != .ident || node.value != 'memdup'
	}
}

fn test_receiver_method_guard_preserves_direct_and_alias_candidates() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('AliasThing'), flat.source_type_id('Thing'))
	tc.type_aliases.set_id(flat.source_type_id('AliasAgain'), flat.source_type_id('AliasThing'))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'pkg'
	for spelling in ['Thing', '&Thing', '  &&Thing  ', 'pkg.Thing', 'other.Thing'] {
		assert t.receiver_method_matches_type_name('Thing.run', flat.source_type_id(spelling))
	}
	assert t.receiver_method_matches_type_name('pkg.Thing.run', flat.source_type_id('Thing'))
	assert t.receiver_method_matches_type_name('pkg.Thing.run', flat.source_type_id('pkg.Thing'))
	assert t.receiver_method_matches_type_name('AliasAgain.run', flat.source_type_id('AliasAgain'))
	assert t.receiver_method_matches_type_name('AliasThing.run', flat.source_type_id('AliasAgain'))
	assert t.receiver_method_matches_type_name('Thing.run', flat.source_type_id('main.AliasAgain'))
	assert !t.receiver_method_matches_type_name('other.Thing.run', flat.source_type_id('Thing'))
	assert !t.receiver_method_matches_type_name('Different.run', flat.source_type_id('AliasAgain'))
}

fn test_decimal_format_accepts_only_complete_precision_and_supported_suffixes() {
	trimmed := decimal_format('.3') or { panic('missing trimmed format') }
	assert trimmed.precision == 3
	assert trimmed.suffix == 0
	for suffix in ['f', 'e', 'E', 'g', 'G'] {
		spec := decimal_format('-012.04' + suffix) or { panic(suffix) }
		assert spec.width == 12
		assert spec.precision == 4
		assert spec.zero && spec.left
		assert spec.suffix == suffix[0]
	}
	for invalid in ['', '.', 'g', '12f', '2.e', '.3F', '1.2fg', '3.2x'] {
		assert decimal_format(invalid) == none
	}
}

fn test_initializers_forget_the_variables_of_the_last_function() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	// Temporaries are numbered per function, so an initializer can need the same name.
	t.set_var_type('__Il_8', flat.source_type_bool)
	t.transform_const_decl(flat.Node{ kind: .const_decl })
	assert t.var_type('__Il_8') == 0
	t.set_var_type('__Il_8', flat.source_type_bool)
	t.transform_global_decl(flat.Node{ kind: .global_decl })
	assert t.var_type('__Il_8') == 0
}

fn test_a_function_literal_collects_only_its_own_entry_declarations() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	outer := t.begin_fn_entry()
	t.fn_entry_decls << flat.NodeId(1)
	enclosing := t.begin_fn_entry()
	assert t.fn_entry_decls.len == 0
	t.fn_entry_decls << flat.NodeId(2)
	assert t.end_fn_entry(enclosing) == [flat.NodeId(2)]
	assert t.has_fn_entry
	assert t.end_fn_entry(outer) == [flat.NodeId(1)]
	assert !t.has_fn_entry
}

fn test_map_address_index_follows_only_the_address_path() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('ages', flat.source_type_id('map[string]int'))
	index := literal_binding_test_node(mut a, .index, [
		a.add_val(.ident, 'ages'),
		a.add_val(.string_literal, 'bob'),
	])
	field := literal_binding_test_node(mut a, .selector, [index])
	in_parens := literal_binding_test_node(mut a, .paren, [field])
	// The value of `m[k] as T` or `m[k] or { ... }` is not the stored entry.
	cast := literal_binding_test_node(mut a, .as_expr, [index])
	fallback := literal_binding_test_node(mut a, .or_expr, [index])
	assert t.map_address_index(index) == -1, 'outside a function'
	t.begin_fn_entry()
	assert t.map_address_index(index) == int(index)
	assert t.map_address_index(in_parens) == int(index)
	assert t.map_address_index(cast) == -1
	assert t.map_address_index(fallback) == -1
	assert t.map_address_index(a.add_val(.ident, 'ages')) == -1
}

fn test_an_owned_map_move_keeps_its_value_until_the_function_returns_only_when_asked() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	map_type := flat.source_type_id('map[string][]string')
	value_type := flat.source_type_id('[]string')
	t.begin_fn_entry()
	t.lower_owned_map_index_move(a.add_val(.ident, 'names'), a.add_val(.ident, 'names'),
		map_type, 'key', value_type, false)
	assert t.fn_entry_decls.len == 0
	t.lower_owned_map_index_move(a.add_val(.ident, 'names'), a.add_val(.ident, 'names'),
		map_type, 'key', value_type, true)
	assert t.fn_entry_decls.len == 1
}

fn test_an_owned_map_move_never_destroys_a_map_behind_a_pointer() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	value_type := flat.source_type_id('[]string')
	mut destroyed := []bool{}
	for map_type in ['map[string][]string', '&map[string][]string'] {
		// A map that is no variable counts as a temporary that the move destroys.
		names := a.add_val(.string_literal, 'names')
		before := t.pending_stmts.len
		t.lower_owned_map_index_move(names, names, flat.source_type_id(map_type), 'key',
			value_type, false)
		destroyed << t.pending_stmts[before..].any(subtree_names(t, it, 'drop_owned'))
	}
	assert destroyed == [true, false]
}

fn subtree_names(t &Transformer, id flat.NodeId, name string) bool {
	node := t.node_value(id)
	if node.value_text() == name {
		return true
	}
	for i in 0 .. int(node.children_count) {
		if subtree_names(t, t.a.child(&node, i), name) {
			return true
		}
	}
	return false
}
