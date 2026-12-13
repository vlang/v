module transform

import v.flat
import v.types

fn test_anonymous_placeholder_queries_keep_exact_ids_and_ignore_module_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.generic_unresolved_cache = &GenericUnresolvedCache{}
	for module_name in ['one', 'two', 'one'] {
		t.cur_module = module_name
		for text in ['struct', 'main.struct', '[]&?main.struct', 'map[main.struct]string'] {
			assert t.generic_arg_is_unresolved(flat.source_type_id(text)), text
		}
		for text in ['int', 'main.Struct', 'main.struct_value', '[]&main.Struct',
			'map[string]main.Struct'] {
			assert !t.generic_arg_is_unresolved(flat.source_type_id(text)), text
		}
	}
	placeholder := flat.source_type_id('collision.struct')
	mut collision := u32(0)
	for i in 0 .. 4096 {
		id := flat.source_type_id('CollisionType${i}')
		if id & 1023 == placeholder & 1023 {
			collision = id
			break
		}
	}
	assert collision != 0 && collision != placeholder
	for _ in 0 .. 3 {
		assert t.generic_arg_is_unresolved(placeholder)
		assert !t.generic_arg_is_unresolved(collision)
	}
}

fn test_alias_method_negative_index_does_not_hide_a_new_declaration() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Alias'), flat.source_type_int)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.collect_alias_methods()
	assert t.resolve_alias_receiver_method(flat.source_type_id('Alias'), 'touch') == none
	tc.fn_param_types['Alias.touch'] = [types.Type(types.int_)]
	tc.fn_ret_types['Alias.touch'] = types.Type(types.void_)
	assert (t.resolve_alias_receiver_method(flat.source_type_id('Alias'), 'touch') or {
		panic('missing alias method')
	}) == 'Alias.touch'
}

// These tests cover the lifecycle of the memoized name lookups: a cached
// negative answer must not survive a later registration, whether that
// registration lands in the transformer table, only in the checker, or in a
// scoped batch worker that is merged back into the master transformer.

fn new_late_registration_transformer(mut a flat.FlatAst, tc &types.TypeChecker) &Transformer {
	mut t := new_transformer(mut a, tc, map[string]bool{})
	t.fn_return_name_cache = new_fn_return_name_cache()
	t.receiver_method_cache = &ReceiverMethodCache{}
	t.cur_module = 'main'
	return t
}

// register_checker_only_signature mirrors generated specializations that are
// published to the checker and the signature log, but not to fn_ret_types.
fn register_checker_only_signature(mut t Transformer, mut tc types.TypeChecker, name string) {
	tc.ensure_private_transform_signatures()
	tc.register_generated_fn_return_type(name, types.Type(types.int_))
	tc.register_generated_fn_param_types(name, []types.Type{})
	t.tc_signature_names_log << name
}

fn test_late_registration_clears_cached_negative_fn_names() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	for name in ['late_local', 'late_ret', 'late_params'] {
		for _ in 0 .. 2 {
			assert !t.is_known_fn_name(name), name
		}
	}
	t.set_fn_ret_type('late_local', flat.source_type_int)
	tc.register_generated_fn_return_type('late_ret', types.Type(types.int_))
	tc.register_generated_fn_param_types('late_params', []types.Type{})
	for name in ['late_local', 'late_ret', 'late_params'] {
		for _ in 0 .. 2 {
			assert t.is_known_fn_name(name), name
		}
	}
}

fn test_late_registration_clears_cached_receiver_method_misses() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	for method in ['local', 'checker'] {
		for _ in 0 .. 2 {
			assert t.resolve_receiver_method_for_type(foo, method) == none, method
		}
	}
	// A checker-only registration leaves fn_ret_types untouched, so it must
	// invalidate the cached miss on its own.
	register_checker_only_signature(mut t, mut tc, 'Foo.checker')
	for _ in 0 .. 2 {
		assert t.resolve_receiver_method_for_type(foo, 'checker') or {
			panic('stale miss for checker')
		} == 'Foo.checker'
	}
	t.set_fn_ret_type('Foo.local', flat.source_type_int)
	for method in ['local', 'checker'] {
		for _ in 0 .. 2 {
			assert t.resolve_receiver_method_for_type(foo, method) or { panic('stale miss for ${method}') } == 'Foo.${method}'
		}
	}
}

fn test_late_registration_in_scoped_batch_reaches_master_caches() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	fn_names := ['batch_local', 'batch_checker']
	methods := ['local', 'checker']
	// The master caches negative answers before the batch runs.
	for _ in 0 .. 2 {
		for name in fn_names {
			assert !t.is_known_fn_name(name), name
		}
		for method in methods {
			assert t.resolve_receiver_method_for_type(foo, method) == none, method
		}
	}
	mut wtc := tc.fork_for_parallel_transform(&a)
	mut w := t.fork_scoped_batch_worker(&a, wtc)
	$if !autofree ? {
		assert voidptr(w.fn_return_name_cache) != voidptr(t.fn_return_name_cache)
		assert voidptr(w.receiver_method_cache) != voidptr(t.receiver_method_cache)
	}
	w.cur_module = 'main'
	// The worker caches the same misses, then registers the names mid-batch.
	for _ in 0 .. 2 {
		for name in fn_names {
			assert !w.is_known_fn_name(name), name
		}
		for method in methods {
			assert w.resolve_receiver_method_for_type(foo, method) == none, method
		}
	}
	w.set_fn_ret_type('batch_local', flat.source_type_int)
	w.set_fn_ret_type('Foo.local', flat.source_type_int)
	register_checker_only_signature(mut w, mut wtc, 'batch_checker')
	register_checker_only_signature(mut w, mut wtc, 'Foo.checker')
	for name in fn_names {
		assert w.is_known_fn_name(name), name
	}
	for method in methods {
		assert w.resolve_receiver_method_for_type(foo, method) or { panic('worker stale miss for ${method}') } == 'Foo.${method}'
	}
	// Until the batch is merged, the master keeps its own view.
	for name in fn_names {
		assert !t.is_known_fn_name(name), name
	}
	t.merge_worker_signatures(w)
	for _ in 0 .. 2 {
		for name in fn_names {
			assert t.is_known_fn_name(name), name
		}
		for method in methods {
			assert t.resolve_receiver_method_for_type(foo, method) or { panic('master stale miss for ${method}') } == 'Foo.${method}'
		}
	}
	// A worker of the next batch starts from the merged signatures.
	wtc2 := tc.fork_for_parallel_transform(&a)
	mut w2 := t.fork_scoped_batch_worker(&a, wtc2)
	w2.cur_module = 'main'
	for name in fn_names {
		assert w2.is_known_fn_name(name), name
	}
	for method in methods {
		assert w2.resolve_receiver_method_for_type(foo, method) or { panic('next batch miss for ${method}') } == 'Foo.${method}'
	}
}

fn test_late_checker_only_registration_in_scoped_batch_reaches_master_caches() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	for _ in 0 .. 2 {
		assert !t.is_known_fn_name('batch_only_checker')
		assert t.resolve_receiver_method_for_type(foo, 'only_checker') == none
	}
	// The worker publishes through the checker only, so neither the worker nor
	// the merge grows fn_ret_types.
	mut wtc := tc.fork_for_parallel_transform(&a)
	mut w := t.fork_scoped_batch_worker(&a, wtc)
	w.cur_module = 'main'
	assert w.resolve_receiver_method_for_type(foo, 'only_checker') == none
	fn_count := t.fn_ret_types.ids.len
	register_checker_only_signature(mut w, mut wtc, 'batch_only_checker')
	register_checker_only_signature(mut w, mut wtc, 'Foo.only_checker')
	assert w.fn_ret_types.ids.len == fn_count
	assert w.resolve_receiver_method_for_type(foo, 'only_checker') or {
		panic('worker stale miss for only_checker')
	} == 'Foo.only_checker'
	t.merge_worker_signatures(w)
	assert t.fn_ret_types.ids.len == fn_count
	for _ in 0 .. 2 {
		assert t.is_known_fn_name('batch_only_checker')
		assert t.resolve_receiver_method_for_type(foo, 'only_checker') or {
			panic('master stale miss for only_checker')
		} == 'Foo.only_checker'
	}
}

fn test_late_registration_cached_answers_follow_module_switches() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_late_registration_transformer(mut a, &tc)
	foo := flat.source_type_id('Foo')
	assert t.resolve_receiver_method_for_type(foo, 'switch') == none
	t.cur_module = 'other'
	assert t.resolve_receiver_method_for_type(foo, 'switch') == none
	t.set_fn_ret_type('Foo.switch', flat.source_type_int)
	t.cur_module = 'main'
	assert t.resolve_receiver_method_for_type(foo, 'switch') or { panic('stale miss after module switch') } == 'Foo.switch'
	// clear_fn_return_name_cache drops the direct-mapped front, but positive
	// answers must still be served from the backing entries afterwards.
	t.clear_fn_return_name_cache()
	assert t.resolve_receiver_method_for_type(foo, 'switch') or { panic('lost entry after clear') } == 'Foo.switch'
	assert t.is_known_fn_name('Foo.switch')
}

fn test_missed_call_retries_after_its_result_type_is_refreshed() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	mut fn_node := flat.Node{ kind: .fn_decl, value: 'factory', typ: flat.source_type_id('T') }
	fn_node.set_generic_params(['T'])
	fn_id := a.add_node(fn_node)
	callee := a.add_val(.ident, 'factory')
	start := a.children.len
	a.children << callee
	call := flat.Node{
		kind:           .call
		children_start: start
		children_count: 1
	}
	id := a.add_node(call)
	decl := GenericFnDecl{ id: fn_id, node: fn_node, module: 'main', file: 'main.v', key: 'factory' }
	decls := {
		'factory': decl
	}
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.ensure_node_module_map()
	t.mark_node_context(id, 'main', 'main.v')
	assert t.node_file_or(int(id), '') == 'main.v'
	assert t.generic_call_specialization(id, call, 'main', decls) == none
	assert t.generic_call_spec_misses[int(id)]
	t.set_node_typ(int(id), flat.source_type_int)
	refreshed := t.a.nodes[int(id)]
	inferred := t.infer_generic_call_args(decl, id, refreshed, 'main') or {
		assert false, 'the refreshed result must make inference succeed'
		return
	}
	assert inferred == [flat.source_type_int]
	mut emitted := GenericFnSpecBoolMap{}
	emitted.set(generic_fn_spec_key('factory', [flat.source_type_int]), true)
	mut recorded := map[int]bool{}
	sites := t.collect_generic_call_sites_after_type_refresh(map[u32]u32{}, decls, []bool{},
		[int(id)], mut emitted, mut recorded)
	assert t.node_file_or(int(id), '') == 'main.v'
	assert sites.len == 1, 'a result-type refresh must retry the missed call'
}

fn test_cloned_inference_cache_preserves_expected_context() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	mut factory := flat.Node{ kind: .fn_decl, value: 'factory', typ: flat.source_type_id('T') }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'factory')
	start := a.children.len
	a.children << callee
	call := flat.Node{ kind: .call, children_start: start, children_count: 1 }
	first := a.add_node(call)
	second := a.add_node(call)
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.ensure_node_context_map_capacity()
	t.mark_node_context(first, 'main', 'main.v')
	t.mark_node_context(second, 'main', 'main.v')
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'factory' }
	decls := {
		'factory': decl
	}
	t.expected_expr_node = int(first)
	t.expected_expr_type = flat.source_type_id('int')
	_, first_args := t.cached_generic_call_specialization(first, call, 'main', decls) or { panic('no int inference') }
	assert first_args == [flat.source_type_id('int')]
	t.expected_expr_node = int(second)
	t.expected_expr_type = flat.source_type_string
	_, uncached_args := t.generic_call_specialization(second, call, 'main', decls) or { panic('no string inference') }
	assert uncached_args == [flat.source_type_string]
	_, cached_args := t.cached_generic_call_specialization(second, call, 'main', decls) or { panic('no cached string inference') }
	assert cached_args == uncached_args
}

fn test_missed_call_retries_when_expected_return_context_becomes_known() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	mut factory := flat.Node{ kind: .fn_decl, value: 'factory', typ: flat.source_type_id('T') }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'factory')
	start := a.children.len
	a.children << callee
	call := flat.Node{ kind: .call, children_start: start, children_count: 1 }
	id := a.add_node(call)
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.ensure_node_context_map_capacity()
	t.mark_node_context(id, 'main', 'main.v')
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'factory' }
	decls := {
		'factory': decl
	}
	assert t.cached_generic_call_specialization(id, call, 'main', decls) == none
	assert t.generic_call_spec_misses[int(id)]
	t.expected_expr_node = int(id)
	t.expected_expr_type = flat.source_type_int
	_, fresh_args := t.generic_call_specialization(id, call, 'main', decls) or {
		panic('expected return context must make inference succeed')
	}
	assert fresh_args == [flat.source_type_int]
	_, retried_args := t.cached_generic_call_specialization(id, call, 'main', decls) or {
		panic('the recorded miss must be retried when context changes')
	}
	assert retried_args == fresh_args
}

fn test_cloned_inference_preserves_struct_literal_fields() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	param := a.add_node(flat.Node{ kind: .param, value: 'p', typ: flat.source_type_id('Box[T]') })
	fn_start := a.children.len
	a.children << param
	mut factory := flat.Node{ kind: .fn_decl, value: 'take', children_start: fn_start, children_count: 1 }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'take')
	mut calls := []flat.NodeId{}
	for typ in [flat.source_type_int, flat.source_type_string] {
		value := a.add_node(flat.Node{ kind: .ident, value: 'item', typ: typ })
		field_start := a.children.len
		a.children << value
		field := a.add_node(flat.Node{ kind: .field_init, value: 'item', children_start: field_start, children_count: 1 })
		arg_start := a.children.len
		a.children << field
		arg := a.add_node(flat.Node{ kind: .struct_init, value: 'Box', children_start: arg_start, children_count: 1 })
		call_start := a.children.len
		a.children << callee
		a.children << arg
		calls << a.add_node(flat.Node{ kind: .call, children_start: call_start, children_count: 2 })
	}
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Box')] = [types.StructField{ name: 'item', typ: types.Type(types.Unknown{ placeholder: flat.source_type_id('T'), generic: true }) }]
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.structs[flat.source_type_id('Box')] = StructInfo{ fields: [FieldInfo{ name: 'item', typ: flat.source_type_id('T') }] }
	t.ensure_node_context_map_capacity()
	for id in calls {
		t.mark_node_context(id, 'main', 'main.v')
	}
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'take' }
	decls := {
		'take': decl
	}
	_, first_args := t.cached_generic_call_specialization(calls[0], a.nodes[int(calls[0])], 'main', decls) or { panic('no int inference') }
	assert first_args == [flat.source_type_int]
	_, uncached_args := t.generic_call_specialization(calls[1], a.nodes[int(calls[1])], 'main', decls) or { panic('no string inference') }
	assert uncached_args == [flat.source_type_string]
	_, cached_args := t.cached_generic_call_specialization(calls[1], a.nodes[int(calls[1])], 'main', decls) or { panic('no cached string inference') }
	assert cached_args == uncached_args
}

fn test_cloned_inference_preserves_live_scope_binding() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'main.v')
	a.add_val(.module_decl, 'main')
	param := a.add_node(flat.Node{ kind: .param, value: 'p', typ: flat.source_type_id('T') })
	fn_start := a.children.len
	a.children << param
	mut factory := flat.Node{ kind: .fn_decl, value: 'take', children_start: fn_start, children_count: 1 }
	factory.set_generic_params(['T'])
	fn_id := a.add_node(factory)
	callee := a.add_val(.ident, 'take')
	arg := a.add_node(flat.Node{ kind: .ident, value: 'value' })
	call_start := a.children.len
	a.children << callee
	a.children << arg
	call := flat.Node{ kind: .call, children_start: call_start, children_count: 2 }
	first := a.add_node(call)
	second := a.add_node(call)
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.cloning_generic_fn_depth = 1
	t.ensure_node_context_map_capacity()
	t.mark_node_context(first, 'main', 'main.v')
	t.mark_node_context(second, 'main', 'main.v')
	decl := GenericFnDecl{ id: fn_id, node: factory, module: 'main', file: 'main.v', key: 'take' }
	decls := {
		'take': decl
	}
	t.set_var_type('value', flat.source_type_int)
	_, first_args := t.cached_generic_call_specialization(first, call, 'main', decls) or { panic('no scoped int inference') }
	assert first_args == [flat.source_type_int]
	t.set_var_type('value', flat.source_type_string)
	_, uncached_args := t.generic_call_specialization(second, call, 'main', decls) or { panic('no scoped string inference') }
	assert uncached_args == [flat.source_type_string]
	_, cached_args := t.cached_generic_call_specialization(second, call, 'main', decls) or { panic('no cached scoped string inference') }
	assert cached_args == uncached_args
}
