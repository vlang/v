module types

import v.flat

fn test_transform_expr_types_keep_parent_and_sibling_caches_unchanged() {
	mut a := flat.FlatAst.new()
	cached := a.add(.ident)
	uncached := a.add(.ident)
	untouched := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(cached, Type(Array{ elem_type: &builtin_int_type }))
	parent.remember_expr_type(untouched, Type(Array{ elem_type: &builtin_bool_type }))
	original := parent.cached_expr_type_ref(cached)
	mut forked := parent.fork_for_parallel_transform(&a)
	sibling := parent.fork_for_parallel_transform(&a)
	assert voidptr(forked.expr_type_values.data) == voidptr(parent.expr_type_values.data)
	assert voidptr(forked.expr_type_set.data) == voidptr(parent.expr_type_set.data)
	warm_id := forked.checked_expr_type_id(cached)?
	warm_type := forked.type_by_id(warm_id)?
	assert warm_type.name() == '[]int'

	forked.remember_expr_type(cached, Type(Array{ elem_type: &builtin_string_type }))
	forked.remember_expr_type(uncached, Type(Array{ elem_type: &builtin_bool_type }))

	assert voidptr(parent.expr_type_values[int(cached)]) == voidptr(original)
	assert parent.expr_type_set[int(cached)]
	assert !parent.expr_type_set[int(uncached)]
	assert parent.cached_expr_type_ref(cached).name() == '[]int'
	assert isnil(parent.cached_expr_type_ref(uncached))
	assert sibling.cached_expr_type_ref(cached).name() == '[]int'
	assert isnil(sibling.cached_expr_type_ref(uncached))
	assert forked.cached_expr_type_ref(cached).name() == '[]string'
	assert forked.cached_expr_type_ref(uncached).name() == '[]bool'
	untouched_ref := parent.cached_expr_type_ref(untouched)
	assert voidptr(forked.cached_expr_type_ref(untouched)) == voidptr(untouched_ref)
	local_id := forked.checked_expr_type_id(cached)?
	local_type := forked.type_by_id(local_id)?
	assert local_type.name() == '[]string'
	assert local_id != warm_id
}

fn test_transform_expr_types_keep_generated_nodes_in_dense_cache() {
	mut a := flat.FlatAst.new()
	source_id := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(source_id, Type(Array{ elem_type: &builtin_int_type }))
	// This node already exists in the AST when the fork starts, but its cache
	// slot is beyond the shared dense prefix.
	generated := a.add(.ident)
	mut forked := parent.fork_for_parallel_transform(&a)
	forked.remember_expr_type(generated, Type(Array{ elem_type: &builtin_string_type }))
	assert forked.expr_type_set[int(generated)]
	assert forked.expr_type_values[int(generated)].name() == '[]string'
	assert int(generated) !in forked.sparse_expr_type_values
	assert parent.expr_type_values.len == int(generated)

	// Growing the fork's arrays must not change which slots belong to its parent.
	forked.remember_expr_type(source_id, Type(Array{ elem_type: &builtin_bool_type }))
	assert forked.cached_expr_type_ref(source_id).name() == '[]bool'
	assert parent.cached_expr_type_ref(source_id).name() == '[]int'
	assert int(source_id) in forked.sparse_expr_type_values
}

fn test_transform_expr_type_invalidation_clears_private_annotations() {
	mut a := flat.FlatAst.new()
	cached := a.add(.ident)
	uncached := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(cached, Type(Array{ elem_type: &builtin_int_type }))
	mut forked := parent.fork_for_parallel_transform(&a)
	for id in [cached, uncached] {
		forked.remember_expr_type(id, Type(Array{ elem_type: &builtin_string_type }))
		retained := forked.cached_expr_type_ref(id)
		_ = forked.checked_expr_type_id(id)?
		forked.invalidate_checked_expr_type(int(id))
		assert isnil(forked.cached_expr_type_ref(id))
		assert forked.checked_expr_type_id(id) == none
		assert int(id) !in forked.sparse_expr_type_values
		assert retained.name() == '[]string'
		forked.remember_expr_type(id, Type(Array{ elem_type: &builtin_bool_type }))
		assert forked.cached_expr_type_ref(id).name() == '[]bool'
		assert isnil(parent.cached_expr_type_ref(id))
	}
}

fn test_nested_transform_query_views_keep_expression_writes_private() {
	mut a := flat.FlatAst.new()
	id := a.add(.ident)
	mut parent := TypeChecker.new(&a)
	parent.reset_node_caches(a.nodes.len)
	parent.remember_expr_type(id, Type(Array{ elem_type: &builtin_int_type }))
	mut forked := parent.fork_for_parallel_transform(&a)
	forked.remember_expr_type(id, Type(Array{ elem_type: &builtin_string_type }))
	mut views := [
		forked.fork_type_parse_view('query.v', 'main'),
		forked.fork_smartcast_query_view(),
		forked.fork_storage_query_view(),
		forked.fork_storage_observation_view(),
		forked.fork_for_parallel_transform(&a),
	]
	for mut view in views {
		view.remember_expr_type(id, Type(Array{ elem_type: &builtin_bool_type }))
		assert view.cached_expr_type_ref(id).name() == '[]bool'
		assert parent.cached_expr_type_ref(id).name() == '[]int'
		assert forked.cached_expr_type_ref(id).name() == '[]string'
	}
}
