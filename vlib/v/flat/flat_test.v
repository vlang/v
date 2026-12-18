module flat

fn test_generic_parameter_and_embed_payload_flags_are_kind_specific() {
	param := Node{ kind: .param, flags: node_flag_generic_value_param }
	literal := Node{ kind: .string_literal, flags: node_flag_embed_payload }
	for node in [param, literal] {
		clone := Node{ kind: node.kind, flags: clone_node_flags(node, false) }
		assert clone.is_generic_value_param() == (node.kind == .param)
		assert clone.is_embed_payload() == (node.kind == .string_literal)
	}
}

fn discard_capacity_on_worker() bool {
	test_discard_unused_capacity_preserves_live_nodes_and_later_appends()
	$if prealloc {
		// Releasing the original arena must also work after its unused pages
		// have been replaced, including the root arena's libc-backed blocks.
		unsafe { prealloc_thread_cleanup() }
	}
	return true
}

fn test_discard_unused_capacity_allows_arena_teardown() {
	$if prealloc {
		handle := spawn discard_capacity_on_worker()
		assert handle.wait()
	}
}

fn test_discard_unused_capacity_preserves_live_nodes_and_later_appends() {
	mut a := FlatAst.new()
	// Dirty the full backing, then discard the former worker append regions.
	a.nodes = []Node{len: 50_000, init: Node{ kind: .ident, value: 'live', typ: source_type_id('int') }}
	a.children = []NodeId{len: 400_000, init: NodeId(17)}
	a.nodes.trim(73)
	a.children.trim(113)
	neighbor := []u8{len: 40_000, init: 0xab}
	node_data := a.nodes.data
	child_data := a.children.data
	node_cap := a.nodes.cap
	child_cap := a.children.cap
	unsafe { a.discard_unused_capacity() }
	assert a.nodes.len == 73
	assert a.children.len == 113
	for node in a.nodes {
		assert node.kind == .ident
		assert node.value == 'live'
		assert node.typ_text() == 'int'
	}
	for child in a.children {
		assert child == NodeId(17)
	}
	for byte in neighbor {
		assert byte == 0xab
	}
	for i in 0 .. 30_000 {
		a.nodes << Node{ kind: .int_literal, value: '42' }
		a.children << NodeId(i)
	}
	assert a.nodes.data == node_data
	assert a.children.data == child_data
	assert a.nodes.cap == node_cap
	assert a.children.cap == child_cap
	for i in 0 .. 30_000 {
		assert a.nodes[73 + i].kind == .int_literal
		assert a.nodes[73 + i].value == '42'
		assert a.children[113 + i] == NodeId(i)
	}
}

fn test_node_kind_has_one_canonical_representation() {
	mut ast := FlatAst.new()
	id := ast.add_node(Node{
		kind: .call
	})
	assert ast.nodes[int(id)].kind == .call
}

fn test_child_count_supports_large_generated_nodes() {
	assert child_count(50_000) == 50_000
}

fn test_node_uses_compact_header_and_uncommon_payload() {
	empty := Node{}
	assert empty.generic_params().len == 0
	mut with_params := Node{}
	with_params.set_generic_params(['T', 'U'])
	assert with_params.generic_params() == ['T', 'U']
	assert sizeof(NodeKind) == 1
	assert sizeof(Op) == 1
	// The original operand ID occupies the former trailing padding on 64-bit.
	assert sizeof(Node) <= 64
	assert sizeof(NodeId) == 4
}

fn test_debugger_source_types_are_copied_and_preserved_independently_of_display_metadata() {
	mut ids := [source_type_int, source_type_id('Alias')]
	mut node := Node{ kind: .debugger_stmt, payload: node_payload_with_debugger_types(['marker'], ids) }
	ids[0] = source_type_bool
	assert node.debugger_value_type_ids() == [source_type_int, source_type_id('Alias')]
	assert node.debugger_value_type_ids().data == node.payload_ptr().debugger_value_types.ids.data
	node.set_generic_params(['marker', 'value', 'display'])
	node.set_generic_params_and_constraints(['marker', 'value', 'display'], []string{})
	assert node.debugger_value_type_ids() == [source_type_int, source_type_id('Alias')]
	cloned := node.clone_owned()
	node.set_debugger_value_type_ids([source_type_string])
	assert cloned.debugger_value_type_ids() == [source_type_int, source_type_id('Alias')]
	mut ast := FlatAst.new()
	id := ast.add_node(cloned)
	ast.intern_node_texts_range(0, ast.nodes.len)
	ast.intern_node_texts_at([int(id)])
	assert ast.node(id).debugger_value_type_ids() == [source_type_int, source_type_id('Alias')]
	mut bare := Node{ kind: .debugger_stmt }
	bare.set_debugger_value_type_ids([source_type_u64])
	bare_id := ast.add_node(bare)
	ast.intern_node_texts_range(int(bare_id), ast.nodes.len)
	ast.intern_node_texts_at([int(bare_id)])
	assert ast.node(bare_id).debugger_value_type_ids() == [source_type_u64]
	assert ast.node(bare_id).generic_params().len == 0
}

fn test_enum_backing_type_identity_survives_payload_replacement_and_owned_cloning() {
	mut node := Node{ kind: .enum_decl, typ: source_type_id('flag') }
	assert node.enum_backing_type_id() == 0
	backing := source_type_id('alias.UInt')
	node.set_enum_backing_type_id(backing)
	assert node.enum_backing_type_id() == backing
	assert node.generic_params().len == 0
	node.set_generic_params(['json_as_number'])
	assert node.enum_backing_type_id() == backing
	assert node.generic_params() == ['json_as_number']
	node.set_generic_params_and_constraints(['json_as_number'], []string{})
	assert node.enum_backing_type_id() == backing
	cloned := node.clone_owned()
	mut ast := FlatAst.new()
	id := ast.add_node(cloned)
	ast.intern_node_texts_range(0, ast.nodes.len)
	assert ast.node(id).enum_backing_type_id() == backing
	ast.intern_node_texts_at([int(id)])
	assert ast.node(id).enum_backing_type_id() == backing
	assert ast.node(id).typ == source_type_id('flag')
	assert ast.node(id).generic_params() == ['json_as_number']
	node.set_enum_backing_type_id(0)
	assert node.enum_backing_type_id() == 0
	assert node.generic_params() == ['json_as_number']
	assert cloned.enum_backing_type_id() == backing
	mut bare := Node{ kind: .enum_decl }
	bare.set_enum_backing_type_id(source_type_u64)
	assert bare.clone_owned().enum_backing_type_id() == source_type_u64
	bare_id := ast.add_node(bare)
	ast.intern_node_texts_range(int(bare_id), ast.nodes.len)
	ast.intern_node_texts_at([int(bare_id)])
	assert ast.node(bare_id).enum_backing_type_id() == source_type_u64
	assert ast.node(bare_id).generic_params().len == 0
}

fn test_canonical_comptime_type_payload_survives_owned_cloning() {
	node := Node{
		kind:    .comptime_for
		typ:     source_type_id('config.Cfg')
		payload: canonical_comptime_type_payload
	}
	assert !isnil(node.payload_ptr())
	assert node.generic_constraints().len == 0
	assert node.generic_constraint_ids().len == 0
	assert node.generic_params().len == 0
	cloned := node.clone_owned()
	assert cloned.typ_text() == 'config.Cfg'
	assert cloned.payload == canonical_comptime_type_payload
	assert !isnil(cloned.payload_ptr())
	assert cloned.generic_params().len == 0
	mut a := FlatAst.new()
	id := a.add_node(node)
	a.intern_node_texts_from(0)
	assert a.node(id).payload == canonical_comptime_type_payload
}

fn test_node_owned_clone_preserves_semantic_flags_and_payload() {
	node := Node{
		value:          'value'
		typ:            source_type_id('[]string')
		payload:        node_payload(['T'])
		children_start: 12
		children_count: 3
		kind:           .for_stmt
		op:             .plus
		is_mut:         true
		flags:          node_flags(true, true)
	}
	cloned := node.clone_owned()
	assert cloned.value == node.value
	assert cloned.typ_text() == node.typ_text()
	assert cloned.generic_params() == ['T']
	assert cloned.children_start == node.children_start
	assert cloned.children_count == node.children_count
	assert cloned.kind == node.kind
	assert cloned.op == node.op
	assert cloned.is_mut
	assert cloned.skip_ownership_drops()
	assert cloned.is_static_type_method()
}

fn test_static_type_method_name_round_trip_with_marker_in_both_parts() {
	encoded := encode_static_type_method_name('models.Cache__static__State', 'reset__static__now')
	assert encode_static_type_method_name('int', 'tag') != 'int__static__tag__static__3'
	receiver, method := decode_static_type_method_name(encoded) or { panic('invalid encoding') }
	assert receiver == 'models.Cache__static__State'
	assert method == 'reset__static__now'
	if _, _ := decode_static_type_method_name('cache__static__reset') {
		assert false
	}
}

fn test_clone_text_table_owned_detaches_scoped_storage() {
	$if prealloc {
		mut ast := FlatAst.new()
		scope := unsafe { prealloc_scope_begin() }
		for i in 0 .. 256 {
			ast.intern_text('scoped_text_${i}')
		}
		unsafe { prealloc_scope_leave(scope) }

		values, ids := ast.clone_text_table_owned()
		assert !unsafe { prealloc_scope_owns(scope, values.data) }
		for idx in [0, 128, 255] {
			assert unsafe { prealloc_scope_owns(scope, ast.text_values[idx].str) }
			assert !unsafe { prealloc_scope_owns(scope, values[idx].str) }
			assert ids[values[idx]] == TextId(idx + 1)
		}
		unsafe { prealloc_scope_free_after(scope) }

		assert values[0] == 'scoped_text_0'
		assert values[255] == 'scoped_text_255'
		assert ids['scoped_text_128'] == TextId(129)
	}
}

fn test_text_intern_passes_detach_reused_source_storage() {
	mut ast := FlatAst.new()
	mut source := []u8{len: 5}
	// Simulate parser scratch being reused between independent intern passes.
	borrowed := unsafe { tos(source.data, source.len) }
	names := ['alpha', 'bravo', 'cider']
	for i, name in names {
		for j in 0 .. source.len {
			source[j] = name[j]
		}
		ast.add_node(Node{
			value:   borrowed
			typ:     source_type_id(borrowed)
			payload: node_payload_with_constraints([borrowed, 'U'], [borrowed, ''])
		})
		if i % 2 == 0 {
			ast.intern_node_texts_range(i, i + 1)
		} else {
			ast.intern_node_texts_at([i])
		}
	}
	for i, name in names {
		node := ast.nodes[i]
		assert node.value == name
		assert node.typ_text() == name
		assert node.generic_params() == [name, 'U']
		assert node.generic_constraints() == [name, '']
		assert node.generic_constraint_ids() == [source_type_id(name), u32(0)]
		assert source_type_name(node.type_text_id()) == name
		assert node.typ == source_type_id(name)
		assert node.typ_text().str == source_type_name(source_type_id(name)).str
	}
}

fn test_text_intern_passes_can_share_probe_caches() {
	mut ast := FlatAst.new()
	mut source := []u8{len: 5}
	borrowed := unsafe { tos(source.data, source.len) }
	mut values := new_text_probe_cache()
	mut types := new_text_probe_cache()
	names := ['alpha', 'bravo', 'cider', 'alpha']
	for i, name in names {
		for j in 0 .. source.len {
			source[j] = name[j]
		}
		ast.add_node(Node{
			value: borrowed
			typ:   source_type_id(borrowed)
		})
		// One pair of caches serves every pass, as a parser's does for the files of a
		// batch: a pass must not reuse what the one before it found at the same address.
		ast.intern_node_texts_range_cached(i, i + 1, mut values, mut types)
	}
	for i, name in names {
		node := ast.nodes[i]
		assert node.value == name
		assert node.typ_text() == name
		assert source_type_name(node.type_text_id()) == name
		assert node.typ == source_type_id(name)
		assert node.typ_text().str == source_type_name(source_type_id(name)).str
		assert node.value.str != borrowed.str
	}
	assert ast.nodes[0].value.str == ast.nodes[3].value.str
	assert ast.text_count() == 3
	// An empty or reversed range reads nothing.
	ast.intern_node_texts_range_cached(4, 4, mut values, mut types)
	ast.intern_node_texts_range_cached(3, 1, mut values, mut types)
	assert ast.text_count() == 3
}

fn test_promote_transform_texts_rebuilds_scoped_table_growth() {
	$if prealloc {
		mut ast := FlatAst.new()
		ast.reserve_transform_texts(4)
		scope := unsafe { prealloc_scope_begin() }
		for i in 0 .. 256 {
			ast.intern_text('promoted_text_${i}')
		}
		assert unsafe { prealloc_scope_owns(scope, ast.text_values.data) }
		unsafe { prealloc_scope_leave(scope) }

		ast.promote_transform_texts_from(0, scope)
		// After promotion the values array must be detached from the scope, and
		// the lookup map must remain usable once the scope is freed — which it
		// cannot be if any of the map's backing were still owned by the scope.
		assert !unsafe { prealloc_scope_owns(scope, ast.text_values.data) }
		for idx in [0, 128, 255] {
			assert !unsafe { prealloc_scope_owns(scope, ast.text_values[idx].str) }
		}
		unsafe { prealloc_scope_free_after(scope) }

		for idx in [0, 128, 255] {
			value := 'promoted_text_${idx}'
			id, canonical := ast.intern_text(value)
			assert id == TextId(idx + 1)
			assert canonical == value
		}
	}
}

fn test_ast_accessors_preserve_bounds_validation() {
	mut a := FlatAst.new()
	id := a.add_val(.ident, 'valid')
	a.children << id
	parent := Node{ children_count: 1 }
	assert a.child(&parent, 0) == id
	assert a.child_node(&parent, 0).value == 'valid'
	assert a.node(id).value == 'valid'
	assert a.child(&parent, -1) == empty_node
	assert a.child(&parent, 1) == empty_node
	assert a.child_node(&parent, -1).kind == .empty
	assert a.child_node(&parent, 1).kind == .empty
	assert a.node(empty_node).kind == .empty
	assert a.node(NodeId(a.nodes.len)).kind == .empty
	outside := Node{ children_start: 4, children_count: 1 }
	assert a.child(&outside, 0) == empty_node
	assert a.child_node(&outside, 0).kind == .empty
	a.children[0] = NodeId(a.nodes.len)
	assert a.child_node(&parent, 0).kind == .empty
}

fn test_node_payloads_survive_gc_collections() {
	// The payload table's chunks hold the only durable pointers to payloads
	// (see flat_payload.c.v); a tracing GC must see through them.
	mut ids := []u32{}
	for i in 0 .. 4096 {
		ids << node_payload(['T${i}', 'U'])
	}
	$if gcboehm ? {
		gc_collect()
		gc_collect()
	}
	for i, id in ids {
		params := unsafe { node_payload_at(id) }.generic_params
		assert params.len == 2
		assert params[0] == 'T${i}'
		assert params[1] == 'U'
	}
}

// A detached spawn describes the node itself, so the mark has to survive copies such
// as generic specialization; otherwise the copy would start a joinable thread again.
fn test_clone_node_flags_keeps_detached_spawn() {
	source := Node{
		kind:  .spawn_expr
		flags: node_flag_detached_spawn | node_flag_skip_ownership_drops
	}
	assert source.is_detached_spawn()
	copy := Node{
		kind:  .spawn_expr
		flags: clone_node_flags(&source, false)
	}
	assert copy.is_detached_spawn()
	assert !copy.skip_ownership_drops()
	assert !Node{
		kind: .spawn_expr
	}.is_detached_spawn()
}

fn test_text_lookup_preserves_bounds_checks() {
	mut a := FlatAst.new()
	id, _ := a.intern_text('known')
	assert a.text(id) == 'known'
	assert a.text(TextId(0)) == ''
	assert a.text(id + 1) == ''
	assert a.text(TextId(0xffffffff)) == ''
}

fn test_clone_node_flags_keeps_borrowed_map_iteration_keys() {
	source := Node{
		kind:  .for_in_stmt
		flags: node_flag_borrowed_map_key | node_flag_skip_ownership_drops
	}
	assert source.borrows_map_key()
	copy := Node{ kind: .for_in_stmt, flags: clone_node_flags(&source, false) }
	assert copy.borrows_map_key()
	assert !copy.skip_ownership_drops()
	assert !Node{ kind: .assign, flags: node_flag_freed_assignment }.borrows_map_key()
	assert !Node{ kind: .for_in_stmt }.borrows_map_key()
}

fn test_text_recent_identity_cache_verifies_complete_spelling() {
	mut ast := FlatAst.new()
	first_text := 'abcdefghAijklmnop'
	second_text := 'abcdefghBijklmnop'
	assert source_type_recent_slot(first_text) == source_type_recent_slot(second_text)
	first_id, first := ast.intern_text(first_text)
	second_id, second := ast.intern_text(second_text)
	assert first_id != second_id
	assert first == first_text
	assert second == second_text
	repeated_id, repeated := ast.intern_text(first_text.clone())
	assert repeated_id == first_id
	assert repeated.str == first.str
	assert ast.text_count() == 2
}

fn test_text_recent_identity_cache_survives_owned_table_replacement() {
	mut ast := FlatAst.new()
	expected_id, _ := ast.intern_text('cached identity')
	mut values, mut ids := ast.clone_text_table_owned()
	ast.text_values = values
	ast.text_ids = ids.move()
	actual_id, actual := ast.intern_text('cached identity'.clone())
	assert actual_id == expected_id
	assert actual.str == ast.text_values[int(expected_id) - 1].str
}

fn parents_test_paren(mut a FlatAst, child NodeId) NodeId {
	start := a.begin_children()
	a.add_child(child)
	return a.add_node(Node{
		kind:           .paren
		children_start: start
		children_count: 1
	})
}

fn parents_test_worker(base &FlatAst) FlatAst {
	mut worker := FlatAst.new()
	worker.nodes << base.nodes
	worker.children << base.children
	unsafe {
		mut owner := base
		owner.fork_parents_to(mut worker, base.nodes.len)
	}
	return worker
}

fn test_rewriting_a_child_slot_before_the_first_parent_lookup_of_a_worker() {
	mut base := FlatAst.new()
	original := base.add_val(.ident, 'original')
	replacement := base.add_val(.ident, 'replacement')
	outer := parents_test_paren(mut base, original)
	assert base.parent(original) == outer
	mut worker := parents_test_worker(&base)
	worker.set_child_slot(outer, worker.nodes[int(outer)].children_start, replacement)
	assert worker.parent(original) == empty_node
	assert worker.parent(replacement) == outer
	// The tree that the worker was forked from keeps its own edges.
	assert base.parent(original) == outer
	assert base.parent(replacement) == empty_node
}

fn test_replacing_a_node_before_the_first_parent_lookup_of_a_worker() {
	mut base := FlatAst.new()
	original := base.add_val(.ident, 'original')
	replacement := base.add_val(.ident, 'replacement')
	outer := parents_test_paren(mut base, original)
	assert base.parent(original) == outer
	slot := base.children.len
	base.add_child(replacement)
	mut worker := parents_test_worker(&base)
	worker.set_node(outer, Node{
		kind:           .paren
		children_start: slot
		children_count: 1
	})
	assert worker.parent(original) == empty_node
	assert worker.parent(replacement) == outer
}

fn test_installing_a_dense_parent_index_replaces_an_unmaterialized_fork() {
	mut base := FlatAst.new()
	original := base.add_val(.ident, 'original')
	replacement := base.add_val(.ident, 'replacement')
	outer := parents_test_paren(mut base, original)
	mut worker := parents_test_worker(&base)
	worker.children[0] = replacement
	worker.install_parent_index([empty_node, outer, empty_node])
	assert worker.parent(original) == empty_node
	assert worker.parent(replacement) == outer
	assert base.parent(original) == outer
}

fn test_forked_tree_starts_from_the_parents_of_its_base() {
	mut base := FlatAst.new()
	leaf := base.add_val(.ident, 'leaf')
	outer := parents_test_paren(mut base, leaf)
	assert base.parent(leaf) == outer
	// A worker's tree: the base, a node of another worker, then its own nodes.
	mut worker := FlatAst.new()
	worker.nodes << base.nodes
	worker.children << base.children
	base.fork_parents_to(mut worker, base.nodes.len + 1)
	worker.add_val(.ident, 'of another worker')
	own := parents_test_paren(mut worker, leaf)
	wrapped := parents_test_paren(mut worker, own)
	assert worker.parent(leaf) == outer
	assert worker.parent(own) == wrapped
	assert worker.parent(NodeId(base.nodes.len)) == empty_node
	// The base keeps its own index.
	assert base.parent(leaf) == outer
	assert base.parents.len == base.nodes.len
}

fn test_forked_parents_copy_only_written_pages() {
	mut base := FlatAst.new()
	original := base.add_val(.ident, 'original')
	replacement := base.add_val(.ident, 'replacement')
	outer := parents_test_paren(mut base, original)
	// Put a second edge on another page of the shared parent index.
	for _ in 0 .. parent_page_size {
		base.add_node(Node{ kind: .ident })
	}
	untouched := base.add_val(.ident, 'untouched')
	untouched_parent := parents_test_paren(mut base, untouched)
	mut worker := parents_test_worker(&base)
	assert worker.parent(original) == outer
	assert worker.parent(untouched) == untouched_parent
	assert unsafe { worker.parent_pages[0] } == unsafe { nil }
	assert unsafe { worker.parent_pages[1] } == unsafe { nil }

	worker.set_child_slot(outer, worker.nodes[int(outer)].children_start, replacement)
	assert worker.parent(original) == empty_node
	assert worker.parent(replacement) == outer
	assert worker.parent(untouched) == untouched_parent
	assert unsafe { worker.parent_pages[0] } != unsafe { nil }
	assert unsafe { worker.parent_pages[1] } == unsafe { nil }

	mut nested := parents_test_worker(&worker)
	assert nested.parent(original) == empty_node
	assert nested.parent(replacement) == outer
	assert nested.parent(untouched) == untouched_parent
	assert base.parent(original) == outer
	nested.free_parents()
	worker.free_parents()
	base.free_parents()
}

struct ParentsTestFork {
	base           FlatAst
	worker         FlatAst
	original       NodeId
	replacement    NodeId
	outer          NodeId
	untouched      NodeId
	untouched_wrap NodeId
}

// parents_test_fork builds a fork whose first parent page is private. The page
// is reachable only through the fork's page table once this returns.
@[noinline]
fn parents_test_fork() &ParentsTestFork {
	mut base := FlatAst.new()
	original := base.add_val(.ident, 'original')
	replacement := base.add_val(.ident, 'replacement')
	outer := parents_test_paren(mut base, original)
	for _ in 0 .. parent_page_size {
		base.add_node(Node{ kind: .ident })
	}
	untouched := base.add_val(.ident, 'untouched')
	untouched_wrap := parents_test_paren(mut base, untouched)
	mut worker := parents_test_worker(&base)
	worker.set_child_slot(outer, worker.nodes[int(outer)].children_start, replacement)
	return &ParentsTestFork{
		base:           base
		worker:         worker
		original:       original
		replacement:    replacement
		outer:          outer
		untouched:      untouched
		untouched_wrap: untouched_wrap
	}
}

// parents_test_clobber_stack overwrites the stack that parents_test_fork used.
@[noinline]
fn parents_test_clobber_stack() int {
	mut words := [4096]u64{}
	for i in 0 .. words.len {
		words[i] = u64(i)
	}
	return int(words[words.len - 1])
}

fn test_parent_index_is_collector_memory_that_survives_collections() {
	t := parents_test_fork()
	$if gcboehm ? {
		$if !gcboehm_leak ? {
			// The collector owns the index, so a tree that is dropped without
			// free_parents does not leak it. A weak reference needs the base of a
			// collectable allocation.
			assert unsafe { gc_weak_reference(t.base.parents.data) } != none
			assert unsafe { gc_weak_reference(t.base.parents_snapshot.data) } != none
			assert unsafe { gc_weak_reference(t.worker.parent_pages) } != none
		}
		// The collector finds the pages of the fork through its page table.
		assert parents_test_clobber_stack() == 4095
		gc_collect()
		for _ in 0 .. 64 {
			garbage := parent_storage(parent_page_size)
			unsafe { vmemset(garbage.data, 0x07, parent_page_size * int(sizeof(NodeId))) }
		}
	}
	mut worker := t.worker
	assert worker.parent(t.original) == empty_node
	assert worker.parent(t.replacement) == t.outer
	assert worker.parent(t.untouched) == t.untouched_wrap
	mut base := t.base
	assert base.parent(t.original) == t.outer
	assert base.parent(t.untouched) == t.untouched_wrap
}
