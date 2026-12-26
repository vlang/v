// vtest build: !v3_no_parallel?
module parser

import v.flat
import v.pref

fn test_merge_text_probes_preserve_canonical_storage_across_independent_passes() {
	mut a := flat.FlatAst.new()
	for word in ['alpha', 'bravo', 'cider'] {
		a.intern_text(word)
	}
	mut source := []u8{len: 5}
	borrowed := unsafe { tos(source.data, source.len) }
	for word in ['alpha', 'bravo', 'cider', 'alpha', 'ghost'] {
		for i, ch in word {
			source[i] = ch
		}
		// Reusing one source address across passes must not reuse a previous cache hit.
		mut values := new_parse_merge_text_cache()
		mut types := new_parse_merge_text_cache()
		for attempt in 0 .. 2 {
			if attempt == 1 {
				gc_collect()
			}
			value, hit := a.probe_text_ptr_cached(borrowed, mut values.ptrs, mut values.values)
			id, typ, type_hit := a.probe_type_text_ptr_cached(borrowed, mut types.ptrs,
				mut types.values, mut types.ids)
			assert value == word
			assert typ == word
			assert hit == (word != 'ghost')
			assert type_hit == hit
			if hit {
				assert id > 0
				assert value.str == a.text(flat.TextId(id)).str
				assert typ.str == value.str
			} else {
				assert id == 0
			}
		}
		value, hit := a.probe_text_ptr_cached('', mut values.ptrs, mut values.values)
		assert hit
		assert value == ''
		assert a.text_values.len == 3
		unsafe {
			// The cache buffers own none of the canonical AST strings.
			free(values)
			free(types)
		}
		assert a.text(flat.TextId(1)) == 'alpha'
		assert a.text(flat.TextId(2)) == 'bravo'
		assert a.text(flat.TextId(3)) == 'cider'
	}
}

fn test_merge_text_probes_promote_payloads_without_attribute_names() {
	mut master := Parser.new(pref.new_preferences())
	mut worker := Parser.new(pref.new_preferences())
	master.a.intern_text('Counter')
	master.a.intern_text('borrow')
	unsafe { master.a.nodes.grow_len(3) }
	// All node names hit the master table. Their metadata still needs a tail pass.
	scope := parser_worker_scope_begin(true)
	enum_payload := flat.node_payload_with_type_metadata([]string{}, flat.source_type_u64,
		[]u32{})
	debugger_payload := flat.node_payload_with_debugger_types([]string{},
		[flat.source_type_int, flat.source_type_u64])
	worker.a.add_node(flat.Node{
		kind:    .enum_decl
		value:   'Counter'
		payload: enum_payload
	})
	worker.a.add_node(flat.Node{
		kind:    .debugger_stmt
		payload: debugger_payload
	})
	mut method := flat.Node{ kind: .interface_field, value: 'borrow' }
	method.set_lifetime_syntax(flat.LifetimeSyntax{ type_uses: flat.source_type_id('loan') })
	lifetime_payload := method.payload
	worker.a.add_node(method)
	parser_worker_scope_leave(scope)
	mut args := ParseMergeCopyArgs{
		master: voidptr(master)
		worker: voidptr(worker)
	}
	parse_merge_copy_thread(voidptr(&args))
	assert args.miss_nodes == [0, 1, 2]
	master.a.intern_node_texts_at(args.miss_nodes)
	assert master.a.nodes[0].payload != enum_payload
	assert master.a.nodes[1].payload != debugger_payload
	assert master.a.nodes[2].payload != lifetime_payload
	parser_worker_scope_free(scope)
	assert master.a.nodes[0].enum_backing_type_id() == flat.source_type_u64
	assert master.a.nodes[0].generic_params().len == 0
	assert master.a.nodes[0].generic_constraint_ids().len == 0
	assert master.a.nodes[1].debugger_value_type_ids() == [flat.source_type_int, flat.source_type_u64]
	assert master.a.nodes[1].generic_params().len == 0
	assert master.a.nodes[1].generic_constraint_ids().len == 0
	assert flat.source_type_name(master.a.nodes[2].lifetime_syntax().type_uses) == 'loan'
}

fn test_merge_leaves_payloads_with_known_names_to_the_ordered_tail() {
	mut master := Parser.new(pref.new_preferences())
	mut worker := Parser.new(pref.new_preferences())
	master.a.intern_text('name')
	master.a.intern_text('json')
	unsafe { master.a.nodes.grow_len(1) }
	scope := parser_worker_scope_begin(true)
	attrs := flat.node_payload(['json'])
	worker.a.add_node(flat.Node{
		kind:    .field_decl
		value:   'name'
		payload: attrs
	})
	parser_worker_scope_leave(scope)
	mut args := ParseMergeCopyArgs{
		master: voidptr(master)
		worker: voidptr(worker)
	}
	// The copy runs on a pool thread, whose arena is released when the pool stops,
	// before the tree is done with. Even when every text is in the master table, the
	// master rebuilds the payload.
	parse_merge_copy_thread(voidptr(&args))
	assert args.miss_nodes == [0]
	assert master.a.nodes[0].payload == attrs
	master.a.intern_node_texts_at(args.miss_nodes)
	parser_worker_scope_free(scope)
	assert master.a.nodes[0].payload != attrs
	assert master.a.nodes[0].generic_params() == ['json']
}
