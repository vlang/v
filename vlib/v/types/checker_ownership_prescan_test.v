module types

$if ownership ? {
	import v.flat
	import v.parser
	import v.pref
}

fn test_destruction_cache_is_limited_to_checked_bodies() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		tc.ownership = new_ownership_state()
		typ := Type(OptionType{ base_type: &Type(String{}) })
		assert tc.ownership_type_requires_destruction(typ)
		assert tc.ownership.destruction_requirements.len == 0
		tc.ownership.frames << OwnershipFrame{}
		assert tc.ownership_type_requires_destruction(String{})
		assert tc.ownership.destruction_requirements.len == 0
		assert tc.ownership_type_requires_destruction(typ)
		assert tc.ownership.destruction_requirements.len == 1
		worker := tc.fork_for_parallel_transform(&a)
		assert worker.ownership_type_requires_destruction(typ)
		assert worker.ownership.destruction_requirements.len == 0
		assert tc.ownership.destruction_requirements.len == 1
	}
}

fn test_ownership_prescan_reports_exhaustion_without_a_source_position() {
	$if ownership ? {
		for returns in [false, true] {
			mut a := flat.FlatAst.new()
			id := a.add_val(.fn_decl, 'pending')
			mut tc := TypeChecker.new(&a)
			tc.cur_file = 'caller.v'
			tc.cur_module = 'caller'
			items := [OwnershipFnScanItem{
				idx:    int(id)
				file:   'pending.v'
				module: 'pending_module'
				name:   'pending'
			}]
			// An exhausted budget must fail before checking the pending function,
			// even when it is synthetic and has no diagnostic source position.
			if returns {
				tc.ownership_prescan_fn_returns(items, 0)
			} else {
				tc.ownership_prescan_owned_call_params(items, 0)
			}
			assert tc.errors.len == 1
			what := if returns {
				'ownership return-alias inference'
			} else {
				'ownership parameter inference'
			}
			assert tc.errors[0].msg == '${what} did not converge for `pending` after 0 rounds; this is a compiler bug, please report it'
			assert tc.errors[0].file == 'pending.v'
			assert tc.errors[0].node == id
			assert tc.cur_file == 'caller.v'
			assert tc.cur_module == 'caller'
			assert !tc.ownership_return_record_calls
			assert tc.ownership_return_current_item == -1
			assert tc.ownership_return_item_by_name.len == 0
			assert tc.ownership_return_edges.len == 0
			assert !tc.ownership_param_track_changes
			assert tc.ownership_param_current_item == -1
			assert tc.ownership_param_item_by_name.len == 0
			assert tc.ownership_param_changed_items.len == 0
		}
	}
}

fn test_autofree_prescan_parameter_copy_preserves_wrapped_field_aliases() {
	$if ownership ? {
		for target in ['string', '?string', 'TextAlias'] {
			mut a := flat.FlatAst.new()
			param := a.add_node(flat.Node{
				kind:  .param
				value: 'text'
				typ:   flat.source_type_string
			})
			value := a.add_val(.ident, 'text')
			field_children := a.begin_children()
			a.add_child(value)
			field := a.add_node(flat.Node{
				kind:           .field_init
				value:          'text'
				children_start: field_children
				children_count: 1
			})
			init_children := a.begin_children()
			a.add_child(field)
			init := a.add_node(flat.Node{
				kind:           .struct_init
				value:          'Box'
				children_start: init_children
				children_count: 1
			})
			return_children := a.begin_children()
			a.add_child(init)
			returned := a.add_node(flat.Node{
				kind:           .return_stmt
				children_start: return_children
				children_count: 1
			})
			fn_children := a.begin_children()
			a.add_child(param)
			a.add_child(returned)
			fn_id := a.add_node(flat.Node{
				kind:           .fn_decl
				value:          'box'
				typ:            flat.source_type_id('Box')
				children_start: fn_children
				children_count: 2
			})
			mut tc := TypeChecker.new(&a)
			tc.autofree_mode = true
			tc.top_level_idx = [i32(fn_id)]
			tc.type_aliases.set(flat.source_type_id('TextAlias'), 'string')
			tc.structs[flat.source_type_id('Box')] = [StructField{
				name: 'text'
				typ:  *tc.parse_type(flat.source_type_id(target))
			}]
			tc.fn_ret_types['box'] = *tc.parse_type(flat.source_type_id('Box'))
			tc.ownership_prescan_fn_return_node('box', *a.node(fn_id), false)
			aliases := tc.ownership_state().ownership_fn_return_param_descs['box'] or {
				[]OwnershipReturnParamDescendant{}
			}
			copies := tc.ownership_state().ownership_fn_return_descs['box'] or {
				[]OwnershipReturnDescendant{}
			}
			// Only the plain string field invokes the parameter-store clone. A
			// wrapper or alias destination must retain its relation to the caller.
			if target == 'string' {
				assert aliases.len == 0
				assert copies.len == 1
				assert copies[0].slot_idx == 0
				assert copies[0].suffix == '.text'
				assert copies[0].type_name == flat.source_type_string
			} else {
				assert copies.len == 0
				assert aliases.len == 1
				assert aliases[0].param_idx == 0
				assert aliases[0].slot_idx == 0
				assert aliases[0].source_suffix == ''
				assert aliases[0].target_suffix == '.text'
			}
		}
	}
}

fn test_autofree_prescan_direct_receiver_copy_requires_independent_exact_return_type() {
	$if ownership ? {
		for index, target in ['Cell', '?Cell', 'CellAlias', 'Cell', 'Cell', 'Cell'] {
			mut a := flat.FlatAst.new()
			param := a.add_node(flat.Node{
				kind:  .param
				value: 'cell'
				typ:   flat.source_type_id('Cell')
			})
			value := a.add_val(.ident, 'cell')
			return_children := a.begin_children()
			a.add_child(value)
			returned := a.add_node(flat.Node{
				kind:           .return_stmt
				children_start: return_children
				children_count: 1
			})
			fn_children := a.begin_children()
			a.add_child(param)
			a.add_child(returned)
			fn_id := a.add_node(flat.Node{
				kind:           .fn_decl
				value:          'Cell.keep'
				typ:            flat.source_type_id(target)
				children_start: fn_children
				children_count: 2
			})
			mut tc := TypeChecker.new(&a)
			tc.autofree_mode = true
			tc.top_level_idx = [i32(fn_id)]
			tc.type_aliases.set(flat.source_type_id('CellAlias'), 'Cell')
			tc.structs[flat.source_type_id('PlainData')] = [StructField{
				name: 'pointer'
				typ:  *tc.parse_type(flat.source_type_id('&int'))
			}]
			tc.structs[flat.source_type_id('Cell')] = [StructField{
				name: 'text'
				typ:  *tc.parse_type(flat.source_type_string)
			}]
			if index >= 3 {
				// Default cloning skips pointer fields, including those inside a
				// plain-data field with no destructor. Recursive value arrays can
				// instead acquire independent storage at every level.
				extra_type := ['&int', 'PlainData', '[]Cell'][index - 3]
				mut fields := tc.structs[flat.source_type_id('Cell')].clone()
				fields << StructField{
					name: 'nested'
					typ:  *tc.parse_type(flat.source_type_id(extra_type))
				}
				tc.structs[flat.source_type_id('Cell')] = fields
			}
			tc.fn_ret_types['Cell.keep'] = *tc.parse_type(flat.source_type_id(target))
			tc.ownership_prescan_fn_return_node('Cell.keep', *a.node(fn_id), false)
			return_sources := tc.ownership_state().ownership_fn_returns_param['Cell.keep'] or {
				[]int{}
			}
			return_params := tc.ownership_state().ownership_fn_return_params['Cell.keep'] or {
				[]OwnershipReturnParamSlot{}
			}
			if target == 'Cell' && index !in [3, 4] {
				assert return_sources.len == 0
				assert return_params.len == 0
				assert 'Cell.keep' in tc.ownership_state().ownership_fns
			} else {
				assert return_sources == [0]
				assert return_params.len == 1
				assert return_params[0].param_idx == 0
				assert return_params[0].slot_idx == 0
			}
		}
	}
}

fn test_ownership_prescan_detached_mut_array_sum_return_summaries() {
	$if ownership ? {
		for index, target in ['Choice', 'Layer', 'Generic[int]', 'Choice', 'Choice', 'RefChoice',
			'MixedChoice', 'DirectValue', 'DirectRef', 'BothNested', 'WrappedDirectValue', 'NestedValue',
			'Generic[string]', '?Choice', '!Choice', '?RefChoice', '!RefChoice', '?Choice', '!Choice',
			'?Choice', 'Choice', 'CyclicValue', 'CyclicRef'] {
			mut a := flat.FlatAst.new()
			name := 'keep_${index}'
			param_type := if index == 3 {
				'[]int'
			} else if index == 20 {
				'&PtrArrayAlias'
			} else {
				'&[]int'
			}
			value_param := a.add_node(flat.Node{
				kind:   .param
				value:  'values'
				typ:    flat.source_type_id(param_type)
				is_mut: index != 3
				op:     if index == 4 { .amp } else { .none }
			})
			borrowed_param := a.add_node(flat.Node{
				kind:  .param
				value: 'borrowed'
				typ:   flat.source_type_id('&Cell')
			})
			mut value := a.add_val(.ident, 'values')
			if index in [17, 18] {
				payload_children := a.begin_children()
				a.add_child(value)
				value = a.add_node(flat.Node{
					kind:           .cast_expr
					value:          'Choice'
					children_start: payload_children
					children_count: 1
				})
				wrapper_children := a.begin_children()
				a.add_child(value)
				value = a.add_node(flat.Node{
					kind:           .cast_expr
					value:          target
					children_start: wrapper_children
					children_count: 1
				})
			} else if index == 19 {
				value = a.add(.none_expr)
			}
			children := a.begin_children()
			a.add_child(value)
			returned := a.add_node(flat.Node{
				kind:           .return_stmt
				children_start: children
				children_count: 1
			})
			fn_children := a.begin_children()
			a.add_child(value_param)
			a.add_child(borrowed_param)
			a.add_child(returned)
			fn_id := a.add_node(flat.Node{
				kind:           .fn_decl
				value:          name
				typ:            flat.source_type_id(target)
				children_start: fn_children
				children_count: 3
			})
			mut tc := TypeChecker.new(&a)
			tc.top_level_idx = [i32(fn_id)]
			tc.sum_types.set(flat.source_type_id('Choice'), ['[]int', '&Cell'])
			tc.sum_types.set(flat.source_type_id('Layer'), ['Choice', 'bool'])
			tc.sum_types.set(flat.source_type_id('Generic'), ['[]T', 'int'])
			tc.sum_generic_params[flat.source_type_id('Generic')] = generic_param_ids(['T'])
			tc.sum_types.set(flat.source_type_id('RefChoice'), ['&[]int', 'int'])
			tc.sum_types.set(flat.source_type_id('MixedChoice'), ['[]int', '&[]int'])
			tc.sum_types.set(flat.source_type_id('ValueInner'), ['[]int', 'bool'])
			tc.sum_types.set(flat.source_type_id('RefInner'), ['&[]int', 'bool'])
			tc.sum_types.set(flat.source_type_id('DirectValue'), ['[]int', 'RefInner'])
			tc.sum_types.set(flat.source_type_id('DirectRef'), ['&[]int', 'ValueInner'])
			tc.sum_types.set(flat.source_type_id('BothNested'), ['ValueInner', 'RefInner'])
			tc.sum_types.set(flat.source_type_id('WrappedDirectValue'), ['DirectValue', 'bool'])
			tc.sum_types.set(flat.source_type_id('NestedValue'), ['ValueInner', 'bool'])
			tc.sum_types.set(flat.source_type_id('CyclicValue'), ['CyclicRef', '[]int'])
			tc.sum_types.set(flat.source_type_id('CyclicRef'), ['CyclicValue', '&[]int'])
			tc.type_aliases.set(flat.source_type_id('PtrArrayAlias'), '&[]int')
			tc.structs[flat.source_type_id('Cell')] = []StructField{}
			tc.fn_ret_types[name] = *tc.parse_type(flat.source_type_id(target))
			tc.ownership_register_fn_param_mut(name, [index != 3, false])
			mut local_types := {
				'values':   *tc.parse_type(flat.source_type_id(param_type))
				'borrowed': *tc.parse_type(flat.source_type_id('&Cell'))
			}
			mut owned_locals := map[string]bool{}
			tc.ownership_prescan_returns_in(name, returned, ['values', 'borrowed'], mut owned_locals, mut local_types)
			fresh := index in [0, 1, 2, 7, 10, 11, 13, 14, 17, 18, 21]
			return_slots := tc.ownership_state().ownership_fn_return_slots[name] or { []int{} }
			return_sources := tc.ownership_state().ownership_fn_returns_param[name] or { []int{} }
			return_params := tc.ownership_state().ownership_fn_return_params[name] or { []OwnershipReturnParamSlot{} }
			assert (name in tc.ownership_state().ownership_fns) == fresh
			assert (0 in return_slots) == fresh
			assert (0 in return_sources) == (!fresh && index != 19)
			assert return_params.len == if fresh || index == 19 { 0 } else { 1 }
			if index == 14 {
				error_fn := a.add_val(.ident, 'error')
				message := a.add_val(.string_literal, 'missing')
				error_children := a.begin_children()
				a.add_child(error_fn)
				a.add_child(message)
				error_call := a.add_node(flat.Node{
					kind:           .call
					children_start: error_children
					children_count: 2
				})
				assert !tc.ownership_prescan_return_copies_mut_array(name, error_call, [
					'values',
					'borrowed',
				], local_types)
			}
			if index == 0 {
				// A sibling pointer return still aliases its own argument; the detached
				// array branch must not remove that independent source mapping.
				borrowed := a.add_val(.ident, 'borrowed')
				borrow_children := a.begin_children()
				a.add_child(borrowed)
				borrow_return := a.add_node(flat.Node{
					kind:           .return_stmt
					children_start: borrow_children
					children_count: 1
				})
				tc.ownership_prescan_returns_in(name, borrow_return, ['values', 'borrowed'], mut owned_locals, mut local_types)
				sibling_sources := tc.ownership_state().ownership_fn_returns_param[name] or { []int{} }
				sibling_params := tc.ownership_state().ownership_fn_return_params[name] or { []OwnershipReturnParamSlot{} }
				assert name in tc.ownership_state().ownership_fns
				assert sibling_sources == [1]
				assert sibling_params.len == 1
				assert sibling_params[0].param_idx == 1
			}
		}
	}
}

fn test_ownership_prescan_wrapped_mut_sum_returns_acquire_owned_storage() {
	$if ownership ? {
		for index, source in ['?Choice', '!Choice', '?Layer', '?Generic[int]', '?MixedChoice',
			'?NestedPointerChoice', '?AliasPointerChoice', '?Choice', '?Choice', '?Choice', '?Choice',
			'?Cycle', '?ScalarChoice', '?Choice', '!Choice', '?[]int', '?AliasChoice', 'Choice',
			'WrappedStorage', 'MixedChoice', 'WrappedLayer', '?OptionalPointerChoice'] {
			mut a := flat.FlatAst.new()
			name := 'wrapped_${index}'
			target := if index == 9 {
				'!Choice'
			} else if index == 10 {
				'?Layer'
			} else {
				source
			}
			param_type := if index == 8 { source } else { '&${source}' }
			param := a.add_node(flat.Node{
				kind:   .param
				value:  'values'
				typ:    flat.source_type_id(param_type)
				is_mut: index != 8
				op:     if index == 7 { .amp } else { .none }
			})
			mut value := a.add_val(.ident, 'values')
			if index == 13 {
				value = a.add(.none_expr)
			} else if index == 14 {
				error_fn := a.add_val(.ident, 'error')
				message := a.add_val(.string_literal, 'missing')
				error_children := a.begin_children()
				a.add_child(error_fn)
				a.add_child(message)
				value = a.add_node(flat.Node{
					kind:           .call
					children_start: error_children
					children_count: 2
				})
			}
			children := a.begin_children()
			a.add_child(value)
			returned := a.add_node(flat.Node{
				kind:           .return_stmt
				children_start: children
				children_count: 1
			})
			fn_children := a.begin_children()
			a.add_child(param)
			a.add_child(returned)
			fn_id := a.add_node(flat.Node{
				kind:           .fn_decl
				value:          name
				typ:            flat.source_type_id(target)
				children_start: fn_children
				children_count: 2
			})
			mut tc := TypeChecker.new(&a)
			tc.top_level_idx = [i32(fn_id)]
			tc.sum_types.set(flat.source_type_id('Choice'), ['[]int', 'int'])
			tc.sum_types.set(flat.source_type_id('Layer'), ['Choice', 'bool'])
			tc.sum_types.set(flat.source_type_id('Generic'), ['[]T', 'int'])
			tc.sum_generic_params[flat.source_type_id('Generic')] = generic_param_ids(['T'])
			tc.sum_types.set(flat.source_type_id('MixedChoice'), ['[]int', '&int'])
			tc.sum_types.set(flat.source_type_id('NestedPointerChoice'), ['Choice', 'MixedChoice'])
			tc.sum_types.set(flat.source_type_id('AliasPointerChoice'), ['[]int', 'IntPointer'])
			tc.sum_types.set(flat.source_type_id('Cycle'), ['Cycle', '[]int'])
			tc.sum_types.set(flat.source_type_id('ScalarChoice'), ['int', 'bool'])
			tc.sum_types.set(flat.source_type_id('WrappedStorage'), ['?[]int', 'int'])
			tc.sum_types.set(flat.source_type_id('WrappedLayer'), ['WrappedStorage', 'bool'])
			tc.sum_types.set(flat.source_type_id('OptionalPointerChoice'), ['[]int', '?&int'])
			tc.type_aliases.set(flat.source_type_id('IntPointer'), '&int')
			tc.type_aliases.set(flat.source_type_id('AliasChoice'), 'Choice')
			tc.fn_ret_types[name] = *tc.parse_type(flat.source_type_id(target))
			tc.ownership_register_fn_param_mut(name, [index != 8])
			mut local_types := {
				'values': *tc.parse_type(flat.source_type_id(param_type))
			}
			if index == 14 {
				assert !tc.ownership_prescan_return_copies_mut_array(name, value, ['values'], local_types)
				continue
			}
			mut owned_locals := map[string]bool{}
			tc.ownership_prescan_returns_in(name, returned, ['values'], mut owned_locals, mut local_types)
			fresh := index in [0, 1, 2, 3, 16, 17, 18, 20]
			return_slots := tc.ownership_state().ownership_fn_return_slots[name] or { []int{} }
			return_sources := tc.ownership_state().ownership_fn_returns_param[name] or { []int{} }
			return_params := tc.ownership_state().ownership_fn_return_params[name] or { []OwnershipReturnParamSlot{} }
			assert (name in tc.ownership_state().ownership_fns) == fresh
			assert (0 in return_slots) == fresh
			assert (0 in return_sources) == (!fresh && index != 13)
			assert return_params.len == if fresh || index == 13 { 0 } else { 1 }
		}
	}
}

fn test_ownership_prescan_retains_return_edges_across_rounds() {
	$if ownership ? {
		// The reverse scan learns leaf's return source first. Only middle is pending
		// in round two, so outer needs the edge it recorded in the first round.
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('returns.v', 'module main
fn leaf(p &int) &int { return p }
fn middle(p &int) &int { return leaf(p) }
fn outer(p &int) &int { return middle(p) }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		items := tc.ownership_fn_scan_items()
		assert items.len == 3
		tc.ownership_prescan_fn_returns(items, 3)
		assert tc.errors.len == 0, tc.errors.str()
		for name in ['leaf', 'middle', 'outer'] {
			assert tc.ownership_state().ownership_fn_returns_param[name] == [0], name
		}
	}
}

fn test_ownership_prescan_fresh_array_returns_with_indexed_writes() {
	$if ownership ? {
		// A caller checked before the body must still see that the returned array
		// owns its fresh storage, both with and without `-autofree`.
		for modes in [[false, false], [true, false], [false, true]] {
			ownership_mode := modes[0]
			autofree_mode := modes[1]
			mut p := parser.Parser.new(pref.new_preferences())
			a := p.parse_text('indexed_returns.v', 'module main
fn make_buf() []u8 {
	mut out := []u8{len: 4}
	for i in 0 .. 4 {
		out[i] = u8(i)
	}
	return out
}
')
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := TypeChecker.new(a)
			tc.ownership_mode = ownership_mode
			tc.autofree_mode = autofree_mode
			tc.collect(a)
			items := tc.ownership_fn_scan_items()
			assert items.len == 1
			tc.ownership_prescan_fn_returns(items, 2)
			assert tc.errors.len == 0, tc.errors.str()
			assert ('make_buf' in tc.ownership_state().ownership_fns) == (ownership_mode
				|| autofree_mode)
			if ownership_mode || autofree_mode {
				assert 0 in (tc.ownership_state().ownership_fn_return_slots['make_buf'] or { []int{} })
			}
		}
	}
}

fn test_worker_fresh_string_returns_are_private_until_merge() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut parent := TypeChecker.new(&a)
		parent.ownership = new_ownership_state()
		parent.ownership.fresh_string_returns['before'] = true
		mut worker := TypeChecker.new(&a)
		worker.ownership_fork_for_parallel_check(parent, true)
		worker.ownership.own_summaries()
		worker.ownership.fresh_string_returns['added'] = true
		assert worker.ownership.fresh_string_returns['before']
		assert 'added' !in parent.ownership.fresh_string_returns
		parent.ownership_merge_parallel_check_worker(worker)
		assert parent.ownership.fresh_string_returns['added']
	}
}

fn test_nested_ownership_batch_changes_reach_parent() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut parent := TypeChecker.new(&a)
		parent.ownership = new_ownership_state()
		mut worker := TypeChecker.new(&a)
		worker.ownership_fork_for_parallel_check(parent, false)
		mut batch := TypeChecker.new(&a)
		batch.ownership_fork_for_parallel_check(worker, true)
		batch.ownership.mark_fn_return_owned('nested')
		batch.ownership.mark_fn_param_key_owned('nested__param_0')
		batch.ownership_add_fn_return_slot('nested', 1)
		assert 'nested' !in worker.ownership.ownership_fns
		worker.ownership_merge_parallel_check_worker(batch)
		assert 'nested' !in parent.ownership.ownership_fns
		parent.ownership_merge_parallel_check_worker(worker)
		assert parent.ownership.ownership_fns['nested']
		assert parent.ownership.ownership_fn_params['nested__param_0']
		assert parent.ownership.ownership_fn_return_slots['nested'] == [1]
	}
}

fn test_ownership_prescan_round_item_indexes_are_private_until_promoted() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		tc.ownership = new_ownership_state()
		tc.ownership_return_item_by_name['outer'] = 0
		tc.ownership_param_item_by_name['outer'] = 0
		$if prealloc {
			// The round writes fn literals inside its own arena; the promoted keys
			// must still be readable after that arena is released and reused.
			scope := unsafe { prealloc_scope_begin() }
			mut r := tc.ownership_prescan_round_fork()
			r.ownership_return_item_by_name['outer' + '__fn_literal_${7}'] = 0
			r.ownership_param_item_by_name['outer' + '__fn_literal_${8}'] = 0
			assert 'outer__fn_literal_7' !in tc.ownership_return_item_by_name
			assert 'outer__fn_literal_8' !in tc.ownership_param_item_by_name
			unsafe { prealloc_scope_leave(scope) }
			tc.ownership_prescan_round_promote(r)
			unsafe { prealloc_scope_free_after(scope) }
			reuse := unsafe { prealloc_scope_begin() }
			mut junk := []string{}
			for i in 0 .. 1000 {
				junk << 'x'.repeat(24) + i.str()
			}
			assert junk.len == 1000
			unsafe { prealloc_scope_end(reuse) }
		} $else {
			mut r := tc.ownership_prescan_round_fork()
			r.ownership_return_item_by_name['outer' + '__fn_literal_${7}'] = 0
			r.ownership_param_item_by_name['outer' + '__fn_literal_${8}'] = 0
			assert 'outer__fn_literal_7' !in tc.ownership_return_item_by_name
			assert 'outer__fn_literal_8' !in tc.ownership_param_item_by_name
			tc.ownership_prescan_round_promote(r)
		}
		assert tc.ownership_return_item_by_name.keys() == ['outer', 'outer__fn_literal_7']
		assert tc.ownership_return_item_by_name['outer__fn_literal_7'] == 0
		assert tc.ownership_param_item_by_name.keys() == ['outer', 'outer__fn_literal_8']
		assert tc.ownership_param_item_by_name['outer__fn_literal_8'] == 0
	}
}

fn test_ownership_prescan_fn_literal_returns_across_rounds() {
	$if ownership ? {
		// The returned fn literal is registered while `outer` is scanned in the first
		// round; later rounds must still find it and record `outer` as its caller.
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('literals.v', 'module main
fn leaf(p &int) &int { return p }
fn middle(p &int) &int { return leaf(p) }
fn outer() fn (&int) &int { return fn (q &int) &int { return middle(q) } }
fn caller(p &int) &int { return outer()(p) }
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		items := tc.ownership_fn_scan_items()
		assert items.len == 4
		tc.ownership_prescan_fn_returns(items, 4)
		assert tc.errors.len == 0, tc.errors.str()
		for name in ['leaf', 'middle'] {
			assert tc.ownership_state().ownership_fn_returns_param[name] == [0], name
		}
		mut literal_returns := 0
		for name, sources in tc.ownership_state().ownership_fn_returns_param {
			if name.contains('__fn_literal_') {
				assert sources == [0], name
				literal_returns++
			}
		}
		assert literal_returns == 1, tc.ownership_state().ownership_fn_returns_param.str()
		tc.ownership_prescan_owned_call_params(items, 4)
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_ownership_prescan_rounds_keep_shared_interner_types() {
	$if ownership ? {
		// The driver turns scoped workers off for programs with missing imports, so
		// a round must not get its own arena: its fork shares tc's interner, and types
		// interned during the round would be freed while tc still refers to them.
		for scoped in [false, true] {
			mut p := parser.Parser.new(pref.new_preferences())
			a := p.parse_text('interned.v', 'module main
fn leaf(p &int, m map[u16][]i8) &int { return p }
fn middle(p &int, m map[u16][]i8) &int { return leaf(p, m) }
fn outer(p &int, q []map[i8]&u16) &int {
	mut local := map[u32][]&i16{}
	local[1] = []&i16{}
	return middle(p, map[u16][]i8{})
}
')
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := TypeChecker.new(a)
			tc.scope_parallel_check_workers = scoped
			tc.collect(a)
			items := tc.ownership_fn_scan_items()
			assert items.len == 3
			tc.ownership_prescan_fn_returns(items, 4)
			tc.ownership_prescan_owned_call_params(items, 4)
			assert tc.errors.len == 0, tc.errors.str()
			$if prealloc {
				// Reuse any arena storage that a round may have released.
				reuse := unsafe { prealloc_scope_begin() }
				mut junk := []string{}
				for i in 0 .. 4000 {
					junk << 'x'.repeat(48) + i.str()
				}
				assert junk.len == 4000
				unsafe { prealloc_scope_end(reuse) }
			}
			for name in ['leaf', 'middle', 'outer'] {
				assert tc.ownership_state().ownership_fn_returns_param[name] == [0], name
			}
			assert tc.parse_type(flat.source_type_id('map[u16][]i8')).name() == 'map[u16][]i8'
			assert tc.parse_type(flat.source_type_id('[]map[i8]&u16')).name() == '[]map[i8]&u16'
			assert tc.parse_type(flat.source_type_id('map[u32][]&i16')).name() == 'map[u32][]&i16'
		}
	}
}

fn test_ownership_prescan_index_write_checks_index_expression() {
	$if ownership ? {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('alias_in_index.v', 'module main
fn make_buf() []u8 {
	mut out := []u8{len: 4}
	out[save(out)] = 1
	return out
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.ownership_mode = true
		tc.collect(a)
		for node in a.nodes {
			if node.kind == .fn_decl && node.value == 'make_buf' {
				assert !tc.ownership_prescan_returns_local_array(node)
				return
			}
		}
		assert false
	}
}

fn test_autofree_generic_proofs_precede_field_drop_analysis() {
	$if ownership ? {
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_text('generic_field.v', 'module main
struct Item {
	data ?[]u8
}
fn (item &Item) free() {}
struct Holder {
mut:
	item Item
}
fn empty[T](v T) ?T { return none }
fn main() {
	mut holder := Holder{item: Item{data: empty([]u8{})}}
	holder.item = Item{}
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.autofree_mode = true
		tc.collect(a)
		_ = tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		tc.ownership_prepare_temporaries()
		// The literal owns the result of the inferred generic call. Field-drop
		// analysis must see its concrete proof before checking the replacement.
		assert tc.ownership.temporary_generic_results.values().contains(true)
		assert tc.ownership.field_drop_assigns.len == 1
		assert tc.ownership.field_drop_types[flat.source_type_id('Item')]
	}
}

fn test_scoped_checker_merge_clones_the_text_of_sum_results() {
	$if ownership ? {
		$if prealloc {
			a := flat.FlatAst.new()
			mut tc := TypeChecker.new(&a)
			tc.ownership_state()
			scope := unsafe { prealloc_scope_begin() }
			mut worker := tc.fork_for_parallel_check()
			mut state := worker.ownership_state()
			state.autofree_sum_results[7] = OwnershipSumResult{
				fn_name: 'main.describe'.clone()
				name:    'shape'.clone()
				file:    'shapes.v'.clone()
				call:    3
			}
			unsafe { prealloc_scope_leave(scope) }
			tc.merge_parallel_check_worker_scoped(worker, true)
			merged := tc.ownership_state().autofree_sum_results[7]
			for text in [merged.fn_name, merged.name, merged.file] {
				assert text.len > 0
				assert !unsafe { prealloc_scope_owns(scope, text.str) }
			}
			// The compiler frees the scope of a worker right after the merge.
			unsafe { prealloc_scope_free_after(scope) }
			assert merged.fn_name == 'main.describe'
			assert merged.name == 'shape'
			assert merged.file == 'shapes.v'
			assert merged.call == 3
		}
	}
}
