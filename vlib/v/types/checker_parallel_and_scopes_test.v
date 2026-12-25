// vtest batch: allowed
module types

import os
import strings
import time
import v.flat
import v.parser
import v.pref

fn test_diagnostic_comparators_preserve_priority_and_interface_order() {
	first := TypeError{
		msg:     "`Item` doesn't implement method `read` of interface `Alpha`"
		node:    flat.NodeId(4)
		file:    'diagnostics.v'
		details: ['first detail']
	}
	second := TypeError{
		msg:     "`Item` doesn't implement method `read` of interface `Beta`"
		node:    first.node
		file:    first.file
		details: ['second detail']
	}
	assert compare_type_errors(&first, &second) == -1
	assert compare_type_errors(&second, &first) == 1
	assert compare_type_errors(&first, &first) == 0
	// Notices without their own priority use the error comparator in a nested scope.
	assert compare_type_notices(&first, &second) == -1
	assert compare_type_notices(&second, &first) == 1
	ordered := TypeError{ ...first, diagnostic_order: 1 }
	later := TypeError{ ...second, diagnostic_order: 3 }
	assert compare_type_errors(&ordered, &later) == -2
	unused := TypeError{ ...first, msg: 'unused parameter: value' }
	assert compare_type_notices(&unused, &first) == 1
	assert compare_type_notices(&first, &unused) == -1
	assert first.msg == "`Item` doesn't implement method `read` of interface `Alpha`"
	assert second.msg == "`Item` doesn't implement method `read` of interface `Beta`"
	assert first.details == ['first detail']
	assert second.details == ['second detail']
}

fn test_diagnostic_comparators_release_searches_before_returning_to_parent_arena() {
	$if prealloc {
		first := TypeError{
			msg:  "`Item` doesn't implement method `read` of interface `Alpha`"
			node: flat.NodeId(4)
			file: 'diagnostics.v'
		}
		second := TypeError{
			msg:  "`Item` doesn't implement method `read` of interface `Beta`"
			node: first.node
			file: first.file
		}
		parent := unsafe { prealloc_scope_begin() }
		defer { unsafe { prealloc_scope_end(parent) } }
		payload := 'parent payload'.clone()
		before := unsafe { prealloc_scope_allocated_size(parent) }
		mut errors_result := 0
		mut notices_result := 0
		// These late comparisons allocate temporary substring searches. Repeating
		// them must not grow the caller arena, including notices' nested fallback.
		for _ in 0 .. 4096 {
			errors_result += compare_type_errors(&first, &second)
			errors_result += compare_type_errors(&second, &first)
			notices_result += compare_type_notices(&first, &second)
			notices_result += compare_type_notices(&second, &first)
		}
		after := unsafe { prealloc_scope_allocated_size(parent) }
		assert after == before
		assert errors_result == 0
		assert notices_result == 0
		assert payload == 'parent payload'
		assert first.file == 'diagnostics.v'
		assert second.msg.ends_with('`Beta`')
	}
}

fn test_parallel_fn_prep_recognizes_source_embedded_veb_context() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'context.v')
	a.add_val(.module_decl, 'veb')
	context_field := a.add_node(flat.Node{
		kind:  .field_decl
		value: 'Context'
	})
	context_children := a.begin_children()
	a.add_child(context_field)
	a.add_node(flat.Node{
		kind:           .struct_decl
		value:          'RegressionContext'
		children_start: context_children
		children_count: 1
	})
	mut tc := TypeChecker.new(&a)
	for i in 0 .. a.nodes.len {
		tc.top_level_idx << i
	}
	tc.build_type_declaration_index(&a)
	tc.cur_file = 'context.v'
	tc.cur_module = 'veb'
	assert tc.source_type_embeds_veb_context(flat.source_type_id('RegressionContext'))

	a.add_node(flat.Node{
		kind:  .type_decl
		value: 'AliasContext'
		typ:   flat.source_type_id('RegressionContext')
	})
	tc.top_level_idx << a.nodes.len - 1
	tc.build_type_declaration_index(&a)
	assert tc.source_type_embeds_veb_context(flat.source_type_id('AliasContext'))
}

fn test_first_type_declaration_index_preserves_conflict_context_and_order() {
	mut a := flat.FlatAst.new()
	a.nodes = [
		flat.Node{ kind: .file, value: 'dep.v' },
		flat.Node{ kind: .module_decl, value: 'dep' },
		flat.Node{ kind: .interface_decl, value: 'Item' },
		flat.Node{ kind: .struct_decl, value: 'dep.Item' },
		flat.Node{ kind: .file, value: 'main.v' },
		flat.Node{ kind: .enum_decl, value: 'Item' },
		flat.Node{ kind: .type_decl, value: 'Item' },
		flat.Node{ kind: .module_decl, value: 'builtin' },
		flat.Node{ kind: .struct_decl, value: 'Item' },
	]
	mut tc := TypeChecker.new(&a)
	for i in 0 .. a.nodes.len {
		tc.top_level_idx << i
	}
	for indexed in [false, true] {
		if indexed {
			tc.build_type_declaration_index(&a)
		}
		tc.cur_module = 'dep'
		assert tc.type_declaration_before(2, 'Item') == none
		assert tc.type_declaration_before(3, 'dep.Item')? == flat.NodeId(2)
		tc.cur_module = 'main'
		assert tc.type_declaration_before(5, 'Item') == none
		assert tc.type_declaration_before(6, 'Item')? == flat.NodeId(5)
		tc.cur_module = 'builtin'
		assert tc.type_declaration_before(8, 'Item')? == flat.NodeId(5)
		assert tc.type_declaration_before(8, 'Missing') == none
	}
	worker := tc.fork_for_parallel_check()
	assert worker.type_declaration_before(8, 'Item')? == flat.NodeId(5)
	worker.free_parallel_check_worker_cache()
}

fn test_static_method_name_index_preserves_aliases_and_late_signatures() {
	path := os.join_path(os.vtmp_dir(), 'v_static_method_index_${os.getpid()}.v')
	os.write_file(path, 'module main\nstruct Widget {}\ntype Alias = Widget\nfn Widget.make() Widget { return Widget{} }\n') or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	assert tc.static_associated_method_names['make']
	key := flat.encode_static_type_method_name('Widget', 'make')
	assert tc.static_assoc_fn_key_for_base(flat.source_type_id('Widget'), 'make')? == key
	assert tc.static_assoc_fn_key_for_base(flat.source_type_id('Alias'), 'make')? == key
	assert tc.static_assoc_fn_key_for_base(flat.source_type_id('Widget'), 'missing') == none
	worker := tc.fork_for_parallel_check()
	assert worker.static_assoc_fn_key_for_base(flat.source_type_id('Alias'), 'make')? == key
	assert worker.static_assoc_fn_key_for_base(flat.source_type_id('Widget'), 'missing') == none
	worker.free_parallel_check_worker_cache()

	// A function literal of a static method gets a static name; registering it
	// keeps the collected method names in step with the signatures.
	literal_key := flat.encode_static_type_method_name('Widget', 'make__fn_literal_7')
	signatures_before := tc.fn_ret_types.len
	tc.register_generated_fn_return_type(literal_key, Type(int_))
	tc.fn_param_types[literal_key] = []Type{}
	assert tc.fn_ret_types.len == signatures_before + 1
	assert tc.static_associated_method_names['make__fn_literal_7']
	assert tc.static_assoc_fn_key_for_base(flat.source_type_id('Widget'), 'make__fn_literal_7')? == literal_key

	late_key := flat.encode_static_type_method_name('Widget', 'late')
	tc.fn_ret_types[late_key] = Type(int_)
	tc.fn_param_types[late_key] = []Type{}
	assert tc.static_assoc_fn_key_for_base(flat.source_type_id('Widget'), 'late')? == late_key
}

fn test_type_promotion_cache_preserves_misses_and_distinct_live_payloads() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	initial_count := tc.type_count()
	mut cache := CheckTypePromotionCache{}
	mut originals := []Type{}
	for i in 0 .. 5000 {
		typ := Type(Struct{ name_id: flat.source_type_id('Item${i}') })
		originals << typ
		assert tc.cached_check_type_promotion(typ, mut cache, false, false) == none
		promoted := tc.cached_check_type_promotion(typ, mut cache, true, false)?
		assert promoted.name() == 'Item${i}'
		assert tc.cached_check_type_promotion(typ, mut cache, false, false)? == promoted
	}
	// More live payloads than slots exercises eviction without losing identity.
	// The interner is now frozen, as it is during parallel clone promotion.
	for i, typ in originals {
		assert tc.cached_check_type_promotion(typ, mut cache, false, true)?.name() == 'Item${i}'
	}
	assert tc.type_count() == initial_count + 5000
}

fn test_type_promotion_cache_verifies_borrowed_metadata_after_reuse() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	mut cache := CheckTypePromotionCache{}
	mut params := [FnParam{ typ: &builtin_int_type }]
	typ := Type(FnType{ params: params, return_type: &builtin_int_type })
	first := tc.cached_check_type_promotion(typ, mut cache, true, false)?
	assert first.name() == 'fn(int) int'

	// The wrapper, list address and length stay the same. The interner must own
	// the first payload, and a frozen probe must not mistake the new one for it.
	params[0] = FnParam{ typ: &builtin_string_type, is_mut: true }
	assert tc.cached_check_type_promotion(typ, mut cache, false, true) == none
	second := tc.cached_check_type_promotion(typ, mut cache, true, false)?
	assert !semantic_types_equal(first, second)
	assert first.name() == 'fn(int) int'
	assert second is FnType
	assert second.params[0].is_mut
	assert second.params[0].typ is String
	assert voidptr(tc.cached_check_type_promotion(typ, mut cache, false, true)?) == voidptr(second)
}

fn test_check_heap_partitions_match_linear_load_selection() {
	for count in [0, 1, 2, 33, 256, 1500] {
		mut items := []CheckWorkItem{}
		mut total := i64(0)
		for i in 0 .. count {
			cost := (i * 31) % 97
			items << CheckWorkItem{ fn_idx: i, cost: cost, rank: i64(i % 13) }
			total += i64(cost) + 1
		}
		for n in [1, 2, 3, 17, 136] {
			mut expected := [][]CheckWorkItem{len: n}
			mut loads := []i64{len: n}
			if n > 1 {
				loads[0] = -total * check_master_bias_pct / i64(100 * n)
			}
			mut sorted := items.clone()
			sorted.sort(a.rank > b.rank)
			for item in sorted {
				mut best := 0
				for bucket in 1 .. n {
					if loads[bucket] < loads[best] {
						best = bucket
					}
				}
				expected[best] << item
				loads[best] += i64(item.cost) + 1
			}
			for mut bucket in expected {
				bucket.sort(a.fn_idx < b.fn_idx)
			}
			assert split_check_items(items, n) == expected
		}
	}
}

fn test_visibility_index_preserves_file_context_and_builtin_aliases() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, 'one.v')
	a.add_val(.module_decl, 'alpha')
	a.add_node(flat.Node{ kind: .fn_decl, value: 'entry', op: .arrow })
	a.add_val(.file, 'one.v')
	a.add_val(.fn_decl, 'trailing')
	a.add_val(.file, 'two.v')
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .fn_decl, value: 'helper', op: .arrow })
	a.add_node(flat.Node{ kind: .fn_decl, value: 'secret' })
	mut tc := TypeChecker.new(&a)
	for i in 0 .. a.nodes.len {
		tc.top_level_idx << i
	}
	tc.cur_module = 'original'
	tc.cur_file = 'original.v'
	tc.collect_declaration_visibility()
	assert tc.declaration_visibility['alpha.entry'].is_pub
	assert tc.declaration_visibility['alpha.trailing'].module_name == 'alpha'
	assert tc.declaration_visibility['helper'].is_pub
	assert tc.declaration_visibility['builtin.helper'].is_pub
	assert tc.declaration_visibility['secret'].module_name == 'builtin'
	assert !tc.declaration_visibility['secret'].is_pub
	assert tc.declaration_visibility['builtin.secret'].module_name == 'builtin'
	assert tc.cur_module == 'original'
	assert tc.cur_file == 'original.v'
	assert tc.file_modules.len == 0
}

fn test_checker_type_promotion_survives_batch_arena_release() {
	$if prealloc {
		for compatibility in [false, true] {
			a := flat.FlatAst.new()
			mut tc := TypeChecker.new(&a)
			if compatibility { tc.type_interner = unsafe { nil } }
			scope := unsafe { prealloc_scope_begin() }
			borrowed := Type(FnType{
				params:      [FnParam{ typ: &Type(Struct{ name_id: flat.source_type_id('ScopedItem'.clone()) }), is_mut: true }]
				return_type: &Type(Array{ elem_type: &Type(string_) })
			})
			unsafe { prealloc_scope_leave(scope) }
			first := tc.promote_check_type(borrowed)
			second := tc.promote_check_type(borrowed)
			if first is FnType && second is FnType {
				assert !unsafe { prealloc_scope_owns(scope, first.params.data) }
				if !compatibility {
					assert first.params.data == second.params.data
				}
			} else {
				assert false
			}
			unsafe { prealloc_scope_free_after(scope) }
			assert first.name() == 'fn(mut ScopedItem) []string'
			assert second.name() == first.name()
		}
	}
}

fn test_pass2_type_promotion_copies_nested_metadata_out_of_worker_arena() {
	$if prealloc {
		mut promotion := Pass2TypePromotion{}
		scope := unsafe { prealloc_scope_begin() }
		borrowed := Type(FnType{
			params:      [FnParam{
				typ:    &Type(ArrayFixed{
					elem_type: &Type(Unknown{ reason: 'worker type'.clone() })
					len:       5
					len_expr:  '5'.clone()
				})
				is_mut: true
			}]
			return_type: &Type(OptionType{ base_type: &Type(string_) })
		})
		unsafe { prealloc_scope_leave(scope) }
		owned := promotion.promote(scope, borrowed)
		again := promotion.promote(scope, borrowed)
		if owned is FnType && again is FnType {
			assert owned.params.data == again.params.data
			assert !unsafe { prealloc_scope_owns(scope, owned.params.data) }
			assert !unsafe { prealloc_scope_owns(scope, owned.return_type) }
			param := owned.params[0].typ
			if param is ArrayFixed {
				assert !unsafe { prealloc_scope_owns(scope, param.len_expr.str) }
				assert !unsafe { prealloc_scope_owns(scope, param.elem_type) }
			} else {
				assert false
			}
		} else {
			assert false
		}
		unsafe { prealloc_scope_free_after(scope) }
		assert semantic_types_equal(owned, again)
		if owned is FnType {
			assert owned.return_type.name() == '?string'
			param := owned.params[0].typ
			assert param is ArrayFixed
			assert param.len_expr == '5'
			assert param.elem_type is Unknown
			assert param.elem_type.reason == 'worker type'
		}
	}
}

fn test_pass2_type_promotion_distinguishes_equal_hashes() {
	mut promotion := Pass2TypePromotion{}
	immutable := Type(Channel{ elem_type: &Type(string_), is_mut: false })
	mutable := Type(Channel{ elem_type: &Type(string_), is_mut: true })
	assert semantic_type_hash(immutable) == semantic_type_hash(mutable)
	assert !semantic_types_equal(immutable, mutable)
	first := promotion.promote(unsafe { nil }, immutable)
	second := promotion.promote(unsafe { nil }, mutable)
	third := promotion.promote(unsafe { nil }, immutable)
	assert first is Channel
	assert !first.is_mut
	assert second is Channel
	assert second.is_mut
	assert third is Channel
	assert !third.is_mut
}

fn test_pass2_type_promotion_distinguishes_equal_hashes_in_worker_storage() {
	$if prealloc {
		mut promotion := Pass2TypePromotion{}
		scope := unsafe { prealloc_scope_begin() }
		child := new_type_reference(Type(string_))
		immutable := Type(Channel{ elem_type: child, is_mut: false })
		mutable := Type(Channel{ elem_type: child, is_mut: true })
		unsafe { prealloc_scope_leave(scope) }
		assert semantic_type_hash(immutable) == semantic_type_hash(mutable)
		assert !semantic_types_equal(immutable, mutable)
		first := promotion.promote(scope, immutable)
		second := promotion.promote(scope, mutable)
		third := promotion.promote(scope, immutable)
		again := promotion.promote(scope, immutable)
		assert first is Channel
		assert !first.is_mut
		assert second is Channel
		assert second.is_mut
		assert third is Channel
		assert !third.is_mut
		assert again is Channel
		assert voidptr(third.elem_type) == voidptr(again.elem_type)
		assert !type_refers_to_scope(scope, first)
		assert !type_refers_to_scope(scope, second)
		unsafe { prealloc_scope_free_after(scope) }
		assert first.elem_type is String
		assert second.elem_type is String
	}
}

fn test_parent_index_ranges_preserve_cross_range_edges_and_function_costs() {
	mut a := flat.FlatAst.new()
	a.add(.ident)
	for kind, children in {
		flat.NodeKind.paren:        [flat.NodeId(0), flat.NodeId(5)]
		flat.NodeKind.fn_decl:      [flat.NodeId(1)]
		flat.NodeKind.expr_stmt:    [flat.NodeId(0)]
		flat.NodeKind.comptime_for: [flat.NodeId(5)]
	} {
		start := a.begin_children()
		for child in children {
			a.add_child(child)
		}
		a.add_node(flat.Node{ kind: kind, children_start: start, children_count: children.len })
	}
	a.add(.ident)
	start := a.begin_children()
	a.add_child(flat.NodeId(5))
	a.add_node(flat.Node{ kind: .paren, children_start: start, children_count: 1 })
	a.add(.for_in_stmt)
	a.add_val(.struct_decl, 'Box@local@1')
	a.add(.goto_stmt)
	a.add(.fn_decl)
	mut serial := TypeChecker.new(&a)
	serial.building_v_fast = true
	serial.build_node_indexes(&a)
	mut split := TypeChecker.new(&a)
	split.building_v_fast = true
	split.init_node_indexes(&a)
	// Visit the later range first to exercise the replay of cross-range edges.
	later := split.fill_node_indexes_range(&a, 3, a.nodes.len, true)
	earlier := split.fill_node_indexes_range(&a, 0, 3, true)
	split.merge_node_index_chunk(earlier)
	split.merge_node_index_chunk(later)
	split.publish_parsed_parents(&a)
	assert split.parsed_parents == serial.parsed_parents
	assert a.parent(flat.NodeId(5)) == flat.NodeId(1)
	assert split.value_used_nodes == serial.value_used_nodes
	assert split.source_index.functions == serial.source_index.functions
	assert split.source_index.events == serial.source_index.events
	assert split.source_index.metadata == serial.source_index.metadata
	assert split.source_index.last_parents() == serial.source_index.last_parents()
	assert split.source_index.last_parents()[5] == 6
	assert split.preflight_node_ids == serial.preflight_node_ids
	assert split.synthetic_top_level_type_ids == serial.synthetic_top_level_type_ids
	assert split.has_goto_nodes == serial.has_goto_nodes
}

fn test_preflight_index_falls_back_after_ast_growth_or_invalidation() {
	mut a := flat.FlatAst.new()
	a.add(.ident)
	loop := a.add(.for_in_stmt)
	comptime_loop := a.add(.comptime_for)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	assert tc.preflight_nodes(.for_in_stmt) == [i32(loop)]
	assert tc.preflight_nodes(.comptime_for) == [i32(comptime_loop)]
	added := a.add(.comptime_for)
	assert tc.preflight_nodes(.comptime_for) == [i32(comptime_loop), i32(added)]
	tc.build_node_indexes(&a)
	a.nodes[int(loop)].kind = .comptime_for
	tc.node_indexes_trusted = false
	assert tc.preflight_nodes(.for_in_stmt).len == 0
	assert tc.preflight_nodes(.comptime_for) == [i32(loop), i32(comptime_loop), i32(added)]
}

fn test_fast_file_index_collects_translated_module_attribute() {
	old_no_file_idx := os.getenv_opt('V3_NO_FILE_IDX')
	os.unsetenv('V3_NO_FILE_IDX')
	defer {
		if value := old_no_file_idx {
			os.setenv('V3_NO_FILE_IDX', value, true)
		}
	}
	path := os.join_path(os.vtmp_dir(), 'v_translated_file_index_${os.getpid()}.v')
	os.write_file(path, '@[translated]\nmodule main\n\nfn main() {}\n') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert file_index_usable(a)

	mut tc := TypeChecker.new(a)
	tc.collect(a)
	assert tc.translated_files[path]
}

fn test_parent_metadata_replay_matches_full_scan() {
	fixture_dir := os.join_path(os.vtmp_dir(), 'v_parent_metadata_${os.getpid()}')
	defer { os.rmdir_all(fixture_dir) or {} }
	os.mkdir_all(os.join_path(fixture_dir, 'v_parent_headers')) or { panic(err) }
	os.mkdir_all(os.join_path(fixture_dir, 'v_parent_system')) or { panic(err) }
	path := os.join_path(fixture_dir, 'main.v')
	os.write_file(path, '@[translated]\nmodule main\nimport strings\n#flag -I @DIR/v_parent_headers -D FEATURE\n#flag -isystem "@DIR/v_parent_system" -Wall\n#flag -I @DIR/v_parent_headers\n@[inline]\nfn make_builder() { mut b := strings.new_builder(10) }\n') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut serial := TypeChecker.new(a)
	serial.init_node_indexes(a)
	serial.collect_node_indexes_metadata(a)
	mut split := TypeChecker.new(a)
	split.init_node_indexes(a)
	for part in 0 .. 3 {
		chunk := split.fill_node_indexes_range(a, a.nodes.len * part / 3, a.nodes.len * (part + 1) / 3, false)
		for idx in chunk.metadata_node_ids {
			split.collect_node_index_metadata(a, idx, a.node(flat.NodeId(idx)))
		}
	}
	assert split.declaration_attributes == serial.declaration_attributes
	assert split.translated_files == serial.translated_files
	assert split.translated_files[path]
	assert split.strings_builder_candidates == serial.strings_builder_candidates
	assert split.strings_builder_candidates.len == 1
	// The ordinary serial entry must preserve real directive operands/deduplication
	// and leave builder candidates attached to their enclosing function.
	mut indexed := TypeChecker.new(a)
	indexed.build_node_indexes(a)
	assert indexed.declaration_attributes == serial.declaration_attributes
	assert indexed.translated_files == serial.translated_files
	assert indexed.strings_builder_candidates == serial.strings_builder_candidates
	assert indexed.insert_include_dirs_by_file == serial.insert_include_dirs_by_file
	assert indexed.insert_include_dirs_by_file[path] == [
		os.real_path(os.join_path(os.dir(path), 'v_parent_headers')),
		os.real_path(os.join_path(os.dir(path), 'v_parent_system')),
	]
	mut fn_index := -1
	for idx, node in a.nodes {
		if node.kind == .fn_decl && node.value == 'make_builder' {
			fn_index = idx
			break
		}
	}
	assert fn_index >= 0
	indexed.build_file_declaration_indexes(a)
	assert indexed.strings_builder_bindings[strings_builder_binding_key(fn_index, 'b')]
	assert indexed.strings_builder_bindings.len == 1
}

fn test_checker_flag_include_dir_consumes_only_the_operand() {
	assert checker_flag_include_dir('-I @VMODROOT/include -D FEATURE') or { '' } == '@VMODROOT/include'
	assert checker_flag_include_dir('-isystem "system includes" -Wall') or { '' } == 'system includes'
	assert checker_flag_include_dir('-D FEATURE -Ijoined/include') or { '' } == 'joined/include'
}

fn test_parallel_checker_dependencies_are_private_and_merged() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	master_dependency, _ := tc.intern_symbol('main.master_dependency')
	worker_dependency, _ := tc.intern_symbol('main.worker_dependency')
	tc.direct_dependencies_by_fn[10] = [master_dependency]
	tc.visible_mutation_cache.rebind_results[1] = true

	mut worker := tc.fork_for_parallel_check()
	assert voidptr(worker.visible_mutation_cache) != voidptr(tc.visible_mutation_cache)
	assert 1 !in worker.visible_mutation_cache.rebind_results
	assert worker.direct_dependencies_by_fn.len == 0
	worker.direct_dependencies_by_fn[10] = [worker_dependency]
	worker.direct_dependencies_by_fn[20] = [master_dependency]
	assert tc.direct_dependencies_by_fn[10] == [master_dependency]
	assert 20 !in tc.direct_dependencies_by_fn

	tc.merge_parallel_check_worker(worker)
	assert tc.direct_dependencies_by_fn[10] == [master_dependency, worker_dependency]
	assert tc.direct_dependencies_by_fn[20] == [master_dependency]
	worker.free_parallel_check_worker_cache()

	mut transform_worker := tc.fork_for_parallel_transform(&a)
	assert isnil(transform_worker.visible_mutation_cache)
	assert transform_worker.direct_dependencies_by_fn.len == 0
	transform_worker.share_direct_dependencies_from(&tc)
	assert transform_worker.direct_dependencies_by_fn[10] == [master_dependency, worker_dependency]
	assert transform_worker.symbol_name(master_dependency) == 'main.master_dependency'
	transform_worker.free_parallel_transform_caches()
}

fn test_nested_parallel_checker_merge_keeps_out_of_range_caches_sparse() {
	mut a := flat.FlatAst.new()
	for _ in 0 .. 4 {
		a.add(.ident)
	}
	mut tc := TypeChecker.new(&a)
	tc.extend_node_caches(a.nodes.len)
	tc.parallel_check_sparse = true
	mut worker := tc.fork_for_parallel_check()
	worker.sparse_resolved_calls[2] = flat.source_type_id('main.answer')
	worker.sparse_resolved_fn_values[2] = 'main.callback'
	worker.sparse_statement_nodes[2] = true
	worker.sparse_expr_type_values[2] = Type(bool_)

	tc.merge_parallel_check_worker_scoped(worker, true)
	assert flat.source_type_name(tc.sparse_resolved_calls[2]) == 'main.answer'
	assert tc.sparse_resolved_fn_values[2] == 'main.callback'
	assert tc.sparse_statement_nodes[2]
	if typ := tc.sparse_expr_type_values[2] {
		assert typ is Primitive
	} else {
		assert false
	}
	assert !tc.resolved_call_set[2]
	assert !tc.statement_nodes[2]
	assert !tc.expr_type_set[2]

	tc.parallel_check_sparse = false
	tc.merge_own_sparse_caches()
	assert flat.source_type_name(tc.resolved_calls[2]) == 'main.answer'
	assert tc.resolved_fn_value_name(2)? == 'main.callback'
	assert tc.statement_nodes[2]
	assert tc.expr_type_values[2] is Primitive
	worker.free_parallel_check_worker_cache()
}

fn test_scoped_checker_merge_deep_clones_diagnostic_details() {
	$if prealloc {
		a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		scope := unsafe { prealloc_scope_begin() }
		mut worker := tc.fork_for_parallel_check()
		worker.notices << TypeError{
			msg:     'scoped notice'.clone()
			details: ['scoped detail'.clone()]
		}
		unsafe { prealloc_scope_leave(scope) }
		tc.merge_parallel_check_worker_scoped(worker, true)
		unsafe { prealloc_scope_free_after(scope) }

		assert tc.notices.len == 1
		assert tc.notices[0].msg == 'scoped notice'
		assert tc.notices[0].details == ['scoped detail']
	}
}

fn test_parallel_interface_indexes_outlive_worker_scopes() {
	if checker_serial_only() {
		return
	}
	mut source := strings.new_builder(16_000)
	source.writeln('module main')
	mut expected := map[string][]string{}
	// Exceed the parallel interface-index threshold with distinct method
	// requirements, so each index has its own concrete implementers.
	for i in 0 .. 16 {
		iface := 'Contract${i}'
		source.writeln('interface ${iface} { value_${i}() int }')
		mut names := []string{}
		for j in 0 .. 4 {
			name := 'Item${i}_${j}'
			names << name
			source.writeln('struct ${name} {}')
			source.writeln('fn (item ${name}) value_${i}() int { return ${j} }')
		}
		// The receiver prefilter must retain promoted methods too.
		names << 'Wrapped${i}'
		source.writeln('struct Wrapped${i} { Item${i}_0 }')
		expected[iface] = names
		// A same-named method with the wrong return type must stay excluded.
		source.writeln('struct Rejected${i} {}')
		source.writeln('fn (item Rejected${i}) value_${i}() string { return "wrong" }')
	}
	path := os.join_path(os.vtmp_dir(), 'v_parallel_interface_scopes_${os.getpid()}.v')
	os.write_file(path, source.str()) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	assert tc.errors.len == 0, tc.errors.str()
	tc.prepare_interface_requirement_indexes()
	mut names := tc.interface_names.keys().map(flat.source_type_name(it))
	names.sort()
	assert names.len == expected.len
	mut expected_ids := map[string]map[u32]int{}
	for iface in names {
		assert flat.TypeTextList{ ids: tc.interface_impl_names(flat.source_type_id(iface)) }.names() == expected[iface], iface
		expected_ids[iface] = tc.interface_type_ids(flat.source_type_id(iface))
	}
	expected_signature := tc.interface_impl_set_signature()
	a.ensure_workers(2)
	defer { a.close_workers() }
	mut retained := map[string][]string{}
	for round in 0 .. 4 {
		// This call releases each worker's scratch arena before returning. Later
		// rounds allocate another set of indexes while the first snapshot stays live.
		opened := round == 0 && tc.begin_interface_impl_queries()
		caller_memo := tc.interface_impl_memo
		assert tc.prepare_interface_impl_indexes_parallel(flat.TypeTextList.from_names(names).ids)
		assert tc.interface_impl_memo == caller_memo
		tc.end_interface_impl_queries(opened)
		assert isnil(tc.interface_impl_memo)
		for iface in names {
			prepared := flat.TypeTextList{
				ids: tc.pre_transform_interface_impl_names(flat.source_type_id(iface)) or {
					panic('missing prepared interface index for ${iface}')
				}
			}.names()
			assert prepared == expected[iface], '${iface}: ${prepared}'
			if iface !in retained {
				retained[iface] = prepared
			}
			assert retained[iface] == expected[iface], iface
		}
		tc.freeze_pre_transform_interface_impl_names()
		assert tc.interface_impl_set_signature() == expected_signature
		for iface in names {
			assert tc.interface_type_ids(flat.source_type_id(iface)) == expected_ids[iface], iface
		}
	}
}

fn test_parent_index_keeps_the_first_parent_and_indexes_appended_nodes() {
	mut a := flat.FlatAst.new()
	child := a.add_val(.ident, 'child')
	first_children := a.begin_children()
	a.add_child(child)
	first_parent := a.add_node(flat.Node{
		kind:           .paren
		children_start: first_children
		children_count: 1
	})
	second_children := a.begin_children()
	a.add_child(child)
	a.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: second_children
		children_count: 1
	})

	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	assert tc.direct_parent_id(child) == first_parent
	assert tc.direct_parent_id(first_parent) == flat.empty_node
	tc.invalidate_node_indexes()
	assert tc.reuse_node_indexes_for_unchanged_ast(&a)
	assert tc.direct_parent_id(child) == first_parent

	appended_child := a.add_val(.ident, 'appended')
	appended_children := a.begin_children()
	a.add_child(appended_child)
	appended_parent := a.add_node(flat.Node{
		kind:           .paren
		children_start: appended_children
		children_count: 1
	})
	assert !tc.reuse_node_indexes_for_unchanged_ast(&a)
	assert tc.direct_parent_id(appended_child) == appended_parent
	assert tc.direct_parent_id(child) == first_parent
	// Lexical narrowing keeps to the nodes of the checked tree.
	assert tc.parsed_parent_id(appended_child) == flat.empty_node
}

fn test_parent_of_a_node_that_its_parent_dropped_waits_for_the_next_index() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)

	shared_child := a.add_val(.ident, 'shared')
	replacement := a.add_val(.ident, 'replacement')
	first_children := a.begin_children()
	a.add_child(shared_child)
	first_parent := a.add_node(flat.Node{
		kind:           .paren
		children_start: first_children
		children_count: 1
	})
	second_children := a.begin_children()
	a.add_child(shared_child)
	second_parent := a.add_node(flat.Node{
		kind:           .expr_stmt
		children_start: second_children
		children_count: 1
	})
	assert tc.direct_parent_id(shared_child) == first_parent

	a.set_child_slot(first_parent, first_children, replacement)
	assert tc.direct_parent_id(replacement) == first_parent
	assert tc.direct_parent_id(shared_child) == flat.empty_node
	a.reset_parents()
	assert tc.direct_parent_id(shared_child) == second_parent
	assert tc.direct_parent_id(replacement) == first_parent
}

fn test_parent_index_follows_replaced_and_wrapped_nodes() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	child := a.add_val(.ident, 'value')
	assert tc.direct_parent_id(child) == flat.empty_node
	start := a.begin_children()
	a.add_child(child)
	first := a.add_node(flat.Node{ kind: .paren, children_start: start, children_count: 1 })
	assert tc.direct_parent_id(child) == first
	// `value` becomes `(value)` inside `first`.
	wrap_start := a.begin_children()
	a.add_child(child)
	wrapper := a.add_node(flat.Node{ kind: .paren, children_start: wrap_start, children_count: 1 })
	a.set_child_slot(first, start, wrapper)
	assert tc.direct_parent_id(wrapper) == first
	assert tc.direct_parent_id(child) == wrapper
	a.set_node(first, flat.Node{ kind: .paren })
	assert tc.direct_parent_id(wrapper) == flat.empty_node
	assert tc.direct_parent_id(flat.empty_node) == flat.empty_node
}

fn test_parent_lookups_of_appended_nodes_do_not_allocate_per_ast_node() {
	$if gcboehm ? {
		mut a := flat.FlatAst.new()
		for _ in 0 .. 8192 {
			a.add_node(flat.Node{ kind: .int_literal, value: '0', typ: flat.source_type_int })
		}
		mut tc := TypeChecker.new(&a)
		tc.build_node_indexes(&a)
		generated := a.add_node(flat.Node{ kind: .int_literal, value: '1', typ: flat.source_type_int })
		before := gc_heap_usage().total_bytes
		for _ in 0 .. 16 {
			assert tc.direct_parent_id(generated) == flat.empty_node
			assert tc.enclosing_infix_type_for_or_expr(generated) == none
			assert !tc.expr_is_standalone_statement(generated)
		}
		allocated := gc_heap_usage().total_bytes - before
		assert allocated < 1024 * 1024, 'parent lookups allocated ${allocated} bytes'
		first_children := a.begin_children()
		a.add_child(generated)
		a.add_child(flat.NodeId(0))
		first := a.add_node(flat.Node{
			kind:           .infix
			op:             .plus
			typ:            flat.source_type_int
			children_start: first_children
			children_count: 2
		})
		second_children := a.begin_children()
		a.add_child(generated)
		second := a.add_node(flat.Node{
			kind:           .paren
			children_start: second_children
			children_count: 1
		})
		assert tc.direct_parent_id(generated) == first
		infix_type := tc.enclosing_infix_type_for_or_expr(generated) or {
			assert false, 'missing generated infix parent type'
			return
		}
		assert infix_type == Type(int_)
		a.set_node(first, flat.Node{ kind: .infix, op: .plus, typ: flat.source_type_int })
		a.reset_parents()
		assert tc.direct_parent_id(generated) == second
		assert tc.enclosing_infix_type_for_or_expr(generated) == none
		statement_children := a.begin_children()
		a.add_child(second)
		a.add_node(flat.Node{
			kind:           .expr_stmt
			children_start: statement_children
			children_count: 1
		})
		assert tc.expr_is_standalone_statement(generated)
	}
}

fn test_generated_fn_params_update_method_suffix_index() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	params := [Type(int_)]
	tc.register_generated_fn_param_types('widgets.Box.open', params)

	assert tc.fn_param_types_for_name('Box.open') == params
	assert tc.fn_param_types_for_name('open') == params
	missing := 'unknown_receiver_suffix.unknown_method'
	assert tc.receiver_method_suffix(missing) == none
	assert !tc.has_receiver_method_suffix(missing)
	assert flat.source_type_existing_id(missing) == none

	tc.register_generated_fn_param_types('other.Door.open', [Type(string_)])
	assert tc.fn_param_types_for_name('open').len == 0
	assert tc.fn_param_types_for_name('Box.open') == params

	tc.fn_param_types.delete('other.Door.open')
	tc.rebuild_fn_param_suffix_index()
	assert tc.fn_param_types_for_name('open') == params
}

fn test_generic_receiver_pattern_index_survives_rebuild_and_worker_fork() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	structured_key := 'Box[[]T].flatten'
	tc.fn_ret_types[structured_key] = Type(int_)
	tc.register_generated_fn_param_types(structured_key, []Type{})
	for i in 0 .. 256 {
		tc.fn_ret_types['irrelevant_${i}'] = Type(int_)
	}

	matched := tc.generic_receiver_method_pattern_match(flat.source_type_id('Box'), flat.TypeTextList.from_names(['[]int']).ids, 'flatten') or {
		assert false
		return
	}
	assert matched.key == structured_key
	assert matched.params == generic_param_ids(['T'])
	assert matched.args_text() == ['int']

	tc.rebuild_fn_param_suffix_index()
	assert tc.generic_receiver_method_index['flatten'] == [structured_key]
	worker := tc.fork_for_parallel_check()
	assert worker.generic_receiver_method_index['flatten'] == [structured_key]
}

fn test_enclosing_generic_param_uses_the_owning_top_level_declaration() {
	mut a := flat.FlatAst.new()
	generic_child := a.add_val(.ident, 'T')
	generic_children := a.begin_children()
	a.add_child(generic_child)
	mut generic_fn := flat.Node{
		kind:           .fn_decl
		children_start: generic_children
		children_count: 1
	}
	generic_fn.set_generic_params(['T'])
	generic_fn_id := a.add_node(generic_fn)

	unrelated_child := a.add_val(.ident, 'T')
	unrelated_children := a.begin_children()
	a.add_child(unrelated_child)
	unrelated_fn_id := a.add_node(flat.Node{
		kind:           .fn_decl
		children_start: unrelated_children
		children_count: 1
	})

	mut tc := TypeChecker.new(&a)
	tc.top_level_idx = [i32(generic_fn_id), i32(unrelated_fn_id)]
	tc.build_enclosing_generic_param_index(&a)
	assert tc.node_has_enclosing_generic_param(generic_child, 'T')
	assert !tc.node_has_enclosing_generic_param(unrelated_child, 'T')
}

fn test_parallel_checker_preserves_all_dependency_edges() {
	old_vjobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer {
		if value := old_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	mut source := strings.new_builder(64_000)
	source.writeln('module main')
	for i in 0 .. 320 {
		source.writeln('fn dependency_${i}() int { return ${i} }')
		source.writeln('fn caller_${i}(flag bool) int { value := if flag { dependency_${i}() } else { ${i} }; return value }')
	}
	source.writeln('fn main() { println(caller_0(true)) }')
	path := os.join_path(os.vtmp_dir(), 'v_parallel_checker_dependencies_${os.getpid()}.v')
	os.write_file(path, source.str()) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.building_v_fast = true
	tc.enable_scoped_parallel_workers()
	tc.collect(a)
	assert tc.check_semantics_opt(true)
	assert tc.errors.len == 0, tc.errors.str()

	mut caller_ids := map[string]int{}
	for i, node in a.nodes {
		if node.kind == .fn_decl && node.value.starts_with('caller_') {
			caller_ids[node.value] = i
		}
	}
	for i in 0 .. 320 {
		dependencies := tc.direct_dependencies(caller_ids['caller_${i}'])
		assert dependencies.any(it == 'dependency_${i}' || it.ends_with('.dependency_${i}')), 'caller_${i}: ${dependencies}'
	}
}

fn assert_preflight_error_keeps_function_semantics(name string, source string, initial_error string, collection_error bool) {
	for want_parallel in [false, true] {
		path := os.join_path(os.vtmp_dir(), 'v_preflight_continuation_${name}_${want_parallel}_${os.getpid()}.v')
		os.write_file(path, source) or { panic(err) }
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.collect(a)
		if collection_error {
			assert tc.errors.any(it.msg.contains(initial_error)), tc.errors.str()
		}
		tc.diagnose_unknown_calls = true
		tc.check_semantics_opt(want_parallel)
		assert tc.errors.any(it.msg.contains(initial_error)), tc.errors.str()
		assert tc.errors.filter(it.msg.contains(initial_error)).len == 1, tc.errors.str()
		assert tc.errors.any(it.msg.contains('unknown function') && it.msg.contains('unknown_call')), tc.errors.str()

		os.rm(path) or {}
	}
}

fn test_preflight_errors_do_not_skip_function_semantics() {
	assert_preflight_error_keeps_function_semantics('collection_error', 'type Recursive = []Recursive\n\nfn main() {\n\tunknown_call()\n}\n', 'recursive declarations of aliases', true)
	assert_preflight_error_keeps_function_semantics('for_in_const_conflict', 'const item = 1\n\nfn report_other_error() {\n\tunknown_call()\n}\n\nfn main() {\n\tfor item in [1, 2] {}\n}\n', 'duplicate of a const name `item`', false)
}

fn test_disabled_resolution_views_reuse_warm_composite_type_parse_cache() {
	$if gcboehm ? {
		for fast_recent in [false, true] {
			a := flat.FlatAst.new()
			mut tc := TypeChecker.new(&a)
			tc.type_cache.parse_enabled = true
			tc.fast_parse_recent = fast_recent
			tc.disable_resolution_type_view_cache()
			tc.cur_file = 'items.v'
			tc.cur_module = 'items'
			tc.fn_context.generic_params = generic_param_ids(['T'])
			tc.resolution_type_mode = true
			tc.structs[flat.source_type_id('items.Item')] = []StructField{}
			assert tc.parse_resolution_type(flat.source_type_id('[]Item')).name() == '[]items.Item'
			before := gc_heap_usage().total_bytes
			for _ in 0 .. 128 {
				assert tc.parse_resolution_type(flat.source_type_id('[]Item')).name() == '[]items.Item'
			}
			allocated := gc_heap_usage().total_bytes - before
			assert allocated < 1024 * 1024, 'warm resolution calls allocated ${allocated} bytes'
			assert isnil(tc.resolution_type_views)
		}
	}
}

fn test_disabled_resolution_views_keep_file_context_and_recursive_aliases() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_cache.parse_enabled = true
	tc.disable_resolution_type_view_cache()
	tc.cur_module = 'main'
	tc.cur_file = 'one.v'
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.register_file_import('dep', 'one')
	assert tc.parse_resolution_type(flat.source_type_id('[]dep.Item')).name() == '[]one.Item'
	tc.cur_file = 'two.v'
	tc.register_file_import('dep', 'two')
	assert tc.parse_resolution_type(flat.source_type_id('[]dep.Item')).name() == '[]two.Item'
	tc.fn_context.generic_params = generic_param_ids(['Item'])
	tc.resolution_type_mode = true
	assert tc.parse_resolution_type(flat.source_type_id('[]dep.Item')).name() == '[]two.Item'
	tc.cur_file = 'one.v'
	assert tc.parse_resolution_type(flat.source_type_id('[]dep.Item')).name() == '[]one.Item'
	assert tc.cur_module == 'main'
	assert tc.fn_context.generic_params == generic_param_ids(['Item'])
	assert tc.resolution_type_mode

	tc.type_aliases.set_id(flat.source_type_id('Handlers'), flat.source_type_id('map[string]fn (Handlers) int'))
	warm := tc.parse_resolution_type(flat.source_type_id('Handlers'))
	assert warm is Alias
	assert (warm as Alias).base_type is Map
	// A recursive edge must remain symbolic even after the complete alias was cached.
	tc.type_cache.alias_parse_stack << flat.source_type_id('Handlers')
	recursive := tc.parse_resolution_type(flat.source_type_id('Handlers'))
	tc.type_cache.alias_parse_stack.delete_last()
	assert recursive is Alias
	assert (recursive as Alias).base_type is Unknown
	assert tc.parse_resolution_type(flat.source_type_id('Handlers')) == Type(warm)
	assert isnil(tc.resolution_type_views)
}

fn test_parsed_parents_survive_wrapping_a_node_in_place() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	start := a.begin_children()
	a.add_child(value)
	statement := a.add_node(flat.Node{ kind: .expr_stmt, children_start: start, children_count: 1 })
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	// Transform wraps `value` as `(value)` inside the statement.
	wrap_start := a.begin_children()
	a.add_child(value)
	wrapper := a.add_node(flat.Node{ kind: .paren, children_start: wrap_start, children_count: 1 })
	a.set_child_slot(statement, start, wrapper)
	assert tc.direct_parent_id(value) == wrapper
	// Lexical narrowing still walks the tree that was checked.
	assert tc.parsed_parent_id(value) == statement
}

fn test_source_work_lifetime_and_costs() {
	mut a := flat.FlatAst.new()
	a.add(.module_decl)
	a.add(.call)
	a.add(.fn_decl)
	a.add(.param)
	a.add_val(.struct_init, 'struct')
	a.add(.fn_decl)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	if _ := tc.source_work(&a) {
		assert false
	}
	tc.building_v_fast = true
	tc.build_node_indexes(&a)
	work := tc.source_work(&a) or { panic('missing source work') }
	assert work.has_anonymous
	assert work.functions == [FunctionCost{2, 10, 9}, FunctionCost{5, 3, 10}]
	assert work.events == [i32(0), 2, 5]
	assert work.metadata == [i32(2), 3, 5]
	mut cursor := FunctionCostCursor{}
	assert cursor.at(work.functions, 4).check == 0
	assert cursor.at(work.functions, 5).transform == 10
	a.set_node(flat.NodeId(1), flat.Node{ kind: .ident })
	if _ := tc.source_work(&a) {
		assert false
	}
	tc.build_node_indexes(&a)
	tc.invalidate_node_indexes()
	if _ := tc.source_work(&a) {
		assert false
	}
	tc.build_node_indexes(&a)
	a.add(.ident)
	if _ := tc.source_work(&a) {
		assert false
	}
}

// A diagnostics server lowers parallel_check_min_items so that the pool checks
// the bodies of a small program too; the diagnostics are those of one thread.

const small_program = 'module main

fn double(x int) int {
	return x * 2
}

fn label(x int) string {
	return double(x)
}

fn total(xs []int) int {
	mut sum := 0
	for x in xs {
		sum += double(x)
	}
	return sum
}

fn main() {
	println(label(total([1, 2, 3])))
}
'

// larger_program repeats the functions of small_program `copies` times, under
// names of their own: enough work for several workers of the pool.
fn larger_program(copies int) string {
	mut source := small_program
	for i in 0 .. copies {
		for name in ['double', 'label', 'total'] {
			body := small_program.all_after('fn ${name}(').all_before('\n}\n')
			source += '\nfn ${name}_${i}(${body.replace('double(', 'double_${i}(')}\n}\n'
		}
	}
	return source
}

fn check_small_program(min_items int) !(bool, []string) {
	return check_program(small_program, min_items)
}

fn check_program(source string, min_items int) !(bool, []string) {
	old_vjobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer {
		if value := old_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	root := os.join_path(os.vtmp_dir(), 'v3 parallel min items ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, source)!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files([path])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.diagnose_unknown_calls = true
	tc.parallel_check_min_items = min_items
	was_parallel := tc.check_semantics_opt(true)
	return was_parallel, tc.errors.map(it.msg)
}

fn test_a_small_program_is_checked_on_one_thread_by_default() {
	was_parallel, errors := check_small_program(min_parallel_check_items)!
	assert !was_parallel
	assert errors.any(it.contains('return')), errors.str()
}

fn test_a_lower_minimum_checks_a_program_on_the_pool_with_the_same_errors() {
	source := larger_program(40)
	_, serial_errors := check_program(source, min_parallel_check_items)!
	was_parallel, errors := check_program(source, 2)!
	assert was_parallel
	assert errors == serial_errors
}

fn test_a_program_with_little_work_is_checked_on_one_thread_even_with_a_lower_minimum() {
	was_parallel, errors := check_small_program(2)!
	assert !was_parallel
	assert errors.any(it.contains('return')), errors.str()
}

fn test_the_jobs_of_a_parallel_check_are_bounded_by_its_work() {
	items := []CheckWorkItem{len: 10, init: CheckWorkItem{
		cost: 50
	}}
	// 500 pays for one worker.
	assert parallel_check_jobs_for_cost(8, items) == 1
	assert parallel_check_jobs_for_cost(8, []CheckWorkItem{len: 10, init: CheckWorkItem{
		cost: 256
	}}) == 8
	assert parallel_check_jobs_for_cost(4, []CheckWorkItem{len: 3, init: CheckWorkItem{
		cost: 256
	}}) == 3
	assert parallel_check_jobs_for_cost(8, []CheckWorkItem{}) == 1
}

fn lexical_parent_cache_children(mut a flat.FlatAst, kind flat.NodeKind, children []flat.NodeId) flat.NodeId {
	start := a.begin_children()
	for child in children {
		a.add_child(child)
	}
	return a.add_node(flat.Node{
		kind:           kind
		children_start: start
		children_count: children.len
	})
}

fn lexical_parent_cache_condition(mut a flat.FlatAst, name string, pattern string) flat.NodeId {
	subject := a.add_val(.ident, name)
	start := a.begin_children()
	a.add_child(subject)
	return a.add_node(flat.Node{
		kind:           .is_expr
		value:          pattern
		children_start: start
		children_count: 1
	})
}

fn test_lexical_parent_cache_preserves_empty_checker_and_invalid_id_handling() {
	mut tc := TypeChecker{}
	tc.expr_type_set = [true]
	tc.invalidate_checked_expr_type(-1)
	assert tc.expr_type_set[0]
	tc.invalidate_checked_expr_type(0)
	assert !tc.expr_type_set[0]
	parent, child, depth := tc.lexical_parent_link(flat.empty_node)
	assert parent == flat.empty_node
	assert child == flat.empty_node
	assert depth == 1
	assert isnil(tc.lexical_parent_memo)
}

fn test_lexical_parent_cache_preserves_if_else_and_for_branch_children() {
	mut a := flat.FlatAst.new()
	then_value := a.add_val(.ident, 'value')
	else_value := a.add_val(.ident, 'value')
	loop_value := a.add_val(.ident, 'value')
	negated_else_value := a.add_val(.ident, 'value')
	mut nested := then_value
	// If narrowing is not subject to the match walk's 64-parent limit.
	for _ in 0 .. 80 {
		nested = lexical_parent_cache_children(mut a, .paren, [nested])
	}
	then_body := lexical_parent_cache_children(mut a, .block, [nested])
	else_body := lexical_parent_cache_children(mut a, .block, [else_value])
	cond := lexical_parent_cache_condition(mut a, 'value', 'int')
	if_node := lexical_parent_cache_children(mut a, .if_expr, [cond, then_body, else_body])
	loop_condition := lexical_parent_cache_condition(mut a, 'value', 'string')
	init := a.add(.empty)
	post := a.add(.empty)
	loop_body := lexical_parent_cache_children(mut a, .block, [loop_value])
	loop := lexical_parent_cache_children(mut a, .for_stmt, [init, loop_condition, post, loop_body])
	negated_condition := lexical_parent_cache_condition(mut a, 'value', 'int')
	negation := lexical_parent_cache_children(mut a, .prefix, [negated_condition])
	a.nodes[int(negation)].op = .not
	negated_then := a.add(.block)
	negated_else := lexical_parent_cache_children(mut a, .block, [negated_else_value])
	negated_if := lexical_parent_cache_children(mut a, .if_expr, [negation, negated_then, negated_else])
	outer_body := lexical_parent_cache_children(mut a, .block, [if_node, loop, negated_if])
	lexical_parent_cache_children(mut a, .fn_decl, [outer_body])
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	for cached in [true, true, false, true] {
		tc.cache_lexical_parents = cached
		assert tc.lexical_smartcast_type_in_parents(then_value, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(else_value, 'value', false) == none
		assert tc.lexical_smartcast_type_in_parents(negated_else_value, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(loop_value, 'value', false)? == Type(String{})
		assert tc.lexical_smartcast_type_in_parents(then_value, 'value', true) == none
	}
	parent, child, depth := tc.lexical_parent_link(then_value)
	assert parent == if_node
	assert child == then_body
	assert depth == 82
}

fn test_lexical_parent_cache_rechecks_condition_and_preceding_writes() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	lhs := a.add_val(.ident, 'value')
	rhs := a.add_val(.int_literal, '1')
	write := lexical_parent_cache_children(mut a, .block, [lhs, rhs])
	body := lexical_parent_cache_children(mut a, .block, [write, value])
	cond := lexical_parent_cache_condition(mut a, 'value', 'int')
	if_node := lexical_parent_cache_children(mut a, .if_expr, [cond, body])
	lexical_parent_cache_children(mut a, .fn_decl, [if_node])
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false)? == Type(int_)
	// Neither the type result nor write analysis is stored in the topology memo.
	a.nodes[int(cond)].value = 'string'
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false)? == Type(String{})
	a.nodes[int(write)].kind = .assign
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false) == none
	tc.cache_lexical_parents = false
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false) == none
	// Rewriting an ordinary ancestor into a function boundary invalidates links,
	// even when no body-local resolve memo was armed.
	a.nodes[int(write)].kind = .block
	tc.cache_lexical_parents = true
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false)? == Type(String{})
	a.nodes[int(body)].kind = .fn_literal
	tc.invalidate_checked_expr_type(int(body))
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false) == none
}

fn test_lexical_parent_cache_forks_own_slots_and_phase_resets_drop_storage() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	parent := lexical_parent_cache_children(mut a, .fn_literal, [value])
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	linked, _, _ := tc.lexical_parent_link(value)
	assert linked == parent
	mut forked := tc.fork_program_view(&a, map[int][]SymbolId{})
	assert isnil(forked.lexical_parent_memo)
	fork_parent, _, _ := forked.lexical_parent_link(value)
	assert fork_parent == parent
	assert voidptr(forked.lexical_parent_memo) != voidptr(tc.lexical_parent_memo)
	fork_generation := forked.lexical_parent_memo.generation
	tc.invalidate_lexical_parent_memo()
	assert forked.lexical_parent_memo.generation == fork_generation
	tc.set_fresh_type_cache(true)
	assert isnil(tc.lexical_parent_memo)
	tc.lexical_parent_link(value)
	tc.reset_body_resolve_memo()
	assert isnil(tc.lexical_parent_memo)
	forked.set_fresh_type_cache_based_on(&tc, true)
	assert isnil(forked.lexical_parent_memo)
}

fn test_loop_narrowing_resolves_assignment_rhs_before_its_write() {
	mut a := flat.FlatAst.new()
	before := a.add_val(.ident, 'value')
	lhs := a.add_val(.ident, 'value')
	rhs_value := a.add_val(.ident, 'value')
	one := a.add_val(.int_literal, '1')
	rhs := lexical_parent_cache_children(mut a, .infix, [rhs_value, one])
	a.nodes[int(rhs)].op = .plus
	write := lexical_parent_cache_children(mut a, .assign, [lhs, rhs])
	a.nodes[int(write)].op = .assign
	after_int := a.add_val(.ident, 'value')
	other_lhs := a.add_val(.ident, 'value')
	other_rhs := a.add_val(.string_literal, 'changed')
	other_write := lexical_parent_cache_children(mut a, .assign, [other_lhs, other_rhs])
	a.nodes[int(other_write)].op = .assign
	after_string := a.add_val(.ident, 'value')
	nested := lexical_parent_cache_children(mut a, .block, [other_write, after_string])
	cond := lexical_parent_cache_condition(mut a, 'value', 'int')
	init := a.add(.empty)
	post := a.add(.empty)
	loop := lexical_parent_cache_children(mut a, .for_stmt, [init, cond, post, before, write,
		after_int, nested])
	lexical_parent_cache_children(mut a, .fn_decl, [loop])
	for cached in [false, true] {
		mut tc := TypeChecker.new(&a)
		tc.cache_lexical_parents = cached
		tc.build_node_indexes(&a)
		tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
		sum := Type(SumType{ name_id: flat.source_type_id('Value') })
		tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', sum)
		tc.remember_expr_type(lhs, sum)
		tc.remember_expr_type(other_lhs, sum)
		assert tc.lexical_smartcast_type_in_parents(before, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(rhs_value, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(after_int, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(after_string, 'value', false) == none
	}
}

fn test_lexical_parent_cache_matches_uncached_reachability_and_diagnostics() {
	path := os.join_path(os.vtmp_dir(), 'v_lexical_parent_differential_${os.getpid()}.v')
	os.write_file(path, 'module main
struct First { value int }
struct Second { value string }
type Value = First | Second
fn (item First) leaf() int { return item.value }
fn inspect(value Value) int {
 if value is First {
  if true { return value.leaf() }
 } else { return 0 }
 return 1
}
fn loop(value Value) {
 for value is First { _ := value.leaf(); break }
}
fn main() {
 value := Value(First{})
 _ := inspect(value)
 loop(value)
 unknown_symbol()
}
')!
	defer { os.rm(path) or {} }
	mut expected_names := []string{}
	mut expected_errors := []TypeError{}
	for cached in [false, true, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.cache_lexical_parents = cached
		tc.diagnose_unknown_calls = true
		tc.diagnostic_files[path] = true
		tc.collect(a)
		tc.collect_selected_file_called_fns()
		mut actual_names := tc.selected_file_called_fns.keys()
		actual_names.sort()
		assert actual_names.len >= 3, actual_names.str()
		tc.check_semantics_opt(false)
		assert tc.errors.any(it.msg.contains('unknown function') && it.msg.contains('unknown_symbol')), tc.errors.str()
		if !cached {
			expected_names = actual_names.clone()
			expected_errors = tc.errors.clone()
		} else {
			assert actual_names == expected_names
			assert tc.errors == expected_errors
			assert !isnil(tc.lexical_parent_memo)
		}
	}
}

fn lexical_smartcast_cache_worker(tc &TypeChecker, start chan bool, idx int) {
	_ := <-start
	for _ in 0 .. 10000 {
		tc.remember_lexical_smartcast_miss(idx)
		assert tc.has_lexical_smartcast_miss(idx)
		_ = tc.has_lexical_smartcast_miss(1 - idx)
	}
}

fn test_lexical_smartcast_misses_support_concurrent_checker_views() {
	tc := &TypeChecker{
		lexical_smartcast_misses: []bool{len: 2}
	}
	assert !tc.has_lexical_smartcast_miss(0)
	assert !tc.has_lexical_smartcast_miss(2)
	start := chan bool{cap: 4}
	mut workers := []thread{}
	for i in 0 .. 4 {
		workers << spawn lexical_smartcast_cache_worker(tc, start, i % 2)
	}
	for _ in 0 .. 4 { start <- true }
	workers.wait()
	assert tc.has_lexical_smartcast_miss(0)
	assert tc.has_lexical_smartcast_miss(1)
}

fn check_contextual_enum_branch_exit(name string, body string) TypeChecker {
	path := os.join_path(os.vtmp_dir(), 'contextual_enum_branch_exit_${name}_${os.getpid()}.v')
	os.write_file(path, 'enum Choice { never auto always }
struct Args { mut: choice Choice }
fn choose(value string, mut args Args) ! {
${body}
}
fn main() {}
') or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	return tc
}

fn test_contextual_enum_match_skips_returning_branches() {
	for i, jump in ['return', 'return error("unrecognized")'] {
		tc := check_contextual_enum_branch_exit('match_${i}', 'args.choice = match value {
			"never" { .never }
			"always" { .always }
			else { ${jump} }
		}')
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_contextual_enum_if_skips_returning_branches() {
	for i, body in [
		'args.choice = if value == "never" { .never } else { return error("unrecognized") }',
		'args.choice = if value == "never" { return } else { .always }',
	] {
		tc := check_contextual_enum_branch_exit('if_${i}', body)
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_contextual_enum_loop_match_skips_break_and_continue() {
	for i, jump in ['break', 'continue'] {
		tc := check_contextual_enum_branch_exit('loop_${i}', 'for value.len > 0 {
			args.choice = match value {
				"always" { .always }
				else { ${jump} }
			}
			break
		}')
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_contextual_enum_match_still_checks_value_tails() {
	for i, tail in ['.missing', '"invalid"'] {
		tc := check_contextual_enum_branch_exit('invalid_${i}', 'args.choice = match value {
			"never" { .never }
			"always" { ${tail} }
			else { return }
		}')
		assert tc.errors.len > 0, 'case ${i}: ${tc.errors}'
		if i == 0 {
			assert tc.errors.any(it.msg.contains('unknown enum field')), tc.errors.str()
		}
	}
}

fn test_contextual_enum_match_still_checks_return_payloads() {
	tc := check_contextual_enum_branch_exit('invalid_return', 'args.choice = match value {
		"never" { .never }
		else { return "invalid" }
	}')
	assert tc.errors.any(it.kind == .return_mismatch), tc.errors.str()
}

fn match_parent_cache_wrap(mut a flat.FlatAst, kind flat.NodeKind, child flat.NodeId) flat.NodeId {
	start := a.begin_children()
	a.add_child(child)
	return a.add_node(flat.Node{
		kind:           kind
		children_start: start
		children_count: 1
	})
}

fn match_parent_cache_match(mut a flat.FlatAst, subject string, pattern string, body flat.NodeId) flat.NodeId {
	pattern_id := a.add_val(.ident, pattern)
	branch_start := a.begin_children()
	a.add_child(pattern_id)
	a.add_child(body)
	branch := a.add_node(flat.Node{
		kind:           .match_branch
		value:          '1'
		children_start: branch_start
		children_count: 2
	})
	subject_id := a.add_val(.ident, subject)
	start := a.begin_children()
	a.add_child(subject_id)
	a.add_child(branch)
	return a.add_node(flat.Node{
		kind:           .match_stmt
		children_start: start
		children_count: 2
	})
}

fn test_match_parent_cache_keeps_outer_matches_and_function_boundaries() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	inner_body := match_parent_cache_wrap(mut a, .block, value)
	inner := match_parent_cache_match(mut a, 'other', 'string', inner_body)
	closure_value := a.add_val(.ident, 'value')
	closure := match_parent_cache_wrap(mut a, .fn_literal, closure_value)
	body_start := a.begin_children()
	a.add_child(inner)
	a.add_child(closure)
	body := a.add_node(flat.Node{
		kind:           .block
		children_start: body_start
		children_count: 2
	})
	outer := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, outer)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.cur_scope.insert_id(flat.source_type_id('other'), 'other', Type(SumType{ name_id: flat.source_type_id('Value') }))
	for _ in 0 .. 3 {
		tc.arm_body_resolve_memo(0, a.nodes.len - 1)
		assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		assert tc.lexical_match_smartcast_type(closure_value) == none
		// Parent links work even outside a checked body, as in reachability
		// analysis. Disable only the topology memo for the reference walk.
		assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		tc.disarm_body_resolve_memo()
		tc.cache_lexical_parents = false
		assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		assert tc.lexical_match_smartcast_type(closure_value) == none
		tc.cache_lexical_parents = true
	}
}

fn test_match_parent_cache_resolves_types_after_a_cached_topology_miss() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	body := match_parent_cache_wrap(mut a, .block, value)
	match_node := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, match_node)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	assert tc.lexical_match_smartcast_type(value) == none
	// A miss in type resolution is not cached: declaration metadata can acquire
	// a variant while the parsed parent links remain unchanged.
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.type_cache.sum_variant_pattern_entries.clear()
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
}

fn test_match_parent_cache_preserves_the_64_parent_limit_for_shorter_suffixes() {
	for wrappers in [0, 60, 61, 62, 80] {
		mut a := flat.FlatAst.new()
		value := a.add_val(.ident, 'value')
		mut current := value
		mut suffix := value
		for i in 0 .. wrappers {
			current = match_parent_cache_wrap(mut a, .paren, current)
			if i == 19 {
				suffix = current
			}
		}
		body := match_parent_cache_wrap(mut a, .block, current)
		match_node := match_parent_cache_match(mut a, 'value', 'int', body)
		match_parent_cache_wrap(mut a, .fn_decl, match_node)
		mut tc := TypeChecker.new(&a)
		tc.build_node_indexes(&a)
		tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
		tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
		tc.arm_body_resolve_memo(0, a.nodes.len - 1)
		if wrappers <= 61 {
			assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		} else {
			assert tc.lexical_match_smartcast_type(value) == none
		}
		// A long query must preserve the exact distance for its shorter suffixes.
		assert tc.lexical_smartcast_type_in_parents(suffix, 'value', true)? == Type(int_)
		tc.disarm_body_resolve_memo()
		tc.cache_lexical_parents = false
		assert tc.lexical_smartcast_type_in_parents(suffix, 'value', true)? == Type(int_)
	}
}

fn test_match_parent_cache_revalidates_slot_collisions_and_parent_generations() {
	mut a := flat.FlatAst.new()
	first := a.add_val(.ident, 'value')
	first_parent := match_parent_cache_wrap(mut a, .fn_literal, first)
	for a.nodes.len < 2048 {
		a.add(.int_literal)
	}
	second := a.add_val(.ident, 'value')
	second_parent := match_parent_cache_wrap(mut a, .match_branch, second)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	for _ in 0 .. 3 {
		parent, child, depth := tc.lexical_parent_link(first)
		assert child == first
		assert parent == first_parent
		assert depth == 1
		other_parent, other_child, other_depth := tc.lexical_parent_link(second)
		assert other_child == second
		assert other_parent == second_parent
		assert other_depth == 1
	}
	a.nodes[int(first_parent)].kind = .paren
	new_parent := match_parent_cache_wrap(mut a, .fn_literal, first_parent)
	tc.build_node_indexes(&a)
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	parent, child, depth := tc.lexical_parent_link(first)
	assert child == first_parent
	assert parent == new_parent
	assert depth == 2
	// Reusing a long-lived checker after generation rollover must also discard
	// entries left by the first generation of the bounded cache.
	tc.lexical_parent_memo.generations[int(first) & 2047] = 1
	tc.lexical_parent_memo.parents[int(first) & 2047] = first_parent
	tc.lexical_parent_memo.generation = u32(0xffff_ffff)
	tc.invalidate_lexical_parent_memo()
	rolled_parent, rolled_child, rolled_depth := tc.lexical_parent_link(first)
	assert rolled_child == first_parent
	assert rolled_parent == new_parent
	assert rolled_depth == 2
}

fn test_match_parent_cache_refreshes_rewritten_ancestors_without_a_new_body() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	body := match_parent_cache_wrap(mut a, .block, value)
	match_node := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, match_node)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
	mut memo := tc.body_resolve_memo
	call_generation := memo.call_generation
	call_slot := int(value) & 2047
	memo.call_ids[call_slot] = int(value)
	memo.call_generations[call_slot] = call_generation
	memo.call_infos[call_slot] = CallInfo{ name: 'kept.call' }
	// Keep the same node ids and active body, but turn the intervening block
	// into a function boundary. Refreshing parent metadata invalidates all links.
	a.nodes[int(body)].kind = .fn_literal
	tc.refresh_node_indexes(&a)
	assert memo.call_generation == call_generation
	assert tc.lexical_match_smartcast_type(value) == none
	a.nodes[int(body)].kind = .block
	tc.invalidate_checked_expr_type(int(body))
	assert memo.call_generation == call_generation
	assert memo.call_generations[call_slot] == call_generation
	assert memo.call_infos[call_slot].name == 'kept.call'
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
	tc.disarm_body_resolve_memo()
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
}

fn test_match_parent_cache_rechecks_parents_added_by_prepared_collect() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	assert tc.lexical_match_smartcast_type(value) == none
	start := a.nodes.len
	body := match_parent_cache_wrap(mut a, .block, value)
	match_node := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, match_node)
	// The appended tree assigns a previously parentless node its first parent.
	// Keep the original body generation active, as a prepared client can do.
	tc.extend_node_indexes(&a, start)
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
	tc.disarm_body_resolve_memo()
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
}

fn test_sum_pattern_cache_keeps_file_imports_and_negative_results_separate() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.sum_types.set(flat.source_type_id('one.Choice'), ['one.Item'])
	tc.sum_types.set(flat.source_type_id('two.Choice'), ['two.Item'])
	tc.cur_module = 'main'
	tc.cur_file = 'one.v'
	tc.register_file_import('dep', 'one')
	tc.cur_file = 'two.v'
	tc.register_file_import('dep', 'two')
	sum_id := flat.source_type_id('dep.Choice')
	one_id := flat.source_type_id('one.Item')
	two_id := flat.source_type_id('two.Item')
	for _ in 0 .. 3 {
		tc.cur_file = 'one.v'
		assert tc.sum_variant_type_for_pattern(sum_id, one_id)? == one_id
		assert tc.sum_variant_type_for_pattern(sum_id, two_id) == none
		tc.cur_file = 'two.v'
		assert tc.sum_variant_type_for_pattern(sum_id, one_id) == none
		assert tc.sum_variant_type_for_pattern(sum_id, two_id)? == two_id
	}
}

fn test_sum_pattern_cache_keeps_module_resolution_separate_in_one_file() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.sum_types.set(flat.source_type_id('one.Choice'), ['one.Item'])
	tc.sum_types.set(flat.source_type_id('two.Choice'), ['two.Item'])
	tc.cur_file = 'shared.v'
	sum_id := flat.source_type_id('Choice')
	pattern_id := flat.source_type_id('Item')
	one_id := flat.source_type_id('one.Item')
	two_id := flat.source_type_id('two.Item')
	for _ in 0 .. 3 {
		tc.cur_module = 'one'
		assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == one_id
		tc.cur_module = 'two'
		assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == two_id
	}
}

fn test_sum_pattern_cache_reuses_many_file_and_module_contexts() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.sum_types.set(flat.source_type_id('one.Choice'), ['one.Item'])
	tc.sum_types.set(flat.source_type_id('two.Choice'), ['two.Item'])
	sum_id := flat.source_type_id('Choice')
	pattern_id := flat.source_type_id('dep.Item')
	one_id := flat.source_type_id('one.Item')
	two_id := flat.source_type_id('two.Item')
	for i in 0 .. 128 {
		tc.cur_file = 'part_${i}.v'
		tc.register_file_import('dep', if i % 2 == 0 { 'one' } else { 'two' })
	}
	// The same source pair resolves differently in every file/module combination.
	// Revisit contexts in reverse order, including cached negative results.
	for _ in 0 .. 3 {
		for i := 127; i >= 0; i-- {
			tc.cur_file = 'part_${i}.v'
			for module_name in ['one', 'two'] {
				tc.cur_module = module_name
				if i % 2 == 0 && module_name == 'one' {
					assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == one_id
				} else if i % 2 == 1 && module_name == 'two' {
					assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == two_id
				} else {
					assert tc.sum_variant_type_for_pattern(sum_id, pattern_id) == none
				}
			}
		}
	}
	// Resolution contexts are hashed, rather than accumulating in one pair's scan bucket.
	assert tc.type_cache.sum_variant_pattern_entries.len == 128
	for _, file_entries in tc.type_cache.sum_variant_pattern_entries {
		assert file_entries.modules.len == 2
		for _, module_entries in file_entries.modules {
			assert module_entries.values.len == 1
		}
	}
}

fn test_pointer_walk_continues_after_a_recursive_struct_field() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	cycle := Type(Struct{ name_id: flat.source_type_id('Cycle') })
	tc.structs[flat.source_type_id('Cycle')] = [
		StructField{ name: 'next', typ: cycle },
		StructField{ name: 'value', typ: Type(Pointer{ base_type: Type(int_) }) },
	]
	mut visited := map[u32]bool{}
	assert tc.type_contains_pointer(cycle, mut visited)
	tc.structs[flat.source_type_id('Cycle')] = [StructField{ name: 'next', typ: cycle }]
	visited.clear()
	assert !tc.type_contains_pointer(cycle, mut visited)
}

// Code being written is completed where it does not parse yet, as V1 parsed it
// in its VLS mode, and only there: each line keeps what it had before what the
// completion writes, so that the questions about it keep their positions.
fn test_a_dot_without_a_name_gets_one() {
	source := 'module main

import os
import strings

fn main() {
	p := Point{}
	println(p.)
	q := os.
	k := 1
	p.
	mut s := 0
	os.
	strings.new_builder(0)
	x := p.
}
'
	assert vls_complete_source(source) == 'module main

import os
import strings

fn main() {
	p := Point{}
	println(p.vlsmember)
	q := os.vlsmember
	k := 1
	p.vlsmember
	mut s := 0
	os.vlsmember
	strings.new_builder(0)
	x := p.vlsmember
}
'
}

fn test_a_call_left_open_is_closed_before_the_next_statement() {
	source := 'module main

fn main() {
	x := s.all_before_last(
	y := s.all_after(os.
	z := 1
	f(a,
}
'
	assert vls_complete_source(source) == 'module main

fn main() {
	x := s.all_before_last()
	y := s.all_after(os.vlsmember)
	z := 1
	f(a,)
}
'
}

fn test_code_that_parses_is_left_as_it_is() {
	source := 'module main

import math as m

fn main() {
	a := m.
		pi
	b := [1
		2]
	c := f(1,
		2)
	d := strings.
		repeat(`x`, 2)
	e := xs.filter(it > 0).
		map(it * 2)
	g := h(
		mut x
		y: 1
	)
	println(if v := m[k] { v } else { 0 })
	asm amd64 {
		mov rax, [rbx
	}
}
'
	assert vls_complete_source(source) == source
}
