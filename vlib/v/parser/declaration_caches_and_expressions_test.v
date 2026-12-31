module parser

import os
import strings
import time
import v.flat
import v.pref
import v.workers

fn test_anonymous_struct_shape_cache_checks_numeric_types_and_names_after_hash_collision() {
	mut cache := AnonymousStructShapeCache{}
	first := flat.source_type_id('AnonCacheFirst')
	second := flat.source_type_id('AnonCacheSecond')
	third := flat.source_type_id('AnonCacheThird')
	cache.append_typed(['item'], [flat.source_type_int], first)
	cache.append_typed(['item'], [flat.source_type_string], second)
	cache.append_typed(['other'], [flat.source_type_int], third)
	// Put distinct shapes ahead of the matching entry in the same bucket.
	hashed := anonymous_struct_typed_shape_hash(['item'], [flat.source_type_int])
	cache.typed_buckets[hashed] = [1, 2, 0]
	assert cache.typed_candidates(['item'], [flat.source_type_int]) or { []u32{} } == [first]
	assert cache.typed_candidates(['item'], [flat.source_type_string]) or { []u32{} } == [second]
	missing_hash := anonymous_struct_typed_shape_hash(['item'], [flat.source_type_u8])
	cache.typed_buckets[missing_hash] = [0, 1, 2]
	if _ := cache.typed_candidates(['item'], [flat.source_type_u8]) {
		assert false, 'a hash collision must not match a different numeric type'
	}
	if _ := cache.typed_candidates(['missing'], [flat.source_type_int]) {
		assert false, 'a missing shape must stay absent'
	}
	cache.append_typed(['item'], [flat.source_type_int], second)
	cache.append_typed(['item'], [flat.source_type_int], first)
	assert cache.typed_candidates(['item'], [flat.source_type_int]) or { []u32{} } == [
		first,
		second,
		first,
	]
	assert cache.typed_shapes.len == 3
}

fn test_anonymous_struct_name_shape_cache_checks_order_and_preserves_candidates() {
	mut cache := AnonymousStructShapeCache{}
	first := flat.source_type_id('AnonCacheNamesFirst')
	second := flat.source_type_id('AnonCacheNamesSecond')
	cache.append_declared(['a', 'b'], first)
	cache.append_declared(['b', 'a'], second)
	hashed := anonymous_struct_name_shape_hash(['a', 'b'])
	cache.name_buckets[hashed] = [1, 0]
	assert cache.name_candidates(['a', 'b']) or { []u32{} } == [first]
	assert cache.name_candidates(['b', 'a']) or { []u32{} } == [second]
	missing_hash := anonymous_struct_name_shape_hash(['a'])
	cache.name_buckets[missing_hash] = [0, 1]
	if _ := cache.name_candidates(['a']) {
		assert false, 'a name hash collision must not match different ordered fields'
	}
	cache.append_declared(['a', 'b'], second)
	cache.append_declared(['a', 'b'], first)
	assert cache.name_candidates(['a', 'b']) or { []u32{} } == [first, second, first]
	assert cache.name_shapes.len == 2
}

fn test_anonymous_struct_shape_cache_owns_input_arrays_and_handles_empty_shapes() {
	mut cache := AnonymousStructShapeCache{}
	candidate := flat.source_type_id('AnonCacheOwned')
	mut names := ['item']
	mut types := [flat.source_type_int]
	cache.append_typed(names, types, candidate)
	cache.append_declared(names, candidate)
	names[0] = 'changed'
	types[0] = flat.source_type_string
	assert cache.typed_candidates(['item'], [flat.source_type_int]) or { []u32{} } == [candidate]
	assert cache.name_candidates(['item']) or { []u32{} } == [candidate]
	cache.append_typed([]string{}, []u32{}, candidate)
	cache.append_declared([]string{}, candidate)
	assert cache.typed_candidates([]string{}, []u32{}) or { []u32{} } == [candidate]
	assert cache.name_candidates([]string{}) or { []u32{} } == [candidate]
	cache.append_typed(['unknown'], [u32(0)], candidate)
	assert cache.typed_candidates(['unknown'], [u32(0)]) or { []u32{} } == [candidate]
	if _ := cache.name_candidates(['unknown']) {
		assert false, 'an inferred-only typed shape must not publish a declared shape'
	}
}

fn test_anonymous_struct_typed_shape_cache_preserves_missing_and_excess_type_semantics() {
	mut cache := AnonymousStructShapeCache{}
	first := flat.source_type_id('AnonCachePadded')
	second := flat.source_type_id('AnonCachePaddedAgain')
	third := flat.source_type_id('AnonCachePaddedExtra')
	fields := ['a', 'b']
	short := [flat.source_type_int]
	padded := [flat.source_type_int, u32(0)]
	extra := [flat.source_type_int, u32(0), flat.source_type_string]
	assert anonymous_struct_typed_shape_hash(fields, short) == anonymous_struct_typed_shape_hash(fields,
		padded)
	assert anonymous_struct_typed_shape_hash(fields, short) == anonymous_struct_typed_shape_hash(fields,
		extra)
	cache.append_typed(fields, short, first)
	assert cache.typed_candidates(fields, padded) or { []u32{} } == [first]
	assert cache.typed_candidates(fields, extra) or { []u32{} } == [first]
	cache.append_typed(fields, padded, second)
	cache.append_typed(fields, extra, third)
	assert cache.typed_shapes.len == 1
	assert cache.typed_shapes[0].field_types == padded
	assert cache.typed_candidates(fields, short) or { []u32{} } == [first, second, third]
	if _ := cache.typed_candidates(fields, [flat.source_type_int, flat.source_type_string]) {
		assert false, 'a missing type must keep the empty spelling identity'
	}
	cache.append_typed([]string{}, [flat.source_type_int], first)
	assert cache.typed_candidates([]string{}, []u32{}) or { []u32{} } == [first]
	assert cache.typed_shapes[1].field_types.len == 0
}

fn anonymous_cache_integer_literal(mut p Parser) flat.Node {
	value := p.a.add_node(flat.Node{
		kind:  .int_literal
		value: '1'
	})
	field := p.a.add_node(flat.Node{
		kind:           .field_init
		value:          'item'
		children_start: p.add_child(value)
		children_count: 1
	})
	init := p.a.add_node(flat.Node{
		kind:           .struct_init
		source_value:   flat.source_type_id('struct')
		children_start: p.add_child(field)
		children_count: 1
	})
	return p.a.nodes[int(init)]
}

fn test_anonymous_struct_cache_resolves_contextual_shapes_per_file() {
	mut p := Parser.new(pref.new_preferences())
	fields := ['item']
	int_types := [flat.source_type_int]

	p.parse_text('inferred.v', 'fn main() {}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	init := anonymous_cache_integer_literal(mut p)
	candidate := p.anonymous_struct_type_for_literal(init) or { panic('missing inferred type') }
	assert p.anonymous_struct_types.typed_candidates(fields, int_types) or {
		[]u32{}
	} == [candidate]
	if _ := p.anonymous_struct_types.name_candidates(fields) {
		assert false, 'an inferred literal type must not become a declared contextual candidate'
	}
	assert p.a.contextual_anon_struct_types[candidate]
	assert p.anonymous_struct_count == 1
	assert p.anonymous_struct_type_for_literal(init) or { u32(0) } == candidate
	assert p.anonymous_struct_count == 1

	p.parse_text('single.v', 'fn consume(value struct { item int }) {}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	single := p.anonymous_struct_types.name_candidates(fields) or { panic('missing declaration') }
	assert single.len == 1
	single_init := anonymous_cache_integer_literal(mut p)
	assert p.anonymous_struct_type_for_literal(single_init) or { u32(0) } == single[0]
	assert p.anonymous_struct_count == 1

	p.parse_text('ambiguous.v', 'fn first(value struct { item int }) {}
fn second(value struct { item i64 }) {}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	declared := p.anonymous_struct_types.name_candidates(fields) or { panic('missing declarations') }
	assert declared.len == 2
	int_candidates := p.anonymous_struct_types.typed_candidates(fields, int_types) or {
		panic('missing int shape')
	}
	assert int_candidates.len == 1
	ambiguous_init := anonymous_cache_integer_literal(mut p)
	if _ := p.anonymous_struct_type_for_literal(ambiguous_init) {
		assert false, 'the literal must keep both declared contextual candidates'
	}
	assert p.anonymous_struct_literal_has_contextual_candidate(ambiguous_init, fields)
	if _ := p.create_anonymous_struct_type_for_literal(ambiguous_init) {
		assert false, 'contextual ambiguity must not synthesize another type'
	}
	assert p.anonymous_struct_count == 2
}

fn test_anonymous_aggregate_caches_respect_file_and_kind_boundaries() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('first.v', 'fn first(value struct { item int }) {}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.anonymous_struct_types.typed_shapes.len == 1
	assert p.anonymous_struct_types.name_shapes.len == 1
	p.parse_text('second.v', 'fn second() {}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.anonymous_struct_types.typed_shapes.len == 0
	assert p.anonymous_struct_types.typed_buckets.len == 0
	assert p.anonymous_struct_types.name_shapes.len == 0
	assert p.anonymous_struct_types.name_buckets.len == 0
	assert p.anonymous_struct_count == 0

	p.parse_text('kinds.v', 'fn main() {
	u := union {number: 1}
	s := struct {number: 2}
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	unions := p.anonymous_union_types.typed_candidates(['number'], [flat.source_type_int]) or { []u32{} }
	structs := p.anonymous_struct_types.typed_candidates(['number'], [flat.source_type_int]) or { []u32{} }
	assert unions.len == 1
	assert structs.len == 1
	assert unions[0] != structs[0]
	assert flat.source_type_name(unions[0]).starts_with('AnonUnion_')
	assert flat.source_type_name(structs[0]).starts_with('AnonStruct_')
}

fn test_cached_header_preserves_export_metadata_and_attributes() {
	mut p := Parser.new(pref.new_preferences())
	mut expected_exports := map[string]string{}
	for module_name in ['exportprobe', 'builtin', 'main'] {
		name := 'callback_${module_name}'
		symbol := 'native_callback_${module_name}'
		first_node := p.a.nodes.len
		first_export := p.export_records.len
		a := p.parse_text('${module_name}.vh', "module ${module_name}
@[export: '${symbol}'; weak]
pub fn ${name}() int
fn ordinary_${module_name}() int
")
		assert p.diagnostics.len == 0, p.diagnostics.str()
		qualified_name := if module_name == 'exportprobe' {
			'${module_name}.${name}'
		} else {
			name
		}
		expected_exports[qualified_name] = symbol
		assert a.export_fn_names == expected_exports
		assert p.export_records.len == first_export + 1
		assert p.export_records[first_export] == ExportRecord{
			file:   '${module_name}.vh'
			module: module_name
			name:   name
			qname:  qualified_name
			value:  symbol
		}
		functions := a.nodes[first_node..].filter(it.kind == .fn_decl)
		assert functions.len == 2
		assert functions.all(it.is_mut)
		attributes := a.nodes[first_node..].filter(it.kind == .directive
			&& it.value.starts_with('@attributes:'))
		assert attributes.len == 1
		assert attributes[0].generic_params() == ["export: '${symbol}'", 'weak']
	}

	export_count := p.export_records.len
	a := p.parse_text('disabled_export.vh', "module exportprobe
@[if false; export: 'disabled_callback']
pub fn disabled() int
fn ordinary_disabled() int
")
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert 'exportprobe.disabled' in a.disabled_fns
	assert a.export_fn_names == expected_exports
	assert p.export_records.len == export_count
}

fn test_deprecated_attribute_marks_the_declaration() {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('deprecated_probe.v', '@[deprecated]
fn old() int {
	return 1
}

fn fresh() int {
	return 2
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	functions := a.nodes.filter(it.kind == .fn_decl)
	assert functions.len == 2
	assert functions[0].is_deprecated()
	assert !functions[1].is_deprecated()
}

fn test_comptime_pkgconfig_function_keeps_dollar_prefix() {
	$if windows {
		// The deterministic probe below uses a POSIX shell helper.
		assert true
	} $else {
		root := os.join_path(os.temp_dir(), 'v_comptime_pkgconfig_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		old_path := os.getenv('PATH')
		defer {
			os.setenv('PATH', old_path, true)
			os.rmdir_all(root) or {}
		}
		pkgconfig := os.join_path(root, 'pkg-config')
		os.write_file(pkgconfig,
			'#!/bin/sh\nif [ "$1" = "--exists" ] && [ "$2" = "present-package" ]; then\n\texit 0\nfi\nexit 1\n')!
		os.chmod(pkgconfig, 0o700)!
		os.setenv('PATH', root, true)

		prefs := pref.new_preferences()
		p := Parser.new(prefs)
		assert p.eval_comptime_cond("\$pkgconfig('present-package')")
		assert !p.eval_comptime_cond("\$pkgconfig('missing-package')")
	}
}

fn write_comptime_guard_source(path string, source string) ! {
	// Keep the generated sources large enough for parallel parsing.
	mut padded := strings.new_builder(40_000)
	padded.write_string(source)
	padded.write_repeated_rune(`\n`, 40_000 - source.len)
	os.write_file_array(path, []u8(padded))!
}

fn test_comptime_guard_file_index_matches_scan_and_incomplete_index() {
	consumer := "module main\nimport dependency\n\$if dependency.flag { const chosen = 'yes' } \$else { const chosen = 'no' }\n\$if chosen == 'yes' { fn selected() {} } \$else { fn rejected() {} }\n"
	dependency := "module dependency\nconst flag = 'GET /users'.starts_with('GET')\n"
	for mode in 0 .. 3 {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('consumer.v', consumer)
		p.parse_text('dependency.v', dependency)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		if mode == 1 {
			p.a.file_node_ids.clear()
		} else if mode == 2 {
			p.a.file_node_ids.delete_last()
			p.a.file_index_incomplete = true
		}
		assert p.resolve_comptime_string_declarations().len == 0
		assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'"
		assert p.a.nodes.filter(it.kind == .fn_decl).map(it.value) == ['selected']
		assert p.resolve_comptime_string_declarations().len == 0
	}
}

fn test_parallel_unresolved_match_guards_do_not_publish_arm_constants() {
	root := os.join_path(os.vtmp_dir(), 'comptime_parallel_match_guards_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	contents := [
		"const flag = 'GET /users'.starts_with('GET')\n",
		"\$match flag { true { const chosen = 'yes' } \$else { const chosen = 'no' } }\n\$if chosen == 'yes' { fn selected() string { return 'yes' } } \$else { fn selected() string { return 'no' } }\n",
		'fn padding() {}\n',
		'fn main() { println(selected()) }\n',
	]
	mut paths := []string{}
	for i, content in contents {
		module_content := 'module main\n' + content
		path := os.join_path(root, '${i}.v')
		write_comptime_guard_source(path, module_content)!
		paths << path
	}
	for parallel in [false, true] {
		mut p := Parser.new(pref.new_preferences())
		if parallel { p.a.worker_pool = workers.new(3) }
		_, used_parallel := p.parse_files_dispatch(paths, parallel)
		assert used_parallel == parallel
		assert !p.diagnostics.any(it.severity == 'error:'), p.diagnostics.str()
		p.resolve_comptime_string_declarations()
		assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'"
		assert p.a.nodes.filter(it.kind == .fn_decl && it.value == 'selected').len == 1
		p.release_source_storage()
		assert p.batch_source_buffers.len == 0
	}
}

fn test_parallel_computed_constant_guards_preserve_chained_declarations() {
	root := os.join_path(os.vtmp_dir(), 'comptime_parallel_const_guards_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	contents := [
		"const route_has_get_method = 'GET /users'.starts_with('GET')\n",
		"\$if route_has_get_method { const chosen = 'yes' } \$else { const chosen = 'no' }\n",
		"\$if chosen == 'yes' { fn selected() string { return 'yes' } } \$else { fn selected() string { return 'no' } }\n",
		'fn main() { println(selected()) }\n',
	]
	mut paths := []string{}
	for i, content in contents {
		path := os.join_path(root, '${i}.v')
		module_content := 'module main\n' + content
		write_comptime_guard_source(path, module_content)!
		paths << path
	}
	for parallel in [false, true] {
		mut p := Parser.new(pref.new_preferences())
		if parallel { p.a.worker_pool = workers.new(3) }
		_, used_parallel := p.parse_files_dispatch(paths, parallel)
		assert used_parallel == parallel
		$if !windows {
			// Windows reads each source on its own: read_batch_source returns '' there.
			if parallel {
				assert p.batch_source_buffers.len > 0
			}
		}
		assert p.diagnostics.len == 0, p.diagnostics.str()
		p.resolve_comptime_string_declarations()
		assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'", p.comptime_const_values.str()
		assert p.a.nodes.filter(it.kind == .fn_decl && it.value == 'selected').len == 1
		p.release_source_storage()
		assert p.batch_source_buffers.len == 0
	}
}

fn test_parallel_unresolved_else_if_guards_preserve_following_declarations() {
	root := os.join_path(os.vtmp_dir(), 'comptime_parallel_else_if_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	contents := [
		"const first = 'GET /users'.starts_with('POST')\n",
		"\$if first { const chosen = 'wrong' } \$else \$if false { const inactive = 'unused' } \$else \$if true { const chosen = 'yes' } \$else { const dead = 'unused' }\nconst following = 'yes'\n",
		"\$if chosen == 'yes' && following == 'yes' { fn selected() string { return 'yes' } } \$else { fn selected() string { return 'no' } }\n",
		'fn main() { println(selected()) }\n',
	]
	mut paths := []string{}
	for i, content in contents {
		path := os.join_path(root, '${i}.v')
		module_content := 'module main\n' + content
		write_comptime_guard_source(path, module_content)!
		paths << path
	}
	for parallel in [false, true] {
		mut p := Parser.new(pref.new_preferences())
		if parallel { p.a.worker_pool = workers.new(3) }
		_, used_parallel := p.parse_files_dispatch(paths, parallel)
		assert used_parallel == parallel
		$if !windows {
			// Windows reads each source on its own: read_batch_source returns '' there.
			if parallel {
				assert p.batch_source_buffers.len > 0
			}
		}
		assert p.diagnostics.len == 0, p.diagnostics.str()
		p.resolve_comptime_string_declarations()
		assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'"
		assert p.comptime_const_values[comptime_const_value_key('main', 'following')] == "'yes'"
		assert !p.comptime_string_consts[comptime_const_value_key('main', 'inactive')]
		assert !p.comptime_string_consts[comptime_const_value_key('main', 'dead')]
		p.release_source_storage()
		assert p.batch_source_buffers.len == 0
	}
}

fn test_parallel_workers_preserve_unresolved_constant_names_for_later_batches() {
	root := os.join_path(os.vtmp_dir(), 'comptime_parallel_later_batch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_size := 40_000
	mut padded := strings.new_builder(source_size)
	mut paths := []string{}
	for i in 0 .. 4 {
		content := if i == 3 {
			"import config\nconst route_has_get_method = config.route.starts_with('GET')\n"
		} else {
			'fn padding_${i}() {}\n'
		}
		path := os.join_path(root, '${i}.v')
		padded.write_string2('module main\n', content)
		padded.write_repeated_rune(`\n`, source_size - padded.len)
		os.write_file_array(path, []u8(padded))!
		padded.clear()
		paths << path
	}
	mut p := Parser.new(pref.new_preferences())
	p.a.worker_pool = workers.new(3)
	_, used_parallel := p.parse_files_dispatch(paths, true)
	assert used_parallel
	$if !windows {
		// Windows reads each source on its own: read_batch_source returns '' there.
		assert p.batch_source_buffers.len > 0
	}
	assert p.comptime_string_consts[comptime_const_value_key('main', 'route_has_get_method')], p.comptime_string_consts.str()
	consumer := os.join_path(root, 'consumer.v')
	p.preload_source(consumer,
		"module main\n\$if route_has_get_method { const chosen = 'yes' } \$else { const chosen = 'no' }\n")
	p.parse_file(consumer)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.a.nodes.any(it.kind == .comptime_if)
	config := os.join_path(root, 'config.v')
	p.preload_source(config, "module config\npub const route = 'GET /users'\n")
	p.parse_file(config)
	p.resolve_comptime_string_declarations()
	assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'", p.comptime_const_values.str()
	p.release_source_storage()
	assert p.batch_source_buffers.len == 0
}

fn test_parallel_guard_names_survive_prepass_scopes_and_thread_fallback() {
	root := os.join_path(os.vtmp_dir(), 'comptime_parallel_name_scopes_${os.getpid()}')
	os.mkdir_all(root)!
	old_fail := os.getenv_opt('V3_TEST_PTHREAD_CREATE_FAIL')
	defer {
		os.rmdir_all(root) or {}
		if value := old_fail {
			os.setenv('V3_TEST_PTHREAD_CREATE_FAIL', value, true)
		} else {
			os.unsetenv('V3_TEST_PTHREAD_CREATE_FAIL')
		}
	}
	mut paths := []string{}
	for i in 0 .. 4 {
		path := os.join_path(root, '${i}.v')
		// Guards also read names in later chunks, before their values are known.
		content := "module main\nconst flag_${i} = 'GET /users'.starts_with('GET')\n\$if flag_${(i + 1) % 4} { const chosen_${i} = 'yes' } \$else { const chosen_${i} = 'no' }\n"
		write_comptime_guard_source(path, content)!
		paths << path
	}
	for fail in ['serial', '', 'parser:all', 'parser:0'] {
		os.setenv('V3_TEST_PTHREAD_CREATE_FAIL', fail, true)
		mut p := Parser.new(pref.new_preferences())
		p.a.worker_pool = workers.new(3)
		defer { p.a.worker_pool.close() }
		p.parse_files_dispatch(paths, fail != 'serial')
		$if !windows {
			// Windows reads each source on its own: read_batch_source returns '' there.
			if fail != 'serial' {
				assert p.batch_source_buffers.len > 0
			}
		}
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert p.resolve_comptime_string_declarations().len == 0
		for i in 0 .. 4 {
			// A later declaration must not enter an earlier chunk's prefix.
			expected := if i == 3 { "'yes'" } else { "'no'" }
			assert p.comptime_const_values[comptime_const_value_key('main', 'chosen_${i}')] == expected, '${fail}: ${i}: ${p.comptime_const_values}'
		}
		p.release_source_storage()
		assert p.batch_source_buffers.len == 0
	}
}

fn test_comptime_metadata_headers_do_not_leave_orphan_selectors() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_metadata_headers.v',
		'fn reflect[T]() {\n\$for item in T.fields {}\n\$for item in T.methods {}\n\$for item in T.values {}\n\$for item in T.variants {}\n\$for item in T.attributes {}\n\$for item in T.params {}\n}\nfn main() {\n\$for word in "one two".fields() { println(word) }\n}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	loops := p.a.nodes.filter(it.kind == .comptime_for)
	assert loops.len == 7
	for loop in loops {
		if loop.value == 'word|strings' {
			assert loop.children_count == 2
			assert p.a.child_node(&loop, 1).kind == .call
		} else {
			assert loop.typ_text() == 'T'
			assert loop.children_count == 1
		}
	}
	assert !p.a.nodes.any(it.kind == .selector && it.children_count == 1
		&& p.a.child_node(&it, 0).kind == .ident && p.a.child_node(&it, 0).value == 'T')
}

fn test_comptime_string_probes_follow_binding_scopes() {
	source := "fn main() {\n f := fn () { x := 'inside'; _ = x }\n _ = f\n \$if x == 'inside' { println('wrong') } \$else { println('ok') }\n}\n"
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_string_fn_literal_scope.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert !p.a.nodes.any(it.kind == .comptime_if)
	assert p.a.nodes.any(it.kind == .string_literal && it.value == 'ok')
	assert !p.a.nodes.any(it.kind == .string_literal && it.value == 'wrong')
	for name, shadow_source in {
		'comptime_string_closure_shadow.v': "fn main() {\n route := 'local'\n check := fn(route string) { \$if route.starts_with('loc') { println('wrong') } }\n check('runtime')\n \$if route.starts_with('loc') { println('restored') } \$else { println('lost') }\n}\n"
		'comptime_string_loop_shadow.v':    "fn main() {\n route := 'constant'\n \$for route in 'runtime'.fields() {\n  \$if route.starts_with('con') { println('wrong') }\n }\n \$if route.starts_with('con') { println('restored') } \$else { println('lost') }\n}\n"
	} {
		start := p.a.nodes.len
		p.parse_text(name, shadow_source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert p.a.nodes[start..].count(it.kind == .comptime_if) == 1, name
		assert p.a.nodes[start..].any(it.kind == .string_literal && it.value == 'restored'), name
		assert !p.a.nodes[start..].any(it.kind == .string_literal && it.value == 'lost'), name
	}
}

fn test_static_value_probe_preserves_deep_expression_recovery() {
	path := os.join_path(@VEXEROOT, 'vlib/v/parser/tests/check_undefined_variables_too_deep_nested.vv')
	source := os.read_file(path)!
	mut compiler := Parser.new(pref.new_preferences())
	compiler.parse_text(path, source)
	assert compiler.diagnostics.any(it.message == 'expr level > 100'), compiler.diagnostics.str()
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut formatter := Parser.new(prefs)
	formatter.parse_text(path, source)
	assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
}

fn test_deep_expression_in_call_argument_is_rejected() {
	source := 'fn main() {\n\tprintln(0${' + 1'.repeat(500)})\n}\n'
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('deep_call_argument.v', source)
	assert p.diagnostics.any(it.message == 'expr level > 100'), p.diagnostics.str()
}

fn test_moderately_deep_expression_in_call_argument_is_accepted() {
	source := 'fn main() {\n\tprintln(0${' + 1'.repeat(50)})\n}\n'
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('moderately_deep_call_argument.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_static_string_conditions_select_declarations_before_collection() {
	source := "const route = 'GET /users/:id'\n\$if route.all_before(' ') == 'GET' && route[5..10] == 'users' {\n fn selected() int { return 1 }\n} \$else {\n fn selected() Unavailable { return unavailable() }\n}\n\$if 'ABC'.to_lower().ends_with('z') {\n fn absent() Unavailable { return unavailable() }\n} \$else {\n fn fallback() int { return 2 }\n}\n"
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_string_declarations.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut names := []string{}
	for node in p.a.nodes {
		if node.kind == .fn_decl { names << node.value }
		assert node.kind != .comptime_if
		assert node.typ_text() != 'Unavailable'
	}
	assert names == ['selected', 'fallback'], names.str()
}

fn test_unresolved_string_probes_stay_deferred() {
	source := "fn main() { \$if 'abc'.repeat(1) == 'abc' { println('yes') } \$else { println('no') } }"
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_string_unknown.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.a.nodes.any(it.kind == .comptime_if)

	start := p.a.nodes.len
	p.parse_text('comptime_string_qualified.v',
		"import route_data\nfn main() { \$if route_data.route == 'module' { assert true } \$else { assert false } }")
	assert p.diagnostics.len == 0, p.diagnostics.str()
	conditions := p.a.nodes[start..].filter(it.kind == .comptime_if)
	assert conditions.len == 1, conditions.str()
	assert conditions[0].value == "route_data.route == 'module'", conditions[0].value
}

fn test_unresolved_declaration_guards_do_not_publish_branch_constants() {
	source := "\$if string is int { const selected = 'yes' } \$else { const selected = 'no' }\n\$if selected == 'yes' { fn chosen() {} } \$else { fn other() {} }\n"
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_string_guard_scope.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	p.resolve_comptime_string_declarations()
	assert p.comptime_value('selected') == none
	assert p.a.nodes.filter(it.kind == .comptime_if).len == 2
}

fn test_guarded_imported_constants_resolve_before_consumers() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('main.v',
		"import route_data as rd\n\$if rd.selected == 'yes' { const chosen = 'yes' } \$else { const chosen = 'no' }\n")
	p.parse_text('route_data.v',
		"module route_data\nimport config as cfg\n\$if cfg.enabled { pub const selected = 'yes' } \$else { pub const selected = 'no' }\n")
	p.parse_text('config.v', 'module config\npub const enabled = true\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	p.resolve_comptime_string_declarations()
	assert p.comptime_const_values[comptime_const_value_key('main', 'chosen')] == "'yes'", p.comptime_const_values.str()
	assert p.a.nodes.all(it.kind != .comptime_if), p.a.nodes.filter(it.kind == .comptime_if).str()
}

fn test_static_string_probes_preserve_shadowing_local_bindings() {
	for body in [
		"fn check(route string) { \$if route.starts_with('con') { println('wrong') } }",
		"fn main() { mut route := 'runtime'; \$if route.starts_with('con') { println('wrong') } }",
		"struct Values { route string }\nfn main() { main := Values{route: 'runtime'}; \$if main.route.starts_with('con') { println('wrong') } }",
	] {
		source := "const route = 'constant'\n${body}\n"
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('comptime_string_shadow_scope.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert p.a.nodes.filter(it.kind == .comptime_if).len == 1
	}
	source := "const route = 'constant'\nfn main() { route := 'local'; \$if route.starts_with('loc') { println('selected') } \$else { println('wrong') } }\n"
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('comptime_string_immutable_scope.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.a.nodes.all(it.kind != .comptime_if)
	assert p.a.nodes.any(it.kind == .string_literal && it.value == 'selected')
	assert !p.a.nodes.any(it.kind == .string_literal && it.value == 'wrong')
}

fn test_unresolved_scalar_import_guards_defer_only_their_imports() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('main.v',
		'import config as cfg\n\$if cfg.enabled {\n import inactive\n}\n\$if string is int {\n import type_guarded\n const enabled = cfg.enabled\n \$if enabled {\n  import nested_inactive\n }\n}\n\$if threads {\n import thread_guarded\n}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	deferred := p.resolve_comptime_string_declarations()
	assert deferred.len == 2, deferred.str()
	for id, _ in deferred {
		assert p.a.nodes[id].kind == .import_decl
		assert p.a.nodes[id].value in ['inactive', 'nested_inactive']
	}
	p.parse_text('config.v', 'module config\npub const enabled = false\n')
	assert p.resolve_comptime_string_declarations().len == 0
	assert p.a.nodes.any(it.kind == .import_decl && it.value == 'type_guarded')
	assert !p.a.nodes.any(it.kind == .import_decl && it.value == 'nested_inactive')
	assert comptime_const_value_key('main', 'enabled') !in p.comptime_const_values
}

fn test_fixed_array_bounds_preserve_comptime_source_without_node_spans() {
	key := 'V3_FIXED_ARRAY_BOUND_SOURCE_TEST'
	previous := os.getenv(key)
	defer { os.setenv(key, previous, true) }
	source := "struct Holder {\n data [\$env('${key}')]int\n}\n"
	for value in ['', '4'] {
		os.setenv(key, value, true)
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('fixed_array_bound_source.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut found := false
		for node in p.a.nodes {
			if node.kind == .field_decl && node.value == 'data' {
				assert node.typ_text() == "[\$env('${key}')]int", node.typ_text()
				found = true
			}
		}
		assert found
	}
}

fn test_inferred_types_relocate_every_nested_expression_link() {
	assert shift_inferred_type('![]&ui2.Signal[typeof(__expr_12)]', 100) == '![]&ui2.Signal[typeof(__expr_112)]'
	assert shift_inferred_type('fn(typeof(__expr_1)) typeof(__expr_22)', 10) == 'fn(typeof(__expr_11)) typeof(__expr_32)'
	assert shift_inferred_type('[]int', 10) == '[]int'
}

fn test_inferred_values_relocate_outside_literal_text() {
	assert shift_inferred_value(.array_init, 'typeof(__expr_4)', 10) == 'typeof(__expr_14)'
	assert shift_inferred_value(.ident, '[]typeof(__expr_4)', 10) == '[]typeof(__expr_14)'
	assert shift_inferred_value(.string_literal, 'typeof(__expr_4)', 10) == 'typeof(__expr_4)'
}

// inferred_type_links lists every `typeof(expr)` link of a merged AST, as the
// spelling's holder and the expression it names, so parses can be compared.
fn inferred_type_links(a &flat.FlatAst) []string {
	mut links := []string{}
	for id, node in a.nodes {
		for field, text in {
			'typ':   node.typ_text()
			'value': node.value_text()
		} {
			if node.kind in [.string_literal, .char_literal, .string_interp] {
				continue
			}
			mut offset := 0
			for {
				start := text[offset..].index('typeof(__expr_') or { break } + offset
				end := text[start..].index(')') or { break } + start
				target := text[start + 'typeof(__expr_'.len..end].int()
				offset = end + 1
				assert target >= 0 && target < a.nodes.len, '${node.kind}.${field} = ${text}'
				target_node := a.nodes[target]
				links << '${id} ${node.kind}.${field} -> ${target_node.kind}:${target_node.value}'
			}
		}
	}
	return links
}

fn test_parallel_merges_relocate_inferred_type_links_in_every_field() {
	root := os.join_path(os.vtmp_dir(), 'inferred_types_parallel_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut paths := []string{}
	padding := '// padding\n'.repeat(100).repeat(150)
	for i in 0 .. 3 {
		path := os.join_path(root, 'padding_${i}.v')
		mut file := os.create(path)!
		defer { file.close() }
		file.write_string('module main\n\nfn padding_${i}() int {\n\treturn ${i}\n}\n')!
		file.write_string(padding)!
		paths << path
	}
	use := os.join_path(root, 'use.v')
	os.write_file(use, "module main\n\nfn main() {\n\tx := 'hello'\n\tmut a := []typeof(x){}\n\ta << x\n\tb := []typeof(x.len + 1){}\n\tf := fn (s typeof(x)) typeof(s.len) {\n\t\treturn s.len\n\t}\n\t_ = b\n\t_ = f\n}\n")!
	paths << use
	mut serial := Parser.new(pref.new_preferences())
	defer {
		serial.release_source_storage()
		serial.a.close_workers()
	}
	_, serial_was_parallel := serial.parse_files_dispatch(paths, false)
	assert !serial_was_parallel
	expected := inferred_type_links(serial.a)
	assert expected.len >= 4, expected.str()
	assert expected.any(it.contains('array_init.value -> ident:x')), expected.str()
	for merge in ['pooled', 'ordered'] {
		if merge == 'ordered' {
			os.setenv('V3_NO_PAR_PARSE_MERGE', '1', true)
		}
		mut p := Parser.new(pref.new_preferences())
		defer {
			p.release_source_storage()
			p.a.close_workers()
		}
		p.a.worker_pool = workers.new(3)
		_, was_parallel := p.parse_files_dispatch(paths, true)
		os.unsetenv('V3_NO_PAR_PARSE_MERGE')
		assert was_parallel, merge
		assert inferred_type_links(p.a) == expected, merge
	}
}

const translated_sizeof_padding = ['module main\n//', u8(` `).repeat(70_000), '\n'].join('')

fn translated_sizeof_compiler(compares_c_output bool) []string {
	mut args := [@VEXE]
	no_gc_job := $if linux {
		os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang']
	} $else {
		false
	}
	// vtest-self removes VFLAGS before running tests. Keep the nested Ubuntu musl
	// compiler and GC settings consistent with the outer test invocation.
	if os.getenv('V_CI_UBUNTU_MUSL') != '' {
		args << ['-cc', 'musl-gcc', '-gc', 'none', '-d', 'use_bundled_libgc']
	} else if no_gc_job {
		args << ['-gc', 'none']
		if compares_c_output {
			args << ['-cc', @CCOMPILER]
		}
	}
	if no_gc_job || compares_c_output {
		$if linux && glibc ? {
			args << '-glibc'
		} $else $if linux && musl ? {
			args << '-musl'
		}
	}
	return args
}

fn test_translated_expressions_and_file_scope() {
	mut p := Parser.new(pref.new_preferences())
	source := 'const translated_regs = [3, 12, 13]!
fn main() {
 value := true
 if if value { true } else { false } { println(13 - - -5) }
 regs := [3, 12, 13]!
 _ = sizeof(translated_regs) / sizeof(translated_regs[0])
 i := 0
 if !value {
  for i = 0; i < sizeof(regs) / sizeof(regs[0]); i++ { println(regs[i]) }
 } else { println(0) }
 mut values := [1, 2]
 ptr := &values[0]
 dst := &values[1]
 ch := *ptr++
 *dst++ = ch
 *dst++ += ch
 result := i++
  + 2
 _ = result
}
'
	p.parse_text('translated.v', '@[translated]\nmodule main\n' + source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	p.parse_text('ordinary.v', 'module main\nfn main() {\nif if true {}\nprintln(13 - - -5)\n}\n')
	assert p.diagnostics.any(it.message.contains('did you write `if` twice'))
	assert p.diagnostics.any(it.message == 'invalid expression: unexpected token `-`')
}

fn test_translated_sizeof_constant_in_later_file() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_later_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'a.v'), '@[translated]
module main
fn main() {
 assert sizeof(later_regs) == sizeof([3]int)
 assert sizeof(LaterRegs) == sizeof([3]int)
 assert sizeof(LocalRegs) == sizeof([3]int)
 assert sizeof(my_type) == sizeof(int)
}

type my_type = int
const LocalRegs = [3, 12, 13]!
')!
	os.write_file(os.join_path(root, 'z.v'), '@[translated]
module main
const later_regs = [3, 12, 13]!
const LaterRegs = [3, 12, 13]!
')!
	// Cross the dispatch threshold so the first pass also exercises worker batches.
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), translated_sizeof_padding)!
	}
	for flags in ['', '-no-parallel'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-check', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_translated_sizeof_cross_output_matches_selected_declarations() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_cross_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, '@[translated]
module main
fn main() {
 assert sizeof(ConstOnLinux) == expected_const_linux
 assert sizeof(ConstOnOther) == expected_const_other
 assert sizeof(GlobalOnLinux) == expected_global_linux
 assert sizeof(GlobalOnOther) == expected_global_other
}
$if linux {
 const ConstOnLinux = [2]u64{}
 type ConstOnOther = u8
 __global GlobalOnLinux = [3]u64{}
 type GlobalOnOther = u16
 const expected_const_linux = 16
 const expected_const_other = 1
 const expected_global_linux = 24
 const expected_global_other = 2
} $else {
 type ConstOnLinux = u8
 const ConstOnOther = [2]u64{}
 type GlobalOnLinux = u16
 __global GlobalOnOther = [3]u64{}
 const expected_const_linux = 1
 const expected_const_other = 16
 const expected_global_linux = 2
 const expected_global_other = 24
}
')!
	for target in ['macos', 'linux'] {
		mut prefs := pref.new_preferences()
		prefs.output_cross_c = true
		prefs.target = pref.target_from(target, pref.host_arch())!
		mut p := Parser.new(prefs)
		a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		// Portable output keeps target guards for directives and statements, but
		// top-level declarations still select one branch before C generation.
		assert !a.nodes.any(it.kind == .comptime_if)
		sizes := a.nodes.filter(it.kind == .sizeof_expr)
		assert sizes.len == 4
		for i, name in ['ConstOnLinux', 'ConstOnOther', 'GlobalOnLinux', 'GlobalOnOther'] {
			is_value := (target == 'linux') == (i % 2 == 0)
			assert sizes[i].children_count == if is_value { 1 } else { 0 }
			if is_value {
				assert a.nodes[int(a.child(&sizes[i], 0))].value == name
				assert !a.nodes.any(it.kind == .type_decl && it.value == name)
			} else {
				assert sizes[i].value_text() == name
				assert a.nodes.any(it.kind == .type_decl && it.value == name)
			}
		}
		out := os.join_path(root, '${target}.c')
		result := os.exec([@VEXE, '-enable-globals', '-gc', 'none', '-cross', '-os', '${target}',
			'-o', '${out}', path])
		assert result.exit_code == 0, result.output
		c_code := os.read_file(out)!
		selected := if target == 'linux' { 'Linux' } else { 'Other' }
		inactive := if target == 'linux' { 'Other' } else { 'Linux' }
		assert c_code.contains('sizeof(main__ConstOn${selected})')
		assert c_code.contains('(sizeof(GlobalOn${selected})')
		assert !c_code.contains('sizeof(main__ConstOn${inactive})')
		assert !c_code.contains('(sizeof(GlobalOn${inactive})')
		assert c_code.contains('sizeof(u8)')
		assert c_code.contains('sizeof(u16)')
	}
	result := os.exec([@VEXE, '-enable-globals', '-gc', 'none', '-os', 'cross', 'run', path])
	assert result.exit_code == 0, result.output
}

fn write_translated_sizeof_location_case(root string, declared_in_sibling bool) ! {
	name := if declared_in_sibling { 'sibling' } else { 'same' }
	suffix := name.capitalize()
	use_file := os.join_path(root, 'a_location_${name}.v')
	declaration_file := if declared_in_sibling {
		os.join_path(root, 'z_location_${name}.v')
	} else {
		use_file
	}
	header := '@[translated]\nmodule main\n'
	source := header + 'fn check_location_${name}() {
 assert sizeof(FileValue${suffix}) == sizeof([2]u64)
 assert sizeof(FileType${suffix}) == sizeof(u8)
 assert sizeof(FunctionValue${suffix}) == sizeof([3]u16)
 assert sizeof(LineValue${suffix}) == sizeof([3]u32)
 assert sizeof(FollowingValue${suffix}) == sizeof([4]u16)
}
'
	declaration_path := declaration_file.replace('\\', '\\\\').replace('"', '\\"')
	declarations := '
$if @FILE == "${declaration_path}" {
 const FileValue${suffix} = [2]u64{}
 type FileType${suffix} = u8
 const enabled_${name} = true
} $else {
 type FileValue${suffix} = u8
 const FileType${suffix} = [2]u64{}
 const enabled_${name} = false
}
$if @FN == "" {
 const FunctionValue${suffix} = [3]u16{}
} $else { type FunctionValue${suffix} = u8 }
$if @LINE == "__LINE__" {
 __global LineValue${suffix} = [3]u32{}
} $else { type LineValue${suffix} = u8 }
$if enabled_${name} {
 const FollowingValue${suffix} = [4]u16{}
} $else { type FollowingValue${suffix} = u8 }
'
	// Compute the location from the complete source of the file containing the declarations.
	prefix := if declared_in_sibling { header } else { source }
	contents := prefix + declarations
	line_start := contents.index('\$if @LINE') or { panic('missing line condition') }
	line := contents[..line_start].count('\n') + 1
	os.write_file(declaration_file, contents.replace('__LINE__', line.str()))!
	if declared_in_sibling {
		os.write_file(use_file, source)!
	}
}

fn write_translated_sizeof_global_import_case(root string) ! {
	os.mkdir_all(os.join_path(root, 'dependency'))!
	os.mkdir_all(os.join_path(root, 'values'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sizeof_global_modules' }")!
	dependency := os.join_path(root, 'dependency', 'dependency.v')
	values := os.join_path(root, 'values', 'values.v')
	main_file := os.join_path(root, 'imported_globals.v')
	os.write_file(dependency, '@[translated]
module dependency
__global Item = [1, 2]!
__global foo = 1
pub fn touch() {}
')!
	os.write_file(values, 'module values\npub type Count = u32\n')!
	os.write_file(main_file, '@[translated]
module main
import dependency
import values as foo
type Item = int
fn check_imported_globals() {
 dependency.touch()
 assert sizeof(Item) == sizeof(int)
 assert sizeof(foo.Count) == sizeof(u32)
}
')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(dependency)
	p.parse_file(values)
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 4
	assert sizes[0].value_text() == 'Item'
	assert sizes[0].children_count == 0
	assert sizes[2].value_text() == 'foo.Count'
}

fn write_translated_sizeof_selected_siblings(root string) ! {
	os.write_file(os.join_path(root, 'selected.v'), '@[translated]\nmodule main\nfn check_selected_siblings() { assert sizeof(SelectedItem) > 0 }\n')!
	os.write_file(os.join_path(root, 'item_notd_feature.v'), '@[translated]\nmodule main\ntype SelectedItem = int\n')!
	os.write_file(os.join_path(root, 'item_d_feature.v'), '@[translated]\nmodule main\nconst SelectedItem = [3, 4]!\n')!
}

fn test_translated_sizeof_globals_and_location_conditions_after_use() {
	// `@FILE` uses the resolved path, e.g. /private/tmp instead of /tmp on macOS.
	root := os.join_path(os.real_path(os.vtmp_dir()), 'translated_sizeof_globals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	write_translated_sizeof_location_case(root, false)!
	write_translated_sizeof_location_case(root, true)!
	write_translated_sizeof_global_import_case(root)!
	write_translated_sizeof_selected_siblings(root)!
	os.write_file(os.join_path(root, 'a.v'), '@[translated]
module main
fn main() {
 assert sizeof(LocalRegs[0]) == sizeof(int)
 assert sizeof(LocalRegs) == sizeof([2]int)
 assert sizeof(LaterRegs[0]) == sizeof(int)
 assert sizeof(LaterRegs) == sizeof([3]int)
 assert sizeof(GroupedRegs[0][0]) == sizeof(int)
 assert sizeof(GroupedRegs[0]) == sizeof([2]int)
 assert sizeof(ConditionalRegs[0]) == sizeof(int)
 assert sizeof(DisabledRegs) == sizeof(int)
 check_location_same()
 check_location_sibling()
 check_imported_globals()
 check_selected_siblings()
}
__global LocalRegs = [1, 2]!
type DisabledRegs = int
@[if false]
__global DisabledRegs = [1, 2]!
')!
	os.write_file(os.join_path(root, 'z.v'), '@[translated]
module main
__global LaterRegs = [1, 2, 3]!
__global (
 UnusedValue = 3
 GroupedRegs [1][2]int = [[1, 2]!]!
)
$if feature ? {
 __global ConditionalRegs = [1, 2]!
} $else {
 __global (
  ConditionalRegs [3]int = [1, 2, 3]!
 )
}
')!
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), translated_sizeof_padding)!
	}
	compiler := translated_sizeof_compiler(false)
	for flags in [[]string{}, ['-d', 'feature'], ['-no-parallel'], ['-no-parallel', '-d', 'feature']] {
		result := os.exec([...compiler, ...flags, '-enable-globals', 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_translated_sizeof_ignores_unparsed_siblings() ! {
	for flags in [[]string{}, ['-no-parallel']] {
		run_translated_sizeof_cases(flags, 'check_unparsed_sibling')!
	}
}

const translated_sizeof_batch_root = os.join_path(os.vtmp_dir(),
	'translated_sizeof_batch_${os.getpid()}_${time.now().unix_nano()}')

const translated_sizeof_feature_modes = [
	[]string{},
	['-d', 'feature'],
	['-no-parallel'],
	['-no-parallel', '-d', 'feature'],
]

fn testsuite_end() {
	os.rmdir_all(translated_sizeof_batch_root) or {}
}

fn write_translated_sizeof_batch_source(path string, include_deferred bool) ! {
	// Keep every probe in one translated input file while giving its declarations unique names.
	mut source := '@[translated]\nmodule main\nimport os\n' + translated_sizeof_active_source +
		translated_sizeof_attributes_source + translated_sizeof_metadata_else_source +
		translated_sizeof_local_source.replace_once('\nfn main() {', '\nfn check_local() {')
	for index, condition in ['sizeof(int) > 0', 'int is $int'] {
		source += translated_sizeof_metadata_source(index, condition)
	}
	source += 'type UnparsedItem = int
fn check_unparsed_sibling() { assert sizeof(UnparsedItem) == sizeof(int) }
'
	mut deferred_dispatch := ''
	if include_deferred {
		source += translated_sizeof_selected_kind_source() + translated_sizeof_compound_source
		deferred_dispatch = '
			"check_selected_kind" { check_selected_kind() }
			"check_compound" { check_compound() }'
	}
	source += 'fn main() {
	for name in os.args[1..] {
		match name {
			"check_active" { check_active() }
			"check_attributes" { check_attributes() }
			"check_metadata_0" { check_metadata_0() }
			"check_metadata_1" { check_metadata_1() }
			"check_metadata_else" { check_metadata_else() }
			"check_local" { check_local() }
			"check_unparsed_sibling" { check_unparsed_sibling() }${deferred_dispatch}
			else { panic("unknown translated sizeof case") }
		}
	}
}
'
	os.write_file(path, source)!
}

fn run_translated_sizeof_cases(flags []string, names ...string) ! {
	with_feature := 'feature' in flags
	serial := '-no-parallel' in flags
	root := os.join_path(translated_sizeof_batch_root, if with_feature {
		'feature'
	} else {
		'default'
	})
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program_${flags.join('_')}${suffix}')
	is_filtered := os.getenv('VTEST_ONLY_FN') != ''
	mut shared_cases := ['check_active', 'check_attributes']
	if !with_feature {
		shared_cases << ['check_unparsed_sibling', 'check_metadata_0', 'check_metadata_1',
			'check_selected_kind', 'check_compound']
		if !serial {
			shared_cases << ['check_local', 'check_metadata_else']
		}
	}
	assert is_filtered || names.all(it in shared_cases), 'missing cases in ${flags}: ${names}'
	verified := '${program}.verified'
	if !is_filtered && os.is_file(verified) {
		return
	}
	if !os.is_file(program) {
		path := os.join_path(root, 'main.v')
		if !os.is_file(path) {
			os.mkdir_all(root)!
			os.write_file(os.join_path(root, 'unused.v'), '@[translated]\nmodule main\nconst UnparsedItem = [3, 4]!\n')!
			write_translated_sizeof_batch_source(path, !with_feature)!
		}
		pending := os.join_path(root, 'pending' + suffix)
		build := os.exec([...translated_sizeof_compiler(false), ...flags, '-o', pending, path])
		assert build.exit_code == 0, build.output
		os.mv(pending, program)!
	}
	if is_filtered {
		result := os.exec([program, ...names])
		assert result.exit_code == 0, '${names} ${flags}: ${result.output}'
		return
	}
	if serial {
		parallel_flags := flags.filter(it != '-no-parallel')
		parallel := os.join_path(root, 'program_${parallel_flags.join('_')}${suffix}')
		// The parallel run also checks the cases that the serial mode exercises.
		if os.is_file('${parallel}.verified') && os.read_bytes(program)! == os.read_bytes(parallel)! {
			os.write_file(verified, '')!
			return
		}
	}
	result := os.exec([program, ...shared_cases])
	if result.exit_code != 0 {
		return error('${shared_cases} ${flags}: ${result.output}')
	}
	os.write_file(verified, '')!
}

const translated_sizeof_active_source = 'type Item = int
fn check_active() {
 assert sizeof(Regs) == sizeof([2]int)
 assert sizeof(NestedRegs) == sizeof([3]int)
 assert sizeof(Item) == sizeof(int)
}
$if feature ? {
 const Regs = [1, 2]!
 $if true {
  const NestedRegs = [1, 2, 3]!
 }
} $else $if false {
 const Item = [1, 2]!
} $else {
 const Regs = [3, 4]!
 $if false {
  const Item = [1, 2]!
 } $else {
  const NestedRegs = [4, 5, 6]!
 }
}
'

fn test_translated_sizeof_respects_comptime_branches_and_attributes() ! {
	for flags in translated_sizeof_feature_modes {
		run_translated_sizeof_cases(flags, 'check_active', 'check_attributes')!
	}
}

fn write_translated_sizeof_lowercase_case(root string) ! {
	use_types := '@[translated]
module main
fn main() {
 assert sizeof(c_record) > 0
 assert sizeof(c_enum) > 0
 assert sizeof(c_interface) > 0
 assert sizeof(c_union) > 0
 assert sizeof(c_box[int]) == sizeof(int)
 assert sizeof(c_box[[2]int]) == sizeof([2]int)
}
'
	definitions := '
struct c_record { value int }
enum c_enum { zero }
interface c_interface { value() int }
union c_union { first int second i64 }
struct c_box[T] { value T }
'
	main_file := os.join_path(root, 'a_lowercase.v')
	os.write_file(main_file, use_types + definitions)!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 8
	assert sizes.all(it.children_count == 0)
	result := os.exec([...translated_sizeof_compiler(false), 'run', main_file])
	assert result.exit_code == 0, result.output
	os.write_file(main_file, use_types.replace_once('fn main()', 'fn check_lowercase()'))!
	os.write_file(os.join_path(root, 'z_lowercase.v'), '@[translated]\nmodule main\n' + definitions)!
}

fn test_translated_sizeof_matches_and_lowercase_declarations() {
	// `@FILE` is the resolved path, e.g. /private/tmp instead of /tmp on macOS.
	root := os.join_path(os.real_path(os.vtmp_dir()), 'translated_sizeof_match_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main_file := os.join_path(root, 'a.v')
	source := '@[translated]
module main
fn main() {
 assert sizeof(Regs) == sizeof([2]int)
 assert sizeof(NestedRegs) == sizeof([3]int)
 assert sizeof(Choice) == sizeof([1]int)
 assert sizeof(Fallback) == sizeof([4]int)
 assert sizeof(DeferredRegs) == sizeof([5]int)
 assert sizeof(EnabledRegs) == sizeof([2]int)
 assert sizeof(FileRegs) == sizeof([2]int)
 assert sizeof(Item) == sizeof(int)
}
'
	declarations := '
type Item = int
const chosen = "active"
$match @OS {
 "unsupported" { const Item = [1, 2]! }
 @OS {
  const enabled = true
  const Regs = [1, 2]!
  $if true {
   $match "nested" {
    "unused" { const Item = [1, 2]! }
    "nested" { const NestedRegs = [1, 2, 3]! }
   }
  }
 }
 $else {
  const Item = [1, 2]!
  fn unused() { println(@FILE) }
 }
}
$if enabled { const EnabledRegs = [1, 2]! }
$match chosen {
 "unused" { const Item = [1, 2]! }
 "active", "also" { const Choice = [1]! }
 $else { const Item = [1, 2]! }
}
$match false {
 true { const Item = [1, 2]! }
 $else { const Fallback = [1, 2, 3, 4]! }
}
$match int {
 int { const DeferredRegs = [1, 2, 3, 4, 5]! }
 $else { const OtherRegs = [6, 7]! }
}
$match @FILE {
 "__DECL_FILE__" { const FileRegs = [1, 2]! }
 $else { type FileRegs = int }
}
'
	os.write_file(main_file, source + declarations.replace('__DECL_FILE__',
		main_file.replace('\\', '\\\\').replace('"', '\\"')))!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_file)
	assert !p.diagnostics.any(it.severity == 'error:'), p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 16
	for i in [0, 2, 4, 6, 8, 10] {
		assert sizes[i].children_count == 1
	}
	assert !p.translated_sizeof_const_names[p.translated_sizeof_declaration_key('Item')]
	assert p.translated_sizeof_const_names[p.translated_sizeof_declaration_key('OtherRegs')]
	compiler := translated_sizeof_compiler(false)
	single := os.exec([...compiler, 'run', main_file])
	assert single.exit_code == 0, single.output
	write_translated_sizeof_lowercase_case(root)!
	os.write_file(main_file, source.replace_once('fn main()', 'fn check_matches()'))!
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { check_matches(); check_lowercase() }\n')!
	later_file := os.join_path(root, 'z.v')
	os.write_file(later_file, '@[translated]\nmodule main\n' + declarations.replace('__DECL_FILE__',
		later_file.replace('\\', '\\\\').replace('"', '\\"')))!
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), translated_sizeof_padding)!
	}
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_translated_sizeof_ignores_constants_from_other_modules() {
	dependency := 'dependency.v'
	main_file := 'main.v'
	mut p := Parser.new(pref.new_preferences())
	p.preload_source(dependency, 'module dependency\npub const item = [1, 2]!\n')
	p.preload_source(main_file, '@[translated]\nmodule main\ntype item = int\nfn main() { assert sizeof(item) == sizeof(int) }\n')
	p.parse_file(dependency)
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 2
	assert sizes[0].value_text() == 'item'
	assert sizes[0].children_count == 0
}

fn test_translated_postfix_before_complex_dereference_assignments() {
	targets := ['*state.dst++', '*state.dst[0]++', '*(state.dst)++', '*targets[0]++', '*get_target()++',
		'*(*cursor)++', '*dst']
	mut source := '@[translated]\nmodule main\n'
	for i, target in targets {
		source += 'fn check_${i}() {\nch := *src++\n${target} = ch\n}\n'
	}
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('translated_deref_assignment.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .fn_decl) == targets.len
}

const translated_sizeof_local_source = 'const c_record = [1, 2]!
fn main() {
 assert sizeof(c_record) > 0
 struct c_record { value int }
 assert sizeof(c_record) > 0
 if true {
  assert sizeof(c_union) > 0
  union c_union { first int second i64 }
 }
 other()
}
fn other() {
 c_union := [1, 2]!
 assert sizeof(c_union) == sizeof([2]int)
 assert sizeof(c_record) == sizeof([2]int)
}
'

fn test_translated_sizeof_function_local_types_keep_their_scope() ! {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('translated_sizeof_local.v', '@[translated]\nmodule main\n' + translated_sizeof_local_source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes[0].value_text().contains('c_record@local@')
	assert sizes[1].value_text() == sizes[0].value_text()
	assert sizes[2].value_text().contains('c_union@local@')
	assert sizes[3].children_count == 1
	assert sizes[5].children_count == 1
	run_translated_sizeof_cases([]string{}, 'check_local')!
}

fn test_translated_sizeof_declaration_cache_is_scoped_and_refreshed() {
	sources := []string{len: 8, init: '@[translated]\nmodule main\nfn use_${index}() { _ = sizeof(c_value) }\n'}
	mut p := Parser.new(pref.new_preferences())
	for module_index in 0 .. 2 {
		dir := 'module_${module_index}'
		mut paths := []string{cap: sources.len + 1}
		for i, source in sources {
			path := os.join_path(dir, 'use_${i}.v')
			p.preload_source(path, source)
			paths << path
		}
		declaration := os.join_path(dir, 'declaration.v')
		paths << declaration
		for is_type in [true, false] {
			p.preload_source(declaration, if is_type {
				'module main\nstruct c_value { value int }\n'
			} else {
				'module main\nconst c_value = 7\n'
			})
			start := p.a.nodes.len
			p.parse_files(paths)
			assert p.diagnostics.len == 0, p.diagnostics.str()
			sizes := p.a.nodes[start..].filter(it.kind == .sizeof_expr)
			assert sizes.len == 8
			assert sizes.all((it.children_count == 0) == is_type)
			assert p.translated_sizeof_scanned_modules.len == 1
		}
	}
}

const translated_sizeof_attributes_source = 'fn check_attributes() {
 $if feature ? {
  assert sizeof(AttributedItem) == sizeof([2]int)
 } $else {
  assert sizeof(AttributedItem) == sizeof(int)
 }
}
@[if feature ?]
const AttributedItem = [1, 2]!
@[if !feature ?]
type AttributedItem = int
'

fn translated_sizeof_metadata_source(index int, condition string) string {
	return 'fn check_metadata_${index}() {
 assert sizeof(MetadataRegs${index}) == sizeof([2]int)
 assert sizeof(MetadataItem${index}) == sizeof(int)
 assert sizeof(metadata_item_${index}) == sizeof(int)
}
$if ${condition} {
 const MetadataRegs${index} = [1, 2]!
 type MetadataItem${index} = int
 type metadata_item_${index} = int
} $else {
 const MetadataOtherRegs${index} = [1, 2, 3]!
 const MetadataItem${index} = [1, 2, 3]!
 const metadata_item_${index} = [1, 2, 3]!
}
'
}

const translated_sizeof_metadata_else_source = 'fn check_metadata_else() { assert sizeof(MetadataElseRegs) == sizeof([2]int) }
$if sizeof(int) == 0 {
 const MetadataElseOtherRegs = [1, 2, 3]!
} $else {
 const MetadataElseRegs = [1, 2]!
}
'

fn test_translated_sizeof_resolves_deferred_constants_and_types() ! {
	for flags in [[]string{}, ['-no-parallel']] {
		run_translated_sizeof_cases(flags, 'check_metadata_0', 'check_metadata_1',
			'check_selected_kind', 'check_compound')!
	}
}

fn test_translated_sizeof_indexes_constants_in_the_deferred_else_branch() ! {
	run_translated_sizeof_cases([]string{}, 'check_metadata_else')!
}

fn write_translated_sizeof_enum_cases(root string, declared_in_sibling bool) ! {
	name := if declared_in_sibling { 'sibling' } else { 'same' }
	suffix := name.capitalize()
	alias := 'color_${name}'
	declarations := 'enum Color${suffix} as u16 { red }
type Alias${suffix} = Color${suffix}
type ${alias} = Color${suffix}
@[flag]
enum Permission${suffix} { read write }
struct Record${suffix} { red [2]u8 }
'
	source := '@[translated]
module main
import definitions as imported
const color_size_${name} = sizeof(Color${suffix}.red)
fn shadow_${name}(${alias} Record${suffix}) { assert sizeof(${alias}.red) == sizeof([2]u8) }
fn check_enum_${name}() {
 assert sizeof(Color${suffix}.red) == sizeof(Color${suffix})
 assert color_size_${name} == sizeof(Color${suffix})
 assert sizeof(Alias${suffix}.red) == sizeof(Color${suffix})
 assert sizeof(${alias}.red) == sizeof(Color${suffix})
 assert sizeof(Permission${suffix}.read | Permission${suffix}.write) == sizeof(Permission${suffix})
 assert sizeof(imported.Imported.red) == sizeof(imported.Imported)
 assert sizeof(imported.Record) == sizeof(i64)
 shadow_${name}(Record${suffix}{})
}
'
	if declared_in_sibling {
		os.write_file(os.join_path(root, 'z_enum_${name}.v'), '@[translated]\nmodule main\n' +
			declarations)!
	}
	os.write_file(os.join_path(root, 'a_enum_${name}.v'), source + if declared_in_sibling {
		''
	} else {
		declarations
	})!
}

fn test_translated_sizeof_enum_members_and_qualified_operands() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_enum_members_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'definitions'))!
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sizeof_enum_members' }")!
	os.write_file(os.join_path(root, 'definitions', 'color.v'), 'module definitions
pub enum Imported as u32 { red }
pub struct Record { value i64 }
')!
	write_translated_sizeof_enum_cases(root, false)!
	write_translated_sizeof_enum_cases(root, true)!
	os.write_file(os.join_path(root, 'values', 'values.v'), '@[translated]
module values
pub const regs = [1, 2]!
pub const Regs = [1, 2, 3]!
pub type count = u16
pub type Count = u32
pub struct Box[T] { value T }
$if int is $int { pub const Chosen = [1, 2]! } $else { pub type Chosen = int }
')!
	os.write_file(os.join_path(root, 'qualified.v'), '@[translated]
module main
import values as foo
const count_bytes = sizeof(foo.Count)
const regs_bytes = sizeof(foo.regs)
fn check_qualified() {
	_ = foo.Box[u64]{}
 assert sizeof(foo.regs) == sizeof([2]int)
 assert sizeof(foo.Regs) == sizeof([3]int)
 assert sizeof(foo.Chosen) == sizeof([2]int)
 assert sizeof(foo.regs[0]) == sizeof(int)
 assert sizeof(foo.count) == sizeof(u16)
 assert sizeof(foo.Count) == sizeof(u32)
 assert sizeof(foo.Box[u64]) == sizeof(u64)
 assert count_bytes == sizeof(u32)
 assert regs_bytes == sizeof([2]int)
}

')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn main() { check_enum_same(); check_enum_sibling(); check_qualified() }
')!
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), translated_sizeof_padding)!
	}
	compiler := translated_sizeof_compiler(false)
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn translated_sizeof_deferred_case(index int, condition string, then_decl string, else_decl string,
	expected string) string {
	// Give each case its own names and keep the declarations after the sizeof uses.
	return 'const chosen_size_${index} = sizeof(Item${index})
fn check_${index}(int string) {
 assert sizeof(Item${index}) == chosen_size_${index}
 assert sizeof(int) == sizeof(string)
}
fn run_${index}() {
 assert sizeof(Item${index}) == sizeof(${expected})
 assert chosen_size_${index} == sizeof(${expected})
 check_${index}("")
}
$if ${condition} { ${then_decl} } $else { ${else_decl} }
'
}

fn translated_sizeof_selected_kind_source() string {
	mut source := ''
	mut calls := []string{cap: 4}
	for condition in ['int is $int', 'int is $float'] {
		for const_in_then in [true, false] {
			index := calls.len
			constant := 'const Item${index} = [1, 2]!'
			alias := 'type Item${index} = int'
			then_decl := if const_in_then { constant } else { alias }
			else_decl := if const_in_then { alias } else { constant }
			expected := if (condition == 'int is $int') == const_in_then {
				'[2]int'
			} else {
				'int'
			}
			source += translated_sizeof_deferred_case(index, condition, then_decl, else_decl,
				expected)
			calls << 'run_${index}()'
		}
	}
	return source + 'fn check_selected_kind() { ${calls.join('; ')} }\n'
}

fn write_translated_sizeof_typed_only_case(root string) ! {
	os.write_file(os.join_path(root, 'typed_only.h'), '#include <stdint.h>
#define Earlier ((uint16_t)0)
#define Foo ((intptr_t)0)
#define Grouped ((uint64_t[2]){0, 0})
#define Callback ((intptr_t (*)(intptr_t))0)
')!
	main_file := os.join_path(root, 'a_typed_only.c.v')
	source := '@[translated]
module main
#include "@VMODROOT/typed_only.h"
const Earlier u16
type Disabled = int
fn main() {
 assert sizeof(Earlier) == sizeof(u16)
 assert sizeof(Foo) == sizeof(int)
 assert sizeof(Grouped) == sizeof([2]u64)
 assert sizeof(Callback) == sizeof(fn (int) int)
 assert sizeof(Mixed) == sizeof([2]int)
 assert sizeof(Disabled) == sizeof(int)
}
'
	declarations := '
const Foo int
const (
 Grouped [2]u64
 Callback fn (int) int
 Mixed = [1, 2]!
)
@[if false]
const Disabled [2]int
'
	os.write_file(main_file, source + declarations)!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 12
	for i in [0, 2, 4, 6, 8] {
		assert sizes[i].children_count == 1
	}
	assert sizes[10].children_count == 0
	single := os.exec([...translated_sizeof_compiler(false), 'run', main_file])
	assert single.exit_code == 0, single.output
	os.write_file(main_file, source.replace_once('fn main()', 'fn check_typed_only()'))!
	os.write_file(os.join_path(root, 'z_typed_only.c.v'), '@[translated]\nmodule main\n' + declarations)!
}

fn test_translated_sizeof_selects_deferred_header_constant_or_type() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_header_kind_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sizeof_header_kind' }")!
	write_translated_sizeof_typed_only_case(root)!
	path := os.join_path(root, 'a.c.v')
	later := os.join_path(root, 'z.c.v')
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), translated_sizeof_padding)!
	}
	mut header := '#include <stdint.h>\n'
	mut constants := ''
	mut assertions := ''
	mut same_file := ''
	mut sibling_file := ''
	mut index := 0
	for in_same_file in [true, false] {
		for condition in ['int is $int', 'int is $float'] {
			for const_in_then in [true, false] {
				header += '#define Item${index} ((int64_t)0)\n#define Pair${index} ((int64_t[2]){0, 0})\n'
				constant := 'const Item${index} i64\nconst (\n Pair${index} [2]i64\n)'
				alias := 'type Item${index} = u8\ntype Pair${index} = u16'
				then_decl := if const_in_then { constant } else { alias }
				else_decl := if const_in_then { alias } else { constant }
				selected := (condition == 'int is $int') == const_in_then
				expected_item := if selected { 'i64' } else { 'u8' }
				expected_pair := if selected { '[2]i64' } else { 'u16' }
				constants += 'const chosen_size_${index} = sizeof(Item${index})\n'
				assertions += ' assert sizeof(Item${index}) == sizeof(${expected_item})
 assert chosen_size_${index} == sizeof(${expected_item})
 assert sizeof(Pair${index}) == sizeof(${expected_pair})
'
				block := '
$if ${condition} {
${then_decl}
} $else {
${else_decl}
}
'
				if in_same_file {
					same_file += block
				} else {
					sibling_file += block
				}
				index++
			}
		}
	}
	os.write_file(os.join_path(root, 'header.h'), header)!
	source := '@[translated]
module main
#include "@VMODROOT/header.h"
${constants}
fn main() {
 check_typed_only()
${assertions}
}
'
	os.write_file(path, source + same_file)!
	os.write_file(later, '@[translated]\nmodule main\n' + sibling_file)!
	binary := os.join_path(root, 'sizeof_header')
	c_file := '${binary}.c'
	args := [...translated_sizeof_compiler(true), '-nocache', '-b', 'c']
	mut checked_c := ''
	for flags in [[]string{}, ['-no-parallel']] {
		if flags.len > 0 {
			generated := os.exec([...args, ...flags, '-o', c_file, root])
			assert generated.exit_code == 0, generated.output
			if os.read_file(c_file)! == checked_c {
				continue
			}
		}
		result := os.exec([...args, ...flags, '-o', binary, 'run', root])
		assert result.exit_code == 0, result.output
		if flags.len == 0 {
			checked_c = os.read_file(c_file)!
		}
	}
}

const translated_sizeof_compound_source = 'fn check_compound() {
 assert sizeof(ItemThen + 0) == sizeof(i64)
 assert sizeof(ItemThen * 2) == sizeof(i64)
 assert sizeof(ItemElse + 0) == sizeof(i64)
 assert sizeof(ItemElse * 2) == sizeof(i64)
}
$if int is $int { const ItemThen = i64(1) } $else { type ItemThen = u8 }
$if int is $float { type ItemElse = u8 } $else { const ItemElse = i64(1) }
'

fn test_translated_sizeof_selects_deferred_global_or_type() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_global_kind_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	mut source := '@[translated]\nmodule main\n'
	mut calls := []string{cap: 4}
	for condition in ['int is $int', 'int is $float'] {
		for global_in_then in [true, false] {
			index := calls.len
			global := '__global Item${index} = [2]i64{}'
			alias := 'type Item${index} = u8'
			then_decl := if global_in_then { global } else { alias }
			else_decl := if global_in_then { alias } else { global }
			expected := if (condition == 'int is $int') == global_in_then { '[2]i64' } else { 'u8' }
			source += translated_sizeof_deferred_case(index, condition, then_decl, else_decl,
				expected)
			calls << 'run_${index}()'
		}
	}
	os.write_file(path, source + 'fn main() { ${calls.join('; ')} }\n')!
	compiler := translated_sizeof_compiler(false)
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, '-enable-globals', 'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_shared_sizeof_scan_preserves_deferred_sibling_constant_context() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_shared_context_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'sibling.v')
	os.write_file(path, 'module main\n$if enabled {\n const Choice = [2]u64{}\n} $else {\n type Choice = u8\n}\n')!
	shared := TranslatedSizeofShared.new()
	for share in [false, true, true] {
		mut p := Parser.new(pref.new_preferences())
		p.cur_module = 'main'
		if share { p.translated_sizeof_shared = shared }
		enabled_key := p.translated_sizeof_declaration_key('enabled')
		p.translated_sizeof_const_names[enabled_key] = true
		assert p.comptime_value('enabled') == none
		p.scan_translated_sizeof_sibling(path)
		choice_key := p.translated_sizeof_declaration_key('Choice')
		assert p.translated_sizeof_const_names[enabled_key]
		assert p.translated_sizeof_const_names[choice_key]
		assert p.translated_sizeof_type_names[p.translated_sizeof_type_key(flat.source_type_id('Choice'))]
	}
}

fn test_comptime_block_requires_final_expression() {
	for body in ['', 'n := 10'] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('comptime_block.v', 'fn main() { x := $comptime { ${body} } }')
		assert p.diagnostics.any(it.message == '`$comptime` block requires a final expression'), p.diagnostics.str()
	}
}
