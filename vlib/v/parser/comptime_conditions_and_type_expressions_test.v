module parser

import os
import strings
import v.flat
import v.pref
import v.workers

fn test_comptime_pkgconfig_function_keeps_dollar_prefix() {
	$if windows {
		// The deterministic probe below uses a POSIX shell helper.
		assert true
	} $else {
		root := os.join_path(os.temp_dir(), 'v3_comptime_pkgconfig_${os.getpid()}')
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
