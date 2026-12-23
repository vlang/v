module parser

import os
import v.flat
import v.pref
import v.scanner
import v.token

fn tmpl_header_test_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v_tmpl_header_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn test_template_header_parses_and_resolves_imports() {
	root := tmpl_header_test_root('resolve')
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'views'))!
	os.mkdir_all(os.join_path(root, 'web', 'models'))!
	os.write_file(os.join_path(root, 'views', 'views.v'), 'module views\n')!
	os.write_file(os.join_path(root, 'web', 'models', 'models.v'), 'module models\n')!
	template_path := os.join_path(root, 'templates', 'layouts', 'base.html')
	os.mkdir_all(os.dir(template_path))!
	os.write_file(template_path, '<!-- header -->\n@import views\n@import web.models as m { Page, Item }\n@params page &m.Page\n<div>@{page.title}</div>\n')!

	mut p := Parser.new(pref.new_preferences())
	header := p.load_template_header(template_path, true)
	assert p.pending_template_diagnostics.len == 0
	assert header.params.text == 'page &m.Page'
	assert header.params.line == 4
	assert header.imports.len == 2
	assert header.import_lines == [2, 3]
	assert header.imports[0].module_path == 'views'
	assert header.imports[0].alias == 'views'
	assert header.imports[0].selective.len == 0
	assert header.imports[0].resolved_dir == os.real_path(os.join_path(root, 'views'))
	assert header.imports[1].module_path == 'web.models'
	assert header.imports[1].alias == 'm'
	assert header.imports[1].selective == ['Page', 'Item']
	assert header.imports[1].resolved_dir == os.real_path(os.join_path(root, 'web', 'models'))
	line := '@import web.models as m { Page, Item }'
	spans := header.imports[1].selective_spans
	assert spans.len == 2
	assert line[spans[0].start..spans[0].end] == 'Page'
	assert line[spans[1].start..spans[1].end] == 'Item'
}

fn test_template_header_import_resolution_is_anchored_to_template_path() {
	root := tmpl_header_test_root('anchor')
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'views'))!
	os.write_file(os.join_path(root, 'views', 'views.v'), 'module views\n')!
	template_path := os.join_path(root, 'templates', 'card.html')
	os.mkdir_all(os.dir(template_path))!
	os.write_file(template_path, '@import views\n@params name string\n<p>@{name}</p>\n')!
	other_caller := os.join_path(root, 'web', 'page.v')
	os.mkdir_all(os.dir(other_caller))!
	os.write_file(other_caller, 'module web\n')!
	os.mkdir_all(os.join_path(root, 'web', 'views'))!
	os.write_file(os.join_path(root, 'web', 'views', 'views.v'), 'module views\n')!

	mut p := Parser.new(pref.new_preferences())
	first := p.resolve_template_import(os.real_path(template_path), 'views')
	second := p.resolve_template_import(os.real_path(template_path), 'views')
	assert first == os.real_path(os.join_path(root, 'views'))
	assert second == first
	// The caller's directory is not the resolution anchor: from `web/` the same
	// import resolves to `web/views`, while the template still resolves root/views.
	assert p.prefs.get_module_path('views', os.real_path(other_caller)) == os.real_path(os.join_path(root,
		'web', 'views'))
}

fn test_template_header_diagnostics() {
	root := tmpl_header_test_root('diagnostics')
	defer {
		os.rmdir_all(root) or {}
	}
	duplicate_path := os.join_path(root, 'duplicate.html')
	os.write_file(duplicate_path, '@import math\n@import math\n<p>ok</p>\n')!
	_, duplicate_diags := parse_template_header(duplicate_path)
	assert duplicate_diags.len == 1
	assert duplicate_diags[0].line == 2
	assert duplicate_diags[0].message.contains('more than once')

	malformed_path := os.join_path(root, 'malformed.html')
	os.write_file(malformed_path, '@import\n<p>ok</p>\n')!
	_, malformed_diags := parse_template_header(malformed_path)
	assert malformed_diags.len == 1
	assert malformed_diags[0].line == 1
	assert malformed_diags[0].message.contains('requires a module path')

	misplaced_path := os.join_path(root, 'misplaced.html')
	os.write_file(misplaced_path, '<div>ok</div>\n@import views\n')!
	_, misplaced_diags := parse_template_header(misplaced_path)
	assert misplaced_diags.len == 1
	assert misplaced_diags[0].line == 2
	assert misplaced_diags[0].message.contains('must be in the template header')

	css_path := os.join_path(root, 'css.html')
	os.write_file(css_path, '@import "x.css";\n@import url("y.css");\n<style>\n@import url("z.css");\n</style>\n')!
	css_header, css_diags := parse_template_header(css_path)
	assert css_header.imports.len == 0
	assert css_diags.len == 0

	duplicate_params_path := os.join_path(root, 'duplicate_params.html')
	os.write_file(duplicate_params_path, '@params a string\n@params b string\n<p>@{a}</p>\n')!
	_, duplicate_params_diags := parse_template_header(duplicate_params_path)
	assert duplicate_params_diags.len == 1
	assert duplicate_params_diags[0].line == 2
	assert duplicate_params_diags[0].message.contains('only once')

	misplaced_params_path := os.join_path(root, 'misplaced_params.html')
	os.write_file(misplaced_params_path, '<p>ok</p>\n@params name string\n')!
	_, misplaced_params_diags := parse_template_header(misplaced_params_path)
	assert misplaced_params_diags.len == 1
	assert misplaced_params_diags[0].line == 2
	assert misplaced_params_diags[0].message.contains('must be in the template header')

	comment_path := os.join_path(root, 'comment.html')
	os.write_file(comment_path, '@import math // trailing comment\n<p>ok</p>\n')!
	comment_header, comment_diags := parse_template_header(comment_path)
	assert comment_diags.len == 1
	assert comment_diags[0].kind == .import_invalid
	assert comment_diags[0].message.contains('unexpected text after `@import`')
	assert comment_header.imports.len == 0

	semicolon_path := os.join_path(root, 'semicolon.html')
	os.write_file(semicolon_path, '@import math;\n<p>ok</p>\n')!
	semicolon_header, semicolon_diags := parse_template_header(semicolon_path)
	assert semicolon_diags.len == 0
	assert semicolon_header.imports.len == 1
	assert semicolon_header.imports[0].module_path == 'math'

	garbage_path := os.join_path(root, 'garbage.html')
	os.write_file(garbage_path, '@import math; garbage\n<p>ok</p>\n')!
	_, garbage_diags := parse_template_header(garbage_path)
	assert garbage_diags.len == 1
	assert garbage_diags[0].kind == .import_invalid
	assert garbage_diags[0].message.contains('unexpected text after `@import`')

	raw_path := os.join_path(root, 'raw.html')
	os.write_file(raw_path, '<script>\n@import math\n@params x string\n</script>\n')!
	raw_header, raw_diags := parse_template_header(raw_path)
	assert raw_diags.len == 0
	assert raw_header.imports.len == 0

	txt_path := os.join_path(root, 'raw.txt')
	os.write_file(txt_path, '<script>\n@import math\n</script>\n')!
	_, txt_diags := parse_template_header(txt_path)
	assert txt_diags.len == 1
	assert txt_diags[0].kind == .import_misplaced
	assert txt_diags[0].line == 2

	missing_path := os.join_path(root, 'missing.html')
	os.write_file(missing_path, '@import definitely_missing_module\n@params x string\n<p>@{x}</p>\n')!
	mut p := Parser.new(pref.new_preferences())
	header := p.load_template_header(missing_path, true)
	assert header.imports.len == 1
	assert header.imports[0].resolved_dir == ''
	assert p.deferred_header_diagnostics.len == 1
	p.flush_deferred_header_diagnostics()
	assert p.diagnostics.len == 1
	assert p.diagnostics[0].line == 1
	assert p.diagnostics[0].file == os.real_path(missing_path)
	assert p.diagnostics[0].message.contains('not found')
}

fn test_template_header_diagnostics_reach_parser() {
	root := tmpl_header_test_root('parser_diag')
	defer {
		os.rmdir_all(root) or {}
	}
	template_path := os.join_path(root, 'missing_import.html')
	os.write_file(template_path, '@import definitely_missing_module\n@params x string\n<p>@{x}</p>\n')!
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, "module main\n\nimport x.templating.html\n\nfn main() {\n\tprintln(\$html('missing_import.html', 'x'))\n}\n")!

	mut p := Parser.new(pref.new_preferences())
	p.parse_file(source_path)
	assert p.diagnostics.len == 1
	assert p.diagnostics[0].message.contains('template import "definitely_missing_module" not found')
	assert p.diagnostics[0].line == 1
	assert os.real_path(p.diagnostics[0].file) == os.real_path(template_path)
	// finalize_typed_templates is idempotent for callers that also call it explicitly.
	p.finalize_typed_templates()
	assert p.diagnostics.len == 1
}

fn test_internal_template_file_marker_is_strict() {
	assert is_internal_template_file('/project/templates/card.html.__v_template___v_html_0123456789abcdef0123456789abcdef')
	assert !is_internal_template_file('/project/.__v_template_dir/card.html')
	assert !is_internal_template_file('/project/card.__v_template_other.html')
	assert !is_internal_template_file('/project/card.html.__v_template___v_html_short')
	assert !is_internal_template_file('/project/card.html.__v_template___v_html_0123456789abcdef')
	assert flat.internal_template_file_node('/project/x').is_internal_template_file_node()
	assert !flat.Node{
		kind:  .file
		value: '/project/templates/card.html.__v_template___v_html_0123456789abcdef0123456789abcdef'
	}.is_internal_template_file_node()
}

fn test_typed_template_parser_context_isolates_parser_state() {
	mut p := Parser.new(pref.new_preferences())
	p.cur_file = 'main.v'
	p.cur_module = 'main'
	p.global_names = map[string]bool{}
	p.global_names['caller_global'] = true
	p.comptime_string_consts = map[string]bool{}
	p.comptime_string_consts['main.path'] = true
	p.comptime_string_imports = map[string]string{}
	p.comptime_string_imports['alias'] = 'some.module'
	p.comptime_const_values = map[string]string{}
	p.comptime_const_values['main.chosen'] = "'yes'"
	p.named_variant_import_types = map[u64]bool{}
	p.named_variant_import_types[u64(1)] = true
	p.named_variant_import_scans = map[string]bool{}
	p.named_variant_import_scans['scan'] = true
	p.may_have_local_types = true
	p.in_select_branch_condition = 2
	p.in_match_branch_condition = 3
	p.in_array_literal = 4
	p.inside_array_init_type_expr = true
	p.in_struct_init_value = 5
	p.in_enum_field_value = 6
	p.seen_default_param_value = true
	p.unsupported_inline_asm_guards = map[int]bool{}
	p.unsupported_inline_asm_guards[7] = true
	p.cross_asm_arch = 'arm64'
	p.cross_asm_pair = true
	p.anonymous_aggregate_scope = 'scope'
	p.anonymous_aggregate_scope_file = 'main.v'
	p.accepted_line_directives[1] = true

	saved := p.enter_typed_template_parser_context('synthetic', TemplateHeader{}, '__v_html')
	assert p.global_names.len == 0
	assert p.comptime_string_consts.len == 0
	assert p.comptime_string_imports.len == 0
	assert p.comptime_const_values.len == 0
	assert p.named_variant_import_types.len == 0
	assert p.named_variant_import_scans.len == 0
	assert !p.may_have_local_types
	assert p.in_select_branch_condition == 0
	assert p.in_match_branch_condition == 0
	assert p.in_array_literal == 0
	assert !p.inside_array_init_type_expr
	assert p.in_struct_init_value == 0
	assert p.in_enum_field_value == 0
	assert !p.seen_default_param_value
	assert p.unsupported_inline_asm_guards.len == 0
	assert p.cross_asm_arch == ''
	assert !p.cross_asm_pair
	assert p.anonymous_aggregate_scope == ''
	assert p.anonymous_aggregate_scope_file == ''
	assert p.accepted_line_directives.len == 0
	assert p.imported_module_names['__v_html']
	assert p.imported_module_names['html']

	p.leave_typed_template_parser_context(saved)
	assert p.global_names['caller_global']
	assert p.comptime_string_consts['main.path']
	assert p.comptime_string_imports['alias'] == 'some.module'
	assert p.comptime_const_values['main.chosen'] == "'yes'"
	assert p.named_variant_import_types[u64(1)]
	assert p.named_variant_import_scans['scan']
	assert p.may_have_local_types
	assert p.in_select_branch_condition == 2
	assert p.in_match_branch_condition == 3
	assert p.in_array_literal == 4
	assert p.inside_array_init_type_expr
	assert p.in_struct_init_value == 5
	assert p.in_enum_field_value == 6
	assert p.seen_default_param_value
	assert p.unsupported_inline_asm_guards[7]
	assert p.cross_asm_arch == 'arm64'
	assert p.cross_asm_pair
	assert p.anonymous_aggregate_scope == 'scope'
	assert p.anonymous_aggregate_scope_file == 'main.v'
	assert p.accepted_line_directives[1]
}

fn test_typed_template_function_names_use_path_and_mode() {
	root := tmpl_header_test_root('names')
	defer {
		os.rmdir_all(root) or {}
	}
	a := os.join_path(root, 'alpha', 'index.html')
	b := os.join_path(root, 'beta', 'index.html')
	hyphen := os.join_path(root, 'foo-bar.html')
	underscore := os.join_path(root, 'foo_bar.html')
	for path in [a, b, hyphen, underscore] {
		os.mkdir_all(os.dir(path))!
		os.write_file(path, '<p>ok</p>')!
	}
	mut p := Parser.new(pref.new_preferences())
	name_a := p.typed_template_fn_name(a)
	name_a_again := p.typed_template_fn_name(a)
	name_b := p.typed_template_fn_name(b)
	name_hyphen := p.typed_template_fn_name(hyphen)
	name_underscore := p.typed_template_fn_name(underscore)
	assert name_a == name_a_again
	assert name_a != name_b
	assert name_hyphen != name_underscore
}

fn test_template_builder_name_avoids_whole_identifier_collisions() {
	header := TemplateHeader{
		params: TemplateParams{
			text: '__v_html_buf_0 string, __v_html_buf_0_parts string'
		}
	}
	name, next := next_template_builder_name('__v_html_buf_', 0, header, ['<p>__v_html_buf_0</p>'], '')
	assert name == '__v_html_buf_0_'
	assert next == 1
	assert !template_contains_identifier(name, '__v_html_buf_0')
	assert !template_contains_identifier('${name}_parts', '__v_html_buf_0_parts')
}

fn test_typed_template_names_are_checkout_independent() {
	root := tmpl_header_test_root('relocation')
	defer {
		os.rmdir_all(root) or {}
	}
	root_a := os.join_path(root, 'checkout-a')
	root_b := os.join_path(root, 'checkout-b')
	path_a := os.join_path(root_a, 'templates', 'index.html')
	path_b := os.join_path(root_b, 'templates', 'index.html')
	for path in [path_a, path_b] {
		os.mkdir_all(os.dir(path))!
		os.write_file(path, '<p>ok</p>')!
	}
	mut prefs_a := pref.new_preferences()
	prefs_a.module_resolution_root = root_a
	mut prefs_b := pref.new_preferences()
	prefs_b.module_resolution_root = root_b
	mut p_a := Parser.new(prefs_a)
	mut p_b := Parser.new(prefs_b)
	assert p_a.typed_template_fn_name(path_a) == p_b.typed_template_fn_name(path_b)
}

fn test_template_incremental_fn_key_uses_real_path() {
	root := tmpl_header_test_root('key')
	defer {
		os.rmdir_all(root) or {}
	}
	a := os.join_path(root, 'a', 'index.html')
	b := os.join_path(root, 'b', 'index.html')
	for path in [a, b] {
		os.mkdir_all(os.dir(path))!
		os.write_file(path, '<p>ok</p>')!
	}
	assert flat.template_incremental_fn_key(os.real_path(a)) == flat.template_incremental_fn_key(os.real_path(a))
	assert flat.template_incremental_fn_key(os.real_path(a)) != flat.template_incremental_fn_key(os.real_path(b))
}

fn test_internal_template_file_node_round_trips_source_path() {
	path := '/tmp/example.html.__v_template___v_html_${'0'.repeat(32)}'
	node := flat.internal_template_file_node(path)
	assert node.is_internal_template_file_node()
	assert !node.skip_ownership_drops()
	assert !node.is_static_type_method()
	assert flat.internal_template_source_path(node.value) == '/tmp/example.html'
}

fn test_hidden_template_import_is_recognized() {
	mut p := Parser.new(pref.new_preferences())
	p.has_template_module_import = true
	id := p.add_hidden_template_module_import()
	node := p.a.nodes[int(id)]
	assert node.is_hidden_template_import()
	assert node.value == internal_template_module_name
	assert !node.pos.is_valid()
	user_import := flat.Node{
		kind:  .import_decl
		value: 'math'
	}
	assert !user_import.is_hidden_template_import()
}

fn test_template_header_simple_text_comment_does_not_hide_misplaced_params() {
	root := tmpl_header_test_root('txt_comment_params')
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'page.txt')
	os.write_file(path, '<!-- literal\n@params x string\n<p>@{x}</p>\n')!
	header, diagnostics := parse_template_header(path)
	assert header.params.text == ''
	assert diagnostics.len == 1
	assert diagnostics[0].kind == .params_misplaced
	assert diagnostics[0].line == 2
}

fn test_template_header_invalid_import_script_does_not_hide_misplaced_import() {
	root := tmpl_header_test_root('header_script_comment')
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'page.html')
	os.write_file(path, '@import math // <script>\n<p>ok</p>\n@import os\n')!
	header, diagnostics := parse_template_header(path)
	assert header.imports.len == 0
	assert diagnostics.len == 2
	assert diagnostics[0].kind == .import_invalid
	assert diagnostics[0].line == 1
	assert diagnostics[1].kind == .import_misplaced
	assert diagnostics[1].line == 3
}

fn test_template_header_double_slash_is_not_a_comment() {
	root := tmpl_header_test_root('double_slash_literal')
	defer {
		os.rmdir_all(root) or {}
	}
	content_path := os.join_path(root, 'content.html')
	os.write_file(content_path, '// note\n@params name string\n<p>@{name}</p>\n')!
	content_header, content_diags := parse_template_header(content_path)
	assert content_header.params.text == ''
	assert content_diags.len == 1
	assert content_diags[0].kind == .params_misplaced
	assert content_diags[0].line == 2

	params_path := os.join_path(root, 'params.html')
	os.write_file(params_path, '@params name string // note\n<p>@{name}</p>\n')!
	params_header, params_diags := parse_template_header(params_path)
	assert params_diags.len == 0
	assert params_header.params.text == 'name string // note'
}

fn test_legacy_template_builder_name_checks_template_lines() {
	root := tmpl_header_test_root('legacy_builder_lines')
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'page.html')
	os.write_file(path, r'<p>${v3tmpl_0()}</p>' + '\n')!
	mut p := Parser.new(pref.new_preferences())
	tmpl := flat.Node{
		kind:  .veb_template
		value: path
		typ:   flat.source_type_id('tmpl')
	}
	bname, _, _, _, _ := p.veb_template_builder_source(tmpl)
	assert bname != 'v3tmpl_0'
	assert bname.starts_with('v3tmpl_0_')
}

fn test_template_param_names_are_cached_and_parser_backed() {
	mut p := Parser.new(pref.new_preferences())
	names := p.template_param_names('item &Item, mut opts Opts')
	assert names == ['item', 'opts']
	assert p.template_param_names('item &Item, mut opts Opts') == names
}

fn test_template_parser_probe_reset_clears_accumulated_state() {
	mut p := Parser.new(pref.new_preferences())
	mut probe := p.template_parser_probe()
	probe.parsed_v_files = 3
	probe.parsed_v_file_paths << '/tmp/a.v'
	probe.parsed_v_header_files = 2
	probe.parsed_v_header_file_paths << '/tmp/a.vh'
	probe.diagnostic_limit_reached = true
	probe.imported_module_names['math'] = true
	probe.imported_module_aliases['math'] = 'math'
	probe.template_headers['x'] = TemplateHeaderCacheEntry{}
	probe.template_identity_cache['x'] = 'y'
	probe.tmpl_import_cache['x'] = 'y'
	probe.typed_html_plans['x'] = [TypedHtmlLinePlan{}]
	probe.template_param_names_cache['x'] = ['a']
	probe.reported_template_diagnostics['x'] = true
	probe.deferred_header_diagnostics['x'] = TemplateDiagnostic{}
	probe.emitted_typed_templates['x'] = true
	probe.template_requests['x'] = TemplateRequest{}
	mut probe_file_set := token.FileSet.new()
	probe_file := probe_file_set.add_file('x', 1)
	probe.typed_template_sources['x'] = RegisteredTemplateSource{
		file: probe_file
	}
	probe.html_template_stack << 'x'
	probe.has_template_module_import = true
	probe.template_module_call_alias = 'stale_alias'
	probe.accepted_line_directives[1] = true
	probe.pending_template_diagnostics << TemplateDiagnostic{
		message: 'stale'
	}
	probe.a.source_texts[1] = 'stale'
	probe.a.file_index_incomplete = true
	probe.a.missing_imports[1] = 'stale'
	probe.a.export_fn_names['x'] = 'stale'
	probe.diagnostics << Diagnostic{
		message: 'stale'
	}
	reset_template_probe(mut probe)
	assert probe.parsed_v_files == 0
	assert probe.parsed_v_file_paths.len == 0
	assert probe.parsed_v_header_files == 0
	assert probe.parsed_v_header_file_paths.len == 0
	assert !probe.diagnostic_limit_reached
	assert probe.imported_module_names.len == 0
	assert probe.imported_module_aliases.len == 0
	assert probe.template_headers.len == 0
	assert probe.template_identity_cache.len == 0
	assert probe.tmpl_import_cache.len == 0
	assert probe.typed_html_plans.len == 0
	assert probe.template_param_names_cache.len == 0
	assert probe.reported_template_diagnostics.len == 0
	assert probe.deferred_header_diagnostics.len == 0
	assert probe.emitted_typed_templates.len == 0
	assert probe.template_requests.len == 0
	assert probe.typed_template_sources.len == 0
	assert probe.html_template_stack.len == 0
	assert !probe.has_template_module_import
	assert probe.template_module_call_alias == ''
	assert probe.accepted_line_directives.len == 0
	assert probe.pending_template_diagnostics.len == 0
	assert probe.a.nodes.len == 0
	assert probe.a.source_texts.len == 0
	assert probe.a.missing_imports.len == 0
	assert probe.a.export_fn_names.len == 0
	assert !probe.a.file_index_incomplete
	assert probe.diagnostics.len == 0
}

fn test_template_parser_probe_uses_parent_preferences() {
	mut prefs := pref.new_preferences()
	prefs.user_defines = ['template_probe_flag']
	mut p := Parser.new(prefs)
	probe := p.template_parser_probe()
	assert probe.prefs == p.prefs
	assert probe.prefs.user_defines == ['template_probe_flag']
}

fn test_template_header_css_import_with_script_does_not_hide_misplaced_import() {
	root := tmpl_header_test_root('css_import_script')
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'page.html')
	os.write_file(path, '@import url("<script>");\n@import os\n')!
	header, diagnostics := parse_template_header(path)
	assert header.imports.len == 0
	assert diagnostics.len == 1
	assert diagnostics[0].kind == .import_misplaced
	assert diagnostics[0].line == 2
}

fn test_template_parser_probe_clears_stale_scanner_diagnostics() {
	mut p := Parser.new(pref.new_preferences())
	mut probe := p.template_parser_probe()
	probe.s.diagnostics << scanner.Diagnostic{
		offset:  0
		end:     1
		message: 'stale scanner diagnostic'
	}
	probe.s.line_directive_offsets << 0
	reset_template_probe(mut probe)
	assert probe.s.diagnostics.len == 0
	assert probe.s.line_directive_offsets.len == 0
	// The next valid import must not inherit the previous probe's scanner diagnostic.
	imp, message := parse_template_import_line(mut probe, '/tmp/probe_page.html', '@import math',
		1, 0)
	assert message == ''
	assert imp.module_path == 'math'
}

fn test_template_parser_probe_reuse_does_not_accumulate_parsed_files() {
	mut p := Parser.new(pref.new_preferences())
	first := p.template_param_names('first int')
	second := p.template_param_names('second string')
	assert first == ['first']
	assert second == ['second']
	probe := p.template_parser_probe()
	assert probe.parsed_v_file_paths.len == 1
	assert probe.parsed_v_file_paths[0] == '<template-params>.v'
}

fn test_template_header_diagnostics_are_sorted_with_body_diagnostics() {
	root := tmpl_header_test_root('diag_order')
	defer {
		os.rmdir_all(root) or {}
	}
	template_path := os.join_path(root, 'page.html')
	os.write_file(template_path, "@import definitely_missing_module\n@include 'missing.html'\n")!
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, "module main\n\nimport x.templating.html\n\nfn main() {\n\tprintln(\$html('page.html'))\n}\n")!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(source_path)
	assert p.diagnostics.len == 2, p.diagnostics.str()
	assert p.diagnostics[0].line == 1
	assert p.diagnostics[0].message.contains('not found')
	assert p.diagnostics[1].line == 2
	assert p.diagnostics[1].message.contains('@include')
}

fn test_typed_template_names_fall_back_to_working_directory_root() {
	root := tmpl_header_test_root('cwd_relocation')
	defer {
		os.rmdir_all(root) or {}
	}
	root_a := os.join_path(root, 'checkout-a')
	root_b := os.join_path(root, 'checkout-b')
	path_a := os.join_path(root_a, 'templates', 'index.html')
	path_b := os.join_path(root_b, 'templates', 'index.html')
	for path in [path_a, path_b] {
		os.mkdir_all(os.dir(path))!
		os.write_file(path, '<p>ok</p>')!
	}
	old_cwd := os.getwd()
	defer {
		os.chdir(old_cwd) or {}
	}
	os.chdir(root_a)!
	mut p_a := Parser.new(pref.new_preferences())
	name_a := p_a.typed_template_fn_name(path_a)
	os.chdir(root_b)!
	mut p_b := Parser.new(pref.new_preferences())
	name_b := p_b.typed_template_fn_name(path_b)
	assert name_a == name_b
}
