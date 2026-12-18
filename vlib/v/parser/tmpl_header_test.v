module parser

import os
import v.flat
import v.pref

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
	os.write_file(template_path, '<!-- header -->\n@import views\n@import web.models as m { Page, Item }\n@params page &m.Page\n<div>\${page.title}</div>\n')!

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
	os.write_file(template_path, '@import views\n@params name string\n<p>\${name}</p>\n')!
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
	os.write_file(duplicate_params_path, '@params a string\n@params b string\n<p>\${a}</p>\n')!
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
	assert comment_diags.len == 0
	assert comment_header.imports.len == 1
	assert comment_header.imports[0].end == '@import math'.len

	missing_path := os.join_path(root, 'missing.html')
	os.write_file(missing_path, '@import definitely_missing_module\n@params x string\n<p>\${x}</p>\n')!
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
	os.write_file(template_path, '@import definitely_missing_module\n@params x string\n<p>\${x}</p>\n')!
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
}
