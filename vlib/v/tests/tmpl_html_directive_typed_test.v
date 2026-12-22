module main

import x.templating.html
import tmpl_html { Card }

fn test_html_directive_renders_typed_partial() {
	items := [Card{ name: '<x>' }, Card{ name: 'b' }]
	out := $html('tmpl_html/list.html', items).str()
	assert out.contains('<li>&lt;x&gt;</li>')
	assert out.contains('<li>b</li>')
}

fn test_html_directive_inline() {
	items := [Card{ name: '<x>' }]
	out := $html('tmpl_html/list_inline.html', items).str()
	assert out.trim_space() == '<ul><li>&lt;x&gt;</li>\n</ul>'
}

fn test_html_directive_in_untyped_parent() {
	item := Card{ name: '<x>' }
	out := $html('tmpl_html/untyped_parent_ok.html', item).str()
	assert out.contains('<li>&lt;x&gt;</li>')
}

fn test_html_directive_path_requires_the_extension() {
	// The path names the file exactly: `$html` and `@include` never append `.html`. The
	// missing-extension diagnostic is covered by
	// `vlib/v/parser/tests/tmpl_html_at_extension_hint_err.*`.
	items := [Card{ name: '<x>' }]
	out := $html('tmpl_html/list_ext.html', items).str()
	assert out.contains('<li>&lt;x&gt;</li>')
}

fn test_html_directive_trailing_struct_args() {
	items := [Card{ name: '<x>' }]
	out := $html('tmpl_html/list_struct.html', items).str()
	assert out.contains('<li title="T">&lt;x&gt;</li>')
}

fn test_html_directive_skips_escaped_calls_and_interpolation_strings() {
	item := Card{ name: '<x>' }
	out := $html('tmpl_html/escaped_call.html', item).str()
	assert out.trim_space() == "@include('missing.html') @include(missing) <li>&lt;x&gt;</li>"
}

fn test_typed_html_direct_struct_literal() {
	out := $html('tmpl_html/card.html', Card{ name: '<x>' }).str()
	assert out.trim_space() == '<li>&lt;x&gt;</li>'
}

fn test_html_directive_in_zero_arg_parent() {
	out := $html('tmpl_html/zero_arg_parent.html').str()
	assert out.contains('<ul><p>%title</p>')
}

fn test_html_template_import_is_independent_of_caller_imports() {
	out := $html('tmpl_html/import_only_in_template.html').str()
	assert out.trim_space() == '<p>5</p>'
}

fn test_html_builder_names_do_not_collide_with_params() {
	out := $html('tmpl_html/hygiene_params.html', 'B', 'L', 'T').str()
	assert out.trim_space() == '<p>B|L|T</p>'
}

fn test_html_header_imports_use_compiler_parser() {
	out := $html('tmpl_html/header_import_compiler.html', -3).str()
	assert out.trim_space() == '<p>3|xx</p>'
}

fn test_html_same_basename_templates_in_different_dirs_are_distinct() {
	alpha := $html('tmpl_html/alpha/index.html', 'x').str()
	beta := $html('tmpl_html/beta/index.html', 'y').str()
	assert alpha.trim_space() == '<p>alpha:x</p>'
	assert beta.trim_space() == '<p>beta:y</p>'
}
