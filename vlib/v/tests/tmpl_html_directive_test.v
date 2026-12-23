module main

import x.templating.html

fn render_escaped(name string) html.Html {
	return $html('tmpl_html/escape.html', name)
}

fn test_html_escapes_interpolations() {
	assert render_escaped('<b>x</b>').str().trim_space() == '<h1>&lt;b&gt;x&lt;/b&gt;</h1><p>&lt;b&gt;x&lt;/b&gt;</p>'
}

fn test_html_raw_is_verbatim() {
	assert $html('tmpl_html/raw.html').str().trim_space() == '<div><i>ok</i></div>'
}

fn test_html_static_text_and_percent_key() {
	out := $html('tmpl_html/static.html').str()
	assert out.contains('<p>%title</p>')
	assert out.contains(r'<p>${name} $5 $$</p>')
}

fn test_tmpl_stays_raw() {
	name := '<b>x</b>'
	assert $tmpl('tmpl_html/tmpl_escape.html').trim_space() == '<h1><b>x</b></h1><p><b>x</b></p>'
}

fn test_html_end_aliases() {
	out := $html('tmpl_html/end_aliases.html').str()
	assert out.contains('<p>if</p>')
	assert out.contains('<span>1</span>')
	assert out.contains('<span>2</span>')
}

fn test_html_if_at_in_condition_is_literal() {
	x := '@foo'
	out := $html('tmpl_html/if_at_string.html', x).str()
	assert out.contains('<p>ok</p>')
}

fn test_html_binding() {
	name := '<x>'
	out := $html('tmpl_html/escape.html', name).str()
	assert out.trim_space() == '<h1>&lt;x&gt;</h1><p>&lt;x&gt;</p>'
}

fn test_html_has_no_veb_tag_sugar() {
	out := $html('tmpl_html/brace_literal.html').str()
	assert out.contains('.card {')
	assert out.contains('<b>x</b>')
	assert !out.contains('<div class="card">')
}

fn test_html_multiline_comment_is_literal() {
	out := $html('tmpl_html/comment_multiline.html').str()
	assert out.contains(r'before ${x} @{y} $${z}')
	assert out.contains('<p>ok</p>')
}

fn test_html_script_and_style_interpolation_is_escaped() {
	out := $html('tmpl_html/script_style.html').str()
	assert out.contains('const s = "&lt;x&gt;"')
	assert out.contains('content: "&lt;y&gt;"')
}

fn test_html_import_in_style_is_literal() {
	out := $html('tmpl_html/import_style.html').str()
	assert out.contains('@import url("x.css");')
}

fn test_html_header_import_is_not_rendered() {
	out := $html('tmpl_html/header_import.html', 'x').str()
	assert out.trim_space() == '<p>x</p>'
}

fn test_html_on_txt_escapes_include_call() {
	out := $html('tmpl_html/at_include_literal.txt').str()
	assert out.contains("@include('card.html', item)")
	assert out.contains('<p>&lt;x&gt;</p>')
}

fn test_html_on_txt_includes_typed_partial() {
	out := $html('tmpl_html/include_parent.txt', '<x>').str()
	assert out.contains('parent [&lt;x&gt;]')
	assert out.contains('ON')
	assert out.contains('@foo')
}

fn test_html_on_svg_includes_typed_partial() {
	out := $html('tmpl_html/include_parent.svg', '<x>').str()
	assert out.trim_space() == '<text>[&lt;x&gt;]\n</text>'
}

fn test_html_on_htm_uses_html_mode() {
	out := $html('tmpl_html/htm_mode.htm', true, '<x>').str()
	assert out.contains('@if ok')
	assert out.contains('@end')
	assert out.contains('<p>&lt;x&gt;</p>')
}

// The `$html` examples in doc/docs.md are marked `v ignore`, so check-md never compiles
// them. These two cases mirror those examples and pin their documented output.
fn docs_render(name string) html.Html {
	return $html('tmpl_html/docs_page.html', name)
}

fn test_docs_example_untyped_page() {
	assert docs_render('<b>').str().trim_space() == '<h1>&lt;b&gt;</h1>'
}

fn test_docs_example_typed_page() {
	assert $html('tmpl_html/docs_typed.html', '<b>', 3).str().trim_space() == '<h1>&lt;b&gt;</h1><p>3</p>'
}

fn test_html_css_import_after_content_is_literal() {
	out := $html('tmpl_html/css_import_literal.html').str()
	assert out.contains('<p>ok</p>')
	assert out.contains('@import "x.css";')
}

fn test_html_raw_elements_keep_directives_literal() {
	out := $html('tmpl_html/raw_directives.html').str()
	assert out.contains('const a = "@if true";')
	assert out.contains('const b = "@include \'missing.html\'";')
	assert out.contains('@if true')
	assert out.contains('@end')
	assert out.contains("@include 'missing.html'")
	assert out.contains('const c = "&lt;x&gt;";')
	assert out.contains('@import url("x.css");')
	assert out.contains('const pre = "ok";')
	assert out.contains('<p>ok</p>')
}

fn test_html_inline_raw_elements_keep_directives_literal() {
	out := $html('tmpl_html/raw_inline.html').str()
	assert out.contains('<script>@if true</script>')
	assert out.contains('<style>@if true</style>')
	assert out.contains('<textarea>@if true</textarea>')
	assert out.contains('<pre>\n<i>pre</i>\n</pre>')
	assert out.contains('<p>&lt;b&gt;</p>')
}

fn test_html_mixed_raw_and_directive_line() {
	out := $html('tmpl_html/raw_mixed.html').str()
	assert out.contains('<script>let a = 1</script>')
	assert out.contains('<p>mixed-yes</p>')
	assert !out.contains('@end')
	assert out.contains('<textarea>plain</textarea><pre>code</pre>')
}

fn test_tmpl_text_mode_has_no_raw_html_context() {
	out := $tmpl('tmpl_html/raw_text_mode.html')
	assert out.contains('<p>yes</p>')
	assert !out.contains('@if true')
	assert !out.contains('@end')
}

fn test_html_raw_tag_inside_interpolation_does_not_change_state() {
	shown := $html('tmpl_html/raw_interpolation_tag.html', true).str()
	assert shown.contains('<p>&lt;script&gt;</p>')
	assert shown.contains('<p>YES</p>')
	assert !shown.contains('@if x')
	hidden := $html('tmpl_html/raw_interpolation_tag.html', false).str()
	assert hidden.contains('<p>&lt;script&gt;</p>')
	assert !hidden.contains('<p>YES</p>')
}

fn test_html_raw_directive_and_outer_directive_on_same_line() {
	shown := $html('tmpl_html/raw_mixed_directive.html', true).str()
	assert shown.contains('<script>@if true</script>')
	assert shown.contains('<p>YES</p>')
	hidden := $html('tmpl_html/raw_mixed_directive.html', false).str()
	assert !hidden.contains('<p>YES</p>')
}

fn test_html_raw_tag_in_midline_comment_does_not_change_state() {
	shown := $html('tmpl_html/raw_comment_midline.html', true).str()
	assert shown.contains('text <!-- <script> -->')
	assert shown.contains('<p>YES</p>')
	hidden := $html('tmpl_html/raw_comment_midline.html', false).str()
	assert hidden.contains('text <!-- <script> -->')
	assert !hidden.contains('<p>YES</p>')
}

fn test_html_raw_tag_in_quoted_attribute_does_not_change_state() {
	shown := $html('tmpl_html/raw_attribute_tag.html', true).str()
	assert shown.contains('<div data-x="<script>"></div>')
	assert shown.contains('<p>YES</p>')
	hidden := $html('tmpl_html/raw_attribute_tag.html', false).str()
	assert hidden.contains('<div data-x="<script>"></div>')
	assert !hidden.contains('<p>YES</p>')
}

fn test_html_multiline_style_and_script_interpolation_is_escaped() {
	out := $html('tmpl_html/raw_style_multiline.html', '<x>').str()
	assert out.contains('a { content: "&lt;x&gt;"; }')
	assert out.contains('b { content: "&lt;y&gt;"; }')
	assert out.contains('const s = "&lt;x&gt;";')
	assert out.contains(r'const t = `${n}`;')
}

fn test_html_mixed_raw_lines_skip_raw_html_calls_and_nested_issues() {
	shown := $html('tmpl_html/raw_mixed_html_call.html', true).str()
	assert shown.contains("<script>@include('missing.html')</script>")
	assert shown.contains('<p>HTML-YES</p>')
	assert shown.contains('const s = "$html(1)";')
	assert shown.contains('<p>NESTED-YES</p>')
	hidden := $html('tmpl_html/raw_mixed_html_call.html', false).str()
	assert !hidden.contains('<p>HTML-YES</p>')
	assert !hidden.contains('<p>NESTED-YES</p>')
}

fn test_html_multiline_comment_preserves_params_like_text() {
	out := $html('tmpl_html/comment_params.html').str()
	assert out.contains('@params x int')
	assert out.contains('<p>ok</p>')
}

fn test_html_brace_open_with_end_alias_keeps_literal_brace() {
	shown := $html('tmpl_html/brace_end.html', true).str()
	assert shown.contains('<p>IN</p>')
	assert shown.contains('<p>AFTER</p>')
	assert shown.trim_space().ends_with('}')
	hidden := $html('tmpl_html/brace_end.html', false).str()
	assert !hidden.contains('<p>IN</p>')
	assert hidden.contains('<p>AFTER</p>')
}

fn test_html_literal_at_text_is_not_a_directive() {
	out := $html('tmpl_html/literal_at_text.html').str()
	assert out.trim_space() == '<p>contact user@if.com and hello @for world</p>'
}

fn test_html_inline_body_keeps_comment_and_raw_includes_literal() {
	out := $html('tmpl_html/inline_comment_raw.html', true).str()
	assert out.contains("<!-- @include('missing.html') -->")
	assert out.contains("<script>@include('missing.html')</script>")
}

fn test_html_simple_text_prefix_directive_renders() {
	shown := $html('tmpl_html/prefix_if.txt', true).str()
	assert shown.contains('Hello')
	assert shown.contains('yes')
	hidden := $html('tmpl_html/prefix_if.txt', false).str()
	assert hidden.contains('Hello')
	assert !hidden.contains('yes')
}
