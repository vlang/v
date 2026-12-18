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
	assert $html('tmpl_html/static.html').str().trim_space() == '<p>%title</p>'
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

fn test_html_on_txt_keeps_html_directive_literal() {
	out := $html('tmpl_html/at_html_literal.txt').str()
	assert out.contains("@html('card.html', item)")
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
