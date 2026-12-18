module main

import x.templating.html

fn test_template_uses_implicit_html_import() {
	inner := $html('tmpl_html/implicit_inner.html', '<x>')
	out := $html('tmpl_html/implicit_outer.html', inner).str()
	assert out.contains('<div><span>&lt;x&gt;</span>')
}

fn test_template_private_html_alias_does_not_collide_with_header_import() {
	out := $html('tmpl_html/private_alias_shadow.html', '<b>ok</b>').str()
	assert out.trim_space() == '<p><b>ok</b></p>'
}

fn test_template_hidden_alias_does_not_collide_with_local() {
	__v_html_templates := 1
	assert __v_html_templates == 1
	out := $html('tmpl_html/implicit_inner.html', '<x>').str()
	assert out.contains('<span>&lt;x&gt;</span>')
}
