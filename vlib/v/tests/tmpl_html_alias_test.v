module main

import x.templating.html as sh

fn test_html_alias_aware() {
	name := '<x>'
	out := $html('tmpl_html/alias.html', name).str()
	assert out.trim_space() == '<p>&lt;x&gt;</p>'
	assert sh.raw('<b>ok</b>').str() == '<b>ok</b>'
}

fn test_html_alias_in_typed_params() {
	out := $html('tmpl_html/alias_typed.html', sh.raw('<b>ok</b>')).str()
	assert out.trim_space() == '<p><b>ok</b></p>'
}

fn test_html_alias_in_template_body() {
	out := $html('tmpl_html/alias_raw.html').str()
	assert out.trim_space() == '<p><b>ok</b></p>'
}
