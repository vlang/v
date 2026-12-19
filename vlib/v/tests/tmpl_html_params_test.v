module main

import x.templating.html

fn test_typed_html_params() {
	out := $html('tmpl_html/params.html', '<x>', 3).str()
	assert out.trim_space() == '<h1>&lt;x&gt;</h1><p>3</p>'
}

fn test_typed_template_with_leading_html_comment() {
	out := $html('tmpl_html/params_comment.html', '<x>').str()
	assert out.contains('<!-- generated -->')
	assert out.contains('<p>&lt;x&gt;</p>')
}

fn test_typed_template_is_emitted_once_per_file() {
	a := $html('tmpl_html/params.html', 'a', 1).str()
	b := $html('tmpl_html/params.html', 'b', 2).str()
	assert a.trim_space() == '<h1>a</h1><p>1</p>'
	assert b.trim_space() == '<h1>b</h1><p>2</p>'
}

fn test_typed_html_param_with_tab_separator() {
	out := $html('tmpl_html/params_tab.html', '<x>').str()
	assert out.trim_space() == '<h1>&lt;x&gt;</h1>'
}
