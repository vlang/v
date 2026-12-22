module main

import x.templating.html

fn test_literal_dollar_in_tmpl() {
	// `$tmpl` keeps its legacy `$$` handling; `$html` treats every `$` literally.
	out := $tmpl('tmpl_html/literal_dollar.txt')
	assert out.contains(r"a: \@{'x'}")
	assert out.contains('b: $5')
	assert out.contains(r'c: \@5')
	assert out.contains("d: @{'x'}")
	assert out.contains('e: v')
	assert out.contains('f: v')
}

fn test_literal_dollar_in_html() {
	out := $html('tmpl_html/literal_dollar.txt').str()
	assert out.contains("a: \$\${'x'}")
	assert out.contains('b: $5')
	assert out.contains('c: \$\$5')
	assert out.contains("d: @{'x'}")
	assert out.contains("e: \${'v'}")
	assert out.contains('f: v')
}

fn test_html_comment_is_literal() {
	out := $html('tmpl_html/comment_literal.html').str()
	assert out.contains(r'<!-- before ${x} @{y} $${z} after -->')
}
