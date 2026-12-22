module parser

fn test_template_line_preserves_interpolation_quotes_and_nested_braces() {
	line := r"${a} ${greet('b')} ${if cond { 'x' } else { 'y' }}"
	assert tmpl_line_content(line, .text, '') == line
	assert tmpl_line_content(line, .veb, 'veb.filter_html') == line
}

fn test_template_at_interpolation_preserves_strings_before_html_escaping() {
	line := r"@{greet('}')} @{if cond { 'x' } else { 'y' }}"
	assert tmpl_line_content(line, .text, '') == r"${greet('}')} ${if cond { 'x' } else { 'y' }}"
	assert tmpl_line_content(line, .veb, 'veb.filter_html') == r"${veb.filter_html(greet('}'))} ${veb.filter_html(if cond { 'x' } else { 'y' })}"
}

fn test_template_line_keeps_expression_escapes_and_escapes_literal_text() {
	line := r"literal 'quote' \slash ${greet('it\'s fine')} ${greet('\n')}"
	assert tmpl_line_content(line, .text, '') == r"literal \'quote\' \\slash ${greet('it\'s fine')} ${greet('\n')}"
}

fn test_html_interpolation_after_include_call() {
	valid := html_interpolation_issues("<div>@include('card.html', 'x') @{ok}</div>")
	assert valid.len == 0, '${valid}'
	invalid := html_interpolation_issues("<div>@include 'card.html' @(...)</div>")
	assert invalid.len == 2, '${invalid}'
}

fn test_html_line_content_interpolates_at_and_keeps_dollar_literal() {
	line := r"<p>${name} $5 $$ @{name}</p>"
	assert tmpl_line_content(line, .html, 'html.filter') == r"<p>\${name} \$5 \$\$ ${html.filter(name)}</p>"
}

fn test_split_template_params_escaped_quote() {
	parts := split_template_params(r"s string = 'it\'s', n int")
	assert parts.len == 2, '${parts}'
	assert parts[0] == r"s string = 'it\'s'"
	assert parts[1] == 'n int'
}

fn test_template_interpolation_ignores_braces_in_rune_literals() {
	line := r"${'abc'.contains_u8(`{`)} ${'abc'.contains_u8(`}`)}"
	assert tmpl_line_content(line, .text, '') == line
	assert tmpl_line_content(r"@{'abc'.contains_u8(`{`)}", .veb, 'veb.filter_html') == r"${veb.filter_html('abc'.contains_u8(`{`))}"
}

fn test_template_literal_escapes_all_control_bytes() {
	line := 'a\x00b\x01c\x1fd\x7fe\tf\rg'
	assert tmpl_line_content(line, .html, 'html.filter') == r'a\x00b\x01c\x1fd\x7fe\tf\rg'
	assert escape_tmpl_comment_line('<!-- \x00\x1b\x7f -->', .html) == r'<!-- \x00\x1b\x7f -->'
	assert escape_tmpl_css_line("a { content: '\x01\x7f'; }") == r"a { content: \'\x01\x7f\'; }"
}
