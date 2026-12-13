module parser

fn test_template_line_preserves_interpolation_quotes_and_nested_braces() {
	line := r"${a} ${greet('b')} ${if cond { 'x' } else { 'y' }}"
	for escape in [false, true] {
		assert tmpl_line_content(line, escape) == line
	}
}

fn test_template_at_interpolation_preserves_strings_before_html_escaping() {
	line := r"@{greet('}')} @{if cond { 'x' } else { 'y' }}"
	assert tmpl_line_content(line, false) == r"${greet('}')} ${if cond { 'x' } else { 'y' }}"
	assert tmpl_line_content(line, true) == r"${veb.filter_html(greet('}'))} ${veb.filter_html(if cond { 'x' } else { 'y' })}"
}

fn test_template_line_keeps_expression_escapes_and_escapes_literal_text() {
	line := r"literal 'quote' \slash ${greet('it\'s fine')} ${greet('\n')}"
	assert tmpl_line_content(line, false) == r"literal \'quote\' \\slash ${greet('it\'s fine')} ${greet('\n')}"
}

fn test_template_interpolation_ignores_braces_in_rune_literals() {
	line := r"${'abc'.contains_u8(`{`)} ${'abc'.contains_u8(`}`)}"
	assert tmpl_line_content(line, false) == line
	assert tmpl_line_content(r"@{'abc'.contains_u8(`{`)}", true) == r"${veb.filter_html('abc'.contains_u8(`{`))}"
}
