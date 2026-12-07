module parser

fn test_template_line_preserves_each_interpolation_expression() {
	for line in [
		r"<div>${a} ${greet('b')}</div>",
		r"<div>${if a == sel { 'x' } else { 'y' }}</div>",
		r"<div>${greet('}')} ${greet('{')}</div>",
		r"<div>${greet('can\'t')} ${greet('\n')}</div>",
	] {
		assert tmpl_line_content(line, false) == line
		assert tmpl_line_content(line, true) == line
	}
}

fn test_template_line_preserves_at_interpolation_expressions() {
	line := r"<div>@{a} @{if a == sel { 'x' } else { 'y' }}</div>"
	assert tmpl_line_content(line, false) == r"<div>${a} ${if a == sel { 'x' } else { 'y' }}</div>"
	assert tmpl_line_content(line, true) == r"<div>${veb.filter_html(a)} ${veb.filter_html(if a == sel { 'x' } else { 'y' })}</div>"
}

fn test_template_line_keeps_literal_escaping_separate_from_expressions() {
	line := r"<div title='a\b'>${greet('a\b')} ${greet('c')}</div>"
	expected := r"<div title=\'a\\b\'>${greet('a\b')} ${greet('c')}</div>"
	assert tmpl_line_content(line, false) == expected
	assert tmpl_line_content(line, true) == expected
}
