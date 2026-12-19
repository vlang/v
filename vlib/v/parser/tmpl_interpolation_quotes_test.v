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

// The escaper is a parameter, not a hardcoded veb function: any function reference
// is emitted around the interpolation.
fn test_template_at_interpolation_uses_the_given_escaper() {
	line := r"@{name} @count"
	assert tmpl_line_content(line, .text, 'shout') == r"${shout(name)} ${shout(count)}"
}

// A string-safe format specifier stays outside the escaper call; a numeric one is
// emitted unescaped, matching the existing `$veb.html` behavior.
fn test_template_format_specifier_stays_outside_the_escaper() {
	assert tmpl_line_content(r"@{s:5s}", .text, 'esc') == r"${esc(s):5s}"
	assert tmpl_line_content(r"@{n:5d}", .text, 'esc') == r"${n:5d}"
}

fn test_template_line_keeps_expression_escapes_and_escapes_literal_text() {
	line := r"literal 'quote' \slash ${greet('it\'s fine')} ${greet('\n')}"
	assert tmpl_line_content(line, .text, '') == r"literal \'quote\' \\slash ${greet('it\'s fine')} ${greet('\n')}"
}

fn test_html_interpolation_after_html_call() {
	issues := html_interpolation_issues("<div>@html('card.html', 'x') @{bad}</div>")
	assert issues.len == 1, '${issues}'
	assert issues[0].start == 29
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
