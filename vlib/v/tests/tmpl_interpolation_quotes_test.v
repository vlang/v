fn quote_template_greet(value string) string {
	return value
}

fn test_template_preserves_quotes_in_each_complete_interpolation() {
	a := 'a'
	cond := true
	result := $tmpl('tmpl/interpolation_quotes.txt')
	assert result == "a b\nx\na b\nx\n} it's fine\nliteral 'quote' and \\slash\nfalse false\n"
}
