module token

fn parsed_directive(args string) string {
	line, file := parse_line_directive(args) or { return 'error: ${err.msg()}' }
	return '${line} ${file}'
}

fn test_parse_line_directive_accepts_tabs_comments_and_limits() {
	assert parsed_directive('42\t"a.zbr"') == '42 a.zbr'
	assert parsed_directive(' // only a comment') == 'error: expected a line number, like `#line 42 "file.v"`'
	assert parsed_directive('2147483647 "max.zbr"') == '2147483647 max.zbr'
	assert parsed_directive('2147483648') == 'error: line number `2147483648` is too large'
}

fn test_parse_line_directive_escapes_only_the_quote_and_backslash() {
	// Inside the file name, a backslash only escapes the closing quote and
	// another backslash; any other one stays part of the name.
	assert parsed_directive('1 "a\\nb"') == '1 a\\nb'
	assert parsed_directive('1 "a\\\\b"') == '1 a\\b'
	assert parsed_directive("1 'it\\'s.zbr'") == "1 it's.zbr"
	// A name quoted with one kind of quote may contain the other unescaped.
	assert parsed_directive('1 "a\'b"') == "1 a'b"
	assert parsed_directive('1 \'a"b\'') == '1 a"b'
}

fn test_line_directives_stay_ordered_when_added_out_of_order() {
	src := 'a\nb\nc\nd\n'
	mut fs := FileSet.new()
	mut f := fs.add_file('x.v', src.len)
	f.index_lines(src)
	// A directive is keyed by the first line after it: `d` is on line 4, so it
	// applies from line 5.
	f.add_line_directive(src.index('d') or { -1 }, 40, 'four.zbr')
	f.add_line_directive(src.index('b') or { -1 }, 20, 'two.zbr')
	directives := f.line_directives()
	assert directives.len == 2
	assert directives[0].line == 3 && directives[0].logical_line == 20
	assert directives[1].line == 5 && directives[1].logical_line == 40
	// A `#line N` without a file keeps the logical file before it, and the list
	// stays ordered when a middle directive is added last.
	f.add_line_directive(src.index('c') or { -1 }, 30, '')
	assert f.line_directives().len == 3
	assert f.line_directives()[1].line == 4
	assert f.line_directives()[1].file == 'two.zbr'
	file, line := f.logical_line(4)
	assert file == 'two.zbr' && line == 30
}

fn test_logical_position_without_directives_is_the_physical_position() {
	src := 'one\ntwo\n'
	mut fs := FileSet.new()
	mut f := fs.add_file('x.v', src.len)
	f.index_lines(src)
	position := f.logical_position_at(4)
	assert position.filename == 'x.v'
	assert position.line == 2 && position.column == 1
	assert f.logical_position(new_pos(1, 4)) == position
}
