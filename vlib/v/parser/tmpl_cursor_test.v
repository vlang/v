module parser

fn test_tmpl_cursor_tracks_lines_and_columns() {
	mut c := new_tmpl_cursor('t.html', 'ab\ncd\r\nef')
	assert c.line == 1 && c.col == 1 && c.at_line_start()
	assert c.peek() == `a`
	assert c.peek_at(2) == `\n`
	c.advance(2)
	assert c.pos == 2 && c.line == 1 && c.col == 3
	c.advance(1)
	assert c.pos == 3 && c.line == 2 && c.col == 1 && c.at_line_start()
	assert c.line_start() == 3
	c.advance(4)
	assert c.line == 3 && c.col == 1
	assert c.line_start() == 7
	assert c.len() == 9
	assert !c.eof()
	c.advance_to(99)
	assert c.pos == c.len() && c.eof()
	c.advance_to(-5)
	assert c.pos == c.len()
	c.advance_to(0)
	assert c.pos == c.len()
}

fn test_tmpl_cursor_hspace_and_starts_with() {
	mut c := new_tmpl_cursor('t.html', ' \t@if ok\nx')
	c.advance(2)
	assert c.only_hspace_before_on_line()
	assert c.starts_with('@if ok')
	assert !c.starts_with('@if missing')
	c.advance(1)
	assert !c.only_hspace_before_on_line()
}
