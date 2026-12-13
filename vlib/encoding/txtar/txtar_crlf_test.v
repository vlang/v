import encoding.txtar

fn test_parse_crlf_file_markers() {
	a := txtar.parse('comment\r\n-- file --\r\ndata\r\n-- b.txt --\r\nmore\r\n')
	assert a.comment == 'comment\r\n'
	assert a.files.len == 2
	assert a.files[0].path == 'file'
	assert a.files[0].content == 'data\r\n'
	assert a.files[1].path == 'b.txt'
	assert a.files[1].content == 'more\r\n'
}

fn test_parse_crlf_marker_at_start_and_end() {
	a := txtar.parse('-- first --\r\n-- last --\r\n')
	assert a.comment == ''
	assert a.files.len == 2
	assert a.files[0].path == 'first'
	assert a.files[0].content == ''
	assert a.files[1].path == 'last'
	assert a.files[1].content == ''
}

fn test_parse_lone_cr_does_not_end_a_marker() {
	a := txtar.parse('-- first --\n-- last --\r')
	assert a.files.len == 1
	assert a.files[0].path == 'first'
	assert a.files[0].content == '-- last --\r\n'
}

fn test_parse_cr_inside_marker_name_is_not_a_line_ending() {
	a := txtar.parse('-- a\r --\n')
	assert a.files.len == 1
	assert a.files[0].path == 'a'
}
