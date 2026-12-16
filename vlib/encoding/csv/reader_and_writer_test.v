module csv

fn test_encoding_csv_reader() {
	data := 'name,email,phone,other\njoe,joe@blow.com,0400000000,test\nsam,sam@likesham.com,0433000000,"test quoted field"\n#chris,chris@nomail.com,94444444,"commented row"\n'
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'email'
			assert row[2] == 'phone'
			assert row[3] == 'other'
		} else if row_count == 2 {
			assert row[0] == 'joe'
			assert row[1] == 'joe@blow.com'
			assert row[2] == '0400000000'
			assert row[3] == 'test'
		} else if row_count == 3 {
			assert row[0] == 'sam'
			assert row[1] == 'sam@likesham.com'
			assert row[2] == '0433000000'
			// quoted field
			assert row[3] == 'test quoted field'
		}
	}
	assert row_count == 3
}

fn test_encoding_csv_reader_with_custom_delimiter() {
	data := 'name|email|phone|other\njoe|joe@blow.com|0400000000|test\nsam|sam@likesham.com|0433000000|"test quoted field"\n#chris|chris@nomail.com|94444444|"commented row"\n'
	mut csv_reader := new_reader(data, delimiter: `|`)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'email'
			assert row[2] == 'phone'
			assert row[3] == 'other'
		} else if row_count == 2 {
			assert row[0] == 'joe'
			assert row[1] == 'joe@blow.com'
			assert row[2] == '0400000000'
			assert row[3] == 'test'
		} else if row_count == 3 {
			assert row[0] == 'sam'
			assert row[1] == 'sam@likesham.com'
			assert row[2] == '0433000000'
			// quoted field
			assert row[3] == 'test quoted field'
		}
	}
	assert row_count == 3
}

fn test_line_break_lf() {
	lf_data := 'name,email\njoe,joe@blow.com\n'
	mut csv_reader := new_reader(lf_data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'email'
		} else if row_count == 2 {
			assert row[0] == 'joe'
			assert row[1] == 'joe@blow.com'
		}
	}
	assert row_count == 2
}

fn test_line_break_cr() {
	cr_data := 'name,email\rjoe,joe@blow.com\r'
	mut csv_reader := new_reader(cr_data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'email'
		} else if row_count == 2 {
			assert row[0] == 'joe'
			assert row[1] == 'joe@blow.com'
		}
	}
	assert row_count == 2
}

fn test_line_break_crlf() {
	crlf_data := 'name,email\r\njoe,joe@blow.com\r\n'
	mut csv_reader := new_reader(crlf_data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'email'
		} else if row_count == 2 {
			assert row[0] == 'joe'
			assert row[1] == 'joe@blow.com'
		}
	}
	assert row_count == 2
}

fn test_no_line_ending() {
	data := 'name,email,phone,other\njoe,joe@blow.com,0400000000,test'
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		csv_reader.read() or { break }
		row_count++
	}
	assert row_count == 2
}

fn test_last_field_empty() {
	data := '"name","description","value"\n"one","first","1"\n"two","second",\n'
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'description'
			assert row[2] == 'value'
		} else if row_count == 2 {
			assert row[0] == 'one'
			assert row[1] == 'first'
			assert row[2] == '1'
		} else if row_count == 3 {
			assert row[0] == 'two'
			assert row[1] == 'second'
			assert row[2] == ''
		}
	}
	assert row_count == 3
}

fn test_empty_fields_no_quotes() {
	data := '1,2,3,4\n,6,7,8\n9,,11,12\n13,14,,16\n17,18,19,\n'

	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == '1'
			assert row[1] == '2'
			assert row[2] == '3'
			assert row[3] == '4'
		} else if row_count == 2 {
			assert row[0] == ''
			assert row[1] == '6'
			assert row[2] == '7'
			assert row[3] == '8'
		} else if row_count == 3 {
			assert row[0] == '9'
			assert row[1] == ''
			assert row[2] == '11'
			assert row[3] == '12'
		} else if row_count == 4 {
			assert row[0] == '13'
			assert row[1] == '14'
			assert row[2] == ''
			assert row[3] == '16'
		} else if row_count == 5 {
			assert row[0] == '17'
			assert row[1] == '18'
			assert row[2] == '19'
			assert row[3] == ''
		}
	}
	assert row_count == 5
}

fn test_empty_line() {
	data := '"name","description","value"\n\n\n"one","first","1"\n\n"two","second",\n'
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'description'
			assert row[2] == 'value'
		} else if row_count == 2 {
			assert row[0] == 'one'
			assert row[1] == 'first'
			assert row[2] == '1'
		} else if row_count == 3 {
			assert row[0] == 'two'
			assert row[1] == 'second'
		}
	}
	assert row_count == 3
}

fn test_field_multiple_line() {
	data := '"name","multiple

 line","value"\n"one","first","1"\n'
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'name'
			assert row[1] == 'multiple\n\n line'
			assert row[2] == 'value'
		} else if row_count == 2 {
			assert row[0] == 'one'
			assert row[1] == 'first'
			assert row[2] == '1'
		}
	}
	assert row_count == 2
}

fn test_field_quotes_for_parts() {
	data := 'a1,"b1",c1\n"a2",b2,c2\na3,b3,"c3"\na4,b4,c4\n'
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == 'a1'
			assert row[1] == 'b1'
			assert row[2] == 'c1'
		} else if row_count == 2 {
			assert row[0] == 'a2'
			assert row[1] == 'b2'
			assert row[2] == 'c2'
		} else if row_count == 3 {
			assert row[0] == 'a3'
			assert row[1] == 'b3'
			assert row[2] == 'c3'
		} else if row_count == 4 {
			assert row[0] == 'a4'
			assert row[1] == 'b4'
			assert row[2] == 'c4'
		}
	}
	assert row_count == 4
}

fn test_field_double_quotes() {
	row1 := '11,"12\n13"\n'
	row2 := '21,"2""2""\n23"\n'
	row3 := '"3""1""",32\n'
	data := row1 + row2 + row3
	mut csv_reader := new_reader(data)
	mut row_count := 0
	for {
		row := csv_reader.read() or { break }
		row_count++
		if row_count == 1 {
			assert row[0] == '11'
			assert row[1] == '12\n13'
		} else if row_count == 2 {
			assert row[0] == '21'
			assert row[1] == '2"2"\n23'
		} else if row_count == 3 {
			assert row[0] == '3"1"'
			assert row[1] == '32'
		}
	}
	assert row_count == 3
}

struct Test {
mut:
	id     int
	bonus  string
	amount int
	yes    bool
}

fn test_decode_to_struct() {
	text := 'id,bonus,amount,yes\r\n1,bomb,1,true\r\n2,rocket,1,false,\r\n3,lightning,2,2\r\n'
	arr := decode[Test](text)
	assert arr[0].id == 1
	assert arr[0].bonus == 'bomb'
	assert arr[0].amount == 1
	assert arr[0].yes == true
	assert arr[1].id == 2
	assert arr[1].bonus == 'rocket'
	assert arr[1].amount == 1
	assert arr[1].yes == false
	assert arr[2].id == 3
	assert arr[2].bonus == 'lightning'
	assert arr[2].amount == 2
	assert arr[2].yes == true
	assert arr.len == 3
}

fn assert_csv_row(row []string, first string, second string, third string) {
	assert row.len == 3
	assert row[0] == first
	assert row[1] == second
	assert row[2] == third
}

fn test_reader_rejects_bare_quotes() {
	for data in ['a"b,c\n', 'a,b"c,d\n', 'a,b"c\n', 'a, b"c,d\n', 'a,b""c,d\n'] {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: bare quote in non-quoted field'
			continue
		}
		assert false, 'accepted a bare quote in ${data}'
	}
}

fn test_reader_bare_quote_check_allows_quoted_fields() {
	mut reader := new_reader('a,"b""c",d\n"a",b,"c"\n')
	assert_csv_row(reader.read()!, 'a', 'b"c', 'd')
	assert_csv_row(reader.read()!, 'a', 'b', 'c')
	mut custom := new_reader('a;"b""c";d\n', delimiter: `;`)
	assert_csv_row(custom.read()!, 'a', 'b"c', 'd')
}

fn test_closing_quote_requires_delimiter_or_record_end() {
	for data in ['a,"b"c,d', 'a,"b" ,c', 'a,"b"c', '"b"c,d', 'a,"b""c"d,e', 'a,"b\nc"d,e'] {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: unexpected character after closing quote'
			continue
		}
		assert false, 'accepted invalid CSV: ${data}'
	}
}

fn test_custom_delimiter_does_not_hide_bare_quotes() {
	for data in ['11,"12\n13"\n21,"2""2""\n23"\n"3""1""",32\n', 'a1,"b1",c1\n"a2",b2,c2\n', 'a;"b"c;d',
		'"b" ;c'] {
		mut reader := new_reader(data, delimiter: `;`)
		reader.read() or {
			expected := if data in ['a;"b"c;d', '"b" ;c'] {
				'encoding.csv: unexpected character after closing quote'
			} else {
				'encoding.csv: bare quote in non-quoted field'
			}
			assert err.msg() == expected
			continue
		}
		assert false, 'accepted invalid CSV with semicolon delimiter: ${data}'
	}
}

fn test_closing_quotes_with_valid_record_boundaries() {
	mut reader := new_reader('a;"b";"c""d"\n"e";"f\ng";\n', delimiter: `;`)
	assert_csv_row(reader.read()!, 'a', 'b', 'c"d')
	assert_csv_row(reader.read()!, 'e', 'f\ng', '')
}

fn test_reader_rejects_text_after_closing_quote() {
	for data in ['a,"b"c,d\n', '"b"c,d\n', 'a,"b"c\n', 'a,"b" ,d\n', 'a,"b\nc"x,d\n', 'a,"b""c"d,e\n'] {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: unexpected character after closing quote'
			continue
		}
		assert false, 'accepted text after a closing quote in ${data}'
	}
}

fn assert_closed_quote_row(row []string, expected [3]string) {
	assert row.len == expected.len
	for i, field in expected {
		assert row[i] == field
	}
}

fn test_reader_closing_quote_allows_delimiter_or_end_of_record() {
	mut reader := new_reader('a,"b","c"\n"a""b",c,\n')
	assert_closed_quote_row(reader.read()!, ['a', 'b', 'c']!)
	assert_closed_quote_row(reader.read()!, ['a"b', 'c', '']!)
	mut custom := new_reader('"a";"b"\n', delimiter: `;`)
	row := custom.read()!
	assert row.len == 2
	assert row[0] == 'a'
	assert row[1] == 'b'
}

fn test_unterminated_quoted_field_is_not_end_of_file() {
	for input in ['"', '"""\n', 'a,b,"c', '"a\nb', '"a\n\n', '"a\n#comment\n'] {
		mut reader := new_reader(input)
		if record := reader.read() {
			assert false, 'accepted truncated record: ${record}'
		} else {
			assert err is UnterminatedQuotedFieldError
			assert err.msg() == 'encoding.csv: unterminated quoted field'
		}
	}
}

fn assert_record_before_unterminated_field(row []string) {
	assert row.len == 2
	assert row[0] == 'a'
	assert row[1] == 'b'
}

fn test_complete_record_before_unterminated_quoted_field() {
	mut reader := new_reader('a,b\n"c')
	assert_record_before_unterminated_field(reader.read()!)
	if record := reader.read() {
		assert false, 'accepted truncated record: ${record}'
	} else {
		assert err is UnterminatedQuotedFieldError
	}
}

fn test_quoted_final_record_and_clean_end_of_file() {
	for input in ['""', '"a"', '"a\nb"', '"a""b"'] {
		mut reader := new_reader(input)
		assert reader.read()!.len == 1
		if record := reader.read() {
			assert false, 'unexpected extra record: ${record}'
		} else {
			assert err is EndOfFileError
		}
	}
}

fn test_reader_reports_unterminated_quoted_fields() {
	for data in ['"unterminated\n', 'a,"unterminated\n', '"first\nsecond', '"first\n\n',
		'"first\n#comment\n', '"escaped""\n'] {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: unterminated quoted field'
			continue
		}
		assert false, 'accepted an unterminated quoted field in ${data}'
	}
}

fn test_reader_distinguishes_unterminated_field_from_clean_eof() {
	mut reader := new_reader('a,b\n"unterminated\n')
	assert_record_before_unterminated_field(reader.read()!)
	reader.read() or {
		assert err.msg() == 'encoding.csv: unterminated quoted field'
		return
	}
	assert false, 'accepted an unterminated final record'
}

fn test_reader_completed_multiline_field_has_clean_eof() {
	mut reader := new_reader('"first\nsecond"\n')
	row := reader.read()!
	assert row.len == 1
	assert row[0] == 'first\nsecond'
	reader.read() or {
		assert err.msg() == 'encoding.csv: end of file'
		return
	}
	assert false, 'read an extra record after a completed field'
}

fn test_completed_comment_like_continuation_is_quoted_data() {
	for input in ['"first\n#comment"\n', '"first\n#comment"', '"first\n#escaped""quote"\n'] {
		mut reader := new_reader(input)
		expected := if input.contains('escaped') {
			'first\n#escaped"quote'
		} else {
			'first\n#comment'
		}
		row := reader.read()!
		assert row.len == 1
		assert row[0] == expected
		if record := reader.read() {
			assert false, 'unexpected extra record: ${record}'
		} else {
			assert err is EndOfFileError
		}
	}
}

fn test_no_ending() {
	data := 'x,y,d
a,b
w'
	mut parser := new_reader(data)
	mut arr := []string{cap: 3}
	for {
		items := parser.read() or { break }
		arr << items.join('-')
	}
	dump(arr)
	assert arr[0].str() == 'x-y-d'
	assert arr[1].str() == 'a-b'
	assert arr[2].str() == 'w'
}

fn test_with_ending() {
	data := 'x,y,d
a,b
w
'
	mut parser := new_reader(data)
	mut arr := []string{cap: 3}
	for {
		items := parser.read() or { break }
		arr << items.join('-')
	}
	dump(arr)
	assert arr[0].str() == 'x-y-d'
	assert arr[1].str() == 'a-b'
	assert arr[2].str() == 'w'
}

struct SingleRecordCase {
	input  string
	count  int
	fields [3]string
}

fn assert_single_record(row []string, expected SingleRecordCase) {
	assert row.len == expected.count
	for i in 0 .. expected.count {
		assert row[i] == expected.fields[i]
	}
}

fn test_reader_single_record_without_line_ending() {
	cases := [
		SingleRecordCase{'a,b,c', 3, ['a', 'b', 'c']!},
		SingleRecordCase{'a,b', 2, ['a', 'b', '']!},
		SingleRecordCase{'"a","b"', 2, ['a', 'b', '']!},
		SingleRecordCase{',', 2, ['', '', '']!},
		SingleRecordCase{'a,', 2, ['a', '', '']!},
		SingleRecordCase{',b', 2, ['', 'b', '']!},
	]!
	for record in cases {
		mut reader := new_reader(record.input)
		assert_single_record(reader.read()!, record)
		reader.read() or {
			assert err.msg() == 'encoding.csv: end of file'
			continue
		}
		assert false, 'read an extra record from ${record.input}'
	}
}

fn test_single_record_is_independent_of_line_ending() {
	cases := [
		SingleRecordCase{'x', 1, ['x', '', '']!},
		SingleRecordCase{'a,b,c', 3, ['a', 'b', 'c']!},
		SingleRecordCase{'"a","b",c', 3, ['a', 'b', 'c']!},
		SingleRecordCase{'a,b,', 3, ['a', 'b', '']!},
		SingleRecordCase{'"a,b","c""d",', 3, ['a,b', 'c"d', '']!},
	]!
	for ending in ['', '\n', '\r', '\r\n'] {
		for record in cases {
			mut reader := new_reader(record.input + ending)
			assert_single_record(reader.read()!, record)
			reader.read() or {
				assert err.msg() == 'encoding.csv: end of file'
				continue
			}
			assert false, 'read an extra record for ${record.input} with ${ending.bytes()}'
		}
	}
}

fn test_reader_single_field_without_line_ending() {
	mut reader := new_reader('value')
	row := reader.read()!
	assert row.len == 1
	assert row[0] == 'value'
	mut custom := new_reader('a;b', delimiter: `;`)
	fields := custom.read()!
	assert fields.len == 2
	assert fields[0] == 'a'
	assert fields[1] == 'b'
}

fn test_reader_empty_and_comment_only_documents() {
	for data in ['', '#comment'] {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: end of file'
			continue
		}
		assert false, 'read a record from ${data}'
	}
}

fn test_encoding_csv_writer_leading_whitespace() {
	mut record := ['', 'b']
	for whitespace in [' ', '\t', '\v', '\f', '\u0085', '\u00a0', '\u1680', '\u2000', '\u2009',
		'\u2028', '\u2029', '\u202f', '\u205f', '\u3000']! {
		for field in [whitespace, whitespace + 'value']! {
			record[0] = field
			mut csv_writer := new_writer()
			csv_writer.write(record)!
			data := csv_writer.str()
			assert data == '"${field}",b\n'
			mut csv_reader := new_reader(data)
			row := csv_reader.read()!
			assert row.len == 2
			assert row[0] == field
			assert row[1] == 'b'
		}
	}
	mut csv_writer := new_writer(delimiter: `;`)
	csv_writer.write(['   ', '\tvalue', 'b'])!
	data := csv_writer.str()
	assert data == '"   ";"\tvalue";b\n'
	mut csv_reader := new_reader(data, delimiter: `;`)
	assert csv_reader.read()! == ['   ', '\tvalue', 'b']
}

fn test_encoding_csv_writer_without_leading_whitespace() {
	mut record := ['', 'b']
	for field in ['', 'value ', 'some value', 'value\t', 'évalue', '\u200bvalue', '\xa0']! {
		record[0] = field
		mut csv_writer := new_writer()
		csv_writer.write(record)!
		assert csv_writer.str() == '${field},b\n'
	}
}

fn test_writer_single_empty_field() {
	single_empty := ['']
	two_empty := ['', '']
	for use_crlf in [false, true] {
		mut writer := new_writer(use_crlf: use_crlf)
		writer.write(single_empty)!
		writer.write(two_empty)!
		ending := if use_crlf { '\r\n' } else { '\n' }
		data := writer.str()
		assert data == '""${ending},${ending}'
		mut reader := new_reader(data)
		assert reader.read()! == single_empty
		assert reader.read()! == two_empty
	}
}

fn test_writer_leading_comment_marker() {
	mut writer := new_writer(delimiter: `;`)
	writer.write(['# value', 'tail'])!
	writer.write(['head', '# value'])!
	data := writer.str()
	assert data == '"# value";tail\nhead;# value\n'
	mut reader := new_reader(data, delimiter: `;`)
	assert reader.read()! == ['# value', 'tail']
	assert reader.read()! == ['head', '# value']
}

fn test_writer_embedded_line_endings() {
	mut record := ['prefix', '', 'suffix']
	for use_crlf in [false, true] {
		for field in ['a\rb', 'a\nb', 'a\r\nb', 'a\r\r\nb', 'a"\rb']! {
			record[1] = field
			mut writer := new_writer(use_crlf: use_crlf)
			writer.write(record)!
			escaped := field.replace('"', '""')
			encoded := if use_crlf {
				escaped.replace('\r\n', '\n').replace('\n', '\r\n')
			} else {
				escaped
			}
			ending := if use_crlf { '\r\n' } else { '\n' }
			output := writer.str()
			assert output == 'prefix,"${encoded}",suffix${ending}'
			mut reader := new_reader(output)
			expected := field.replace('\r\n', '\n')
			row := reader.read()!
			assert row.len == 3
			assert row[0] == 'prefix'
			assert row[1] == expected
			assert row[2] == 'suffix'
		}
	}
}

const writer_example_rows = [
	['name', 'email', 'phone', 'other'],
	['joe', 'joe@blow.com', '0400000000', 'test'],
	['sam', 'sam@likesham.com', '0433000000', 'needs, quoting'],
]!

fn test_encoding_csv_writer() {
	mut csv_writer := new_writer()

	for row in writer_example_rows {
		csv_writer.write(row) or {}
	}

	assert csv_writer.str() == 'name,email,phone,other\njoe,joe@blow.com,0400000000,test\nsam,sam@likesham.com,0433000000,"needs, quoting"\n'

	/*
	mut csv_writer2 := new_writer(delimiter:':')
	csv_writer.write(['foo', 'bar', '2']) or {}
	assert csv_writer.str() == 'foo:bar:2'
	*/
}

fn test_encoding_csv_writer_delimiter() {
	mut csv_writer := new_writer(delimiter: ` `)

	for row in writer_example_rows {
		csv_writer.write(row) or {}
	}

	assert csv_writer.str() == 'name email phone other\njoe joe@blow.com 0400000000 test\nsam sam@likesham.com 0433000000 "needs, quoting"\n'
}

fn test_encoding_csv_writer_preserves_carriage_returns() {
	mut record := ['', 'c']
	for field in ['a\rb', '\rvalue', 'value\r', '\r', 'a"\rb']! {
		record[0] = field
		for use_crlf in [false, true] {
			mut csv_writer := new_writer(use_crlf: use_crlf)
			csv_writer.write(record)!
			data := csv_writer.str()
			line_ending := if use_crlf { '\r\n' } else { '\n' }
			assert data == '"${field.replace('"', '""')}",c${line_ending}'
			mut csv_reader := new_reader(data)
			row := csv_reader.read()!
			assert row.len == 2
			assert row[0] == field
			assert row[1] == 'c'
		}
	}
}

fn test_encoding_csv_writer_field_line_endings() {
	field := 'a\nb\r\nc\rd\n'
	record := [field, 'c']
	mut csv_writer := new_writer()
	csv_writer.write(record)!
	assert csv_writer.str() == '"a\nb\r\nc\rd\n",c\n'

	mut crlf_writer := new_writer(use_crlf: true)
	crlf_writer.write(record)!
	crlf_writer.write(['next', 'row'])!
	assert crlf_writer.str() == '"a\r\nb\r\nc\rd\r\n",c\r\nnext,row\r\n'
}
