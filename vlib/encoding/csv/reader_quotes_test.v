module csv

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
