import encoding.csv

fn test_encoding_csv_writer_leading_whitespace() {
	mut record := ['', 'b']
	for whitespace in [' ', '\t', '\v', '\f', '\u0085', '\u00a0', '\u1680', '\u2000', '\u2009',
		'\u2028', '\u2029', '\u202f', '\u205f', '\u3000']! {
		for field in [whitespace, whitespace + 'value']! {
			record[0] = field
			mut csv_writer := csv.new_writer()
			csv_writer.write(record)!
			data := csv_writer.str()
			assert data == '"${field}",b\n'
			mut csv_reader := csv.new_reader(data)
			row := csv_reader.read()!
			assert row.len == 2
			assert row[0] == field
			assert row[1] == 'b'
		}
	}
	mut csv_writer := csv.new_writer(delimiter: `;`)
	csv_writer.write(['   ', '\tvalue', 'b'])!
	data := csv_writer.str()
	assert data == '"   ";"\tvalue";b\n'
	mut csv_reader := csv.new_reader(data, delimiter: `;`)
	assert csv_reader.read()! == ['   ', '\tvalue', 'b']
}

fn test_encoding_csv_writer_without_leading_whitespace() {
	mut record := ['', 'b']
	for field in ['', 'value ', 'some value', 'value\t', 'évalue', '\u200bvalue', '\xa0']! {
		record[0] = field
		mut csv_writer := csv.new_writer()
		csv_writer.write(record)!
		assert csv_writer.str() == '${field},b\n'
	}
}

fn test_writer_single_empty_field() {
	single_empty := ['']
	two_empty := ['', '']
	for use_crlf in [false, true] {
		mut writer := csv.new_writer(use_crlf: use_crlf)
		writer.write(single_empty)!
		writer.write(two_empty)!
		ending := if use_crlf { '\r\n' } else { '\n' }
		data := writer.str()
		assert data == '""${ending},${ending}'
		mut reader := csv.new_reader(data)
		assert reader.read()! == single_empty
		assert reader.read()! == two_empty
	}
}

fn test_writer_leading_comment_marker() {
	mut writer := csv.new_writer(delimiter: `;`)
	writer.write(['# value', 'tail'])!
	writer.write(['head', '# value'])!
	data := writer.str()
	assert data == '"# value";tail\nhead;# value\n'
	mut reader := csv.new_reader(data, delimiter: `;`)
	assert reader.read()! == ['# value', 'tail']
	assert reader.read()! == ['head', '# value']
}

fn test_writer_embedded_line_endings() {
	mut record := ['prefix', '', 'suffix']
	for use_crlf in [false, true] {
		for field in ['a\rb', 'a\nb', 'a\r\nb', 'a\r\r\nb', 'a"\rb']! {
			record[1] = field
			mut writer := csv.new_writer(use_crlf: use_crlf)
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
			mut reader := csv.new_reader(output)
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
	mut csv_writer := csv.new_writer()

	for row in writer_example_rows {
		csv_writer.write(row) or {}
	}

	assert csv_writer.str() == 'name,email,phone,other\njoe,joe@blow.com,0400000000,test\nsam,sam@likesham.com,0433000000,"needs, quoting"\n'

	/*
	mut csv_writer2 := csv.new_writer(delimiter:':')
	csv_writer.write(['foo', 'bar', '2']) or {}
	assert csv_writer.str() == 'foo:bar:2'
	*/
}

fn test_encoding_csv_writer_delimiter() {
	mut csv_writer := csv.new_writer(delimiter: ` `)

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
			mut csv_writer := csv.new_writer(use_crlf: use_crlf)
			csv_writer.write(record)!
			data := csv_writer.str()
			line_ending := if use_crlf { '\r\n' } else { '\n' }
			assert data == '"${field.replace('"', '""')}",c${line_ending}'
			mut csv_reader := csv.new_reader(data)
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
	mut csv_writer := csv.new_writer()
	csv_writer.write(record)!
	assert csv_writer.str() == '"a\nb\r\nc\rd\n",c\n'

	mut crlf_writer := csv.new_writer(use_crlf: true)
	crlf_writer.write(record)!
	crlf_writer.write(['next', 'row'])!
	assert crlf_writer.str() == '"a\r\nb\r\nc\rd\r\n",c\r\nnext,row\r\n'
}
