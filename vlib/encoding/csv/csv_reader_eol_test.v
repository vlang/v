module csv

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
