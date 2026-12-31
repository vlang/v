module csv

import os

fn test_reader_reports_delimiter_errors() {
	mut same := new_reader('a,b\n', comment: `,`)
	if _ := same.read() {
		assert false, 'a comment equal to the delimiter must be rejected'
	} else {
		assert err.msg() == 'encoding.csv: comment cannot be the same as delimiter'
	}
	for delimiter in [u8(0), `"`, `\r`, `\n`] {
		mut reader := new_reader('a,b\n', delimiter: delimiter)
		if _ := reader.read() {
			assert false, 'delimiter ${delimiter} must be rejected'
		} else {
			assert err.msg() == 'encoding.csv: invalid delimiter'
		}
	}
}

fn test_sequential_reader_skips_a_ram_bom() {
	text := '\xEF\xBB\xBFa,b\n1,2\n'
	mut reader := csv_sequential_reader(scr_buf: text.str, scr_buf_len: text.len)!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.is_bom_present
	assert reader.get_next_row()! == ['a', 'b']
}

fn test_sequential_reader_skips_a_file_bom() {
	path := os.join_path(os.vtmp_dir(), 'csv_seq_bom_${os.getpid()}.csv')
	os.write_file(path, '\xEF\xBB\xBFa,b\n1,2\n')!
	defer {
		os.rm(path) or {}
	}
	mut reader := csv_sequential_reader(file_path: path)!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.is_bom_present
	assert reader.get_next_row()! == ['a', 'b']
}

fn test_random_access_reader_skips_a_ram_bom() {
	text := '\xEF\xBB\xBFa,b\n1,2\n'
	mut reader := csv_reader_from_string(text)!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.is_bom_present
	assert reader.get_row(0)! == ['a', 'b']
	assert reader.get_row(1)! == ['1', '2']
}

fn test_random_access_reader_skips_a_file_bom() {
	path := os.join_path(os.vtmp_dir(), 'csv_file_bom_${os.getpid()}.csv')
	os.write_file(path, '\xEF\xBB\xBFa,b\n1,2\n')!
	defer {
		os.rm(path) or {}
	}
	mut reader := csv_reader(file_path: path)!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.is_bom_present
	assert reader.get_row(0)! == ['a', 'b']
}

fn test_random_access_reader_rejects_an_unclosed_quote() {
	if _ := csv_reader_from_string('"a,b\n') {
		assert false, 'an unclosed quote must be rejected while mapping'
	} else {
		assert err.msg().contains('quote not closed')
	}
}

fn test_rows_count_counts_rows_from_ram_and_file() {
	text := 'a,b\n1,2\n3,4\n'
	mut ram := csv_reader_from_string(text)!
	defer {
		ram.dispose_csv_reader()
	}
	assert ram.rows_count()! == 3
	path := os.join_path(os.vtmp_dir(), 'csv_rows_count_${os.getpid()}.csv')
	os.write_file(path, text)!
	defer {
		os.rm(path) or {}
	}
	mut file := csv_reader(file_path: path)!
	defer {
		file.dispose_csv_reader()
	}
	assert file.rows_count()! == 3
}

// Without a header row get_cellt has no type information and returns the raw
// cell string.
fn test_get_cellt_without_a_header_reads_the_raw_cell() {
	mut reader := csv_reader_from_string('a,b\n1,2\n')!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.get_cellt(x: 0, y: 1)! == CellValue('1')
}

// quote_remove strips quotes only when the cell starts and ends with them. A
// leading space makes the cell unquoted (as in Go's encoding/csv), so it is kept.
fn test_quote_remove_keeps_a_cell_with_a_space_before_the_quote() {
	mut reader := csv_reader_from_string(' "a",b\n')!
	defer {
		reader.dispose_csv_reader()
	}
	reader.quote_remove = true
	assert reader.get_cell(x: 0, y: 0)! == ' "a"'
}

fn test_quote_remove_of_an_empty_quoted_cell_returns_the_empty_cell() {
	mut reader := csv_reader_from_string('"",b\n')!
	defer {
		reader.dispose_csv_reader()
	}
	reader.quote_remove = true
	assert reader.get_cell(x: 0, y: 0)! == reader.empty_cell
}

struct DecodeExtraColumn {
mut:
	id      int
	missing string
}

fn test_decode_of_empty_data_returns_an_empty_array() {
	rows := decode[DecodeExtraColumn]('')
	assert rows.len == 0
}

fn test_decode_skips_a_field_with_no_matching_column() {
	rows := decode[DecodeExtraColumn]('id\n7\n')
	assert rows.len == 1
	assert rows[0].id == 7
	assert rows[0].missing == ''
}

fn test_multiline_quoted_cells() ! {
	for ending in ['\n', '\r\n'] {
		text := 'a,b${ending}"x${ending}y",2${ending}'
		mut mapped := csv_reader(
			scr_buf:      text.str
			scr_buf_len:  text.len
			end_line_len: ending.len
			quote_remove: true
		)!
		defer { mapped.dispose_csv_reader() }
		assert mapped.get_row(1)! == ['x${ending}y', '2']
		mut seq := csv_sequential_reader(
			scr_buf:      text.str
			scr_buf_len:  text.len
			end_line_len: ending.len
		)!
		defer { seq.dispose_csv_reader() }
		assert seq.get_next_row()! == ['a', 'b']
		assert seq.get_next_row()! == ['x${ending}y', '2']
	}
}

fn test_sequential_unclosed_multiline_quote() {
	text := '"a\nb'
	mut seq := csv_sequential_reader(scr_buf: text.str, scr_buf_len: text.len)!
	defer { seq.dispose_csv_reader() }
	if _ := seq.get_next_row() {
		assert false
	} else {
		assert err.msg().contains('quote not closed')
	}
}

fn test_sequential_doubled_quotes_across_buffers() ! {
	text := '"ab""cd","say ""hi"" now"'
	path := os.join_path(os.vtmp_dir(), 'csv_doubled_${os.getpid()}.csv')
	os.write_file(path, text)!
	defer { os.rm(path) or {} }
	mut reader := csv_sequential_reader(file_path: path, mem_buf_size: 4)!
	defer { reader.dispose_csv_reader() }
	assert reader.get_next_row()! == ['ab"cd', 'say "hi" now']
}

fn test_sequential_final_cell_without_newline() ! {
	for text, expected in {
		'one':       ['one']
		'1,2':       ['1', '2']
		'one,':      ['one', 'empty']
		'"one",':    ['one', 'empty']
		'# ignored': []string{}
	} {
		mut reader := csv_sequential_reader(
			scr_buf:     text.str
			scr_buf_len: text.len
			empty_cell:  'empty'
		)!
		defer { reader.dispose_csv_reader() }
		assert reader.get_next_row()! == expected
		assert reader.has_data() == 0
		assert reader.get_next_row()! == []
	}
}

fn test_sequential_consumes_each_line_ending_once() ! {
	for ending in ['\n', '\r\n'] {
		text := 'a,b${ending}c,"d"${ending}'
		mut reader := csv_sequential_reader(
			scr_buf:      text.str
			scr_buf_len:  text.len
			end_line_len: ending.len
		)!
		defer { reader.dispose_csv_reader() }
		assert reader.get_next_row()! == ['a', 'b']
		assert reader.row_count == 1
		assert reader.get_next_row()! == ['c', 'd']
		assert reader.row_count == 2
		assert reader.has_data() == 0
	}
}

fn test_get_row_single_row() {
	mut reader := csv_reader_from_string('a,b,c\n')!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.get_row(0)! == ['a', 'b', 'c']
}

fn test_get_row_last_row_without_final_newline() {
	mut reader := csv_reader_from_string('a,b\n1,2')!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.get_row(1)! == ['1', '2']
}

fn test_build_header_dict_empty_first_value_stays_string() {
	mut reader := csv_reader_from_string('id,name\n1,\n2,bob\n')!
	defer {
		reader.dispose_csv_reader()
	}
	reader.build_header_dict(GetHeaderConf{})!
	assert reader.get_cellt(x: 1, y: 2)! == CellValue('bob')
}

fn test_comment_with_quote_is_ignored() {
	mut reader := csv_reader_from_string('# 5" pipes\na,b\n')!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.get_cell(x: 0, y: 0)! == 'a'
}

fn test_hash_in_first_cell_is_not_comment() {
	mut reader := csv_reader_from_string('lang,year\nC#,2000\nV,2019\n')!
	defer {
		reader.dispose_csv_reader()
	}
	assert reader.get_row(1)! == ['C#', '2000']
}

fn test_final_cell_boundaries_and_comment_at_eof() ! {
	for text in ['one', 'one\n# ignored "'] {
		mut reader := csv_reader_from_string(text)!
		defer { reader.dispose_csv_reader() }
		assert reader.get_row(0)! == ['one']
		assert reader.get_row(1)!.len == 0
	}
	mut reader := csv_reader_from_string('a,b\n1,')!
	defer { reader.dispose_csv_reader() }
	assert reader.get_row(1)! == ['1', '']
}

fn test_random_access_counts_respect_eof_and_end_index() ! {
	for mapped in [true, false] {
		for text in ['one\ntwo', 'one\ntwo\n', 'one\ntwo\n# ignored'] {
			mut reader := csv_reader(
				scr_buf:        text.str
				scr_buf_len:    text.len
				create_map_csv: mapped
			)!
			defer { reader.dispose_csv_reader() }
			assert reader.rows_count()! == 2
		}
		text := 'one\ntwo,extra\nthird\n'
		mut reader := csv_reader(
			scr_buf:        text.str
			scr_buf_len:    text.len
			end_index:      7
			create_map_csv: mapped
		)!
		defer { reader.dispose_csv_reader() }
		assert reader.rows_count()! == 2
		if mapped {
			assert reader.get_row(1)! == ['two']
		}
	}
}

fn test_header_inference_requires_complete_numbers() ! {
	text := 'day,phone,version,sign,exp,dot,integer,decimal,scientific\n2024-01-31,555-1234,1.2.3,++2,1e-,1e2.3,-42,+.5,2E-2\n'
	mut reader := csv_reader_from_string(text)!
	defer { reader.dispose_csv_reader() }
	reader.build_header_dict()!
	for i, sample in ['2024-01-31', '555-1234', '1.2.3', '++2', '1e-', '1e2.3'] {
		assert reader.header_list[i].htype == .string
		assert reader.get_cellt(x: i, y: 1)! == CellValue(sample)
	}
	assert reader.get_cellt(x: 6, y: 1)! == CellValue(-42)
	assert reader.get_cellt(x: 7, y: 1)! == CellValue(f32(0.5))
	assert reader.get_cellt(x: 8, y: 1)! == CellValue(f32(0.02))
}

fn test_rebuilding_header_replaces_labels_and_column_types() ! {
	mut reader := csv_reader_from_string('title,x\nname,age\nbob,42\n')!
	defer {
		reader.dispose_csv_reader()
	}
	reader.build_header_dict()!
	reader.build_header_dict(header_row: 1)!
	assert reader.header_list.map(it.label) == ['name', 'age']
	assert reader.header_map == {
		'name': 0
		'age':  1
	}
	assert reader.get_cellt(x: 1, y: 2)! == CellValue(42)
}
