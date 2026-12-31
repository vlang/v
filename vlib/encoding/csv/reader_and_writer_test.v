// csv reader 1.0 alpha
//
// Copyright (c) 2023 Dario Deledda. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// This file contains tests
//
// Known limitations:
module csv

import strings
import os
import rand
import runtime

/******************************************************************************
*
* Test Data
*
******************************************************************************/
// dataset 1
const txt1 = '

#
# pippo
#
a,b,c,d,e,f,g
0,dario,.2,3.2e-2,4,"pero5",6
# first comment, test @# again
1,2,3,4,5,6,7
2,3,4,5,6,7,8
3,4,5,6,7,8,9

a,"b,c,d",0,#,3,"pippo"

# last comment
'

const target_header_list = [
	csv.HeaderItem{
		label:  'a'
		column: 0
		htype:  .int
	},
	csv.HeaderItem{
		label:  'b'
		column: 1
		htype:  .string
	},
	csv.HeaderItem{
		label:  'c'
		column: 2
		htype:  .f32
	},
	csv.HeaderItem{
		label:  'd'
		column: 3
		htype:  .f32
	},
	csv.HeaderItem{
		label:  'e'
		column: 4
		htype:  .int
	},
	csv.HeaderItem{
		label:  'f'
		column: 5
		htype:  .string
	},
	csv.HeaderItem{
		label:  'g'
		column: 6
		htype:  .int
	},
]

const target_data = [
	['a', 'b', 'c', 'd', 'e', 'f', 'g'],
	['0', 'dario', '.2', '3.2e-2', '4', '"pero5"', '6'],
	['1', '2', '3', '4', '5', '6', '7'],
	['2', '3', '4', '5', '6', '7', '8'],
	['3', '4', '5', '6', '7', '8', '9'],
	['a', '"b,c,d"', '0', '#', '3', '"pippo"'], // 6 columns for test purpose
]

// dataset 2 crlf string from windows
const txt2 = '

#
# pippo
#
a,b,c,d,e,f,g
0,dario,.2,3.2e-2,4,"pero5",6
# first comment, test @# again
1,2,3,4,5,6,7
2,3,4,5,6,7,8
3,4,5,6,7,8,9

a,"b,c,d",,#,3,"pippo"

# last comment
'

// dataset 3/4
const txt3 = 'a,b,c,d\r\n0,1,2,3\r\n4,5,6,7\r\n'
const txt4 = 'a,b,c,d\n0,1,2,3\n4,5,6,7\n'

/******************************************************************************
*
* Test Sequential Functions
*
******************************************************************************/
fn test_csv_sequential() {
	mut csvr := csv.csv_sequential_reader(scr_buf: txt1.str, scr_buf_len: txt1.len)!
	mut data := [][]string{}
	for csvr.has_data() > 1 {
		data << csvr.get_next_row()!
	}
	csvr.dispose_csv_reader()
	assert data[0][0] == 'a', 'test_csv_sequential1 reading failed!'
	// there is a final empty row in txt1
	assert data[data.len - 2][0] == 'a', 'test_csv_sequential2 reading failed!'
	assert data[data.len - 2][1] == 'b,c,d', 'test_csv_sequential3 reading failed!'

	csvr = csv.csv_sequential_reader(scr_buf: txt2.str, scr_buf_len: txt2.len)!
	csvr.empty_cell = '####'
	data = [][]string{}
	for csvr.has_data() > 1 {
		data << csvr.get_next_row()!
	}
	csvr.dispose_csv_reader()
	assert data[data.len - 2][2] == '####', 'test_csv_sequential4 reading failed!'
	assert data[data.len - 2][5] == 'pippo', 'test_csv_sequential5 reading failed!'

	// create a temp file to test csv parsing from file
	file_path_str := os.join_path(os.temp_dir(), 'test_csv.csv')
	// println("file_path_str: ${file_path_str}")

	// test Windows confguration
	mut tmp_txt1 := txt1.replace('\n', '\r\n')

	mut f := os.open_file(file_path_str, 'wb')!
	unsafe {
		f.write_ptr(tmp_txt1.str, tmp_txt1.len)
	}
	// f.write_string(tmp_txt1)!
	f.close()

	csvr = csv.csv_sequential_reader(
		file_path:    file_path_str
		mem_buf_size: 64
		end_line_len: csv.endline_crlf_len
	)!
	data = [][]string{}
	for csvr.has_data() > 1 {
		data << csvr.get_next_row()!
	}
	csvr.dispose_csv_reader()

	assert data[0][0] == 'a', 'test_csv_sequential1 reading failed!'
	// there is a final empty row in txt1
	assert data[data.len - 2][0] == 'a', 'test_csv_sequential2 reading failed!'
	assert data[data.len - 2][1] == 'b,c,d', 'test_csv_sequential3 reading failed!'

	// remove the temp file
	os.rm(file_path_str)!
}

/******************************************************************************
*
* Test Random Access Functions
*
******************************************************************************/
fn perform_test(mut csvr csv.RandomAccessReader) ! {
	csvr.build_header_dict(csv.GetHeaderConf{})!

	// test the Header reader
	// println("csvr.header_list: ${csvr.header_list}")
	assert csvr.header_list == target_header_list, 'header_list not matched!'

	/*
	println("--------------------------------")
	for x in csvr.csv_map#[..5] {
		println(x.len)
		println(x)
	}
	println("--------------------------------")
	*/

	// test the data reading
	mut data := [][]string{len: csvr.csv_map.len}
	for x in 0 .. csvr.csv_map.len {
		data[x] = csvr.get_row(x)!
		// if x % 10000 == 0 {
		//	println("#${x:-6d}")
		//}
	}

	/*
	// debug print
	println("---------------")
	for x in 0..csvr.csv_map.len {
		println(csvr.get_row(x)!)
	}
	*/

	// test if we have the same amount of data rows
	assert data.len == csvr.csv_map.len, 'data len not equal'

	// test the data retriever
	for row_count, row in target_data {
		// println("${data[row_count]} ${row}")
		assert data[row_count] == row, ''
	}

	// test lfcr cr
	assert csvr.get_cell(x: 6, y: 4)! == '9'

	// test the get cell behaviour
	assert csvr.get_cell(x: csvr.header_map['b'], y: 1)! == 'dario', 'get_cell failed 1'
	assert csvr.get_cell(x: csvr.header_map['g'], y: 5)! == csvr.default_cell, 'get_cell out of data failed 2'
	assert csvr.get_cell(x: 0, y: -1)! == csvr.default_cell
	assert csvr.get_cell(x: -1, y: 0)! == csvr.default_cell
	assert csvr.get_cellt(x: 0, y: 1)! == csv.CellValue(0), 'get_cellt [int] failed'
	assert csvr.get_cellt(x: 1, y: 1)! == csv.CellValue('dario'), 'get_cellt [string] failed'
	assert csvr.get_cellt(x: 2, y: 1)! == csv.CellValue(f32(.2)), 'get_cell [f32] failed'

	// test the filter quote flag
	csvr.quote_remove = true
	assert csvr.get_cell(x: 1, y: 5)! == 'b,c,d', 'get_cell filer quote flag failed'
}

fn test_get_cellt_negative_coordinates_with_a_header() ! {
	mut reader := csv.csv_reader_from_string('id,name\n1,bob\n')!
	defer {
		reader.dispose_csv_reader()
	}
	reader.build_header_dict()!
	assert reader.get_cellt(x: -1, y: 1)! == csv.CellValue(reader.default_cell)
	assert reader.get_cellt(x: -1, y: -1)! == csv.CellValue(reader.default_cell)
	assert reader.get_cellt(x: 1, y: -1)! == csv.CellValue(reader.default_cell)
	// An int column converts default_cell, as it does for a row past the end.
	assert reader.get_cellt(x: 0, y: -1)! == reader.get_cellt(x: 0, y: 99)!
	assert reader.get_row(-1)!.len == 0
}

fn perform_test2(mut csvr csv.RandomAccessReader) ! {
	csvr.build_header_dict(csv.GetHeaderConf{})!
	// test the empty cells
	assert csvr.get_cell(x: csvr.header_map['c'], y: 5)! == csvr.empty_cell, 'get_cell empty_cell failed 2'
}

fn perform_test3(mut csvr csv.RandomAccessReader) ! {
	csvr.build_header_dict(csv.GetHeaderConf{})!
	/*
	// debug print
	println("---------------")
	for x in 0..csvr.csv_map.len {
		println(csvr.get_row(x)!)
	}
	*/
	assert csvr.get_cell(x: csvr.header_map['d'], y: 2)! == '7', 'test \n \r\n failed'
}

fn test_csv_string() {
	// test the csv parsing from RAM
	mut csvr := csv.csv_reader_from_string(txt1)!
	perform_test(mut csvr)!
	csvr.dispose_csv_reader()

	// create a temp file to test csv parsing from file
	file_path_str := os.join_path(os.temp_dir(), 'test_csv.csv')
	// println("file_path_str: ${file_path_str}")

	// test Windows confguration
	mut tmp_txt1 := txt1.replace('\n', '\r\n')

	mut f := os.open_file(file_path_str, 'wb')!
	unsafe {
		f.write_ptr(tmp_txt1.str, tmp_txt1.len)
	}
	// f.write_string(tmp_txt1)!
	f.close()

	// parse the temp file
	csvr = csv.csv_reader(
		file_path:    file_path_str
		mem_buf_size: 32
		end_line_len: csv.endline_crlf_len
	)!
	perform_test(mut csvr)!
	csvr.dispose_csv_reader()

	// remove the temp file
	os.rm(file_path_str)!

	csvr = csv.csv_reader_from_string(txt2)!
	perform_test2(mut csvr)!
	csvr.dispose_csv_reader()

	// test crlf endline
	csvr = csv.csv_reader(
		scr_buf:      txt3.str
		scr_buf_len:  txt3.len
		end_line_len: csv.endline_crlf_len
	)!
	perform_test3(mut csvr)!
	csvr.dispose_csv_reader()

	// test cr endline
	csvr =
		csv.csv_reader(scr_buf: txt4.str, scr_buf_len: txt4.len, end_line_len: csv.endline_cr_len)!
	perform_test3(mut csvr)!
	csvr.dispose_csv_reader()
}

fn assert_large_first_cell(mut reader csv.RandomAccessReader, want string) ! {
	cell := reader.get_cell(x: 0, y: 0)!
	assert cell == want
	// These nonempty fixtures return an owned copy of the cell.
	unsafe { cell.free() }
}

fn test_random_access_large_cells() {
	file_path := os.join_path(os.temp_dir(), 'test_csv_large_cell.csv')
	cell_body := u8(`Q`).repeat(70_000)
	large_cell := 'left${cell_body}right'
	// Interpolation copies the body into the new string.
	unsafe { cell_body.free() }
	quoted_cell := '"${large_cell}"'
	csv_text := quoted_cell + ',tail\r\n'
	os.write_file(file_path, csv_text)!
	// The reader uses the written file.
	unsafe { csv_text.free() }

	for mem_buf_size in [16, 64 * 1024] {
		mut csvr := csv.csv_reader(
			file_path:    file_path
			mem_buf_size: mem_buf_size
			end_line_len: csv.endline_crlf_len
			quote_remove: true
		)!
		assert_large_first_cell(mut csvr, large_cell)!
		csvr.quote_remove = false
		assert_large_first_cell(mut csvr, quoted_cell)!
		csvr.dispose_csv_reader()
	}
	// Both window sizes have finished comparing these expected strings.
	unsafe {
		large_cell.free()
		quoted_cell.free()
	}
	os.rm(file_path)!

	// The cell ends at the read window boundary; quote trimming must not
	// inspect the exclusive end offset.
	boundary_cell := 'B'.repeat(64 * 1024 - 2)
	boundary_text := '"${boundary_cell}",tail\n'
	os.write_file(file_path, boundary_text)!
	// The synchronous write has finished using the source.
	unsafe { boundary_text.free() }
	mut boundary_reader := csv.csv_reader(file_path: file_path, quote_remove: true)!
	assert_large_first_cell(mut boundary_reader, boundary_cell)!
	// The expected cell is a separate allocation from the reader source.
	unsafe { boundary_cell.free() }
	boundary_reader.dispose_csv_reader()
	os.rm(file_path)!

	ram_cell := u8(`R`).repeat(70_000)
	ram_text := '"${ram_cell}",tail\n'
	mut ram_reader := csv.csv_reader_from_string(ram_text)!
	ram_reader.quote_remove = true
	assert_large_first_cell(mut ram_reader, ram_cell)!
	// Only ram_text is borrowed by the reader.
	unsafe { ram_cell.free() }
	ram_reader.dispose_csv_reader()
	// The RAM reader borrows this string through the read.
	unsafe { ram_text.free() }
}

const csv_test_workers = if runtime.nr_cpus() >= 8 { 8 } else { 4 }

fn numbered_rows(start int, end int, columns int) strings.Builder {
	// Each cell contains at most six digits and one delimiter.
	mut b := strings.new_builder((end - start) * columns * 7)
	mut value := u64(start * columns)
	for _ in start .. end {
		for col in 0 .. columns {
			if col > 0 {
				b.write_u8(`,`)
			}
			b.write_u_decimal(value)
			value++
		}
		b.write_string('\n')
	}
	return b
}

struct NumberedRowsResult {
mut:
	widths []int
	sum    u64
}

fn read_numbered_rows(mut reader csv.RandomAccessReader, start int, end int) !NumberedRowsResult {
	defer { reader.dispose_csv_reader() }
	mut result := NumberedRowsResult{
		widths: []int{cap: end - start}
	}
	for row_index in start .. end {
		mut row := reader.get_row(row_index)!
		result.widths << row.len
		for x in row {
			result.sum += x.parse_uint(10, 32)!
		}
		// The numbered fixture has only nonempty cells with owned strings.
		unsafe { row.free() }
	}
	return result
}

fn test_random_access_quote_remove_only_strips_quoted_cells() {
	data := 'plain,"quoted",mix\n'
	mut cr := csv.csv_reader(
		scr_buf:      data.str
		scr_buf_len:  data.len
		quote_remove: true
	)!
	assert cr.get_cell(x: 0, y: 0)! == 'plain'
	assert cr.get_cell(x: 1, y: 0)! == 'quoted'
	assert cr.get_cell(x: 2, y: 0)! == 'mix'
	cr.dispose_csv_reader()
}

fn test_quote_remove_decodes_doubled_quotes_in_quoted_cells() {
	mut reader := csv_reader_from_string('"say ""hi""","""","a""""b",plain\n')!
	defer { reader.dispose_csv_reader() }
	reader.quote_remove = true
	assert reader.get_row(0)! == ['say "hi"', '"', 'a""b', 'plain']
	reader.quote_remove = false
	assert reader.get_cell(x: 0, y: 0)! == '"say ""hi"""'
}

fn test_quote_remove_decodes_the_configured_quote() {
	text := "'can''t',tail\n"
	mut reader := csv_reader(
		scr_buf:      text.str
		scr_buf_len:  text.len
		quote:        `'`
		quote_remove: true
	)!
	defer { reader.dispose_csv_reader() }
	assert reader.get_cell(x: 0, y: 0)! == "can't"
}

fn test_random_access_reader_closes_file_when_map_fails() {
	dir := os.join_path(os.vtmp_dir(), 'csv_map_failure_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'bad.csv')
	// The unterminated quote makes map_csv fail after the file was opened.
	os.write_file(path, 'a,b\n"unterminated\n')!
	if _ := csv.csv_reader(file_path: path) {
		assert false, 'csv_reader accepted an unterminated quoted field'
	} else {
		assert err.msg().contains('quote not closed')
	}
	// Without the close, the open handle keeps the file locked on Windows.
	os.rm(path)!
}

fn test_coherence() {
	parts := csv_test_workers
	rows := 1000
	columns := 1000
	cell_count := u64(rows * columns)
	file_path_str := os.join_path(os.temp_dir(), 'test_csv.csv')
	{
		// The row offsets and parser expect LF even when the Windows CRT writes the file.
		mut f := os.open_file(file_path_str, 'wb')!
		defer {
			f.close()
		}
		// Generate independent row ranges and write them in row order.
		mut jobs := []thread strings.Builder{cap: parts}
		for part in 0 .. parts {
			jobs << spawn numbered_rows(part * rows / parts, (part + 1) * rows / parts, columns)
		}
		for job in jobs {
			mut b := job.wait()
			defer {
				// The synchronous write has finished borrowing this chunk.
				unsafe { b.free() }
			}
			unsafe { f.write_full_buffer(b.data, uint(b.len))! }
		}
	}

	// The large file crosses many default read windows. Smaller fixtures
	// exercise tiny windows and cells that span a window boundary.
	mut csvr := csv.csv_reader(file_path: file_path_str, create_map_csv: false)!
	// Reserve one slot per row and one for the final working row.
	csvr.csv_map = [][]i64{cap: rows + 1}
	csvr.map_csv()!

	assert csvr.csv_map.len == rows
	// Share the read-only offsets, but give each range its own file and window.
	mut readers := [csvr]
	for _ in 1 .. parts {
		mut reader := csv.csv_reader(file_path: file_path_str, create_map_csv: false)!
		reader.copy_configuration(csvr)
		readers << reader
	}
	mut reads := []thread !NumberedRowsResult{cap: parts}
	for part, mut reader in readers {
		reads << spawn read_numbered_rows(mut reader, part * rows / parts, (part + 1) * rows / parts)
	}
	mut sum := u64(0)
	for job in reads {
		result := job.wait()!
		for width in result.widths {
			assert width == columns
		}
		sum += result.sum
	}

	// This reader owns the map and has finished using each row's offsets.
	unsafe {
		for offsets in csvr.csv_map {
			offsets.free()
		}
		csvr.csv_map.free()
	}

	// remove the temp file
	os.rm(file_path_str)!

	assert sum == cell_count * (cell_count - 1) / 2, 'csv coherence test failed'
}

// Debug code
fn main() {
	test_csv_string()
}

// Multithreaded tests

struct CsvRowValues {
	number int
	value  f32
}

fn format_csv_rows(rows []CsvRowValues, start int) strings.Builder {
	mut b := strings.new_builder(rows.len * 64)
	for offset, row in rows {
		i := start + offset
		float_text := row.value.str()
		b.write_decimal(row.number)
		b.write_string(', ')
		b.write_u_decimal(u64(i))
		b.write_string(', 3, "txt1')
		b.write_u_decimal(u64(i))
		b.write_string('", "txt2')
		b.write_u_decimal(u64(i))
		b.write_string('", ')
		b.writeln(float_text)
		// The builder has copied the float text.
		unsafe { float_text.free() }
	}
	return b
}

fn create_csv(file_path string, size int) !i64 {
	mut f := os.open_file(file_path, 'w')!
	defer {
		f.close()
	}
	f.writeln('pippo,count,count1,pera,sempronio,float')!
	// Draw values in row order so the workers never share the random generator.
	rows := []CsvRowValues{len: size, init: CsvRowValues{
		number: rand.int()
		value:  f32(rand.u32()) / 1000.0
	}}
	parts := csv_test_workers
	mut jobs := []thread strings.Builder{cap: parts}
	for part in 0 .. parts {
		start := part * size / parts
		end := (part + 1) * size / parts
		jobs << spawn format_csv_rows(rows[start..end], start)
	}
	mut chunks := jobs.wait()
	defer {
		// Workers have finished borrowing rows and the file writes are synchronous.
		unsafe {
			rows.free()
			for mut chunk in chunks {
				chunk.free()
			}
			chunks.free()
		}
	}
	for chunk in chunks {
		unsafe { f.write_full_buffer(chunk.data, uint(chunk.len))! }
	}
	return i64(size) * (size - 1) / 2
}

// format_csv_rows inserts a single space after each comma. The returned
// view borrows the cell until the worker finishes parsing it.
fn numeric_text(cell string) string {
	return if cell.starts_with(' ') { cell.substr_unsafe(1, cell.len) } else { cell }
}

fn read_lines(mut csvr csv.RandomAccessReader, mut data [][]csv.CellValue, start_row int, end_row int) {
	for count, col_elem in csvr.header_list {
		match col_elem.htype {
			.string {
				for row_index in start_row .. end_row {
					data[count][row_index - 1] = csvr.get_cell(x: count, y: row_index) or {
						panic('Str get_cell failed')
					}
				}
			}
			.int {
				for row_index in start_row .. end_row {
					cell := csvr.get_cell(x: count, y: row_index) or {
						panic('Int get_cell failed')
					}
					text := numeric_text(cell)
					data[count][row_index - 1] = text.int()
					// The conversion has finished borrowing the cell.
					unsafe { cell.free() }
				}
			}
			.f32 {
				for row_index in start_row .. end_row {
					cell := csvr.get_cell(x: count, y: row_index) or {
						panic('F32 get_cell failed')
					}
					text := numeric_text(cell)
					data[count][row_index - 1] = text.f32()
					// The conversion has finished borrowing the cell.
					unsafe { cell.free() }
				}
			}
		}
	}
}

fn test_multithreading() {
	file_path_str := os.join_path(os.temp_dir(), 'test_csv.csv')
	size := 10_000

	// create the test file
	res_count := create_csv(file_path_str, size)!

	slices := csv_test_workers
	mem_buf_size := 1024 * 1024 / slices

	mut csvr := []&csv.RandomAccessReader{cap: slices}

	csvr << csv.csv_reader(
		file_path:      file_path_str
		mem_buf_size:   mem_buf_size
		create_map_csv: false
	)!
	// Reserve space for the header, data rows, and the final working row.
	csvr[0].csv_map = [][]i64{cap: size + 2}
	csvr[0].map_csv()!
	csvr[0].build_header_dict(csv.GetHeaderConf{})!

	// init other csv readers using the first reader configuration
	for _ in 1 .. slices {
		mut tmp_csvr := csv.csv_reader(
			file_path:      file_path_str
			mem_buf_size:   mem_buf_size
			create_map_csv: false
		)!
		tmp_csvr.copy_configuration(csvr[0])
		csvr << tmp_csvr
	}

	// Allocate one result column per header before starting the workers.
	data_rows := csvr[0].csv_map.len - 1
	n_columns := csvr[0].header_list.len
	mut data := [][]csv.CellValue{cap: n_columns}
	for _ in 0 .. n_columns {
		// Workers populate each used slot before it is read.
		data << unsafe { []csv.CellValue{len: data_rows} }
	}

	// Skip the header and partition all data rows, including any remainder.
	mut threads := []thread{cap: slices}
	for i, mut reader in csvr {
		start := 1 + i * data_rows / slices
		end := 1 + (i + 1) * data_rows / slices
		threads << spawn read_lines(mut reader, mut &data, start, end)
	}
	threads.wait()

	// release the csv readers
	for mut item in csvr {
		item.dispose_csv_reader()
	}

	// check for the integer column sum
	mut ck_count := i64(0)
	for i in 0 .. data_rows {
		ck_count += data[1][i] as int
	}

	assert ck_count == res_count, 'check on csv file failed!'

	// The first reader owns the shared offsets and headers.
	unsafe {
		for offsets in csvr[0].csv_map {
			offsets.free()
		}
		csvr[0].csv_map.free()
		for header in csvr[0].header_list {
			header.label.free()
		}
		csvr[0].header_list.free()
		csvr[0].header_map.free()
	}

	// The result columns and their populated strings belong to this test.
	for column in data {
		for row_index in 0 .. data_rows {
			cell := column[row_index]
			if cell is string {
				unsafe { cell.free() }
			}
		}
		unsafe { column.free() }
	}
	unsafe { data.free() }

	// remove the temp file
	os.rm(file_path_str)!
}

// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

fn test_new_reader_from_file() {
	test_file_path_for_reader := os.join_path(os.temp_dir(), 'test_new_reader_from_file.csv')

	text := 'id,bonus,amount,yes\n1,bomb,1,true\n2,rocket,1,false,\n3,lightning,2,2\n'
	os.write_file(test_file_path_for_reader, text)!

	mut reader := new_reader_from_file(test_file_path_for_reader)!
	mut writer := new_writer()

	for {
		row := reader.read() or { break }
		writer.write(row) or { panic(err) }
	}

	assert text == writer.str()

	os.rm(test_file_path_for_reader)!
}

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

const bare_quote_cases = ['a"b,c\n', 'a,b"c,d\n', 'a,b"c\n', 'a, b"c,d\n', 'a,b""c,d\n']!

fn test_reader_rejects_bare_quotes() {
	for data in bare_quote_cases {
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

const invalid_closing_quote_at_eof_cases = ['a,"b"c,d', 'a,"b" ,c', 'a,"b"c', '"b"c,d', 'a,"b""c"d,e',
	'a,"b\nc"d,e']!

fn test_closing_quote_requires_delimiter_or_record_end() {
	for data in invalid_closing_quote_at_eof_cases {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: unexpected character after closing quote'
			continue
		}
		assert false, 'accepted invalid CSV: ${data}'
	}
}

const semicolon_quote_error_cases = ['11,"12\n13"\n21,"2""2""\n23"\n"3""1""",32\n',
	'a1,"b1",c1\n"a2",b2,c2\n', 'a;"b"c;d', '"b" ;c']!

fn test_custom_delimiter_does_not_hide_bare_quotes() {
	for data in semicolon_quote_error_cases {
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

const text_after_closing_quote_cases = ['a,"b"c,d\n', '"b"c,d\n', 'a,"b"c\n', 'a,"b" ,d\n',
	'a,"b\nc"x,d\n', 'a,"b""c"d,e\n']!

fn test_reader_rejects_text_after_closing_quote() {
	for data in text_after_closing_quote_cases {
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

const truncated_record_cases = ['"', '"""\n', 'a,b,"c', '"a\nb', '"a\n\n', '"a\n#comment\n']!

fn test_unterminated_quoted_field_is_not_end_of_file() {
	for input in truncated_record_cases {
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

const quoted_final_record_cases = ['""', '"a"', '"a\nb"', '"a""b"']!

fn test_quoted_final_record_and_clean_end_of_file() {
	for input in quoted_final_record_cases {
		mut reader := new_reader(input)
		assert reader.read()!.len == 1
		if record := reader.read() {
			assert false, 'unexpected extra record: ${record}'
		} else {
			assert err is EndOfFileError
		}
	}
}

const unterminated_field_cases = ['"unterminated\n', 'a,"unterminated\n', '"first\nsecond', '"first\n\n',
	'"first\n#comment\n', '"escaped""\n']!

fn test_reader_reports_unterminated_quoted_fields() {
	for data in unterminated_field_cases {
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

const quoted_comment_cases = ['"first\n#comment"\n', '"first\n#comment"', '"first\n#escaped""quote"\n']!

fn test_completed_comment_like_continuation_is_quoted_data() {
	for input in quoted_comment_cases {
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

const single_record_endings = ['', '\n', '\r', '\r\n']!

fn test_single_record_is_independent_of_line_ending() {
	cases := [
		SingleRecordCase{'x', 1, ['x', '', '']!},
		SingleRecordCase{'a,b,c', 3, ['a', 'b', 'c']!},
		SingleRecordCase{'"a","b",c', 3, ['a', 'b', 'c']!},
		SingleRecordCase{'a,b,', 3, ['a', 'b', '']!},
		SingleRecordCase{'"a,b","c""d",', 3, ['a,b', 'c"d', '']!},
	]!
	for ending in single_record_endings {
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

const empty_document_cases = ['', '#comment']!

fn test_reader_empty_and_comment_only_documents() {
	for data in empty_document_cases {
		mut reader := new_reader(data)
		reader.read() or {
			assert err.msg() == 'encoding.csv: end of file'
			continue
		}
		assert false, 'read a record from ${data}'
	}
}

const leading_whitespace_cases = [' ', '\t', '\v', '\f', '\u0085', '\u00a0', '\u1680', '\u2000',
	'\u2009', '\u2028', '\u2029', '\u202f', '\u205f', '\u3000']!

fn test_encoding_csv_writer_leading_whitespace() {
	mut record := ['', 'b']
	for whitespace in leading_whitespace_cases {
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

const unquoted_field_cases = ['', 'value ', 'some value', 'value\t', 'évalue', '\u200bvalue',
	'\xa0']!

fn test_encoding_csv_writer_without_leading_whitespace() {
	mut record := ['', 'b']
	for field in unquoted_field_cases {
		record[0] = field
		mut csv_writer := new_writer()
		csv_writer.write(record)!
		assert csv_writer.str() == '${field},b\n'
	}
}

const writer_crlf_modes = [false, true]!

fn test_writer_single_empty_field() {
	single_empty := ['']
	two_empty := ['', '']
	for use_crlf in writer_crlf_modes {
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

const embedded_line_ending_cases = ['a\rb', 'a\nb', 'a\r\nb', 'a\r\r\nb', 'a"\rb']!

fn test_writer_embedded_line_endings() {
	mut record := ['prefix', '', 'suffix']
	for field in embedded_line_ending_cases {
		record[1] = field
		escaped := field.replace('"', '""')
		expected := field.replace('\r\n', '\n')
		for use_crlf in writer_crlf_modes {
			mut writer := new_writer(use_crlf: use_crlf)
			writer.write(record)!
			encoded := if use_crlf {
				escaped.replace('\r\n', '\n').replace('\n', '\r\n')
			} else {
				escaped
			}
			ending := if use_crlf { '\r\n' } else { '\n' }
			output := writer.str()
			assert output == 'prefix,"${encoded}",suffix${ending}'
			mut reader := new_reader(output)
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

const carriage_return_cases = ['a\rb', '\rvalue', 'value\r', '\r', 'a"\rb']!

fn test_encoding_csv_writer_preserves_carriage_returns() {
	mut record := ['', 'c']
	for field in carriage_return_cases {
		record[0] = field
		escaped := field.replace('"', '""')
		for use_crlf in writer_crlf_modes {
			mut csv_writer := new_writer(use_crlf: use_crlf)
			csv_writer.write(record)!
			data := csv_writer.str()
			line_ending := if use_crlf { '\r\n' } else { '\n' }
			assert data == '"${escaped}",c${line_ending}'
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

fn test_rows_count_excludes_quoted_newlines_and_skipped_records() ! {
	for ending in ['\n', '\r\n'] {
		text := '\xEF\xBB\xBF# initial${ending}a,b${ending}# skip${ending}${ending}"x${ending}y",2${ending}'
		for mapped in [true, false] {
			mut r := csv_reader(
				scr_buf:        text.str
				scr_buf_len:    text.len
				end_line_len:   ending.len
				create_map_csv: mapped
			)!
			defer { r.dispose_csv_reader() }
			assert r.rows_count()! == 2
			if mapped {
				assert r.csv_map.len == 2
			}
		}
	}
}

struct CsvIntegerWidths {
	a i8
	b i16
	c i32
	d i64
	e u8
	f u16
	g u32
	h u64
}

fn test_decode_integer_widths() {
	rows := decode[CsvIntegerWidths]('a,b,c,d,e,f,g,h\n-10,-300,-70000,-5000000000,250,65530,4000000000,15000000000000000000\n')
	assert rows == [CsvIntegerWidths{-10, -300, -70000, -5000000000, 250, 65530, 4000000000, 15000000000000000000}]
}

fn test_decode_checked_reports_malformed_rows() ! {
	bad := 'id,bonus\n1,ok\n2,b"ad\n3,later\n'
	if _ := decode_checked[Test](bad) {
		assert false, 'expected a malformed field error'
	} else {
		assert err !is EndOfFileError
	}
	assert decode[Test](bad).len == 1
	assert decode_checked[Test]('')! == []
	assert decode_checked[Test]('id\n7')![0].id == 7
}
