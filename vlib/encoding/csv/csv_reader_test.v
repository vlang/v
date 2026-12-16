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
	assert csvr.get_cellt(x: 0, y: 1)! == csv.CellValue(0), 'get_cellt [int] failed'
	assert csvr.get_cellt(x: 1, y: 1)! == csv.CellValue('dario'), 'get_cellt [string] failed'
	assert csvr.get_cellt(x: 2, y: 1)! == csv.CellValue(f32(.2)), 'get_cell [f32] failed'

	// test the filter quote flag
	csvr.quote_remove = true
	assert csvr.get_cell(x: 1, y: 5)! == 'b,c,d', 'get_cell filer quote flag failed'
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

fn test_coherence() {
	parts := csv_test_workers
	rows := 1000
	columns := 1000
	cell_count := u64(rows * columns)
	file_path_str := os.join_path(os.temp_dir(), 'test_csv.csv')
	{
		mut f := os.open_file(file_path_str, 'w')!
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
