/*
csv random access reader 1.0 alpha

Copyright (c) 2023 Dario Deledda. All rights reserved.
Use of this source code is governed by an MIT license
that can be found in the LICENSE file.

Known limitations:
- no stream reading
*/
module csv

import os

/******************************************************************************
*
* Consts
*
******************************************************************************/
// endline lengths
pub const endline_cr_len = 1
pub const endline_crlf_len = 2

// Type of read buffer
pub const ram_csv = 1
pub const file_csv = 0

/******************************************************************************
*
* Structs
*
******************************************************************************/
pub enum ColumType {
	string = 0
	int    = 1
	f32    = 2
}

pub struct HeaderItem {
pub mut:
	label  string
	column int
	htype  ColumType = .string
}

@[heap]
pub struct RandomAccessReader {
pub mut:
	index i64

	f              os.File
	f_len          i64
	is_bom_present bool

	start_index i64
	end_index   i64 = -1

	end_line      u8  = `\n`
	end_line_len  int = endline_cr_len // size of the endline rune \n = 1, \r\n = 2
	separator     u8  = `,`            // comma is the default separator
	separator_len int = 1              // size of the separator rune
	quote         u8  = `"`            // double quote is the standard quote char
	quote_remove  bool // if true clear the cell from the quotes
	comment       u8 = `#` // every line that start with the quote char is ignored

	default_cell string = '*' // return this string if out of the csv boundaries
	empty_cell   string = '#' // retunrn this if empty cell
	// ram buffer
	mem_buf_type  u32     // buffer type 0=File,1=RAM
	mem_buf       voidptr // buffer used to load chars from file
	mem_buf_size  i64     // size of the buffer
	mem_buf_start i64 = -1 // start index in the file of the read buffer
	mem_buf_end   i64 = -1 // end index in the file of the read buffer
	// csv map for quick access
	create_map_csv bool = true // flag to enable the csv map creation
	csv_map        [][]i64
	// header
	header_row  int = -1 // row index of the header in the csv_map
	header_list []HeaderItem   // list of the header item
	header_map  map[string]int // map from header label to column index
}

@[params]
pub struct RandomAccessReaderConfig {
pub:
	scr_buf        voidptr // pointer to the buffer of data
	scr_buf_len    i64     // if > 0 use the RAM pointed from scr_buf as source of data
	file_path      string
	start_index    i64
	end_index      i64    = -1
	mem_buf_size   int    = 1024 * 64 // default buffer size 64KByte
	separator      u8     = `,`
	comment        u8     = `#` // every line that start with the quote char is ignored
	default_cell   string = '*'   // return this string if out of the csv boundaries
	empty_cell     string // return this string if empty cell
	end_line_len   int = endline_cr_len // size of the endline rune
	quote          u8  = `"`            // double quote is the standard quote char
	quote_remove   bool // if true clear the cell from the quotes
	create_map_csv bool = true // if true make the map of the csv file
}

/******************************************************************************
*
* Init, dispose, fill buffer
*
******************************************************************************/

// csv_reader_from_string create a csv reader from a string
pub fn csv_reader_from_string(in_str string) !&RandomAccessReader {
	return csv_reader(RandomAccessReaderConfig{ scr_buf: in_str.str, scr_buf_len: in_str.len })!
}

// csv_reader create a random access csv reader
pub fn csv_reader(cfg RandomAccessReaderConfig) !&RandomAccessReader {
	mut cr := &RandomAccessReader{}

	cr.start_index = cfg.start_index
	cr.end_index = cfg.end_index

	if cfg.scr_buf != 0 && cfg.scr_buf_len > 0 {
		cr.mem_buf_type = ram_csv // RAM buffer
		cr.mem_buf = cfg.scr_buf
		cr.mem_buf_size = cfg.scr_buf_len
		if cfg.end_index == -1 {
			cr.end_index = cfg.scr_buf_len
		}

		// check if BOM header is in the memory buffer
		unsafe {
			if *&u8(cr.mem_buf) == 0xEF && *(&u8(cr.mem_buf) + 1) == 0xBB
				&& *(&u8(cr.mem_buf) + 2) == 0xBF {
				cr.is_bom_present = true
				cr.index += 3 // skip the BOM
			}
		}
	}
	// check if is a file source
	else if cfg.file_path.len > 0 {
		if !os.exists(cfg.file_path) {
			return error('ERROR: file ${cfg.file_path} not found!')
		}
		cr.mem_buf_type = file_csv // File buffer
		cr.f = os.open_file(cfg.file_path, 'rb')!
		cr.f.seek(0, .end) or {
			cr.f.close()
			return err
		}
		cr.f_len = cr.f.tell() or {
			cr.f.close()
			return err
		}
		cr.f.seek(cfg.start_index, .start) or {
			cr.f.close()
			return err
		}
		cr.index = cr.f.tell() or {
			cr.f.close()
			return err
		}
		// allocate the memory
		unsafe {
			cr.mem_buf = malloc(cfg.mem_buf_size)
			cr.mem_buf_size = cfg.mem_buf_size
		}

		if cfg.end_index == -1 {
			cr.end_index = cr.f_len
		}

		// check if BOM header is in the file
		if cr.index == 0 {
			read_bytes := cr.f.read_into_ptr(cr.mem_buf, 4) or {
				cr.dispose_csv_reader()
				return err
			}
			if read_bytes == 4 {
				unsafe {
					if *&u8(cr.mem_buf) == 0xEF && *(&u8(cr.mem_buf) + 1) == 0xBB
						&& *(&u8(cr.mem_buf) + 2) == 0xBF {
						cr.is_bom_present = true
						cr.index += 3 // skip the BOM
					}
				}
			}
			cr.f.seek(cfg.start_index, .start) or {
				cr.dispose_csv_reader()
				return err
			}
		}
	}

	cr.default_cell = cfg.default_cell
	cr.empty_cell = cfg.empty_cell
	cr.end_line_len = cfg.end_line_len
	cr.separator = cfg.separator
	cr.comment = cfg.comment
	cr.quote_remove = cfg.quote_remove
	cr.quote = cfg.quote

	cr.create_map_csv = cfg.create_map_csv
	if cr.create_map_csv {
		cr.map_csv() or {
			cr.dispose_csv_reader()
			return err
		}
	}

	return cr
}

// dispose_csv_reader release the resources used by the csv_reader
pub fn (mut cr RandomAccessReader) dispose_csv_reader() {
	if cr.mem_buf_type == ram_csv {
		// do nothing, ram buffer is static
	} else if cr.mem_buf_type == file_csv {
		// file close
		if cr.f.is_opened {
			cr.f.close()
		}

		// free the allocated memory
		if cr.mem_buf_size > 0 {
			unsafe {
				free(cr.mem_buf)
			}
			cr.mem_buf = unsafe { nil }
			cr.mem_buf_size = 0
		}
	}
}

fn (mut cr RandomAccessReader) fill_buffer(i i64) !i64 {
	// use ram
	if cr.mem_buf_type == ram_csv {
		// do nothing, ram buffer are static for now
		cr.mem_buf_start = i
		cr.mem_buf_end = cr.mem_buf_size
		read_bytes_count := cr.mem_buf_end - cr.mem_buf_start
		// println("fill_buffer RAM: ${i} read_bytes_count: ${read_bytes_count} mem_buf_start: ${cr.mem_buf_start} mem_buf_end: ${cr.mem_buf_end}")
		return i64(read_bytes_count)
		// use file
	} else if cr.mem_buf_type == file_csv {
		cr.start_index = i
		cr.f.seek(cr.start_index, .start)!
		// IMPORTANT: add 64 bit support in vlib!!
		read_bytes_count := cr.f.read_into_ptr(cr.mem_buf, int(cr.mem_buf_size))!
		cr.mem_buf_start = i
		cr.mem_buf_end = i + read_bytes_count
		// println("fill_buffer FILE: ${i} read_bytes_count: ${read_bytes_count} mem_buf_start: ${cr.mem_buf_start} mem_buf_end: ${cr.mem_buf_end}")
		return i64(read_bytes_count)
	}
	return i64(-1)
}

fn (mut cr RandomAccessReader) scan_buffer(i i64) !i64 {
	n := cr.fill_buffer(i)!
	if n <= 0 {
		return error('CSV input ended before the configured end index')
	}
	return if n > cr.end_index - i { cr.end_index - i } else { n }
}

// copy_configuration copies the configuration from another csv RandomAccessReader
// this function is a helper for using the RandomAccessReader in multi threaded applications
// pay attention to the free process
pub fn (mut cr RandomAccessReader) copy_configuration(src_cr RandomAccessReader) {
	cr.header_row = src_cr.header_row
	unsafe {
		cr.header_list = &src_cr.header_list
		cr.header_map = &src_cr.header_map
		cr.csv_map = &src_cr.csv_map
	}
}

/******************************************************************************
*
* Csv mapper, mapped reader
*
******************************************************************************/
// map_csv indexes cells, treating line breaks inside quoted fields as data.
pub fn (mut cr RandomAccessReader) map_csv() ! {
	mut count := 0
	mut i := i64(0)
	mut capture_flag := true
	mut drop_row := false
	mut quote_flag := false // true if we are parsing inside a quote

	// if File return to the start of the file
	if cr.mem_buf_type == file_csv {
		cr.f.seek(cr.start_index, .start)!
	}

	unsafe {
		p := &u8(cr.mem_buf)
		cr.csv_map << []i64{}
		cr.csv_map[0] << if cr.is_bom_present { 3 } else { 0 } // skip the BOM data

		// mut counter := i64(0)
		for i < cr.end_index {
			read_bytes_count := cr.scan_buffer(i)!

			// DEBUG print
			// perc := f32(counter) / f32(cr.end_index) * 100.0
			// println("${perc:.2f}")

			// println("${i:-12d} of ${cr.f_len:-12d} readed: ${read_bytes_count}")
			mut p1 := p
			mut i1 := i64(0)
			for i1 < read_bytes_count {
				// println("loop char: ${*&u8(p1):c}")
				if drop_row && *p1 != cr.end_line {
					p1++
					i1++
					continue
				}
				// manage quote char
				if *p1 == cr.quote {
					quote_flag = !quote_flag
					p1++
					i1++
				}
				// manage comment line (only at the start of a row)
				else if !quote_flag && *p1 == cr.comment && cr.csv_map[cr.csv_map.len - 1].len == 1
					&& (i + i1) == cr.csv_map[cr.csv_map.len - 1][0] {
					drop_row = true
					p1++
					i1++
					// println("drop_row: ${cr.csv_map.len - 1}")
				}
				// capture separator
				else if !quote_flag && capture_flag && *p1 == cr.separator && !drop_row {
					cr.csv_map[cr.csv_map.len - 1] << (i + i1)

					p1 += cr.separator_len
					i1 += cr.separator_len
				}
				// capture end line
				else if !quote_flag && *p1 == cr.end_line {
					count++

					cr.csv_map[cr.csv_map.len - 1] << (i + i1) - (cr.end_line_len - 1)
					p1 += cr.end_line_len
					i1 += cr.end_line_len

					if drop_row == true {
						cr.csv_map[cr.csv_map.len - 1].clear()
						drop_row = false
					} else {
						// skip empty rows
						if cr.csv_map[cr.csv_map.len - 1].len == 2
							&& cr.csv_map[cr.csv_map.len - 1][0] == cr.csv_map[cr.csv_map.len - 1][1] {
							// recycle the row
							cr.csv_map[cr.csv_map.len - 1].clear()
						} else {
							// it all ok, insert a new row
							cr.csv_map << []i64{cap: cr.csv_map[cr.csv_map.len - 1].len}
						}
					}

					cr.csv_map[cr.csv_map.len - 1] << (i + i1) - (cr.end_line_len - 1)

					p1 -= (cr.end_line_len - 1)
					i1 -= (cr.end_line_len - 1)

					// DEBUG checks
					// r := &u8(cr.mem_buf) + (i + i1) - (cr.end_line_len - 1)
					// r := p1
					// println("char: ${*r:c}")
				} else {
					p1++
					i1++
				}
			}
			i += read_bytes_count
			// counter += i1
		}
	}
	if quote_flag {
		return error('ERROR: quote not closed at row ${count}!')
	}
	// EOF is the last cell boundary, including for an empty trailing cell.
	last := cr.csv_map.len - 1
	if drop_row || cr.csv_map[last][0] >= i {
		cr.csv_map.delete(last)
	} else {
		cr.csv_map[last] << i
	}

	// if File return to the start of the file
	if cr.mem_buf_type == file_csv {
		cr.f.seek(cr.start_index, .start)!
	}

	// println("map_csv Done! ${count}")
}

// get_row returns the cells of row y, or an empty array for an out-of-range index.
pub fn (mut cr RandomAccessReader) get_row(y int) ![]string {
	mut h := []string{}
	if y >= 0 && y < cr.csv_map.len {
		for x in 0 .. (cr.csv_map[y].len - 1) {
			h << cr.get_cell(x: x, y: y)!
		}
	}
	return h
}

@[params]
pub struct GetCellConfig {
pub:
	x int
	y int
}

// get_cell returns the cell value or default_cell for out-of-bounds coordinates.
pub fn (mut cr RandomAccessReader) get_cell(cfg GetCellConfig) !string {
	if cfg.x < 0 || cfg.y < 0 {
		return cr.default_cell
	}
	if cfg.y < cr.csv_map.len && cfg.x < (cr.csv_map[cfg.y].len - 1) {
		mut start := cr.csv_map[cfg.y][cfg.x]
		mut end := cr.csv_map[cfg.y][cfg.x + 1]

		if cfg.x > 0 {
			start++
		}

		if start < 0 || end < start || end > cr.end_index
			|| (cr.mem_buf_type == file_csv && end > cr.f_len) {
			return error('ERROR: CSV cell range is outside the source!')
		}
		len := end - start
		if len == 0 {
			return cr.empty_cell
		}
		if len > i64(max_int) - 1 {
			return error('ERROR: CSV cell is too large to return!')
		}

		read_file_cell := cr.mem_buf_type == file_csv && len > cr.mem_buf_size
		if read_file_cell {
			cr.f.seek(start, .start)!
		} else {
			// Keep the configured file buffer as a read window, not a cell limit.
			if !(start >= cr.mem_buf_start && end <= cr.mem_buf_end) {
				cr.fill_buffer(start)!
			}
			if start < cr.mem_buf_start || end > cr.mem_buf_end {
				return error('ERROR: CSV cell is not fully available in the read buffer!')
			}
		}

		mut tmp_mem := unsafe { malloc_noscan(int(len + 1)) }
		if read_file_cell {
			read_bytes_count := cr.f.read_into_ptr(tmp_mem, int(len)) or {
				unsafe {
					free(tmp_mem)
				}
				return err
			}
			if read_bytes_count != int(len) {
				unsafe {
					free(tmp_mem)
				}
				return error('ERROR: CSV cell changed while it was being read!')
			}
		} else {
			mem_start := unsafe { &u8(cr.mem_buf) + start - cr.start_index }
			unsafe {
				vmemcpy(tmp_mem, mem_start, int(len))
			}
		}

		unsafe {
			mut cell_len := int(len)
			if cr.quote_remove && cell_len >= 2 && tmp_mem[0] == cr.quote
				&& tmp_mem[cell_len - 1] == cr.quote {
				// Decode in place. The write position stays behind the unread bytes.
				closing := cell_len - 1
				cell_len = 0
				for i := 1; i < closing; i++ {
					if tmp_mem[i] == cr.quote && i + 1 < closing && tmp_mem[i + 1] == cr.quote {
						i++
					}
					tmp_mem[cell_len] = tmp_mem[i]
					cell_len++
				}
			}
			if cell_len == 0 {
				free(tmp_mem)
				return cr.empty_cell
			}
			tmp_mem[cell_len] = 0 // 0 for C string compatibility
			return tos(tmp_mem, cell_len)
		}
	}
	return cr.default_cell
}

pub type CellValue = f32 | int | string

// get_cellt returns the cell converted to its column type, or the raw string without a header.
// Out-of-bounds coordinates read default_cell, which is converted if the column has a type.
pub fn (mut cr RandomAccessReader) get_cellt(cfg GetCellConfig) !CellValue {
	if cr.header_row >= 0 && cfg.x >= 0 && cfg.x < cr.header_list.len {
		h := cr.header_list[cfg.x]
		res := cr.get_cell(cfg)!
		match h.htype {
			.int {
				return res.trim_space().int()
			}
			.string {
				return res
			}
			.f32 {
				return res.trim_space().f32()
			}
		}
	}
	return cr.get_cell(cfg)!
}

/******************************************************************************
*
* Header management
*
******************************************************************************/
@[params]
pub struct GetHeaderConf {
pub:
	header_row int // row where to inspect the header
}

fn infer_column_type(sample string) ColumType {
	mut digits := false
	mut decimal := false
	mut exponent := false
	for i, c in sample {
		match c {
			`0`...`9` { digits = true }
			`+`, `-` {
				if i != 0 && sample[i - 1] !in [`e`, `E`] { return .string }
			}
			`.` {
				if decimal || exponent { return .string }
				decimal = true
			}
			`e`, `E` {
				if exponent || !digits { return .string }
				exponent = true
				digits = false
			}
			else { return .string }
		}
	}
	if !digits { return .string }
	return if decimal || exponent { ColumType.f32 } else { ColumType.int }
}

// build_header_dict replaces the previous header and infers column types
// from the first row after the new header.
// Only complete signed or unsigned decimal numbers, optionally with an exponent,
// are inferred as numeric. Empty samples and dates remain strings.
pub fn (mut cr RandomAccessReader) build_header_dict(cfg GetHeaderConf) ! {
	if cr.csv_map.len > 0 && cfg.header_row >= 0 && cfg.header_row < cr.csv_map.len {
		cr.header_row = cfg.header_row
		cr.header_list = []HeaderItem{}
		cr.header_map = map[string]int{}
		for col in 0 .. (cr.csv_map[cfg.header_row].len - 1) {
			// fill the base struct
			label := cr.get_cell(x: col, y: cfg.header_row)!
			mut h := HeaderItem{
				label:  label
				column: col
				htype:  .string
			}

			if cfg.header_row + 1 < cr.csv_map.len {
				sample := cr.get_cell(x: col, y: cfg.header_row + 1)!
				h.htype = infer_column_type(sample.trim_space())
			}

			cr.header_list << h
			cr.header_map[label] = col
		}
	}
}

/******************************************************************************
*
* Utility function
*
******************************************************************************/
// rows_count returns the mapped record count or scans for unquoted record endings.
pub fn (mut cr RandomAccessReader) rows_count() !i64 {
	if cr.create_map_csv || cr.csv_map.len > 0 {
		return i64(cr.csv_map.len)
	}
	mut quoted := false
	mut at_start := true
	mut comment := false
	mut count := i64(0)
	mut i := i64(0)

	if cr.mem_buf_type == file_csv {
		cr.f.seek(cr.start_index, .start)!
	}
	unsafe {
		p := &u8(cr.mem_buf)
		for i < cr.end_index {
			read_bytes_count := cr.scan_buffer(i)!
			// println("${i:-12d} of ${cr.f_len:-12d} readed: ${read_bytes_count}")
			mut p1 := p
			mut i1 := 0
			for i1 < read_bytes_count {
				if cr.is_bom_present && i + i1 < 3 {
					p1++
					i1++
					continue
				}
				if at_start && *p1 == cr.comment {
					comment = true
				}
				if !comment && *p1 == cr.quote {
					quoted = !quoted
				}
				if !quoted && *p1 == cr.end_line {
					if !comment && !at_start {
						count++
					}
					comment = false
					at_start = true
				} else if *p1 != `\r` || cr.end_line_len != 2 {
					at_start = false
				}
				p1++
				i1++
			}
			i += read_bytes_count
		}
	}
	if cr.mem_buf_type == file_csv {
		cr.f.seek(cr.start_index, .start)!
	}
	if !at_start && !comment && !quoted {
		count++
	}
	return count
}
