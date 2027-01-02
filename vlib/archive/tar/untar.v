module tar

import strconv

// max_long_name_size bounds the GNU long-name (`L`) entry payload. Ustar paths
// are at most 255 bytes; 4096 bytes leaves room for long absolute paths.
pub const max_long_name_size = 4096

// max_entry_size bounds the size field of a single tar header. It keeps the
// remaining-size counter and callback `pending` values safe on 32-bit targets,
// where a 12-digit octal field would otherwise truncate into a negative `int`.
pub const max_entry_size = 1 << 30

// Untar uses a reader to parse the contents of a unix tar file.
// Reuses a fixed array of 512 bytes to parse each TAR block.
@[heap]
pub struct Untar {
mut:
	reader     Reader
	max_blocks int
	buffer     [512]u8 // data to parse block
	read       Read    // last read to send/receive to/from reader implementation

	state State // true when reading data blocks or long names
	size  u64   // remaining data size during state_data

	long_path &LongPath = unsafe { nil } // not nil to hold a file long_name

	pax         []u8
	pax_size    ?u64
	blank_block int = -1 // last no-data block with all-zeros
}

enum State {
	header
	data
	long_path
	pax
	skip
}

// new_untar builds a untar with a given Reader.
pub fn new_untar(reader Reader) &Untar {
	return &Untar{
		reader: reader
	}
}

// str returns a string representation with max_blocks and last read.
pub fn (u Untar) str() string {
	return 'max_blocks:${u.max_blocks} last_read:${u.read}'
}

// read_all_blocks parses the data blocks of any decompressed *.tar.gz array.
// The data blocks length must be divisible by 512.
pub fn (mut u Untar) read_all_blocks(blocks []u8) !ReadResult {
	if blocks.len % 512 != 0 {
		return error('data_blocks size is not a multiple of 512')
	}
	u.max_blocks = blocks.len / 512
	for i := 0; i < blocks.len; i += 512 {
		result := u.read_single_block(blocks[i..i + 512])!
		if result != .continue {
			return result
		}
	}
	return .end_of_file
}

// read_single_block parses one data block at a time.
// The data block length must be 512. Two consecutive no data blocks
// have 512 zeroes returns a .end_archive result.
pub fn (mut u Untar) read_single_block(block []u8) !ReadResult {
	if block.len != 512 {
		return error('data_block size is not 512')
	}
	u.read.block_number++ // 1,2,3...

	mut is_blank_block := true
	for i in 0 .. 512 {
		u.buffer[i] = block[i]
		if block[i] != 0 {
			is_blank_block = false
		}
	}
	match u.state {
		.header {
			if is_blank_block {
				// current non-data block is a blank block
				prev_block := u.read.block_number - 1
				result := if u.blank_block == prev_block {
					// two consecutive blank blocks
					u.read.special = .blank_2
					ReadResult.end_archive
				} else {
					// first blank block
					u.read.special = .blank_1
					ReadResult.continue
				}
				u.read.path_len = 0
				u.reader.other_block(mut u.read, '${result}')
				u.blank_block = u.read.block_number
				return result
			}
			u.read_header()!
		}
		.skip, .pax {
			n := u.take_block()
			if u.state == .pax {
				u.pax << u.buffer[..n]
				if u.size == 0 {
					u.apply_pax()!
					u.pax.clear()
				}
			}
			if u.size == 0 { u.state = .header }
		}
		.data {
			u.read_data()
		}
		.long_path {
			u.read_long_path()
		}
	}

	return if u.read.stop_early {
		.stop_early
	} else {
		.continue
	}
}

fn (mut u Untar) read_header() ! {
	u.read.long_path = unsafe { nil }
	entry_size := u.entry_size()!
	if entry_size > max_entry_size {
		return error('tar: entry size ${entry_size} exceeds the limit ${max_entry_size}')
	}
	u.size = entry_size
	if override_size := u.pax_size {
		if override_size > max_entry_size {
			return error('tar: entry size ${override_size} exceeds the limit ${max_entry_size}')
		}
		u.size = override_size
		u.pax_size = none
	}
	header := u.buffer[156] // pos 0x9c
	block_header := BlockHeader.from(header) or {
		u.long_path = unsafe { nil }
		if u.size > 0 { u.state = .skip }
		u.read.special = .unknown
		u.read.path_len = 0
		u.reader.other_block(mut u.read, 'size:${u.size}')
		return
	}
	if block_header !in [.file, .legacy_file, .dir] {
		u.long_path = unsafe { nil }
	}
	match block_header {
		.extended {
			if !u.checksum_ok() { return error('Checksum error: extended header') }
			if u.size > 0 { u.state = .pax }
		}
		.dir, .file, .legacy_file {
			if !u.checksum_ok() {
				if block_header == .dir {
					return error('Checksum error: directory reading:${u.read}')
				}
				return error('Checksum error file reading:${u.read}')
			}
			u.read.special = .no
			if u.long_path != unsafe { nil } {
				u.read.set_long_path(u.long_path)
				u.long_path = unsafe { nil }
			} else {
				u.read.set_short_path(u.buffer, true)
			}
			if block_header == .dir || (block_header == .legacy_file && u.read.get_path().ends_with('/')) {
				u.reader.dir_block(mut u.read, u.size)
			} else {
				if u.size > 0 { u.state = .data }
				u.reader.file_block(mut u.read, u.size)
			}
		}
		.long_name {
			u.read.special = .long_name
			u.reader.other_block(mut u.read, 'size:${u.size}')
			if u.size > 0 {
				if u.size > max_long_name_size {
					return error('tar: GNU long name size ${u.size} exceeds the limit ${max_long_name_size}')
				}
				u.state = .long_path
				if u.size > max_int { return error('tar: long name too large') }
				u.long_path = new_long_path(int(u.size))
			}
		}
		.hard_link, .sym_link, .char_dev, .block_dev, .fifo {
			if !u.checksum_ok() {
				return error('Checksum error link/device reading:${u.read}')
			}
			u.read.special = .ignore
			u.reader.other_block(mut u.read, block_header.str())
		}
		.global {
			u.read.special = .global
			u.read.set_short_path(u.buffer, false)
			u.reader.other_block(mut u.read, 'size:${u.size}')
			if u.size > 0 {
				u.state = .data
			}
		}
	}
}

fn (mut u Untar) take_block() int {
	part := if u.size > 512 { 512 } else { int(u.size) }
	u.size -= u64(part)
	return part
}

fn (mut u Untar) entry_size() !u64 {
	if u.buffer[124] & 0x80 == 0 { return u.extract_octal(124, 12) }
	if u.buffer[124] != 0x80 || u.buffer[125] != 0 || u.buffer[126] != 0 || u.buffer[127] != 0 {
		return error('tar: negative or oversized base-256 size')
	}
	mut size := u64(0)
	for i in 128 .. 136 { size = (size << 8) | u64(u.buffer[i]) }
	return size
}

// PAX lengths count the decimal prefix, separator, value and final newline in bytes.
fn (mut u Untar) apply_pax() ! {
	text := u.pax.bytestr()
	mut pos := 0
	for pos < text.len {
		space := text.index_after(' ', pos) or { return error('tar: invalid PAX length') }
		length := int(strconv.parse_uint(text[pos..space], 10, 31)!)
		if length <= space - pos + 2 || length > text.len - pos || text[pos + length - 1] != `\n` {
			return error('tar: invalid PAX record')
		}
		record := text[space + 1..pos + length - 1]
		if record.starts_with('path=') {
			path := record[5..]
			u.long_path = new_long_path(path.len)
			u.long_path.append(path.bytes())
		} else if record.starts_with('size=') {
			u.pax_size = strconv.parse_uint(record[5..], 10, 64)!
		}
		pos += length
	}
}

// reader_data calls Reader.data_block for implementor to collect data parts as file content
fn (mut u Untar) read_data() {
	if u.size > 0 {
		part := u.take_block()
		pending := if u.size > max_int { max_int } else { int(u.size) }
		// The consumer runs synchronously before the parser buffer is reused.
		data_part := unsafe { (&u.buffer[0]).vbytes(part) }
		u.reader.data_block(mut u.read, data_part, pending)
	}
	if u.size <= 0 {
		u.long_path = unsafe { nil }
		u.read.long_path = unsafe { nil } // real clear
		u.state = .header
	}
}

fn (mut u Untar) read_long_path() {
	if u.size > 0 {
		part := u.take_block()
		// The consumer runs synchronously before the parser buffer is reused.
		data_part := unsafe { (&u.buffer[0]).vbytes(part) }
		if u.long_path != unsafe { nil } {
			// this long path field collects the data parts as file long name
			u.long_path.append(data_part)
			u.reader.other_block(mut u.read, 'data_part:${data_part.len}')
		}
	}
	if u.size <= 0 {
		u.state = .header
	}
}

// extract_path returns the block path for directories and files.
fn (mut u Untar) extract_path() string {
	mut name := []u8{}
	mut i := 0
	for {
		if i >= u.buffer.len {
			break
		}
		letter := u.buffer[i]
		if letter == 0 {
			break
		}
		name << letter
		i++
	}
	return name.bytestr()
}

// checksum_ok verifies the validity for dir and files blocks.
fn (mut u Untar) checksum_ok() bool {
	mut v := u64(0)
	for n := 0; n < 512; n++ {
		if n < 148 || n > 155 {
			v += u.buffer[n]
		} else {
			v += 0x20
		}
	}
	parse := u.extract_octal(148, 8)
	return v == parse
}

// extract_octal reads an octal number at block position `pos` with a given number of `digits`.
fn (mut u Untar) extract_octal(pos int, digits int) u64 {
	mut i := u64(0)
	mut p := pos
	mut n := digits
	for {
		if (u.buffer[p] < `0` || u.buffer[p] > `7`) && n > 0 {
			p++
			n--
		} else {
			break
		}
	}
	for {
		if u.buffer[p] >= `0` && u.buffer[p] <= `7` && n > 0 {
			i *= 8
			i += u8(u.buffer[p] - `0`)
			p++
			n--
		} else {
			break
		}
	}
	return i
}

@[heap]
struct LongPath {
mut:
	name     []u8
	last_pos int
}

// new_long_path builds a LongPath with a fixed maximum name size
fn new_long_path(size int) &LongPath {
	return &LongPath{
		name: []u8{len: size}
	}
}

// appends copies the data to the
fn (mut l LongPath) append(data []u8) {
	if l.name.len >= l.last_pos + data.len {
		for i, d in data {
			l.name[l.last_pos + i] = d
		}
		l.last_pos += data.len
	}
}

// get_path returns the string from name appended as C string.
fn (l LongPath) get_path() string {
	mut s := []u8{}
	for n in l.name {
		if n == 0 {
			break
		}
		s << n
	}
	return s.bytestr()
}
