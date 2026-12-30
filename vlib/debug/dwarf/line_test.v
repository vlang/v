module dwarf

import encoding.binary

// Minimum instruction length, max operations, default is_stmt, line base (-5),
// line range, opcode base, then twelve standard opcode lengths.
const line_program_parameters = [u8(1), 1, 1, 0xfb, 14, 13, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
const max_u64_uleb128 = [u8(0xff), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x01]

const set_address_4000 = [u8(0), 9, 2, 0x00, 0x40, 0, 0, 0, 0, 0, 0]
const set_address_5000 = [u8(0), 9, 2, 0x00, 0x50, 0, 0, 0, 0, 0, 0]
const end_sequence_bytes = [u8(0), 1, 1]
const copy_and_end_sequence = [u8(1), 0, 1, 1]

// Reserve space for the full unit. The caller fills in the unit length.
fn v4_line_header(capacity int) []u8 {
	mut b := []u8{len: 10, cap: capacity}
	b[4] = 4 // version
	header_start := b.len
	b << line_program_parameters
	// Directory table and one file with directory index 1, time 0 and size 0.
	b << 'src\x00\x00'.bytes()
	b << 'main.c\x00\x01\x00\x00\x00'.bytes()
	b[6] = u8(b.len - header_start)
	return b
}

// Advance line by 9, copy, advance PC by 4, copy.
const v4_line_rows = [u8(3), 9, 1, 2, 4, 1]

fn line_fixture() []u8 {
	mut b := v4_line_header(64)
	b[0] = 60 // unit length excluding the four-byte length field
	b << set_address_4000
	b << v4_line_rows
	b << end_sequence_bytes
	return b
}

fn test_line_table() {
	t := parse_line_table(line_fixture(), 8, [], [])!
	assert t.dirs == ['src']
	assert t.files.len == 1
	assert t.files[0].name == 'main.c'
	assert t.files[0].dir == 'src'
	assert t.rows.len == 3
	assert t.rows[0].address == 0x4000
	assert t.rows[0].file == 'main.c'
	assert t.rows[0].line == 10
	assert t.rows[0].is_stmt
	assert t.rows[1].address == 0x4004
	assert t.rows[1].line == 10
	assert t.rows[2].end_sequence
}

fn test_line_tables_plural() {
	both := line_fixture().repeat(2)
	ts := parse_line_tables(both, 8, [], [])!
	assert ts.len == 2
	assert ts[0].rows.len == 3
	assert ts[1].rows[0].line == 10
}

fn test_line_bad_version() {
	mut b := line_fixture()
	b[4] = 9
	if _ := parse_line_table(b, 8, [], []) {
		assert false, 'expected version error'
	} else {
		assert err.msg().contains('version')
	}
}

fn test_line_truncated() {
	if _ := parse_line_table([u8(1), 2], 8, [], []) {
		assert false, 'expected truncation error'
	} else {
		assert err.msg().contains('truncated')
	}
}

fn test_ranges() {
	// Three pairs of 64-bit addresses. Leave the terminating pair zeroed.
	mut b := []u8{len: 48}
	binary.little_endian_put_u64_at(mut b, 0x100, 0)
	binary.little_endian_put_u64_at(mut b, 0x200, 8)
	// Base address selection entry.
	binary.little_endian_put_u64_at(mut b, 0xffffffffffffffff, 16)
	binary.little_endian_put_u64_at(mut b, 0x4000, 24)
	rs := parse_ranges(b, 8)!
	assert rs.len == 2
	assert rs[0].begin == 0x100 && rs[0].end == 0x200
	assert rs[1].begin == 0xffffffffffffffff
	if _ := parse_ranges([u8(1), 2, 3], 8) {
		assert false, 'expected truncation error'
	} else {
		assert err.msg().contains('truncated')
	}
}

fn test_loc_expr() {
	// fbreg -8 ; addr 0x4000 ; plus_uconst 5 ; lit0 ; plus
	data := [u8(0x91), 0x78, 0x03, 0x00, 0x40, 0, 0, 0, 0, 0, 0, 0x23, 0x05, 0x30, 0x22]
	ops := parse_loc_expr(data, 8)!
	assert ops.len == 5
	assert ops[0].op == dw_op_fbreg
	assert ops[0].operands == [u64(0xfffffffffffffff8)]
	assert ops[1].op == dw_op_addr
	assert ops[1].operands == [u64(0x4000)]
	assert ops[2].operands == [u64(5)]
	assert ops[3].op == 0x30
	assert ops[4].op == dw_op_plus
	if _ := parse_loc_expr([u8(0xff)], 8) {
		assert false, 'expected unknown op error'
	} else {
		assert err.msg().contains('unsupported location op')
	}
}

fn test_loc_branch_displacements_are_signed() {
	data := [u8(dw_op_bra), 0xfc, 0xff, dw_op_skip, 0xfc, 0xff, dw_op_call2, 0xfc, 0xff]
	ops := parse_loc_expr(data, 8)!
	assert ops.len == 3
	assert ops[0].operands == [u64(0xfffffffffffffffc)]
	assert ops[1].operands == [u64(0xfffffffffffffffc)]
	// call2 is an unsigned DIE offset, not a displacement.
	assert ops[2].operands == [u64(0xfffc)]
}

fn test_line_truncated_header_params() {
	// DWARF 4 unit of length 8 with only two bytes of header parameters.
	c := [u8(8), 0, 0, 0, 4, 0, 2, 0, 0, 0, 1, 1]
	if _ := parse_line_table(c, 8, [], []) {
		assert false, 'expected truncated params error'
	} else {
		assert err.msg().contains('truncated')
	}
}

fn test_line_skips_unknown_extended_opcode() {
	mut b := v4_line_header(68)
	b << set_address_4000
	b << v4_line_rows[..3]
	// A vendor extension whose operand would emit a row if read as an opcode.
	b << [u8(0), 2, 0x80, 1]
	b << v4_line_rows[3..]
	b << end_sequence_bytes
	b[0] = u8(b.len - 4)
	table := parse_line_table(b, 8, [], [])!
	expected := parse_line_table(line_fixture(), 8, [], [])!
	assert table.rows == expected.rows
}

fn test_line_rejects_truncated_unknown_extended_opcode() {
	mut b := v4_line_header(47)
	b << [u8(0), 2, 0x80]
	b[0] = u8(b.len - 4)
	if _ := parse_line_table(b, 8, [], []) {
		assert false, 'expected missing extension operand'
	} else {
		assert err.msg().contains('truncated extended opcode')
	}
}

// A v4 unit whose header declares opcode 13 as a standard opcode with the given operand count.
fn unknown_standard_opcode_unit(operand_count u8, program []u8) []u8 {
	mut b := v4_line_header(72)
	// opcode_base and the header length, then the new operand count after the twelve known ones.
	b[15] = 14
	b[6]++
	b.insert(28, operand_count)
	b << program
	b[0] = u8(b.len - 4)
	return b
}

fn test_line_skips_unknown_standard_opcode_operands() {
	// Copy, opcode 13 with its operands, copy.
	for operand_count, operands in [
		[]u8{},
		[u8(0x80), 0x01],
		// An operand may be signed or padded, so only its length matters.
		[u8(0x01), 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x7f],
	] {
		mut program := [u8(1), 13]
		program << operands
		program << u8(1)
		table := parse_line_table(unknown_standard_opcode_unit(u8(operand_count), program), 8, [], [])!
		assert table.files[0].name == 'main.c'
		assert table.rows.len == 2
		assert table.rows[0] == table.rows[1]
		assert table.rows[0].line == 1
	}
}

fn test_line_rejects_truncated_unknown_standard_opcode() {
	for program in [[u8(13)], [u8(13), 0x80]] {
		if _ := parse_line_table(unknown_standard_opcode_unit(1, program), 8, [], []) {
			assert false, 'expected missing opcode operand'
		} else {
			assert err.msg().contains('truncated standard opcode operand')
		}
	}
}

fn test_line_truncated_extended_leb() {
	mut b := v4_line_header(46)
	b << [u8(0), 0x80]
	unit_len := b.len - 4
	b[0] = u8(unit_len)
	if _ := parse_line_table(b, 8, [], []) {
		assert false, 'expected truncated extended error'
	} else {
		assert err.msg().contains('truncated')
	}
}

fn test_line_rejects_multi_op() {
	mut b := line_fixture()
	// max_ops is byte 11: min(10)=1, max(11)=1 -> set to 2
	b[11] = 2
	// unit_length stays valid (same total length)
	if _ := parse_line_table(b, 8, [], []) {
		assert false, 'expected multi-op rejection'
	} else {
		assert err.msg().contains('multi-op')
	}
}

fn test_line_define_file() {
	mut b := v4_line_header(79)
	b << set_address_4000
	// Define generated.c in directory 1 with time and size zero.
	b << '\x00\x10\x03generated.c\x00\x01\x00\x00'.bytes()
	// Set file 2 and copy.
	b << '\x04\x02\x01'.bytes()
	b << end_sequence_bytes
	unit_len := b.len - 4
	b[0] = u8(unit_len)
	b[1] = u8(unit_len >> 8)
	b[2] = u8(unit_len >> 16)
	b[3] = u8(unit_len >> 24)
	t := parse_line_table(b, 8, [], [])!
	assert t.rows.len == 2
	assert t.rows[0].file == 'generated.c'
}

// Leave space for the unit and header lengths until the program is complete.
fn v5_line_header(capacity int) []u8 {
	mut b := []u8{len: 12, cap: capacity}
	b[4] = 5 // version
	b[6] = 8 // address size
	b << line_program_parameters
	return b
}

// Two inline directory paths, then the file path and directory index formats.
const v5_dirs_and_file_formats = [u8(1), 1, 0x08, 2, `d`, `0`, 0, `d`, `1`, 0, 2, 1, 0x08, 2, 0x0f]

// Set file 0 and copy, then set file 1 and copy.
const v5_two_file_rows = [u8(4), 0, 1, 4, 1, 1]

fn finish_v5_line_unit(mut b []u8, program_start int) {
	binary.little_endian_put_u32_at(mut b, u32(b.len - 4), 0)
	binary.little_endian_put_u32_at(mut b, u32(program_start - 12), 8)
}

fn v5_zero_based_fixture() []u8 {
	mut b := v5_line_header(76)
	b << v5_dirs_and_file_formats
	b << u8(2)
	b << 'a.c\x00\x00'.bytes()
	b << 'b.c\x00\x01'.bytes()
	program_start := b.len
	b << set_address_4000
	b << v5_two_file_rows
	b << end_sequence_bytes
	finish_v5_line_unit(mut b, program_start)
	return b
}

fn test_line_v5_zero_based() {
	t := parse_line_table(v5_zero_based_fixture(), 8, [], [])!
	assert t.dirs == ['d0', 'd1']
	assert t.files.len == 2
	assert t.files[0].name == 'a.c'
	assert t.files[0].dir == 'd0'
	assert t.files[1].name == 'b.c'
	assert t.files[1].dir == 'd1'
	assert t.rows.len == 3
	assert t.rows[0].file == 'a.c'
	assert t.rows[1].file == 'b.c'
}

// One DW_FORM_line_strp directory path with an invalid line-string offset.
const v5_bad_directory_offset = [u8(1), 1, 0x1f, 1, 0xff, 0xff, 0xff, 0xff]

fn test_line_v5_bad_strp_offset() {
	mut d := v5_line_header(41)
	d << v5_bad_directory_offset
	program_start := d.len
	d << end_sequence_bytes
	finish_v5_line_unit(mut d, program_start)
	if _ := parse_line_table(d, 8, [], []) {
		assert false, 'expected bad strp offset error'
	} else {
		assert err.msg().contains('strp')
	}
}

fn test_loc_truncated_leb() {
	if _ := parse_loc_expr([u8(0x91)], 8) {
		assert false, 'expected truncated fbreg error'
	} else {
		assert err.msg().contains('truncated')
	}
	if _ := parse_loc_expr([u8(0x10)], 8) {
		assert false, 'expected truncated constu error'
	} else {
		assert err.msg().contains('truncated')
	}
	if _ := parse_loc_expr([u8(0x9e), 0x80], 8) {
		assert false, 'expected truncated implicit error'
	} else {
		assert err.msg().contains('truncated')
	}
}

fn test_loc_call_ref_is_4_bytes() {
	ops := parse_loc_expr([u8(0x9a), 1, 2, 3, 4], 8)!
	assert ops.len == 1
	assert ops[0].op == dw_op_call_ref
	assert ops[0].operands == [u64(0x04030201)]
	if _ := parse_loc_expr([u8(0x9a), 1, 2, 3], 8) {
		assert false, 'expected truncated call_ref error'
	} else {
		assert err.msg().contains('truncated')
	}
}

fn v5_two_file_header(capacity int) []u8 {
	mut b := v5_line_header(capacity)
	b << v5_dirs_and_file_formats
	b << u8(2)
	b << 'main.c\x00\x00'.bytes()
	b << 'helper.h\x00\x01'.bytes()
	return b
}

fn test_line_v5_initial_file_is_one() {
	mut b := v5_two_file_header(94)
	program_start := b.len
	b << set_address_4000
	b << copy_and_end_sequence
	b << set_address_5000
	b << copy_and_end_sequence
	finish_v5_line_unit(mut b, program_start)
	t := parse_line_table(b, 8, [], [])!
	assert t.rows.len == 4
	assert t.rows[0].file == 'helper.h'
	assert t.rows[0].address == 0x4000
	assert t.rows[1].end_sequence
	assert t.rows[2].file == 'helper.h'
	assert t.rows[2].address == 0x5000
	assert t.rows[3].end_sequence
}

fn test_line_v5_huge_set_file_is_unknown() {
	mut b := v5_two_file_header(90)
	program_start := b.len
	b << set_address_4000
	b << u8(4)
	b << max_u64_uleb128
	b << copy_and_end_sequence
	finish_v5_line_unit(mut b, program_start)
	t := parse_line_table(b, 8, [], [])!
	assert t.rows.len == 2
	assert t.rows[0].file == ''
}

fn test_line_v5_huge_dir_index_is_unknown() {
	mut b := v5_line_header(74)
	b << v5_dirs_and_file_formats
	b << u8(1)
	b << 'a.c\x00'.bytes()
	b << max_u64_uleb128
	program_start := b.len
	b << set_address_4000
	b << end_sequence_bytes
	finish_v5_line_unit(mut b, program_start)
	t := parse_line_table(b, 8, [], [])!
	assert t.files.len == 1
	assert t.files[0].name == 'a.c'
	assert t.files[0].dir == ''
}

// One inline directory path, then file formats for path, directory index and MD5.
const v5_md5_formats = [u8(1), 1, 0x08, 1, `d`, `0`, 0, 3, 1, 0x08, 2, 0x0f, 5, 0x1e]

const first_file_md5 = []u8{len: 16, init: u8(index)}

const second_file_md5 = []u8{len: 16, init: u8(0xf0 + index)}

// v5_md5_fixture is a v5 line table whose file entries carry a
// DW_LNCT_MD5 column in DW_FORM_data16, as clang always emits.
fn v5_md5_fixture() []u8 {
	mut b := v5_line_header(107)
	b << v5_md5_formats
	// two files, each with a 16-byte checksum
	b << u8(2)
	b << 'a.c\x00\x00'.bytes()
	b << first_file_md5
	b << 'b.h\x00\x00'.bytes()
	b << second_file_md5
	program_start := b.len
	b << set_address_4000
	b << v5_two_file_rows
	b << end_sequence_bytes
	finish_v5_line_unit(mut b, program_start)
	return b
}

fn test_line_v5_md5_data16() {
	t := parse_line_table(v5_md5_fixture(), 8, [], [])!
	assert t.dirs == ['d0']
	assert t.files.len == 2
	assert t.files[0].name == 'a.c'
	assert t.files[0].dir == 'd0'
	assert t.files[0].md5.len == 16
	assert t.files[0].md5[0] == 0
	assert t.files[0].md5[15] == 15
	assert t.files[1].name == 'b.h'
	assert t.files[1].md5[0] == 0xf0
	assert t.rows.len == 3
	assert t.rows[0].file == 'a.c'
	assert t.rows[1].file == 'b.h'
}

fn test_line_v5_truncated_md5() {
	mut b := v5_md5_fixture()
	// Shrink header_length so the second checksum runs past the header.
	b[8] -= 30
	if _ := parse_line_table(b, 8, [], []) {
		assert false, 'expected truncated data16 error'
	} else {
		assert err.msg().contains('truncated')
	}
}
