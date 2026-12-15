module hex

const hello_data = [u8(`H`), `e`, `l`, `l`, `o`]!
const multiline_data = [17]u8{init: u8(index)}
const full_row_data = [16]u8{init: u8(index)}

// hexdump only reads these byte views of the fixed fixtures.
const hello_bytes = unsafe { (&hello_data[0]).vbytes(hello_data.len) }
const multiline_bytes = unsafe { (&multiline_data[0]).vbytes(multiline_data.len) }
const full_row_bytes = unsafe { (&full_row_data[0]).vbytes(full_row_data.len) }

fn test_hexdump() {
	d := hexdump(hello_bytes)
	assert d.starts_with('00000000')
	assert d.contains('48 65 6c 6c 6f')
	assert d.contains('|Hello|')
	assert d.ends_with('\n')
}

fn test_hexdump_empty() {
	assert hexdump([]u8{}) == ''
}

fn test_hexdump_multiline() {
	d := hexdump(multiline_bytes)
	assert d.starts_with('00000000')
	assert d.contains('00000010')
}

fn test_hexdump_exact_partial_row() {
	// Exact Go Dump-compatible output for a 5-byte partial row:
	// full-width 49-char hex field (incl. the extra gap after byte 8),
	// space-padded, then the ASCII column.
	assert hexdump(hello_bytes) == '00000000  48 65 6c 6c 6f                                    |Hello|\n'
}

fn test_hexdump_exact_full_row() {
	// A complete 16-byte row is 79 bytes and carries the double-space
	// separator after the 8th byte.
	d := hexdump(full_row_bytes)
	assert d == '00000000  00 01 02 03 04 05 06 07  08 09 0a 0b 0c 0d 0e 0f  |................|\n'
	assert d.len == 79
}
