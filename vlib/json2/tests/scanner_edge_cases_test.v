import io
import json2

// ChunkedReader hands out a fixed number of bytes per read, so a test can make
// the reader-backed scanner cross a buffer boundary at every byte.
struct ChunkedReader {
	data       []u8
	chunk_size int
mut:
	pos int
}

fn (mut r ChunkedReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	mut n := r.chunk_size
	remaining := r.data.len - r.pos
	if n > remaining {
		n = remaining
	}
	if n > buf.len {
		n = buf.len
	}
	read := copy(mut buf[..n], r.data[r.pos..r.pos + n])
	r.pos += read
	return read
}

fn new_chunked_scanner(text string, chunk_size int) &json2.ReaderScanner {
	return json2.new_reader_scanner(
		reader:      ChunkedReader{
			data:       text.bytes()
			chunk_size: chunk_size
		}
		buffer_size: chunk_size
	)
}

fn token_text(token json2.Token) string {
	return '${token.kind}:${token.literal()}'
}

fn token_position(token json2.Token) string {
	return '${token.line}:${token.col}'
}

struct ScanErrorCase {
	text     string
	expected string
}

fn test_token_full_col_includes_the_literal_length() {
	mut word := json2.new_scanner('true')
	word_token := word.next()!
	assert word_token.full_col() == 5
}

fn test_in_memory_scanner_counts_crlf_as_one_line() {
	mut scanner := json2.new_scanner(' \r\n1')
	token := scanner.next()!
	assert token.kind == .int
	assert token_position(token) == '2:1'
}

fn test_in_memory_scanner_reports_invalid_bytes() {
	mut scanner := json2.new_scanner([u8(1)].bytestr())
	scanner.next() or {
		assert err.msg().contains('invalid token')
		return
	}
	assert false
}

fn test_in_memory_scanner_reports_incomplete_escapes() {
	cases := [
		ScanErrorCase{'"abc' + '\\', 'incomplete backslash escape at end of JSON input'},
		ScanErrorCase{'"\\u12', 'incomplete unicode escape'},
		ScanErrorCase{'"\\' + u8(229).ascii_str() + '"', 'unicode endpoint not allowed'},
	]
	for c in cases {
		mut scanner := json2.new_scanner(c.text)
		scanner.next() or {
			assert err.msg().contains(c.expected), c.text
			continue
		}
		assert false, c.text
	}
}

fn test_in_memory_scanner_reports_bad_numbers_and_literals() {
	cases := [
		ScanErrorCase{'-x', 'invalid token `-`'},
		ScanErrorCase{'trux', 'invalid token `t`'},
		ScanErrorCase{'falsx', 'invalid token `f`'},
		ScanErrorCase{'01', 'leading zeroes in a number are not allowed'},
	]
	for c in cases {
		mut scanner := json2.new_scanner(c.text)
		scanner.next() or {
			assert err.msg().contains(c.expected), c.text
			continue
		}
		assert false, c.text
	}
}

fn test_reader_scanner_reads_numbers_at_byte_boundaries() {
	mut scanner := new_chunked_scanner('[0,-12,3.5,1e2,1E-2,2e+3]', 1)
	defer {
		scanner.free()
	}
	mut got := []string{}
	for {
		token := scanner.next()!
		got << token_text(token)
		if token.is_eof() {
			break
		}
	}
	assert got == ['lsbr:', 'int:0', 'comma:', 'int:-12', 'comma:', 'float:3.5', 'comma:', 'int:1e2',
		'comma:', 'int:1E-2', 'comma:', 'int:2e+3', 'rsbr:', 'eof:']
}

fn test_reader_scanner_reads_a_trailing_number() {
	mut scanner := new_chunked_scanner('12', 1)
	defer {
		scanner.free()
	}
	token := scanner.next()!
	assert token_text(token) == 'int:12'
	assert scanner.next()!.is_eof()
}

fn test_reader_scanner_reports_bad_numbers() {
	cases := [
		ScanErrorCase{'01', 'leading zeroes in a number are not allowed'},
		ScanErrorCase{'1e', 'invalid exponent'},
		ScanErrorCase{'1e+', 'invalid exponent'},
		ScanErrorCase{'-]', 'invalid token `]`'},
		ScanErrorCase{'-', 'invalid token `-`'},
	]
	for c in cases {
		mut scanner := new_chunked_scanner(c.text, 1)
		scanner.next() or {
			assert err.msg().contains(c.expected), c.text
			scanner.free()
			continue
		}
		scanner.free()
		assert false, c.text
	}
}

fn test_reader_scanner_tracks_lines_across_crlf() {
	mut scanner := new_chunked_scanner('[1,\r\n2]', 3)
	defer {
		scanner.free()
	}
	mut positions := []string{}
	for {
		token := scanner.next()!
		positions << token_position(token)
		if token.is_eof() {
			break
		}
	}
	assert positions == ['1:1', '1:2', '1:3', '2:1', '2:2', '2:3']
}

fn test_reader_scanner_reports_escape_errors() {
	cases := [
		ScanErrorCase{'"\\U0041"', 'unicode endpoints must be in lowercase `u`'},
		ScanErrorCase{'"\\' + u8(229).ascii_str() + '"', 'unicode endpoint not allowed'},
		ScanErrorCase{'"abc' + '\\', 'incomplete backslash escape at end of JSON input'},
	]
	for c in cases {
		mut scanner := new_chunked_scanner(c.text, 1)
		scanner.next() or {
			assert err.msg().contains(c.expected), c.text
			scanner.free()
			continue
		}
		scanner.free()
		assert false, c.text
	}
}

fn test_reader_scanner_empty_and_whitespace_input_is_eof() {
	mut empty := new_chunked_scanner('', 1)
	empty_token := empty.next()!
	assert empty_token.is_eof()
	assert token_position(empty_token) == '1:1'
	empty.free()

	mut whitespace := new_chunked_scanner(' \r\n', 1)
	whitespace_token := whitespace.next()!
	assert whitespace_token.is_eof()
	assert whitespace_token.line == 2
	whitespace.free()
}
