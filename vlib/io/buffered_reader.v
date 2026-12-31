module io

import os

// BufferedReader provides a buffered interface for a reader.
pub struct BufferedReader {
mut:
	reader          Reader
	buf             []u8
	offset          int // current offset in the buffer
	len             int
	can_unread_byte bool
	fails           int // how many times fill_buffer has read 0 bytes in a row
	mfails          int // maximum fails, after which we can assume that the stream has ended
pub mut:
	end_of_stream bool // whether we reached the end of the upstream reader
	total_read    int  // total number of bytes read
}

// BufferedReaderConfig are options that can be given to a buffered reader.
pub struct BufferedReaderConfig {
pub:
	reader  Reader
	cap     int = 128 * 1024 // large for fast reading of big(ish) files
	retries int = 2          // how many times to retry before assuming the stream ended
}

// BufferedReadLineConfig are options that can be given to the read_line() function.
@[params]
pub struct BufferedReadLineConfig {
pub:
	delim   u8 = `\n` // line delimiter; default `\n` mode strips both `\n` and `\r\n`
	max_len int // maximum returned line length in bytes; 0 means unlimited
}

// ReadLineLimitError is returned when read_line exceeds its configured max_len.
pub struct ReadLineLimitError {
	Error
}

fn (err ReadLineLimitError) msg() string {
	return 'io.BufferedReader.read_line: line exceeds the configured maximum length'
}

// new_buffered_reader creates a new BufferedReader.
pub fn new_buffered_reader(o BufferedReaderConfig) &BufferedReader {
	if o.cap <= 0 {
		panic('new_buffered_reader should be called with a positive `cap`')
	}
	// create
	r := &BufferedReader{
		reader: o.reader
		buf:    []u8{len: o.cap, cap: o.cap}
		offset: 0
		mfails: o.retries
	}
	return r
}

fn (mut r BufferedReader) copy_unread(mut buf []u8) !int {
	read := copy_bytes(mut buf, r.buf[r.offset..r.len])
	if read == 0 {
		return NotExpected{
			cause: 'invalid copy of buffer'
			code:  -1
		}
	}
	r.offset += read
	r.total_read += read
	return read
}

// buffered returns the number of bytes that can be read without reading the source.
pub fn (r &BufferedReader) buffered() int {
	return r.len - r.offset
}

// read returns buffered data or propagates the underlying read error.
pub fn (mut r BufferedReader) read(mut buf []u8) !int {
	r.can_unread_byte = false
	if buf.len == 0 {
		return 0
	}

	if r.needs_fill() {
		r.fill_buffer()!
	}
	return r.copy_unread(mut buf)
}

// peek returns up to n bytes without advancing the cursor.
// It returns fewer bytes at EOF or when n exceeds the buffer capacity.
// Other read errors propagate and leave any buffered bytes available.
pub fn (mut r BufferedReader) peek(n int) ![]u8 {
	r.can_unread_byte = false
	if n < 0 {
		return error('cannot peek a negative number of bytes')
	}
	if r.needs_fill() {
		r.fill_buffer()!
	}
	for r.buffered() < n && r.buffered() < r.buf.len {
		r.fill_buffer() or {
			if err is Eof {
				break
			}
			return err
		}
	}
	count := if n < r.buffered() { n } else { r.buffered() }
	return r.buf[r.offset..r.offset + count].clone()
}

// free deallocates the memory for a buffered reader's internal buffer.
pub fn (mut r BufferedReader) free() {
	r.can_unread_byte = false
	unsafe {
		r.buf.free()
	}
}

// fill_buffer keeps unread bytes and appends one nonempty read.
fn (mut r BufferedReader) fill_buffer() ! {
	if r.end_of_stream {
		return Eof{}
	}
	if r.offset > 0 {
		r.len = copy_bytes(mut r.buf, r.buf[r.offset..r.len])
		r.offset = 0
	}
	for {
		n := r.reader.read(mut r.buf[r.len..]) or {
			if err is Eof || err is os.Eof {
				r.end_of_stream = true
				return Eof{}
			}
			return err
		}
		validate_reader_count(n, r.buf.len - r.len)!
		if n > 0 {
			r.fails = 0
			r.len += n
			return
		}
		r.fails++
		if r.fails >= r.mfails {
			r.end_of_stream = true
			return Eof{}
		}
	}
}

// needs_fill returns whether the buffer needs refilling.
fn (r BufferedReader) needs_fill() bool {
	return r.offset >= r.len
}

// end_of_stream returns whether the end of the stream was reached.
pub fn (r BufferedReader) end_of_stream() bool {
	return r.end_of_stream
}

// read_line attempts to read a line from the buffered reader.
// It reads until it finds the specified delimiter or the end of stream.
// The returned string does not include the delimiter.
// With the default delimiter `\n`, both `\n` and `\r\n` line endings are
// accepted, and neither terminator byte is included in the returned string.
pub fn (mut r BufferedReader) read_line(config BufferedReadLineConfig) !string {
	if config.max_len < 0 {
		return error('io.BufferedReader.read_line: max_len must be zero (unlimited) or a positive number of bytes')
	}
	r.can_unread_byte = false
	if r.end_of_stream && r.offset == r.len {
		return Eof{}
	}
	mut line := []u8{}
	for {
		if r.needs_fill() {
			r.fill_buffer() or {
				if err !is Eof || line.len == 0 {
					return err
				}
				if config.max_len > 0 && line.len > config.max_len {
					return ReadLineLimitError{}
				}
				return line.bytestr()
			}
		}
		// try and find a newline character
		mut i := r.offset
		for ; i < r.len; i++ {
			r.total_read++
			c := r.buf[i]
			if c == config.delim {
				// great, we hit something
				mut end := i
				if config.delim == `\n` {
					if i > r.offset && r.buf[i - 1] == `\r` {
						end--
					} else if i == r.offset && line.len > 0 && line[line.len - 1] == `\r` {
						line.delete_last()
					}
				}
				if config.max_len > 0 && line.len + end - r.offset > config.max_len {
					return ReadLineLimitError{}
				}
				line << r.buf[r.offset..end]
				r.offset = i + 1
				return line.bytestr()
			}
		}
		if config.max_len > 0 {
			partial_len := line.len + i - r.offset
			trailing_cr := config.delim == `\n` && config.max_len < max_int
				&& partial_len == config.max_len + 1
				&& (if i > r.offset {
					r.buf[i - 1] == `\r`
				} else {
					line.len > 0 && line[line.len - 1] == `\r`
				})
			if partial_len > config.max_len && !trailing_cr {
				return ReadLineLimitError{}
			}
		}
		line << r.buf[r.offset..i]
		r.offset = i
	}
	return Eof{}
}
