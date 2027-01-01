module bytes

import io

// Buffer is a variable-sized buffer of bytes with Read and Write methods.
// Read reports io.Eof once the buffer is empty; Write implements io.Writer.
// Mirrors Go's bytes.Buffer (simplified): it has no Grow, Next, ReadFrom,
// WriteTo or rune methods, and bytes returns a copy.
pub struct Buffer {
mut:
	buf []u8
	pos int
}

// Reclaim a consumed prefix only after at least half the bytes were read.
// This keeps alternating reads and writes from copying the tail on every read.
fn (mut b Buffer) advance(n int) {
	b.pos += n
	if b.pos == b.buf.len {
		b.buf.clear()
		b.pos = 0
	} else if b.pos >= b.buf.len - b.pos {
		b.buf.delete_many(0, b.pos)
		b.pos = 0
	}
}

// new_buffer returns an empty buffer.
pub fn new_buffer() Buffer {
	return Buffer{}
}

// new_buffer_with_bytes creates a buffer containing a copy of b.
pub fn new_buffer_with_bytes(b []u8) Buffer {
	return Buffer{ buf: b.clone() }
}

// write appends p and returns the number of bytes written.
pub fn (mut b Buffer) write(p []u8) !int {
	b.buf << p
	return p.len
}

// write_byte appends c.
pub fn (mut b Buffer) write_byte(c u8) {
	b.buf << c
}

// write_string appends s and returns the number of bytes written.
pub fn (mut b Buffer) write_string(s string) int {
	b.buf << s.bytes()
	return s.len
}

// bytes returns a copy of the unread bytes.
pub fn (b Buffer) bytes() []u8 {
	return b.buf[b.pos..].clone()
}

// str returns the unread bytes as a string.
pub fn (b Buffer) str() string {
	return b.buf[b.pos..].bytestr()
}

// len returns the number of unread bytes.
pub fn (b Buffer) len() int {
	return b.buf.len - b.pos
}

// peek returns a copy of up to the next n unread bytes without advancing the buffer.
// Fewer than n bytes are returned when fewer remain, and a nonpositive n returns an
// empty slice. Unlike Go's Buffer.Peek, no error is reported for a short peek; the
// returned slice is independent of the buffer's internal storage.
pub fn (b Buffer) peek(n int) []u8 {
	if n <= 0 || b.pos >= b.buf.len {
		return []u8{}
	}
	mut end := b.pos + n
	if end > b.buf.len || end < b.pos {
		end = b.buf.len
	}
	return b.buf[b.pos..end].clone()
}

// reset discards the buffer contents.
pub fn (mut b Buffer) reset() {
	b.buf = []u8{}
	b.pos = 0
}

// read fills p with available bytes and reports io.Eof when drained.
pub fn (mut b Buffer) read(mut p []u8) !int {
	if p.len == 0 {
		return 0
	}
	if b.len() == 0 {
		return io.Eof{}
	}
	n := if p.len < b.len() { p.len } else { b.len() }
	for i in 0 .. n {
		p[i] = b.buf[b.pos + i]
	}
	b.advance(n)
	return n
}

// read_byte consumes the next byte or returns an error if empty.
pub fn (mut b Buffer) read_byte() !u8 {
	if b.len() == 0 {
		return error('bytes.Buffer: empty')
	}
	c := b.buf[b.pos]
	b.advance(1)
	return c
}
