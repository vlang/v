module bytes

import io

// Buffer is a variable-sized buffer of bytes with Read and Write methods.
// Read reports io.Eof once the buffer is empty; Write implements io.Writer.
// Mirrors Go's bytes.Buffer (simplified): it has no Grow, Next, ReadFrom,
// WriteTo or rune methods, and bytes returns a copy.
// The seek, read_from and write_to positions are relative to the unread
// window (offset 0 is the current read cursor), because consumed bytes may
// be reclaimed by advance.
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

// read_byte consumes the next byte or returns io.Eof if empty.
pub fn (mut b Buffer) read_byte() !u8 {
	if b.len() == 0 {
		return io.Eof{}
	}
	c := b.buf[b.pos]
	b.advance(1)
	return c
}

// seek sets the read cursor relative to the start of the unread window
// (.start), the current cursor (.current), or the end of unread bytes (.end).
// It returns an error if the resulting position is negative or past the end.
pub fn (mut b Buffer) seek(pos i64, mode io.SeekMode) ! {
	base := match mode {
		.start { i64(0) }
		.current { i64(0) }
		.end { i64(b.len()) }
	}
	target := base + pos
	if target < 0 || target > i64(b.len()) {
		return error('bytes.Buffer: seek position out of range')
	}
	b.pos += int(target)
}

// read_from reads up to buf.len bytes at offset pos in the unread window
// without moving the sequential read cursor. It returns 0 at or past the end.
pub fn (b Buffer) read_from(pos u64, mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if pos >= u64(b.len()) {
		return 0
	}
	available := b.len() - int(pos)
	n := if buf.len < available { buf.len } else { available }
	base := b.pos + int(pos)
	for i in 0 .. n {
		buf[i] = b.buf[base + i]
	}
	return n
}

// write_to writes buf at offset pos in the unread window without moving the
// sequential read cursor. It overwrites existing bytes and grows the buffer
// when the write extends past the end, but rejects pos past the current end
// so no uninitialized gap is introduced.
// unsafe mutates the borrowed slice header because io.RandomWriter's receiver
// is immutable.
pub fn (b &Buffer) write_to(pos u64, buf []u8) !int {
	if pos > u64(b.len()) {
		return error('bytes.Buffer: write_to position out of range')
	}
	if buf.len == 0 {
		return 0
	}
	start := b.pos + int(pos)
	available := b.buf.len - start
	unsafe {
		if buf.len > available {
			b.buf.grow_len(buf.len - available)
		}
		for i in 0 .. buf.len {
			b.buf[start + i] = buf[i]
		}
	}
	return buf.len
}

// peek returns a copy of up to n unread bytes without advancing the read
// cursor, or an error when n is negative.
pub fn (mut b Buffer) peek(n int) ![]u8 {
	if n < 0 {
		return error('bytes.Buffer: negative peek count')
	}
	available := if n < b.len() { n } else { b.len() }
	return b.buf[b.pos..b.pos + available].clone()
}

// close is a no-op for an in-memory buffer; it is idempotent.
pub fn (mut b Buffer) close() {}
