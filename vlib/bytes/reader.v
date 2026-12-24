module bytes

import io

// Reader implements io.Reader for a byte slice: read reports io.Eof once
// the data is exhausted so it composes with io.multi_reader and io.read_all.
// It also implements the unified io interfaces for seeking, peeking and
// positioned reads over a copy of the input slice.
pub struct Reader {
mut:
	data []u8
	pos  int
}

// new_reader creates a reader for a copy of b.
pub fn new_reader(b []u8) Reader {
	return Reader{ data: b.clone() }
}

// read copies available bytes into buf and reports io.Eof when exhausted.
pub fn (mut r Reader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	n := if buf.len < r.data.len - r.pos { buf.len } else { r.data.len - r.pos }
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

// len returns the number of unread bytes.
pub fn (r Reader) len() int {
	return r.data.len - r.pos
}

// reset replaces the reader contents with a copy of b and rewinds it.
pub fn (mut r Reader) reset(b []u8) {
	r.data = b.clone()
	r.pos = 0
}

// seek sets the read cursor relative to .start, .current or .end, returning
// an error if the resulting position is negative or past the end of the data.
pub fn (mut r Reader) seek(pos i64, mode io.SeekMode) ! {
	base := match mode {
		.start { i64(0) }
		.current { i64(r.pos) }
		.end { i64(r.data.len) }
	}
	target := base + pos
	if target < 0 || target > i64(r.data.len) {
		return error('bytes.Reader: seek position out of range')
	}
	r.pos = int(target)
}

// read_from reads up to buf.len bytes at absolute offset pos without moving
// the sequential read cursor. It returns 0 at or past the end of the data.
pub fn (r Reader) read_from(pos u64, mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if pos >= u64(r.data.len) {
		return 0
	}
	available := r.data.len - int(pos)
	n := if buf.len < available { buf.len } else { available }
	for i in 0 .. n {
		buf[i] = r.data[int(pos) + i]
	}
	return n
}

// peek returns a copy of up to n unread bytes without advancing the read
// cursor, or an error when n is negative.
pub fn (mut r Reader) peek(n int) ![]u8 {
	if n < 0 {
		return error('bytes.Reader: negative peek count')
	}
	remaining := r.data.len - r.pos
	available := if n < remaining { n } else { remaining }
	return r.data[r.pos..r.pos + available].clone()
}

// read_byte consumes the next byte or returns io.Eof when exhausted.
pub fn (mut r Reader) read_byte() !u8 {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	c := r.data[r.pos]
	r.pos++
	return c
}

// bytes returns a copy of the unread bytes.
pub fn (r Reader) bytes() []u8 {
	return r.data[r.pos..].clone()
}

// close is a no-op for an in-memory reader; it is idempotent.
pub fn (mut r Reader) close() {}
