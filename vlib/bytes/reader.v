module bytes

import io

// Reader implements io.Reader for a byte slice: read reports io.Eof once
// the data is exhausted so it composes with io.multi_reader and io.read_all.
// It is a subset of Go's bytes.Reader: only read and reset are provided.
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
