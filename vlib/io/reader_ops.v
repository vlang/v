module io

import os

// LimitedReader reads at most n further bytes from an underlying reader;
// after that it reports Eof. It is the V-idiomatic equivalent of Go's
// io.LimitedReader.
@[heap]
pub struct LimitedReader {
mut:
	r Reader
	n i64
}

// limited_reader wraps r so that at most n further bytes can be read.
pub fn limited_reader(r Reader, n i64) LimitedReader {
	return LimitedReader{
		r: r
		n: n
	}
}

// read implements Reader for LimitedReader.
pub fn (mut l LimitedReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if l.n <= 0 {
		return Eof{}
	}
	limit := if i64(buf.len) > l.n { int(l.n) } else { buf.len }
	// Borrow the caller's storage without cloning or changing its array header.
	mut view := unsafe { buf[..limit] }
	n := l.r.read(mut view)!
	validate_reader_count(n, limit)!
	l.n -= i64(n)
	return n
}

// TeeReader mirrors every byte read into a writer as well as returning it.
// Write failures surface through read, like Go's io.TeeReader.
@[heap]
pub struct TeeReader {
mut:
	r Reader
	w Writer
}

// tee_reader wraps r so that everything read from it is also written to w.
pub fn tee_reader(r Reader, w Writer) TeeReader {
	return TeeReader{
		r: r
		w: w
	}
}

// read implements Reader for TeeReader.
pub fn (mut t TeeReader) read(mut buf []u8) !int {
	n := t.r.read(mut buf)!
	validate_reader_count(n, buf.len)!
	if n > 0 {
		written := t.w.write(buf[..n])!
		if written != n {
			return error('io: tee_reader: short or invalid write')
		}
	}
	return n
}

// MultiReader concatenates several readers in order; when one is exhausted,
// the next takes over (Go's io.MultiReader).
@[heap]
pub struct MultiReader {
mut:
	readers []Reader
}

// multi_reader returns a reader over the concatenation of readers.
pub fn multi_reader(readers []Reader) MultiReader {
	return MultiReader{
		readers: readers.clone()
	}
}

// read implements Reader for MultiReader. Only io.Eof or os.Eof advances to the next reader.
// Other errors and zero-byte reads leave the current reader in place.
pub fn (mut m MultiReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	for m.readers.len > 0 {
		n := m.readers[0].read(mut buf) or {
			if err is Eof || err is os.Eof {
				m.readers.delete(0)
				continue
			}
			return err
		}
		validate_reader_count(n, buf.len)!
		return n
	}
	return Eof{}
}

// StringReader reads the bytes of a string and reports Eof once they are
// exhausted (Go's strings.Reader, read-only direction).
pub struct StringReader {
mut:
	s   string
	pos int
}

// new_string_reader returns a StringReader that reads from s.
pub fn new_string_reader(s string) StringReader {
	return StringReader{
		s: s
	}
}

// read implements Reader for StringReader. It copies up to buf.len unread
// bytes into buf and returns Eof when no bytes remain.
pub fn (mut r StringReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if r.pos >= r.s.len {
		return Eof{}
	}
	n := if buf.len < r.s.len - r.pos { buf.len } else { r.s.len - r.pos }
	for i in 0 .. n {
		buf[i] = r.s[r.pos + i]
	}
	r.pos += n
	return n
}

// len returns the number of unread bytes.
pub fn (r StringReader) len() int {
	return r.s.len - r.pos
}

// reset makes r read from s, starting at its first byte.
pub fn (mut r StringReader) reset(s string) {
	r.s = s
	r.pos = 0
}

// seek sets the read cursor relative to .start, .current or .end, returning
// an error if the resulting position is negative or past the end of s.
pub fn (mut r StringReader) seek(pos i64, mode os.SeekMode) ! {
	base := match mode {
		.start { i64(0) }
		.current { i64(r.pos) }
		.end { i64(r.s.len) }
	}
	if pos < -base || pos > i64(r.s.len) - base {
		return error('io.StringReader: seek position out of range')
	}
	r.pos = int(base + pos)
}

// read_from reads up to buf.len bytes at absolute offset pos without moving
// the sequential read cursor. It returns Eof at or past the end unless buf is empty.
pub fn (r &StringReader) read_from(pos u64, mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if pos >= u64(r.s.len) {
		return Eof{}
	}
	available := r.s.len - int(pos)
	n := if buf.len < available { buf.len } else { available }
	for i in 0 .. n {
		buf[i] = r.s[int(pos) + i]
	}
	return n
}

// peek returns a copy of up to n unread bytes without advancing the read
// cursor, or an error when n is negative.
pub fn (mut r StringReader) peek(n int) ![]u8 {
	if n < 0 {
		return error('io.StringReader: negative peek count')
	}
	remaining := r.s.len - r.pos
	count := if n < remaining { n } else { remaining }
	mut out := []u8{len: count}
	for i in 0 .. count {
		out[i] = r.s[r.pos + i]
	}
	return out
}

// read_byte consumes the next byte or returns Eof when exhausted.
pub fn (mut r StringReader) read_byte() !u8 {
	if r.pos >= r.s.len {
		return Eof{}
	}
	c := r.s[r.pos]
	r.pos++
	return c
}

// bytes returns a copy of the unread bytes.
pub fn (r StringReader) bytes() []u8 {
	mut out := []u8{len: r.len()}
	for i in 0 .. out.len {
		out[i] = r.s[r.pos + i]
	}
	return out
}

// close is a no-op for an in-memory string reader.
pub fn (mut r StringReader) close() {}

// BytesReader reads a byte slice and reports Eof once it is exhausted
// (Go's bytes.Reader, read-only direction). The slice is not copied, so it
// must not be mutated while it is being read.
pub struct BytesReader {
mut:
	data []u8
	pos  int
}

// new_bytes_reader returns a BytesReader that reads from data.
pub fn new_bytes_reader(data []u8) BytesReader {
	return BytesReader{
		data: data
	}
}

// read implements Reader for BytesReader. It copies up to buf.len unread
// bytes into buf and returns Eof when no bytes remain.
pub fn (mut r BytesReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if r.pos >= r.data.len {
		return Eof{}
	}
	n := if buf.len < r.data.len - r.pos { buf.len } else { r.data.len - r.pos }
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

// read_from implements RandomReader for BytesReader. It copies up to buf.len
// bytes starting at pos into buf and returns how many were copied. It returns
// Eof when pos is at or past the end, and 0 when buf is empty. The sequential
// position is left unchanged.
pub fn (r &BytesReader) read_from(pos u64, mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if pos >= u64(r.data.len) {
		return Eof{}
	}
	start := int(pos)
	n := if buf.len < r.data.len - start { buf.len } else { r.data.len - start }
	for i in 0 .. n {
		buf[i] = r.data[start + i]
	}
	return n
}

// len returns the number of unread bytes.
pub fn (r BytesReader) len() int {
	return r.data.len - r.pos
}

// reset makes r read from data, starting at its first byte.
pub fn (mut r BytesReader) reset(data []u8) {
	r.data = data
	r.pos = 0
}

// seek sets the read cursor relative to .start, .current or .end, returning
// an error if the resulting position is negative or past the end of data.
pub fn (mut r BytesReader) seek(pos i64, mode os.SeekMode) ! {
	base := match mode {
		.start { i64(0) }
		.current { i64(r.pos) }
		.end { i64(r.data.len) }
	}
	if pos < -base || pos > i64(r.data.len) - base {
		return error('io.BytesReader: seek position out of range')
	}
	r.pos = int(base + pos)
}

// peek returns a copy of up to n unread bytes without advancing the read
// cursor, or an error when n is negative.
pub fn (mut r BytesReader) peek(n int) ![]u8 {
	if n < 0 {
		return error('io.BytesReader: negative peek count')
	}
	remaining := r.data.len - r.pos
	count := if n < remaining { n } else { remaining }
	return r.data[r.pos..r.pos + count].clone()
}

// read_byte consumes the next byte or returns Eof when exhausted.
pub fn (mut r BytesReader) read_byte() !u8 {
	if r.pos >= r.data.len {
		return Eof{}
	}
	c := r.data[r.pos]
	r.pos++
	return c
}

// bytes returns a copy of the unread bytes.
pub fn (r BytesReader) bytes() []u8 {
	return r.data[r.pos..].clone()
}

// close is a no-op for an in-memory byte reader.
pub fn (mut r BytesReader) close() {}

// SectionReader reads a fixed window of an underlying reader and then
// reports Eof, without the RandomReader tracking of Go's io.SectionReader
// (read-only direction).
@[heap]
pub struct SectionReader {
mut:
	r     Reader
	count i64
	off   i64
}

// section_reader reads exactly `count` bytes from r, then reports Eof.
pub fn section_reader(r Reader, count i64) SectionReader {
	return SectionReader{
		r:     r
		count: count
	}
}

// read implements Reader for SectionReader.
pub fn (mut s SectionReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	if s.off >= s.count {
		return Eof{}
	}
	remaining := s.count - s.off
	limit := if i64(buf.len) > remaining { int(remaining) } else { buf.len }
	// Borrow the caller's storage without cloning or changing its array header.
	mut view := unsafe { buf[..limit] }
	n := s.r.read(mut view)!
	validate_reader_count(n, limit)!
	s.off += i64(n)
	return n
}

// read_byte returns the next byte from a reader, or Eof at the end of the
// stream. It is the V-idiomatic equivalent of Go's ReadByte default.
pub fn read_byte(mut r Reader) !u8 {
	mut b := []u8{len: 1}
	n := r.read(mut b)!
	validate_reader_count(n, 1)!
	if n == 0 {
		return Eof{}
	}
	return b[0]
}

// read_full fills buf completely from r, returning Eof when the stream ends
// before buf is full. A successful zero-byte read returns a no-progress error.
// read_at_least reads at least `min` bytes from `r` into `buf`, returning the
// number of bytes read. It returns an error if fewer than `min` bytes were
// available. Mirrors Go's io.ReadAtLeast.
pub fn read_at_least(mut r Reader, mut buf []u8, min int) !int {
	if min < 0 || min > buf.len {
		return error('io: invalid min read size')
	}
	mut n := 0
	for n < min {
		remaining := buf.len - n
		mut view := unsafe { buf[n..] }
		read := r.read(mut view) or {
			if n >= min {
				return n
			}
			return err
		}
		validate_reader_count(read, remaining)!
		if read == 0 {
			if n >= min {
				return n
			}
			return error('io: unexpected EOF')
		}
		n += read
	}
	return n
}

pub fn read_full(mut r Reader, mut buf []u8) ! {
	mut n := 0
	for n < buf.len {
		remaining := buf.len - n
		// Borrow the unread suffix so writes fill the original caller buffer.
		mut view := unsafe { buf[n..] }
		read := r.read(mut view)!
		validate_reader_count(read, remaining)!
		if read == 0 {
			return error('io: read_full: no progress')
		}
		n += read
	}
}

// read_byte returns the next byte from a buffered reader, or Eof at the end
// of the stream (like bufio.Reader.ReadByte).
pub fn (mut b BufferedReader) read_byte() !u8 {
	b.can_unread_byte = false
	if b.offset >= b.len {
		b.fill_buffer()!
	}
	ch := b.buf[b.offset]
	b.offset++
	b.total_read++
	b.can_unread_byte = true
	return ch
}

// unread_byte returns the last-read byte to the buffer, so the next read
// returns it again. Only one unread after a successful read_byte is allowed;
// other read operations, peeking, and failed reads invalidate that permission.
pub fn (mut b BufferedReader) unread_byte() ! {
	if !b.can_unread_byte || b.offset <= 0 {
		return error('io: unread_byte: no byte to unread')
	}
	b.offset--
	b.total_read--
	b.can_unread_byte = false
}

fn validate_reader_count(n int, size int) ! {
	if n < 0 || n > size {
		return error('io: invalid read count')
	}
}
