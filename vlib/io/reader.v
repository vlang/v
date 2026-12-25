module io

import os

// is_eof reports whether err is a stream end. os.File still returns the legacy
// os.Eof, so io helpers accept both EOF types without changing os.File.
fn is_eof(err IError) bool {
	return err is Eof || err is os.Eof
}

// Eof error means that we reach the end of the stream.
pub struct Eof {
	Error
}

// NotExpected is a generic error that means that we receave a not expected error.
pub struct NotExpected {
	cause string
	code  int
}

fn (err NotExpected) msg() string {
	return err.cause
}

fn (err NotExpected) code() int {
	return err.code
}

// Reader represents a stream of data that can be read.
pub interface Reader {
	// read reads up to buf.len bytes and places
	// them into buf.
	// A type that implements this should return
	// `io.Eof` on end of stream (EOF) instead of just returning 0
mut:
	read(mut buf []u8) !int
}

pub const read_all_len = 10 * 1024
pub const read_all_grow_len = 1024

// ReadAllConfig allows options to be passed for the behaviour
// of read_all.
pub struct ReadAllConfig {
pub:
	read_to_end_of_stream bool
	reader                Reader
}

// read_all reads until Eof and returns any other read error.
// A zero-length read also ends the stream unless read_to_end_of_stream is true,
// in which case it returns a no-progress error.
pub fn read_all(config ReadAllConfig) ![]u8 {
	mut r := config.reader
	read_till_eof := config.read_to_end_of_stream

	mut b := []u8{len: read_all_len}
	mut read := 0
	for {
		if b.len == read {
			unsafe { b.grow_len(read_all_grow_len) }
		}
		remaining := b.len - read
		// Borrow the unread suffix directly so read bytes stay in b without cloning.
		mut view := unsafe { b[read..] }
		new_read := r.read(mut view) or {
			if is_eof(err) {
				break
			}
			return err
		}
		if new_read < 0 {
			return error('io.read_all: reader returned a negative read count (${new_read})')
		}
		if new_read > remaining {
			return error('io.read_all: reader returned a read count larger than the buffer (${new_read})')
		}
		read += new_read
		if new_read == 0 {
			if !read_till_eof {
				break
			}
			return error('io.read_all: no progress')
		}
	}
	return b[..read]
}

// read_any reads until the reader returns zero bytes.
// Reader errors, including Eof, propagate unchanged.
pub fn read_any(mut r Reader) ![]u8 {
	mut b := []u8{len: read_all_len}
	mut read := 0
	for {
		new_read := r.read(mut b[read..])!
		if new_read < 0 {
			return error('io.read_any: reader returned a negative read count (${new_read})')
		}
		read += new_read
		if new_read == 0 {
			break
		}
		if b.len == read {
			unsafe { b.grow_len(read_all_grow_len) }
		}
	}
	return b[..read]
}

// read_exact reads exactly buf.len bytes into buf, looping over short reads.
// It returns an Eof error if the stream ends before buf is full.
// Invalid read counts are rejected; other reader errors propagate unchanged.
pub fn read_exact(mut r Reader, mut buf []u8) ! {
	mut read := 0
	for read < buf.len {
		new_read := r.read(mut buf[read..])!
		if new_read < 0 {
			return error('io.read_exact: reader returned a negative read count (${new_read})')
		}
		if new_read > buf.len - read {
			return error('io.read_exact: reader returned a read count larger than the buffer (${new_read})')
		}
		if new_read == 0 {
			return Eof{}
		}
		read += new_read
	}
}

// RandomReader represents a stream of readable data from at a random location.
pub interface RandomReader {
	read_from(pos u64, mut buf []u8) !int
}
