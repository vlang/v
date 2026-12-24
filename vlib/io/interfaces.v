module io

import os

// SeekMode is an alias for os.SeekMode, used by Seeker and by seek methods on
// in-memory streams. It lets callers refer to seek origins through io without
// changing the existing Seeker signature.
pub type SeekMode = os.SeekMode

// Closer is implemented by resources that release underlying storage or handles.
// close is idempotent for in-memory streams; it returns nothing so that os.File,
// pipe ends and io/fs.File implement it without breaking their signatures.
pub interface Closer {
mut:
	close()
}

// Flusher is implemented by writers that buffer data before forwarding it to
// an underlying destination. flush ensures all buffered bytes are written.
pub interface Flusher {
mut:
	flush() !
}

// Peeker is implemented by readers that can inspect up to n upcoming bytes
// without advancing the read position. A negative n is an error; when fewer
// than n bytes remain, implementations return the available bytes (possibly
// empty) or an Eof error.
pub interface Peeker {
mut:
	peek(n int) ![]u8
}

// ByteReader is implemented by readers that can consume a single byte.
pub interface ByteReader {
mut:
	read_byte() !u8
}

// StringWriter is implemented by writers that accept a UTF-8 string directly.
pub interface StringWriter {
mut:
	write_string(s string) !int
}

// Resetter is implemented by streams that can return to an empty initial state.
pub interface Resetter {
mut:
	reset()
}

// Sized is implemented by streams that know how many bytes remain readable.
pub interface Sized {
	len() int
}

// Bytes is implemented by byte-oriented streams that can expose their readable
// bytes. Implementations decide whether the returned slice is a copy or a view.
pub interface Bytes {
	bytes() []u8
}

// ReadCloser groups Reader and Closer.
pub interface ReadCloser {
	Reader
	Closer
}

// WriteCloser groups Writer and Closer.
pub interface WriteCloser {
	Writer
	Closer
}

// ReadWriteCloser groups Reader, Writer and Closer.
pub interface ReadWriteCloser {
	Reader
	Writer
	Closer
}

// ReadWriteSeeker groups Reader, Writer and Seeker.
pub interface ReadWriteSeeker {
	Reader
	Writer
	Seeker
}

// ReadWriteSeekCloser groups Reader, Writer, Seeker and Closer.
pub interface ReadWriteSeekCloser {
	Reader
	Writer
	Seeker
	Closer
}

// RandomReadWriter groups RandomReader and RandomWriter for streams that
// support positioned reads and writes without moving the sequential cursor.
pub interface RandomReadWriter {
	RandomReader
	RandomWriter
}
