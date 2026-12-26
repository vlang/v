module io

// Closer is implemented by resources that release underlying storage or handles.
pub interface Closer {
mut:
	close()
}

// Peeker is implemented by readers that can inspect up to n upcoming bytes
// without advancing the read position. A negative n is an error. When fewer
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
