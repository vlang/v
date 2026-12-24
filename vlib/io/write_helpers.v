module io

// write_all writes every byte of buf to w, retrying short writes.
// Zero, negative, or oversized write counts return an error; other writer
// errors propagate unchanged. An error may leave partial output in w.
pub fn write_all(mut w Writer, buf []u8) ! {
	mut written := 0
	for written < buf.len {
		// Borrow the unwritten suffix without cloning the caller's bytes.
		view := unsafe { buf[written..] }
		n := w.write(view) or { return err }
		if n <= 0 || n > buf.len - written {
			return error('io.write_all: invalid write count (${n})')
		}
		written += n
	}
}

// write_byte writes the single byte c to w through the Writer interface.
// It uses a one-byte buffer and rejects zero, negative, or oversized counts.
pub fn write_byte(mut w Writer, c u8) ! {
	return write_all(mut w, [c])
}
