module io

// CopySettings provides additional options to io.cp
@[params]
pub struct CopySettings {
pub mut:
	buffer_size int = 64 * 1024 // The buffer size used during the copying. A larger buffer is more performant, but uses more RAM.
}

// cp copies from `src` to `dst` until `src` returns Eof.
// Other read errors and all write errors are returned to the caller.
// A nonpositive `params.buffer_size` falls back to a 32 KiB buffer.
pub fn cp(mut src Reader, mut dst Writer, params CopySettings) ! {
	buf_len := if params.buffer_size > 0 { params.buffer_size } else { 32 * 1024 }
	mut buf := []u8{len: buf_len}
	copy_buffer(mut dst, mut src, mut buf)!
}
