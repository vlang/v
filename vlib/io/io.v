module io

// CopySettings provides additional options to io.cp
@[params]
pub struct CopySettings {
pub mut:
	buffer_size int = 64 * 1024 // The buffer size used during the copying. A larger buffer is more performant, but uses more RAM.
}

// cp copies from `src` to `dst` until `src` returns io.Eof or os.Eof.
// It retries short writes and rejects invalid counts or a lack of progress.
// Other read errors and all write errors are returned to the caller.
@[manualfree]
pub fn cp(mut src Reader, mut dst Writer, params CopySettings) ! {
	mut buf := []u8{len: params.buffer_size}
	defer {
		unsafe {
			buf.free()
		}
	}
	copy_buffer(mut dst, mut src, mut buf)!
}
