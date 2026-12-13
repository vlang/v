module io

import os

// CopySettings provides additional options to io.cp
@[params]
pub struct CopySettings {
pub mut:
	buffer_size int = 64 * 1024 // The buffer size used during the copying. A larger buffer is more performant, but uses more RAM.
}

// cp copies from `src` to `dst` until `src` returns Eof.
// Other read errors and all write errors are returned to the caller.
@[manualfree]
pub fn cp(mut src Reader, mut dst Writer, params CopySettings) ! {
	mut buf := []u8{len: params.buffer_size}
	defer {
		unsafe {
			buf.free()
		}
	}
	for {
		bytes := src.read(mut buf) or {
			if err is Eof || err is os.Eof {
				break
			}
			return err
		}
		dst.write(buf[..bytes]) or { return err }
	}
}
