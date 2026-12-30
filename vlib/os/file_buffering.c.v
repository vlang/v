module os

fn C.setvbuf(stream &C.FILE, buffer &char, mode i32, size uint) i32

// FileBufferMode describes the available buffering modes for an os.File: unbuffered, line buffered and block/fully buffered.
// Normally all files are block buffered. If a stream refers to a terminal (as stdout normally does), it is line buffered.
// The standard error stream stderr is always unbuffered by default.
pub enum FileBufferMode {
	fully_buffered = C._IOFBF // many characters are saved up and written as a block
	line_buffered  = C._IOLBF // characters are saved up until a newline is output or input is read from any stream attached to a terminal device (typically stdin)
	not_buffered   = C._IONBF // information appears on the destination file or terminal as soon as it is written
}

// setvbuf sets the buffer and buffering mode for the given file `f`. See also os.FileBufferMode.
// It returns 0 on success. It returns nonzero on failure (the mode is invalid, or the request cannot be honored).
// Except for unbuffered files, the buffer argument should point to a buffer at least size bytes long; this buffer will be used instead of the current buffer.
// If the argument buffer is nil, only the mode is affected; a new buffer will be allocated on the next read or write operation.
// Note: make sure, that the space, that buffer points to (when != 0), still exists by the time the file stream is closed, which also happens at program termination.
// Note: f.setvbuf() may be used only after opening a file stream, and before any other operations have been performed on it.
@[unsafe]
pub fn (mut f File) setvbuf(buffer &char, mode FileBufferMode, size uint) int {
	$if freestanding || syscalls {
		// stdio buffering does not exist without libc; writes go straight to
		// the file descriptor
		return 0
	}
	$if !freestanding && !syscalls {
		return C.setvbuf(f.cfile, buffer, int(mode), size)
	}
}

// set_buffering sets the buffering mode for `f` using a library-managed buffer,
// returning an error when the mode cannot be honored. Unlike setvbuf, callers do
// not pass a raw pointer or keep a buffer alive until the file is closed.
// It may be used only after opening a file stream and before any other operations
// have been performed on it.
pub fn (mut f File) set_buffering(mode FileBufferMode) ! {
	$if freestanding || syscalls {
		return
	}
	$if !freestanding && !syscalls {
		// The Windows CRT rejects a size below 2 for a buffered mode with a nil
		// buffer; unbuffered mode requires size 0.
		default_size := $if windows { uint(C.BUFSIZ) } $else { uint(0) }
		size := if mode == .not_buffered { uint(0) } else { default_size }
		// Only a nil buffer pointer is passed, so no caller-owned memory is borrowed.
		res := unsafe { f.setvbuf(&char(nil), mode, size) }
		if res != 0 {
			return error('os.File.set_buffering: setvbuf failed with code ${res}')
		}
	}
}

// set_buffer sets the buffer for the file, and the file buffering mode (see also os.FileBufferMode).
// Unlike File.setvbuf, it allows you to pass an existing V []u8 array directly.
// Note: f.set_buffer() may be used only after opening a file stream, and before any other operations have been performed on it.
pub fn (mut f File) set_buffer(mut buffer []u8, mode FileBufferMode) int {
	$if freestanding || syscalls {
		return 0
	}
	$if !freestanding && !syscalls {
		return unsafe { f.setvbuf(buffer.data, mode, uint(buffer.len)) }
	}
}

// set_line_buffered sets the file buffering mode to FileBufferMode.line_buffered.
// Note: f.set_line_buffered() may be used only after opening a file stream, and before any other operations have been performed on it.
pub fn (mut f File) set_line_buffered() {
	$if freestanding || syscalls {
		return
	}
	$if !freestanding && !syscalls {
		// The Windows CRT rejects a size below 2 for a buffered mode, even with a nil buffer, and
		// its invalid parameter handler then ends the program.
		size := $if windows { uint(C.BUFSIZ) } $else { uint(0) }
		unsafe { f.setvbuf(&char(nil), .line_buffered, size) }
	}
}

// set_unbuffered sets the file buffering mode to FileBufferMode.not_buffered.
// Note: f.set_unbuffered() may be used only after opening a file stream, and before any other operations have been performed on it.
pub fn (mut f File) set_unbuffered() {
	$if freestanding || syscalls {
		return
	}
	$if !freestanding && !syscalls {
		unsafe { f.setvbuf(&char(nil), .not_buffered, uint(0)) }
	}
}
