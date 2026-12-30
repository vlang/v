module os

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

fn C.fseeko(&C.FILE, u64, i32) i32

fn C._fseeki64(&C.FILE, u64, i32) i32

fn C.getc(&C.FILE) i32

fn C.freopen(&char, &char, &C.FILE) &C.FILE

fn C._wfreopen(&u16, &u16, &C.FILE) &C.FILE

fn fix_windows_path(path string) string {
	mut p := path
	$if windows {
		p = path.replace('/', '\\')
	}
	return p
}

// OpenOptions configures open_file_opts.
pub struct OpenOptions {
pub:
	// mode is the mode string that open_file takes.
	mode string = 'r'
	// no_follow makes the open fail when the final path component is a
	// symbolic link, instead of opening its target.
	no_follow bool
}

// open_mode_flags parses an open_file mode string into open flags.
// It also reports whether the opened file has to be seeked to its end.
fn open_mode_flags(mode string) !(int, bool) {
	mut flags := 0
	mut seek_to_end := false
	for m in mode {
		match m {
			`w` {
				flags |= o_create | o_trunc | o_wronly
			}
			`a` {
				flags |= o_create | o_append | o_wronly
				seek_to_end = true
			}
			`r` {
				flags |= o_rdonly
			}
			`b` {
				flags |= o_binary
			}
			`s` {
				flags |= o_sync
			}
			`n` {
				flags |= o_nonblock
			}
			`c` {
				flags |= o_noctty
			}
			`x` {
				flags |= o_create | o_excl
			}
			`+` {
				flags &= ~o_wronly
				flags |= o_rdwr
			}
			else {}
		}
	}
	if flags & o_excl != 0 && !mode.contains_any('wa') {
		return error('os.open_file: mode `x` must be combined with `w` or `a`')
	}
	if mode == 'r+' {
		flags = o_rdwr
	}
	return flags, seek_to_end
}

// open_file tries to open or create a file with custom flags and permissions.
// On Unix-like systems the file is close-on-exec: programs started later do not
// inherit it.
// `mode` combines `r` (read), `w` (write, creating or truncating the file),
// `a` (append, creating the file), `+` (read and write) and `b` (binary). On
// Unix, `s`, `n` and `c` also set `O_SYNC`, `O_NONBLOCK` and `O_NOCTTY`.
// `x` combines with `w` or `a` (`wx`, `wx+`, `ax`): it atomically creates a new
// file, and fails if the path exists at creation time (`O_CREAT | O_EXCL`).
// `options[0]` sets the permissions of a newly created file (default `0o666`).
// On Unix, the umask clears bits from them, as for any `open` call; on Windows,
// they only select read-only or read-write. With `x`, they apply to a file the
// call itself created, never to an existing one.
@[noinline]
pub fn open_file(path string, mode string, options ...int) !File {
	permission := if options.len > 0 { options[0] } else { 0o666 }
	return open_file_with(path, mode, false, permission)
}

// open_file_opts tries to open or create a file with OpenOptions.
// It is open_file with a no_follow option: with opts.no_follow, the final path
// component is not followed, and a symbolic link there makes the open fail.
// On Windows, any reparse point (a symbolic link or a junction) is rejected the
// same way. no_follow is not supported in freestanding builds.
pub fn open_file_opts(path string, opts OpenOptions) !File {
	return open_file_with(path, opts.mode, opts.no_follow, 0o666)
}

@[noinline]
fn open_file_with(path string, mode string, no_follow bool, permission_in int) !File {
	flags, seek_to_end := open_mode_flags(mode)!
	mut permission := permission_in
	$if windows {
		if permission < 0o600 {
			permission = 0x0100
		} else {
			permission = 0x0100 | 0x0080
		}
	}
	p := fix_windows_path(path)
	$if freestanding || syscalls {
		if no_follow {
			return error('os.open_file_opts: no_follow is not supported in freestanding builds')
		}
		fd, e := bf_openat(p.str, u64(flags), u64(permission))
		if e != 0 {
			return error_with_code('Failed to open or create file "${path}": ${posix_get_error_msg(e)}', e)
		}
		mut f_res := File{
			fd:        fd
			is_opened: true
		}
		if seek_to_end {
			// ensure appending will work, even on bsd/macos systems:
			f_res.seek(0, .end) or {}
		}
		return f_res
	}
	$if !freestanding && !syscalls {
		mut fd := -1
		// A `defer` in a branch of an `$if` expression does not run, so this is a block.
		$if windows {
			if no_follow {
				fd = windows_open_no_follow(p, flags)!
			} else {
				w_path := p.to_wide()
				// to_wide allocates a buffer that nothing else holds, so it is freed here.
				defer { unsafe { free(w_path) } }
				fd = C._wopen(w_path, flags, permission)
			}
		} $else $if vlibc ? {
			open_flags := if no_follow { flags | C.O_NOFOLLOW } else { flags }
			fd64, e := vlibc_open(p, u64(open_flags | C.O_CLOEXEC), u64(permission))
			if e != .enoerror {
				// error_posix() below reads the C errno.
				C.errno = int(e)
				return error_posix()
			}
			fd = int(fd64)
		} $else {
			open_flags := if no_follow { flags | C.O_NOFOLLOW } else { flags }
			fd = C.open(&char(p.str), open_flags | C.O_CLOEXEC, permission)
		}
		if fd == -1 {
			return error_posix()
		}
		// `x` only matters to `open`; not every C library accepts it in fdopen.
		fdopen_mode := mode.replace('x', '')
		mut cfile := C.fdopen(fd, &char(fdopen_mode.str))
		if isnil(cfile) {
			fd_close(fd)
			return error('Failed to open or create file "${path}"')
		}
		mut res := File{
			cfile:     cfile
			fd:        fd
			is_opened: true
		}
		if seek_to_end {
			// ensure appending will work, even on bsd/macos systems:
			res.seek(0, .end) or {}
		}
		return res
	}
}

// open tries to open a file from a given path for reading.
pub fn open(path string) !File {
	$if freestanding || syscalls {
		fd, e := bf_openat(path.str, u64(o_rdonly), u64(0))
		if e != 0 {
			return error_with_code('failed to open file "${path}": ${posix_get_error_msg(e)}', e)
		}
		return File{
			fd:        fd
			is_opened: true
		}
	}
	$if !freestanding && !syscalls {
		/*
	$if linux {
		$if !android {
			fd := int(C.syscall(sys_open, path.str, 511))
			if fd == -1 {
				return error('failed to open file "${path}"')
			}
			return File{
				fd: fd
				is_opened: true
			}
		}
	}
	*/
		cfile := vfopen(path, 'rb')!
		fd := fileno(cfile)
		return File{
			cfile:     cfile
			fd:        fd
			is_opened: true
		}
	}
}

// create creates or opens a file at a specified location and returns a write-only `File` object.
@[noinline]
pub fn create(path string) !File {
	$if freestanding || syscalls {
		// the 0o666 mode is reduced by the process umask, as with the libc path
		fd, e := bf_openat(path.str, u64(o_wronly | o_create | o_trunc), u64(0o666))
		if e != 0 {
			return error_with_code('failed to create file "${path}": ${posix_get_error_msg(e)}', e)
		}
		return File{
			fd:        fd
			is_opened: true
		}
	}
	$if !freestanding && !syscalls {
		cfile := vfopen(path, 'wb')!
		fd := fileno(cfile)
		return File{
			cfile:     cfile
			fd:        fd
			is_opened: true
		}
	}
}

// Standard streams belong to the process. An opened file can reuse their descriptor numbers.
fn standard_stream(fd int, stream voidptr) File {
	mut f := File{
		fd:        fd
		cfile:     stream
		is_opened: true
	}
	$if ownership ? {
		f.borrowed = true
	}
	return f
}

// stdin returns an os.File for stdin.
pub fn stdin() File {
	$if freestanding || syscalls {
		return standard_stream(0, voidptr(0))
	} $else {
		return standard_stream(0, voidptr(C.stdin))
	}
}

// stdout returns an os.File for stdout.
pub fn stdout() File {
	$if freestanding || syscalls {
		return standard_stream(1, voidptr(0))
	} $else {
		return standard_stream(1, voidptr(C.stdout))
	}
}

// stderr returns an os.File for stderr.
pub fn stderr() File {
	$if freestanding || syscalls {
		return standard_stream(2, voidptr(0))
	} $else {
		return standard_stream(2, voidptr(C.stderr))
	}
}

// eof returns true, when the end of file has been reached.
pub fn (f &File) eof() bool {
	$if freestanding || syscalls {
		// without a stdio stream there is no EOF flag to inspect; reads report
		// Eof{} instead
		return false
	}
	$if !freestanding && !syscalls {
		cfile := unsafe { &C.FILE(f.cfile) }
		return C.feof(cfile) != 0
	}
}

// reopen allows a `File` to be reused. It is mostly useful for reopening standard input and output.
pub fn (mut f File) reopen(path string, mode string) ! {
	$if freestanding || syscalls {
		// there is no FILE* stream to reattach to in -freestanding builds
		return error('File.reopen() is not implemented in freestanding builds')
	}
	$if !freestanding && !syscalls {
		p := fix_windows_path(path)
		mut cfile := &C.FILE(unsafe { nil })
		$if windows {
			w_path := p.to_wide()
			// to_wide allocates a buffer that nothing else holds, so it is freed here.
			defer { unsafe { free(w_path) } }
			w_mode := mode.to_wide()
			// to_wide allocates a buffer that nothing else holds, so it is freed here.
			defer { unsafe { free(w_mode) } }
			cfile = C._wfreopen(w_path, w_mode, f.cfile)
		} $else {
			cfile = C.freopen(&char(p.str), &char(mode.str), f.cfile)
		}
		if isnil(cfile) {
			// freopen closes the original stream even on failure.
			f.is_opened = false
			f.cfile = cfile
			return error('Failed to reopen file "${path}"')
		}
		f.cfile = cfile
	}
}

// read implements the Reader interface.
pub fn (f &File) read(mut buf []u8) !int {
	$if freestanding || syscalls {
		if !f.is_opened {
			return error_file_not_opened()
		}
		if buf.len == 0 {
			return Eof{}
		}
		nr, e := bf_read(f.fd, buf.data, buf.len)
		if e == 0 && nr == 0 {
			race_file_read()
			return Eof{}
		}
		if e != 0 {
			return NotExpected{
				cause: 'unexpected error from read: ${posix_get_error_msg(e)}'
				code:  e
			}
		}
		race_file_read()
		return nr
	}
	$if !freestanding && !syscalls {
		if !f.is_opened || isnil(f.cfile) {
			return error_file_not_opened()
		}
		if buf.len == 0 {
			return Eof{}
		}
		// the following is needed, because on FreeBSD, C.feof is a macro:
		nbytes := int(C.fread(buf.data, 1, buf.len, unsafe { &C.FILE(f.cfile) }))
		// if no bytes were read, check for errors and end-of-file.
		if nbytes <= 0 {
			if C.feof(unsafe { &C.FILE(f.cfile) }) != 0 {
				race_file_read()
				return Eof{}
			}
			if C.ferror(unsafe { &C.FILE(f.cfile) }) != 0 {
				return NotExpected{
					cause: 'unexpected error from fread'
					code:  -1
				}
			}
		}
		race_file_read()
		return nbytes
	}
}

// **************************** Write ops  ***************************

// write implements the Writer interface.
// It returns how many bytes were actually written.
pub fn (mut f File) write(buf []u8) !int {
	$if freestanding || syscalls {
		if !f.is_opened {
			return error_file_not_opened()
		}
		if buf.len == 0 {
			return 0
		}
		race_file_write()
		unsafe { f.write_full_buffer(buf.data, uint(buf.len))! }
		return buf.len
	}
	$if !freestanding && !syscalls {
		if !f.is_opened || isnil(f.cfile) {
			return error_file_not_opened()
		}
		/*
	$if linux {
		$if !android {
			res := C.syscall(sys_write, f.fd, s.str, s.len)
			return int(res)
		}
	}
	*/
		// An empty array can have a nil `data`, which libc declares fwrite must not get.
		if buf.len == 0 {
			return 0
		}
		race_file_write()
		written := int(C.fwrite(buf.data, 1, buf.len, f.cfile))
		if written == 0 && buf.len != 0 {
			return error('0 bytes written')
		}
		return written
	}
}

// writeln writes the string `s` into the file, and appends a \n character.
// It returns how many bytes were written, including the \n character.
pub fn (mut f File) writeln(s string) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	$if freestanding || syscalls {
		race_file_write()
		written := f.write_string(s)!
		f.write_string('\n')!
		return written + 1
	}
	$if !freestanding && !syscalls {
		written := f.write_string(s)!
		race_file_write()
		x := C.fputs(c'\n', f.cfile)
		if x < 0 {
			return error('could not add newline')
		}
		return written + 1
	}
}

// write_string writes the string `s` into the file.
// It returns how many bytes were actually written.
pub fn (mut f File) write_string(s string) !int {
	unsafe { f.write_full_buffer(s.str, uint(s.len))! }
	return s.len
}

// write_to implements the RandomWriter interface.
// It returns how many bytes were actually written.
// It resets the seek position to the end of the file.
pub fn (mut f File) write_to(pos u64, buf []u8) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	$if freestanding || syscalls {
		f.seek(pos, .start) or {}
		race_file_write()
		unsafe { f.write_full_buffer(buf.data, uint(buf.len))! }
		f.seek(0, .end) or {}
		return buf.len
	}
	$if !freestanding && !syscalls {
		f.seek(pos, .start) or {}
		race_file_write()
		// An empty array can have a nil `data`, which libc declares fwrite must not get.
		res := if buf.len == 0 { 0 } else { int(C.fwrite(buf.data, 1, buf.len, f.cfile)) }
		if res == 0 && buf.len != 0 {
			return error('0 bytes written')
		}
		f.seek(0, .end) or {}
		return res
	}
}

// write_bytes writes all bytes of `data` to the file with a single write call.
// It returns `data.len` on success, or an error if the file is closed or fewer
// bytes than requested were written.
// Unlike write_ptr, callers cannot pass an invalid pointer.
pub fn (mut f File) write_bytes(data []u8) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	size := data.len
	// `data` is a valid V slice; forwarding its backing pointer avoids copying
	// and keeps a single implementation of raw writes.
	res := unsafe { f.write_ptr(data.data, size) }
	if res != size {
		return error('os.File.write_bytes: short write (${res} of ${size} bytes)')
	}
	return res
}

// write_all writes all bytes of `data` to the file, retrying partial writes.
// It returns `data.len` on success, or an error if the file is closed or `data`
// is too large for the full-buffer implementation.
pub fn (mut f File) write_all(data []u8) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	if u64(data.len) > u64(max_u32) {
		return error('os.File.write_all: buffer exceeds maximum write size')
	}
	// `data` owns a valid buffer for the duration of the call; delegate to the
	// existing full-buffer implementation instead of duplicating its retry loop.
	unsafe { f.write_full_buffer(data.data, u32(data.len))! }
	return data.len
}

// write_ptr writes `size` bytes to the file, starting from the address in `data`.
// Note: write_ptr is unsafe and should be used carefully, since if you pass invalid
// pointers to it, it will cause your programs to segfault.
@[unsafe]
pub fn (mut f File) write_ptr(data voidptr, size int) int {
	$if freestanding || syscalls {
		race_file_write()
		f.write_full_buffer(data, uint(size)) or { return 0 }
		return size
	}
	$if !freestanding && !syscalls {
	}
	race_file_write()
	return int(C.fwrite(data, 1, size, f.cfile))
}

// write_full_buffer writes a whole buffer of data to the file, starting from the
// address in `buffer`, no matter how many tries/partial writes it would take.
// The size in bytes, of the `buffer`, should be passed in `buffer_len`.
@[unsafe]
pub fn (mut f File) write_full_buffer(buffer voidptr, buffer_len uint) ! {
	if buffer_len <= uint(0) {
		return
	}
	if !f.is_opened {
		return error_file_not_opened()
	}
	$if freestanding || syscalls {
		mut remaining_bytes := i64(buffer_len)
		mut ptr := unsafe { &u8(buffer) }
		for remaining_bytes > 0 {
			race_file_write()
			nw, we := bf_write(f.fd, ptr, int(remaining_bytes))
			if we == 4 { // EINTR
				continue
			}
			if we != 0 {
				return error(posix_get_error_msg(we))
			}
			if nw == 0 {
				return error('Failed to write')
			}
			ptr = unsafe { &u8(voidptr(uint(ptr) + uint(nw))) }
			remaining_bytes -= nw
		}
		return
	}
	$if !freestanding && !syscalls {
		mut ptr := unsafe { &u8(buffer) }
		mut remaining_bytes := i64(buffer_len)
		for remaining_bytes > 0 {
			unsafe {
				C.errno = 0
				race_file_write()
				x := i64(C.fwrite(ptr, 1, remaining_bytes, f.cfile))
				cerror := int(C.errno)
				ptr += x
				remaining_bytes -= x
				if cerror != 0 {
					if cerror == C.EINTR {
						continue
					}
					if i64(x) != i64(buffer_len) {
						return error(posix_get_error_msg(cerror))
					}
				}
				if x <= 0 {
					return error('C.fwrite returned 0')
				}
			}
		}
	}
}

// write_bytes_at writes all bytes of `data` to the file at byte offset `pos`,
// counting from the start of the file (pos 0), then resets the seek position to
// the end of the file. It returns `data.len` on success, or an error if the file
// is closed or fewer bytes than requested were written.
// Unlike write_ptr_at, callers cannot pass an invalid pointer.
pub fn (mut f File) write_bytes_at(data []u8, pos u64) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	size := data.len
	// `data` is a valid V slice; forwarding its backing pointer keeps one
	// implementation of positioned writes.
	res := unsafe { f.write_ptr_at(data.data, size, pos) }
	if res != size {
		return error('os.File.write_bytes_at: short write (${res} of ${size} bytes)')
	}
	return res
}

// write_ptr_at writes `size` bytes to the file, starting from the address in `data`,
// at byte offset `pos`, counting from the start of the file (pos 0).
// Note: write_ptr_at is unsafe and should be used carefully, since if you pass invalid
// pointers to it, it will cause your programs to segfault.
@[unsafe]
pub fn (mut f File) write_ptr_at(data voidptr, size int, pos u64) int {
	$if freestanding || syscalls {
		f.seek(pos, .start) or {}
		race_file_write()
		f.write_full_buffer(data, uint(size)) or { return 0 }
		f.seek(0, .end) or {}
		return size
	}
	$if !freestanding && !syscalls {
		f.seek(pos, .start) or {}
	}
	race_file_write()
	res := int(C.fwrite(data, 1, size, f.cfile))
	f.seek(0, .end) or {}
	return res
}

// **************************** Read ops  ***************************

// fread wraps C.fread and handles error and end-of-file detection.
fn fread(ptr voidptr, item_size int, items int, stream &C.FILE) !int {
	nbytes := int(C.fread(ptr, item_size, items, stream))
	// If no bytes were read, check for errors and end-of-file.
	if nbytes <= 0 {
		// If fread encountered end-of-file return the none error. Note that fread
		// may read data and encounter the end-of-file, but we shouldn't return none
		// in that case which is why we only check for end-of-file if no data was
		// read. The caller will get none on their next call because there will be
		// no data available and the end-of-file will be encountered again.
		if C.feof(stream) != 0 {
			race_file_read()
			return Eof{}
		}
		// If fread encountered an error, return it. Note that fread and ferror do
		// not tell us what the error was, so we can't return anything more specific
		// than there was an error. This is because fread and ferror do not set
		// errno.
		if C.ferror(stream) != 0 {
			return error('file read error')
		}
	}
	race_file_read()
	return nbytes
}

// fsys_fread is the freestanding counterpart of `fread`: it reads at most
// `size` bytes from the file's fd, retrying when a signal interrupts the read
// (EINTR is never leaked, following Zig's syscall wrappers), returns the byte
// count, and errors with Eof{} when the file cursor was at the end.
$if freestanding || syscalls {
	fn (f &File) fsys_fread(ptr voidptr, size int) !int {
		for {
			nr, re := bf_read(f.fd, &u8(voidptr(uint(ptr))), size)
			if re == 4 { // EINTR
				continue
			}
			if re != 0 {
				return error('file read error')
			}
			if nr == 0 {
				race_file_read()
				return Eof{}
			}
			race_file_read()
			return nr
		}
	}
}

// read_bytes reads `size` bytes from the beginning of the file.
// Utility method, same as .read_bytes_at(size, 0).
pub fn (f &File) read_bytes(size int) []u8 {
	return f.read_bytes_at(size, 0)
}

// read_bytes_at reads `size` bytes at the given position in the file.
pub fn (f &File) read_bytes_at(size int, pos u64) []u8 {
	mut arr := []u8{len: size}
	nreadbytes := f.read_bytes_into(pos, mut arr) or {
		// return err
		return []
	}
	return arr[0..nreadbytes]
}

// read_bytes_with_newline reads from the current position of the file into the provided buffer.
// Each consecutive call on the same file, continues reading, from where it previously ended.
// A read call is either stopped, if the buffer is full, a newline was read or EOF.
// On EOF, the method returns the number of bytes read so far (0 when nothing was read).
// The methods will also return any IO error encountered.
pub fn (f &File) read_bytes_with_newline(mut buf []u8) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	if buf.len == 0 {
		return error(@FN + ': `buf.len` == 0')
	}
	newline := 10
	$if freestanding || syscalls {
		mut cbuf := []u8{len: 1}
		mut buf_ptr := 0
		mut nbytes := 0
		for buf_ptr < buf.len {
			nr, re := bf_read(f.fd, cbuf.data, 1)
			if re == 4 { // EINTR
				continue
			}
			if re != 0 {
				return error('file read error')
			}
			if nr == 0 {
				race_file_read()
				return nbytes
			}
			c := cbuf[0]
			if c == u8(newline) {
				buf[buf_ptr] = c
				nbytes++
				race_file_read()
				return nbytes
			}
			buf[buf_ptr] = c
			buf_ptr++
			nbytes++
		}
		race_file_read()
		return nbytes
	}
	$if !freestanding && !syscalls {
		mut c := 0
		mut buf_ptr := 0
		mut nbytes := 0

		stream := unsafe { &C.FILE(f.cfile) }
		for (buf_ptr < buf.len) {
			c = C.getc(stream)
			match c {
				C.EOF {
					if C.feof(stream) != 0 {
						race_file_read()
						return nbytes
					}
					if C.ferror(stream) != 0 {
						return error('file read error')
					}
				}
				newline {
					buf[buf_ptr] = u8(c)
					nbytes++
					race_file_read()
					return nbytes
				}
				else {
					buf[buf_ptr] = u8(c)
					buf_ptr++
					nbytes++
				}
			}
		}
		race_file_read()
		return nbytes
	}
}

// read_bytes_into fills `buf` with bytes at the given position in the file.
// `buf` *must* have length greater than zero.
// Returns the number of read bytes, or an error.
pub fn (f &File) read_bytes_into(pos u64, mut buf []u8) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	if buf.len == 0 {
		return error(@FN + ': `buf.len` == 0')
	}
	// Note: fseek errors if pos == os.file_size, which we accept
	unsafe { f.seek(pos, .start) or {} }
	$if freestanding || syscalls {
		return f.fsys_fread(buf.data, buf.len)
	}
	$if !freestanding && !syscalls {
		nbytes := fread(buf.data, 1, buf.len, f.cfile)!
		return nbytes
	}
}

// read_from implements the RandomReader interface.
pub fn (f &File) read_from(pos u64, mut buf []u8) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	if buf.len == 0 {
		return 0
	}
	unsafe { f.seek(pos, .start) or {} }
	$if freestanding || syscalls {
		return f.fsys_fread(buf.data, buf.len)
	}
	$if !freestanding && !syscalls {
		nbytes := fread(buf.data, 1, buf.len, f.cfile)!
		return nbytes
	}
}

// read_into_ptr reads at most `max_size` bytes from the file and writes it into ptr.
// Returns the amount of bytes read or an error.
pub fn (f &File) read_into_ptr(ptr &u8, max_size int) !int {
	if !f.is_opened {
		return error_file_not_opened()
	}
	$if freestanding || syscalls {
		return f.fsys_fread(ptr, max_size)
	}
	$if !freestanding && !syscalls {
		return fread(ptr, 1, max_size, f.cfile)
	}
}

// **************************** Utility  ops ***********************

// flush writes any buffered unwritten data left in the file stream.
pub fn (mut f File) flush() {
	if !f.is_opened {
		return
	}
	$if freestanding || syscalls {
		// there is no stdio stream buffer to flush
		return
	}
	$if !freestanding && !syscalls {
		C.fflush(f.cfile)
	}
}

pub struct FileNotOpenedError {
	Error
}

pub fn (err FileNotOpenedError) msg() string {
	return 'os: file not opened'
}

pub struct SizeOfTypeIs0Error {
	Error
}

pub fn (err SizeOfTypeIs0Error) msg() string {
	return 'os: size of type is 0'
}

fn error_file_not_opened() IError {
	return &FileNotOpenedError{}
}

fn error_size_of_type_0() IError {
	return &SizeOfTypeIs0Error{}
}

// read_struct reads a single plain-data struct of type `T`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) read_struct[T](mut t T) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := int(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	$if freestanding || syscalls {
		nbytes := f.fsys_fread(voidptr(&t), tsize)!
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
		return
	}
	$if !freestanding && !syscalls {
		nbytes := fread(voidptr(&t), 1, tsize, f.cfile)!
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
	}
}

// read_struct_at reads a single plain-data struct of type `T` at position specified in file.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) read_struct_at[T](mut t T, pos u64) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := int(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	$if freestanding || syscalls {
		f.seek(pos, .start) or {}
		nbytes := f.fsys_fread(voidptr(&t), tsize)!
		f.seek(0, .end) or {}
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
		return
	}
	$if !freestanding && !syscalls {
		f.seek(pos, .start) or {}
		nbytes := fread(voidptr(&t), 1, tsize, f.cfile)!
		f.seek(0, .end) or {}
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
	}
}

// read_raw reads and returns a single plain-data instance of type `T`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) read_raw[T]() !T {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := int(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	mut t := T{}
	$if freestanding || syscalls {
		nbytes := f.fsys_fread(voidptr(&t), tsize)!
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
		return t
	}
	$if !freestanding && !syscalls {
		nbytes := fread(&t, 1, tsize, f.cfile)!
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
		return t
	}
}

// read_raw_at reads and returns a single plain-data instance of type `T` starting at file byte offset `pos`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) read_raw_at[T](pos u64) !T {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := int(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	mut t := T{}
	$if freestanding || syscalls {
		f.seek(pos, .start)!
		nbytes := f.fsys_fread(voidptr(&t), tsize)!
		f.seek(0, .end)!
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
		return t
	}
	$if !freestanding && !syscalls {
		f.seek(pos, .start)!
		nbytes := fread(voidptr(&t), 1, tsize, f.cfile)!
		f.seek(0, .end)!
		if nbytes != tsize {
			return error_with_code('incomplete struct read', nbytes)
		}
		return t
	}
}

// write_struct writes a single plain-data struct of type `T`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) write_struct[T](t &T) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := int(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	$if freestanding || syscalls {
		race_file_write()
		f.write_full_buffer(t, uint(tsize))!
		return
	}
	$if !freestanding && !syscalls {
		C.errno = 0
		race_file_write()
		nbytes := int(C.fwrite(t, 1, tsize, f.cfile))
		if C.errno != 0 {
			return error(posix_get_error_msg(C.errno))
		}
		if nbytes != tsize {
			return error_with_code('incomplete struct write', nbytes)
		}
	}
}

// write_struct_at writes a single plain-data struct of type `T` at file byte offset `pos`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) write_struct_at[T](t &T, pos u64) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := uint(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	f.seek(pos, .start) or {}
	unsafe { f.write_full_buffer(t, tsize)! }
	f.seek(0, .end) or {}
}

// TODO: `write_raw[_at]` implementations are copy-pasted from `write_struct[_at]`

// write_raw writes a single plain-data instance of type `T`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) write_raw[T](t &T) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := uint(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	unsafe { f.write_full_buffer(t, tsize)! }
}

// write_raw_at writes a single plain-data instance of type `T` starting at file byte offset `pos`.
// `T` must not contain strings, dynamic arrays, maps, pointers, interfaces, or function values.
pub fn (mut f File) write_raw_at[T](t &T, pos u64) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	tsize := uint(sizeof(T))
	if tsize == 0 {
		return error_size_of_type_0()
	}
	f.seek(pos, .start)!
	unsafe { f.write_full_buffer(t, tsize)! }
	f.seek(0, .end)!
}

pub enum SeekMode {
	start
	current
	end
}

// seek moves the file cursor (if any) associated with a file to a new location, offset `pos` bytes from the origin.
// The origin is dependent on the `mode` and can be:
// - `.start` -> the origin is the start of the file
// - `.current` -> the current position/cursor in the file
// - `.end` -> the end of the file
//
// If the file is not seek-able, or an error occurs, the error will
// be returned to the caller.
// A successful call to the fseek() function clears the end-of-file
// indicator for the file.
pub fn (mut f File) seek(pos i64, mode SeekMode) ! {
	if !f.is_opened {
		return error_file_not_opened()
	}
	whence := int(mode)
	$if freestanding || syscalls {
		_, e := bf_lseek(f.fd, pos, i64(whence))
		if e != 0 {
			return error(posix_get_error_msg(e))
		}
		return
	}
	$if !freestanding && !syscalls {
		mut res := 0
		$if x64 {
			$if windows {
				res = C._fseeki64(f.cfile, pos, whence)
			} $else {
				res = C.fseek(f.cfile, pos, whence)
			}
		}
		$if x32 {
			res = C.fseek(f.cfile, pos, whence)
		}
		if res == -1 {
			return error(posix_get_error_msg(C.errno))
		}
	}
}

// tell will return the current offset of the file cursor measured from the start of the file, in bytes.
// It is complementary to seek, i.e. you can use the return value as the `pos` parameter to .seek( pos, .start ),
// so that your next read will happen from the same place.
pub fn (f &File) tell() !i64 {
	if !f.is_opened {
		return error_file_not_opened()
	}

	$if freestanding || syscalls {
		cur, e := bf_lseek(f.fd, i64(0), i64(int(SeekMode.current)))
		if e != 0 {
			return error(posix_get_error_msg(e))
		}
		return cur
	}
	$if !freestanding && !syscalls {
		mut pos := i64(0)
		mut ret := 0
		$if windows {
			ret = C.fgetpos(f.cfile, &pos)
		} $else {
			pos = i64(C.ftell(f.cfile))
		}
		if ret == -1 || pos == -1 {
			return error(posix_get_error_msg(C.errno))
		}
		return pos
	}
}

// stat returns metadata for the file's open descriptor, like POSIX fstat.
// Unlike stat/1, it describes what was opened: replacing the path afterwards
// cannot make it report another file. On POSIX, dev and inode match lstat/1 of
// the path when nothing was swapped between the open and the stat.
pub fn (f &File) stat() !Stat {
	if !f.is_opened {
		return error_file_not_opened()
	}
	return file_stat_fd(f.fd)
}
