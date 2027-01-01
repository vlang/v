module os

import strings

// needed for os.executable() on macOS. Declared outside `$if macos`: `-cross` output
// keeps the macOS branch of executable(), while a top-level `$if macos` is resolved
// for the host that generates it.
fn C._dyld_get_image_name(image u32) &char
fn C._dyld_image_count() u32
fn C._dyld_get_image_header(image u32) voidptr

// The `filetype` of a Mach-O header (`struct mach_header`, after magic, cputype and
// cpusubtype) and its value for the main executable.
const macho_header_filetype_offset = 12
const macho_filetype_execute = u32(2)

// BSD sysctl identifiers stay in V so executable lookup does not require C headers.
const sysctl_ctl_kern = i32(1)
const freebsd_kern_proc = i32(14)
const freebsd_kern_proc_pathname = i32(12)
const openbsd_kern_proc_args = i32(55)
const openbsd_kern_proc_argv = i32(1)

@[markused]
pub const args = startup_arguments()

fn startup_arguments() []string {
	$if !gcboehm ?&& !vgc ?&& !prealloc && !freestanding && !syscalls {
		// Register before dependent modules install their own exit callbacks.
		at_exit(free_startup_values) or {}
	}
	return arguments()
}

$if !gcboehm ?&& !vgc ?&& !prealloc {
	fn free_startup_values() {
		// Free only the array buffers. The suffixes and environment names are literals,
		// and the argument strings are released separately.
		unsafe {
			wd_at_startup.free()
			(&array(&windows_temp_env_names)).free()
			(&array(&executable_suffixes)).free()
			// An index, because with -autofree the value of a for-in loop is a
			// copy, and freeing it would not free the argument.
			for i in 0 .. args.len {
				args[i].free()
			}
			(&array(&args)).free()
		}
	}
}

fn C.readdir(&C.DIR) &C.dirent

fn C.readlink(pathname &char, buf &char, bufsiz uint) i32

fn C.getline(voidptr, voidptr, voidptr) i32

fn C.sigaction(sig i32, act voidptr, oldact voidptr) i32

fn C.wait4(pid i32, status &i32, options i32, rusage &C.rusage) i32

struct C.rusage {}

fn C.open(&char, i32, ...int) i32

fn C._wopen(&u16, i32, ...int) i32

fn C.fdopen(fd i32, mode &char) &C.FILE

fn C.ferror(stream &C.FILE) i32

fn C.feof(stream &C.FILE) i32

fn C.CopyFile(&u16, &u16, bool) i32

fn C.SetFileAttributesW(lpFileName &u16, dwFileAttributes u32) bool

fn write_file_direct(path string, text string) ! {
	$if freestanding || syscalls {
		return fsys_write_file(path, unsafe { text.str.vbytes(text.len) })
	}
	$if !freestanding && !syscalls {
		mut f := create(path)!
		defer {
			f.close()
		}
		mut sp := text.str
		mut remaining := text.len
		for remaining > 0 {
			C.errno = 0
			written := int(C.write(f.fd, sp, remaining))
			if written < 0 {
				cerror := int(C.errno)
				if cerror == C.EINTR {
					continue
				}
				return error(posix_get_error_msg(cerror))
			}
			if written == 0 {
				return error('0 bytes written')
			}
			remaining -= written
			sp = unsafe { &u8(voidptr(uint(sp) + uint(written))) }
		}
	}
}

// fn C.lstat(charptr, voidptr) u64

fn C._wstat64(&u16, voidptr) u64

@[noescape: 'path']
fn C.chown(path &char, owner i32, group i32) i32

fn C.ftruncate(i32, u64) i32

fn C._chsize_s(i32, u64) i32

// read_bytes returns all bytes read from file in `path`.
@[manualfree]
pub fn read_bytes(path string) ![]u8 {
	$if freestanding || syscalls {
		return fsys_read_file(path)!
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			mut data, e := vlibc_read_file(path)
			if e != .enoerror {
				unsafe { data.free() }
				return error_with_code('read_bytes failed: ${e}', int(e))
			}
			return data
		} $else {
			mut fp := vfopen(path, 'rb')!
			defer {
				C.fclose(fp)
			}
			fsize := find_cfile_size(fp)!
			if fsize == 0 {
				mut sb := slurp_file_in_builder(fp)!
				return unsafe { sb.reuse_as_plain_u8_array() }
			}
			mut res := []u8{len: fsize}
			nr_read_elements := int(C.fread(res.data, 1, fsize, fp))
			if nr_read_elements == 0 && fsize > 0 {
				return error('fread failed')
			}
			race_file_read()
			res.trim(nr_read_elements)
			return res
		}
	}
}

// write_bytes writes all the `bytes` to `path` and reports buffered write failures.
@[manualfree]
pub fn write_bytes(path string, bytes []u8) ! {
	$if freestanding || syscalls {
		fsys_write_file(path, bytes)!
		return
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			e := vlibc_write_file(path, bytes)
			if e != .enoerror {
				return error_with_code('write_bytes failed: ${e}', int(e))
			}
			return
		} $else {
			write_file_array(path, bytes)!
		}
	}
}

fn find_cfile_size(fp &C.FILE) !int {
	// NB: Musl's fseek returns -1 for virtual files, while Glibc's fseek returns 0
	cseek := C.fseek(fp, 0, C.SEEK_END)
	raw_fsize := C.ftell(fp)
	if raw_fsize != 0 && cseek != 0 {
		return error('fseek failed')
	}
	if raw_fsize < 0 {
		if cseek != 0 {
			return error('ftell failed')
		}
		// fseek succeeded but ftell returned -1 (e.g. device files like NUL on Windows).
		// Rewind before returning so the caller can read from the beginning.
		C.rewind(fp)
		return 0
	}
	// Directories and other non-regular files can make ftell() return LONG_MAX with glibc.
	// With 64-bit `int` (v3), the old truncation guard below no longer rejects that,
	// and `read_file` would try to allocate `LONG_MAX + 1` bytes, which overflows.
	if raw_fsize > i64(max_int) - 1 {
		return error('file size ${raw_fsize} is too large to be read into memory')
	}
	len := int(raw_fsize)
	// For files > 2GB, C.ftell can return values that, when cast to `int`, can result in values below 0.
	if i64(len) < raw_fsize {
		return error('int(${raw_fsize}) cast results in ${len}')
	}
	C.rewind(fp)
	return len
}

const buf_size = 4096

// slurp_file_in_builder reads an entire file into a strings.Builder chunk by chunk, without relying on its file size.
// It is intended for reading 0 sized files, or a dynamic files in a virtual filesystem like /proc/cpuinfo.
// For these, we can not allocate all memory in advance (since we do not know the final size), and so we have no choice
// but to read the file in `buf_size` chunks.
@[manualfree]
fn slurp_file_in_builder(fp &C.FILE) !strings.Builder {
	buf := [buf_size]u8{}
	mut sb := strings.new_builder(buf_size)
	for {
		mut nbytes := fread(&buf[0], 1, buf_size, fp) or {
			// Free the boxed error on EOF. Other errors pass to the caller.
			at_end := err is Eof
			if at_end {
				unsafe { err.free() }
				break
			}
			unsafe { sb.free() }
			return err
		}
		unsafe { sb.write_ptr(&buf[0], nbytes) }
	}
	return sb
}

// read_file reads the file in `path` and returns the contents.
@[manualfree]
pub fn read_file(path string) !string {
	$if freestanding || syscalls {
		data := fsys_read_file(path)!
		defer {
			unsafe { data.free() }
		}
		return data.bytestr()
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			mut data, e := vlibc_read_file(path)
			defer { unsafe { data.free() } }
			if e != .enoerror {
				return error_with_code('read_file failed: ${e}', int(e))
			}
			return data.bytestr()
		} $else {
			mode := 'rb'
			mut fp := vfopen(path, mode)!
			defer {
				C.fclose(fp)
			}
			allocate := find_cfile_size(fp)!
			if allocate == 0 {
				mut sb := slurp_file_in_builder(fp)!
				res := sb.str()
				unsafe { sb.free() }
				return res
			}
			unsafe {
				mut str := malloc_noscan(allocate + 1)
				nelements := int(C.fread(str, 1, allocate, fp))
				is_eof := int(C.feof(fp))
				is_error := int(C.ferror(fp))
				if is_eof == 0 && is_error != 0 {
					free(str)
					return error('fread failed')
				}
				race_file_read()
				str[nelements] = 0
				if nelements == 0 {
					// It is highly likely that the file was a virtual file from
					// /sys or /proc, with information generated on the fly, so
					// fsize was not reliably reported. Using vstring() here is
					// slower (it calls strlen internally), but will return more
					// consistent results.
					// For example reading from /sys/class/sound/card0/id produces
					// a `PCH\n` string, but fsize is 4096, and otherwise you would
					// get a V string with .len = 4096 and .str = "PCH\n\\000".
					return str.vstring()
				}
				return str.vstring_with_len(nelements)
			}
		}
	}
}

// truncate changes the size of the file located in `path` to `len`.
// Existing bytes are preserved when shrinking, and extensions are filled with zero bytes.
// Note that changing symbolic links on Windows only works as admin.
pub fn truncate(path string, len u64) ! {
	$if freestanding || syscalls {
		e := fs_truncate(path, len)
		if e != 0 {
			return error_with_code('truncate: ' + fsys_errno_message(e), e)
		}
		return
	}
	$if !freestanding && !syscalls {
		$if windows {
			// A `defer` in a branch of an `$if` expression does not run, so this is a block.
			w_path := path.to_wide()
			// to_wide allocates a buffer that nothing else holds, so it is freed here.
			defer { unsafe { free(w_path) } }
			fp := C._wopen(w_path, o_wronly, 0)
			if fp < 0 {
				return error_posix()
			}
			defer {
				C.close(fp)
			}
			if C._chsize_s(fp, len) != 0 {
				return error_posix()
			}
		} $else {
			fp := C.open(&char(path.str), o_wronly | C.O_CLOEXEC, 0)
			if fp < 0 {
				return error_posix()
			}
			defer {
				C.close(fp)
			}
			if C.ftruncate(fp, len) != 0 {
				return error_posix()
			}
		}
	}
}

// file_size returns the size in bytes, of the file located in `path`.
// If an error occurs it returns 0.
// Note that use of this on symbolic links on Windows returns always 0.
pub fn file_size(path string) u64 {
	attr := stat(path) or {
		$if freestanding || syscalls {
			eprintln('os.file_size() Cannot determine file-size: ' +
				posix_get_error_msg(bf_last_errno()))
		} $else {
			eprintln('os.file_size() Cannot determine file-size: ' + posix_get_error_msg(C.errno))
		}
		return 0
	}
	return attr.size
}

// rename_dir renames the folder from `src` to `dst`.
// Use mv to move or rename a file in a platform independent manner.
pub fn rename_dir(src string, dst string) ! {
	$if freestanding || syscalls {
		code := bf_rename(src, dst)
		if code != 0 {
			return error_with_code('failed to rename ${src} to ${dst}: ${posix_get_error_msg(code)}',
				code)
		}
	} $else $if windows {
		w_src := src.replace('/', '\\')
		w_dst := dst.replace('/', '\\')
		ret := C._wrename(w_src.to_wide(), w_dst.to_wide())
		if ret != 0 {
			code := C.errno
			return error_posix(
				msg:  'failed to rename ${src} to ${dst}: ${posix_get_error_msg(code)}'
				code: code
			)
		}
	} $else {
		$if vlibc ? {
			e := vlibc_rename(src, dst)
			if e != .enoerror {
				code := int(e)
				return error_with_code('failed to rename ${src} to ${dst}: ${posix_get_error_msg(code)}',
					code)
			}
		} $else {
			ret := C.rename(&char(src.str), &char(dst.str))
			if ret != 0 {
				code := C.errno
				return error_posix(
					msg:  'failed to rename ${src} to ${dst}: ${posix_get_error_msg(code)}'
					code: code
				)
			}
		}
	}
}

// rename renames `src` to the exact path `dst`, replacing an existing file or link.
// Use mv to move a file into a directory or across volumes. A cross-volume rename
// fails with EXDEV or Windows ERROR_NOT_SAME_DEVICE (17), which os.is_exist
// interprets as EEXIST. Errors carry GetLastError on Windows and errno elsewhere.
// Freestanding and syscall builds use Linux errno numbers on every platform.
// Windows uses `MoveFileExW` with `MOVEFILE_REPLACE_EXISTING`; other systems use `rename(2)`,
// which replaces `dst` atomically. The tests pin these differences on Windows, Linux and macOS;
// cases they do not try may differ too:
// - a link at `dst` is replaced, not followed, but Windows refuses a link to a folder;
// - Windows refuses a read-only `dst` and a `dst` that is open (as `os.open_file` opens it),
//   POSIX replaces both;
// - a folder `src` replaces a file on Windows, and only an empty folder on POSIX;
// - when `src` and `dst` are hard links to the same file, Windows removes `src`, while POSIX
//   does nothing and reports success, so `src` is still there;
// - a separator at the end of `dst` is dropped on Windows: a file at `dst` is replaced, and a
//   missing `dst` is created. POSIX refuses it, with `ENOTDIR` when a file is at `dst`; when
//   nothing is, Linux gives `ENOTDIR` and macOS `ENOENT`.
pub fn rename(src string, dst string) ! {
	$if freestanding || syscalls {
		code := bf_rename(src, dst)
		if code != 0 {
			return error_with_code('failed to rename ${src} to ${dst}: ${posix_get_error_msg(code)}',
				code)
		}
	} $else $if windows {
		w_src := src.replace('/', '\\').to_wide()
		w_dst := dst.replace('/', '\\').to_wide()
		defer {
			// MoveFileExW borrows both buffers allocated by to_wide.
			unsafe {
				free(w_src)
				free(w_dst)
			}
		}
		if C.v_os_move_file_ex_w(w_src, w_dst, movefile_replace_existing) == 0 {
			// Read the code before any other call can change it.
			code := int(C.GetLastError())
			return error_win32(
				msg:  'failed to rename ${src} to ${dst}: ${get_error_msg(code)}'
				code: code
			)
		}
	} $else $if vlibc ? {
		e := vlibc_rename(src, dst)
		if e != .enoerror {
			return error_with_code('failed to rename ${src} to ${dst}: ${posix_get_error_msg(int(e))}', int(e))
		}
		return
	} $else {
		if C.rename(&char(src.str), &char(dst.str)) != 0 {
			code := C.errno
			return error_posix(
				msg:  'failed to rename ${src} to ${dst}: ${posix_get_error_msg(code)}'
				code: code
			)
		}
	}
}

@[params]
pub struct CopyParams {
pub:
	fail_if_exists bool
}

// cp copies the file src to the file or directory dst. If dst specifies a directory, the file will be copied into dst
// using the base filename from src. If dst specifies a file that already exists, it will be replaced by
// default. Can be overridden to fail by setting fail_if_exists: true
pub fn cp(src string, dst string, config CopyParams) ! {
	$if windows {
		w_src := src.replace('/', '\\')
		mut w_dst := dst.replace('/', '\\')
		if is_dir(w_dst) {
			w_dst = join_path_single(w_dst, file_name(w_src))
		}
		if exists(w_dst) && same_file(w_src, w_dst)! {
			return error('cp: source and destination are the same file')
		}
		wide_src := w_src.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wide_src) } }
		wide_dst := w_dst.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wide_dst) } }
		if C.CopyFile(wide_src, wide_dst, config.fail_if_exists) == 0 {
			// we must save error immediately, or it will be overwritten by other API function calls.
			code := int(C.GetLastError())
			return error_win32(
				msg:  'cp: failed to copy ${src} to ${dst}'
				code: code
			)
		}
	} $else {
		mut w_dst := dst
		if is_dir(dst) {
			w_dst = join_path_single(w_dst, file_name(src))
		}
		if exists(w_dst) && same_file(src, w_dst)! {
			return error('cp: source and destination are the same file')
		}
		fp_from := C.open(&char(src.str), C.O_RDONLY | C.O_CLOEXEC, 0)
		if fp_from < 0 { // Check if file opened
			return error_with_code('cp: failed to open ${src} for reading', int(fp_from))
		}
		mode_flags := C.S_IWUSR | C.S_IRUSR
		mut open_flags := C.O_WRONLY | C.O_CREAT | C.O_TRUNC | C.O_CLOEXEC
		if config.fail_if_exists {
			open_flags |= C.O_EXCL
		}
		fp_to := C.open(&char(w_dst.str), open_flags, mode_flags)
		if fp_to < 0 { // Check if file opened (permissions problems ...)
			C.close(fp_from)
			return error_with_code('cp: failed to open ${w_dst} for writing', int(fp_to))
		}
		// TODO: use defer{} to close files in case of error or return.
		// Currently there is a C-Error when building.
		mut buf := [1024]u8{}
		mut count := int(0)
		for {
			count = int(C.read(fp_from, &buf[0], sizeof(buf)))
			if count == 0 {
				break
			}
			if count < 0 {
				C.close(fp_to)
				C.close(fp_from)
				return error_with_code('cp: failed to read from ${src}', int(count))
			}
			mut written := 0
			for written < count {
				C.errno = 0
				n := int(C.write(fp_to, &buf[written], count - written))
				if n < 0 {
					cerror := int(C.errno)
					if cerror == C.EINTR {
						continue
					}
					C.close(fp_to)
					C.close(fp_from)
					return error_with_code('cp: failed to write to ${w_dst}', cerror)
				}
				if n == 0 {
					C.close(fp_to)
					C.close(fp_from)
					return error_with_code('cp: failed to write to ${w_dst}', int(-1))
				}
				written += n
			}
		}
		from_attr := stat(src)!
		if C.chmod(&char(w_dst.str), from_attr.mode) < 0 {
			C.close(fp_to)
			C.close(fp_from)
			return error_with_code('failed to set permissions for ${w_dst}', int(-1))
		}
		C.close(fp_to)
		C.close(fp_from)
	}
}

// vfopen returns an opened C file, given its path and open mode.
// Note: os.vfopen is useful for compatibility with C libraries, that expect `FILE *`.
// If you write pure V code, os.create or os.open are more convenient.
// On Unix-like systems the file is close-on-exec: programs started later do not
// inherit it.
pub fn vfopen(path string, mode string) !&C.FILE {
	if path == '' {
		return error('vfopen called with ""')
	}
	$if windows {
		w_path := path.to_wide()
		w_mode := mode.to_wide()
		defer {
			unsafe {
				free(w_path)
				free(w_mode)
			}
		}
		fp := C._wfopen(w_path, w_mode)
		if isnil(voidptr(fp)) {
			return error_posix(msg: 'failed to open file "${path}"')
		}
		return fp
	} $else {
		fp := C.fopen(&char(path.str), &char(mode.str))
		if isnil(voidptr(fp)) {
			return error_posix(msg: 'failed to open file "${path}"')
		}
		// fopen cannot ask for O_CLOEXEC portably (macOS ignores mode "e"). Without
		// it, a program spawned meanwhile by another thread inherits the file.
		C.fcntl(C.fileno(fp), C.F_SETFD, C.FD_CLOEXEC)
		return fp
	}
}

// fileno returns the file descriptor of an opened C file.
pub fn fileno(cfile voidptr) int {
	$if windows {
		return C._fileno(cfile)
	} $else {
		// Required on FreeBSD/OpenBSD/NetBSD as stdio.h defines fileno(..) with a macro
		// that performs a field access on its argument without casting from void*.
		return C.fileno(unsafe { &C.FILE(cfile) })
	}
}

// vpopen starts the specified command through the shell and returns a C FILE*
// to read its standard output. It does not wait for the command to finish: the
// exit code is returned by vpclose, which also closes the FILE*.
fn vpopen(path string) voidptr {
	// *C.FILE {
	$if windows {
		mode := 'rb'
		wpath := path.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wpath) } }
		wmode := mode.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wmode) } }
		windows_avoid_long_temp_env()
		return C._wpopen(wpath, wmode)
	} $else {
		cpath := path.str
		return C.popen(&char(cpath), c'r')
	}
}

fn posix_wait_status_exited(status int) bool {
	return (status & 0x7f) == 0
}

fn posix_wait_status_exit_code(status int) int {
	return (status >> 8) & 0xff
}

fn posix_wait_status_signaled(status int) bool {
	signal := status & 0x7f
	return signal != 0 && signal != 0x7f
}

fn posix_wait_status_signal(status int) int {
	return status & 0x7f
}

fn posix_wait4_to_exit_status(waitret int) (int, bool) {
	$if windows {
		return waitret, false
	} $else {
		mut ret := 0
		mut is_signaled := true
		if posix_wait_status_exited(waitret) {
			ret = posix_wait_status_exit_code(waitret)
			is_signaled = false
		} else if posix_wait_status_signaled(waitret) {
			ret = posix_wait_status_signal(waitret)
			is_signaled = true
		}
		return ret, is_signaled
	}
}

// posix_get_error_msg returns error code representation in string.
pub fn posix_get_error_msg(code int) string {
	// there is no strerror(3) in -freestanding; the message table is V-side
	$if freestanding || syscalls {
		return fsys_errno_message(code)
	}
	$if !freestanding && !syscalls {
		ptr_text := C.strerror(code) // voidptr?
		if ptr_text == 0 {
			return ''
		}
		// strerror() returns a static buffer that a later call can overwrite, and that
		// must not be freed with the error that keeps the message.
		return unsafe { cstring_to_vstring(ptr_text) }
	}
}

// vpclose will close a file pointer opened with `vpopen`.
fn vpclose(f voidptr) int {
	$if windows {
		return C._pclose(f)
	} $else {
		ret, _ := posix_wait4_to_exit_status(C.pclose(f))
		return ret
	}
}

// system works like `exec`, but only returns a return code.
@[deprecated: 'use os.system_args with an argument array; command strings can allow shell injection']
pub fn system(cmd string) int {
	// if cmd.contains(';') || cmd.contains('&&') || cmd.contains('||') || cmd.contains('\n') {
	// TODO: remove panic
	// panic(';, &&, || and \\n are not allowed in shell commands')
	// }
	mut ret := 0
	$if windows {
		// overcome bug in system & _wsystem (cmd) when first char is quote `"`
		wcmd := if cmd.len > 1 && cmd[0] == `"` && cmd[1] != `"` { '"${cmd}"' } else { cmd }
		flush_stdout()
		flush_stderr()
		windows_avoid_long_temp_env()
		wide_cmd := wcmd.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wide_cmd) } }
		unsafe {
			ret = C._wsystem(wide_cmd)
		}
	} $else {
		$if ios {
			unsafe {
				arg := [c'/bin/sh', c'-c', &u8(cmd.str), 0]
				pid := 0
				ret = C.posix_spawn(&pid, c'/bin/sh', 0, 0, arg.data, 0)
				status := 0
				ret = C.waitpid(pid, &status, 0)
				if posix_wait_status_exited(status) {
					ret = posix_wait_status_exit_code(status)
				}
			}
		} $else {
			unsafe {
				ret = C.system(&char(cmd.str))
			}
		}
	}
	if ret == -1 {
		print_c_errno()
	}
	$if !windows {
		pret, is_signaled := posix_wait4_to_exit_status(ret)
		ret = pret
		if is_signaled {
			eprintln('Terminated by signal ${pret:2d} (' + sigint_to_signal_name(pret) + ')')
			ret = pret + 128
		}
	}
	return ret
}

// exists returns true if `path` (file or directory) exists.
//
// Note that when used on symlinks, if the target of the symlink does not exist, the behavior of this function is complex.
// On linux, mac, and similar systems, on such a symlink, this function returns false.
// (This may make sense, in the sense that such a path does not contain anything readable.
// It is also the same as the libc 'access' function, and may be familiar from that regard.
// On the other hand, this case may be surprising, since it means this function can return "false" for a path that exists enough
// that trying to create a new file or dir there subsequently (even aside from TOCTOU issues) will fail with EEXIST.)
// On windows systems, a symlink with a target that does not exist, this function returns true.
// Consider using lstat() for a less ambiguous result about whether a path is occupied or not;
// whether lstat returns any result or a "not exists" error gives a clear indication of whether the path is occupied.
pub fn exists(path string) bool {
	$if freestanding || syscalls {
		_, e := bf_stat(path, true)
		return e == 0
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			_, e := vlibc_stat(path)
			return e == .enoerror
		} $else $if windows {
			// GetFileAttributesW is a Win32 call, so a longPathAware executable can use paths
			// past MAX_PATH with it, where the CRT's _waccess cannot.
			p := path.replace('/', '\\')
			w_path := p.to_wide()
			// to_wide allocates a buffer that nothing else holds, so it is freed here.
			defer { unsafe { free(w_path) } }
			return C.GetFileAttributesW(w_path) != u32(C.INVALID_FILE_ATTRIBUTES)
		} $else {
			return C.access(&char(path.str), f_ok) != -1
		}
	}
}

// is_executable returns `true` if `path` is executable.
// Warning: `is_executable()` is known to cause a TOCTOU vulnerability when used incorrectly
// (for more information: https://github.com/vlang/v/blob/master/vlib/os/README.md).
pub fn is_executable(path string) bool {
	$if windows {
		// Note: https://docs.microsoft.com/en-us/cpp/c-runtime-library/reference/access-waccess?view=vs-2019
		// i.e. there is no X bit there, the modes can be:
		// 00 Existence only
		// 02 Write-only
		// 04 Read-only
		// 06 Read and write
		// Windows decides by extension, so check that first: a name that already
		// carries an executable extension needs a single existence check, without
		// opening the file to resolve links (`real_path`), which costs several
		// times more and runs for every hit in `find_abs_path_of_executable`.
		// A name without one may still be a link to an executable, so resolve it.
		if win_has_executable_extension(path) {
			return exists(path)
		}
		p := real_path_keep_prefix(path)
		return exists(p) && win_has_executable_extension(p)
	}
	$if solaris {
		attr := stat(path) or { return false }
		return (int(attr.mode) & (s_ixusr | s_ixgrp | s_ixoth)) != 0
	}
	$if freestanding || syscalls {
		// without libc there is no access() syscall wrapper needed; the mode
		// bits of the resolved path answer the question directly
		stx, e := bf_stat(path, true)
		if e != 0 {
			return false
		}
		return (u32(stx.mode) & s_ixusr) != 0 || (u32(stx.mode) & s_ixgrp) != 0
			|| (u32(stx.mode) & s_ixoth) != 0
	}
	$if vlibc ? {
		st, e := vlibc_stat(path)
		if e != .enoerror {
			return false
		}
		return (st.mode & s_ixusr) != 0 || (st.mode & s_ixgrp) != 0 || (st.mode & s_ixoth) != 0
	}
	$if !freestanding && !syscalls {
		return C.access(&char(path.str), x_ok) != -1
	}
}

// win_has_executable_extension reports whether `path` ends in one of the
// extensions Windows runs directly.
// Note: Extensions like 'ps1', 'vbs', 'js', 'msi', 'scr', 'pif' require specific interpreters and are not directly executable
fn win_has_executable_extension(path string) bool {
	ext := path.to_lower().all_after_last('.')
	return ext in ['exe', 'com', 'bat', 'cmd']
}

// is_writable returns `true` if `path` is writable.
// Warning: `is_writable()` is known to cause a TOCTOU vulnerability when used incorrectly
// (for more information: https://github.com/vlang/v/blob/master/vlib/os/README.md).
@[manualfree]
pub fn is_writable(path string) bool {
	$if freestanding || syscalls {
		stx, e := bf_stat(path, true)
		if e != 0 {
			return false
		}
		return (u32(stx.mode) & s_iwusr) != 0 || (u32(stx.mode) & s_iwgrp) != 0
			|| (u32(stx.mode) & s_iwoth) != 0
	}
	$if vlibc ? {
		st, e := vlibc_stat(path)
		if e != .enoerror {
			return false
		}
		return (st.mode & s_iwusr) != 0 || (st.mode & s_iwgrp) != 0 || (st.mode & s_iwoth) != 0
	}
	$if !freestanding && !syscalls {
		$if windows {
			p := path.replace('/', '\\')
			wp := p.to_wide()
			res := C._waccess(wp, w_ok) != -1
			unsafe { free(wp) } // &u16
			unsafe { p.free() }
			return res
		} $else {
			return C.access(&char(path.str), w_ok) != -1
		}
	}
}

// is_readable returns `true` if `path` is readable.
// Warning: `is_readable()` is known to cause a TOCTOU vulnerability when used incorrectly
// (for more information: https://github.com/vlang/v/blob/master/vlib/os/README.md).
@[manualfree]
pub fn is_readable(path string) bool {
	$if freestanding || syscalls {
		stx, e := bf_stat(path, true)
		if e != 0 {
			return false
		}
		return (u32(stx.mode) & s_irusr) != 0 || (u32(stx.mode) & s_irgrp) != 0
			|| (u32(stx.mode) & s_iroth) != 0
	}
	$if vlibc ? {
		st, e := vlibc_stat(path)
		if e != .enoerror {
			return false
		}
		return (st.mode & s_irusr) != 0 || (st.mode & s_irgrp) != 0 || (st.mode & s_iroth) != 0
	}
	$if windows {
		p := path.replace('/', '\\')
		wp := p.to_wide()
		res := C._waccess(wp, r_ok) != -1
		unsafe { free(wp) } // &u16
		unsafe { p.free() }
		return res
	} $else {
		return C.access(&char(path.str), r_ok) != -1
	}
}

// rm removes file in `path`.
// On Windows it clears the file's read-only attribute for deletion and preserves
// its other attributes. If deletion fails, it attempts to restore the original attributes.
// A directory symlink or junction is removed itself, without touching its target.
pub fn rm(path string) ! {
	$if !freestanding && !syscalls {
		$if vlibc ? {
			// Darwin reports EPERM for directories. Preserve the original error
			// when a file or symlink cannot be unlinked.
			mut e := vlibc_unlink(path)
			if e == .eisdir || e == .eperm {
				dir_err := vlibc_rmdir(path)
				if dir_err != .enotdir {
					e = dir_err
				}
			}
			if e != .enoerror {
				code := int(e)
				return error_with_code('Failed to remove "${path}": ' + posix_get_error_msg(code),
					code)
			}
			return
		}
	}
	$if freestanding || syscalls {
		// bf_unlink translates errors to Linux numbers, including Darwin's EPERM.
		mut e := bf_unlink(path)
		if e == 21 || e == 1 { // EISDIR or EPERM
			dir_err := bf_rmdir(path)
			if dir_err != 20 { // ENOTDIR
				e = dir_err
			}
		}
		if e != 0 {
			return error_with_code('Failed to remove "${path}": ' + fsys_errno_message(e), e)
		}
		return
	}
	$if !freestanding && !syscalls {
		mut rc := 0
		$if windows {
			// A long-path-aware CRT can delete a literal device name on the first
			// attempt, before the extended-path retry checks for ambiguous names.
			if path.len >= windows_max_path && !path.starts_with('\\\\?\\')
				&& !path.starts_with('\\\\.\\') && win32_reserved_device_component(file_name(path)) {
				return error_posix(
					code: C.EINVAL
					msg:  'Failed to remove "${path}": reserved device name'
				)
			}
			wpath := path.to_wide()
			defer {
				// This call owns the wide path passed to the Windows APIs.
				unsafe { free(wpath) }
			}
			attrs := C.GetFileAttributesW(wpath)
			is_dir_link := attrs != u32(C.INVALID_FILE_ATTRIBUTES)
				&& attrs & u32(C.FILE_ATTRIBUTE_DIRECTORY) != 0
				&& attrs & u32(C.FILE_ATTRIBUTE_REPARSE_POINT) != 0
			if is_dir_link {
				// _wremove (DeleteFileW) refuses directory reparse points with EACCES,
				// even dangling ones; remove_directory_windows opens and deletes only the link itself.
				remove_directory_windows(path, wpath)!
				return
			}
			mut changed := false
			if attrs != u32(C.INVALID_FILE_ATTRIBUTES)
				&& attrs & u32(C.FILE_ATTRIBUTE_DIRECTORY) == 0
				&& attrs & u32(C.FILE_ATTRIBUTE_READONLY) != 0 {
				without_read_only := attrs & ~u32(C.FILE_ATTRIBUTE_READONLY)
				new_attrs := if without_read_only == 0 {
					u32(C.FILE_ATTRIBUTE_NORMAL)
				} else {
					without_read_only
				}
				changed = C.SetFileAttributesW(wpath, new_attrs)
			}
			rc = C._wremove(wpath)
			if rc == -1 {
				code := int(C.errno)
				// The CRT cannot resolve paths past MAX_PATH when long paths are
				// disabled in the OS, while listing them (Win32) still works, so
				// `rmdir_all` and `v wipe-cache` fail with ENOENT on files that
				// exist. Retry such paths through their extended-length form.
				if windows_needs_extended_path(path) && rm_windows_extended(path) {
					return
				}
				if changed {
					C.SetFileAttributesW(wpath, attrs)
				}
				return error_posix(
					code: code
					msg:  'Failed to remove "${path}": ' + posix_get_error_msg(code)
				)
			}
		} $else {
			rc = C.remove(&char(path.str))
		}
		if rc == -1 {
			return error_posix(msg: 'Failed to remove "${path}": ' + posix_get_error_msg(C.errno))
		}
		// C.unlink(path.cstr())
	}
}

// rmdir removes the empty directory at `path`.
// On Windows it also removes a read-only directory, and leaves its attributes
// as they were when the removal fails. A directory symlink
// or junction at `path` is removed itself there, without touching its target; on Linux,
// rmdir refuses a symlink.
pub fn rmdir(path string) ! {
	$if !freestanding && !syscalls {
		$if vlibc ? {
			e := vlibc_rmdir(path)
			if e != .enoerror {
				code := int(e)
				return error_with_code('Failed to remove "${path}": ' + posix_get_error_msg(code),
					code)
			}
			return
		}
	}
	$if freestanding || syscalls {
		e := bf_rmdir(path)
		if e != 0 {
			return error_with_code('Failed to remove "${path}": ' + fsys_errno_message(e), e)
		}
		return
	}
	$if !freestanding && !syscalls {
		$if windows {
			wpath := path.to_wide()
			defer {
				// This call owns the wide path passed to the Windows APIs.
				unsafe { free(wpath) }
			}
			remove_directory_windows(path, wpath) or {
				// Like `os.rm` above, retry paths past MAX_PATH through their
				// extended-length form, which plain Win32 calls cannot resolve when
				// long paths are disabled in the OS. `err` keeps the original
				// attempt's error when the retry also fails.
				if windows_needs_extended_path(path) {
					wext := windows_extended_path(path).to_wide()
					defer {
						unsafe { free(wext) }
					}
					if C.RemoveDirectoryW(wext) {
						return
					}
				}
				return err
			}
		} $else {
			rc := C.rmdir(&char(path.str))
			if rc == -1 {
				return error_posix()
			}
		}
	}
}

// print_c_errno will print the current value of `C.errno`.
fn print_c_errno() {
	e := C.errno
	se := unsafe { cstring_to_vstring(C.strerror(e)) }
	eprintln('errno=${e} err=${se}')
}

// get_raw_line returns a one-line string from stdin along with `\n` if there is any.
@[manualfree]
pub fn get_raw_line() string {
	$if freestanding {
		// libc's getline allocates the line with libc's malloc, which the bare
		// runtime's own free must not release. Read one byte at a time, so stdin
		// is not consumed past the line. `-syscalls` keeps libc's allocator and
		// stdio, so it stays on getline and shares stdin's buffer with
		// input_character and get_raw_stdin.
		mut line := []u8{cap: 128}
		mut ch := u8(0)
		for {
			nr, e := bf_read(0, &ch, 1)
			if e != 0 || nr <= 0 {
				break
			}
			line << ch
			if ch == `\n` {
				break
			}
		}
		res := line.bytestr()
		unsafe { line.free() }
		return res
	} $else $if windows {
		is_console := is_atty(0) > 0
		wide_char_size := if is_console { 2 } else { 1 }
		h_input := C.GetStdHandle(C.STD_INPUT_HANDLE)
		if h_input == invalid_handle_value {
			return ''
		}
		unsafe {
			initial_size := 256 * wide_char_size
			mut buf := malloc_noscan(initial_size)
			defer { unsafe { buf.free() } }
			mut capacity := initial_size
			mut offset := 0

			for {
				required_space := offset + wide_char_size
				if required_space > capacity {
					new_capacity := capacity * 2
					new_buf := realloc_data(buf, capacity, new_capacity)
					if new_buf == 0 {
						break
					}
					buf = new_buf
					capacity = new_capacity
				}

				pos := buf + offset
				mut bytes_read := u32(0)
				res := if is_console {
					C.ReadConsole(h_input, pos, 1, voidptr(&bytes_read), 0)
				} else {
					C.ReadFile(h_input, pos, 1, voidptr(&bytes_read), 0)
				}

				if !res || bytes_read == 0 {
					break
				}

				// check for `\n` and Ctrl+Z
				if is_console {
					read_char := *(&u16(pos))
					if read_char == `\n` {
						offset += wide_char_size
						break
					} else if read_char == 0x1A {
						break
					}
				} else {
					read_byte := *pos
					if read_byte == `\n` {
						offset += wide_char_size
						break
					} else if read_byte == 0x1A {
						break
					}
				}

				offset += wide_char_size
			}

			return if is_console {
				string_from_wide2(&u16(buf), offset / 2)
			} else {
				// let defer buf.free() to avoid memory leak
				buf.vstring_with_len(offset).clone()
			}
		}
	} $else {
		max := uint(0)
		buf := &u8(unsafe { nil })

		mut str := ''
		nr_chars := unsafe { C.getline(voidptr(&buf), &max, C.stdin) }
		if nr_chars >= 0 && buf != 0 {
			str = unsafe { tos(buf, nr_chars) }
		} else if int(C.feof(C.stdin)) == 0 && int(C.ferror(C.stdin)) != 0 {
			panic('get_raw_line(): error reading from stdin')
		}
		race_file_read()
		ret := str.clone()
		$if !autofree {
			unsafe {
				if buf != 0 {
					C.free(buf)
				}
			}
		}
		return ret
	}
}

// get_raw_stdin reads all bytes from stdin until EOF, preserving newlines and NUL bytes.
pub fn get_raw_stdin() []u8 {
	$if windows {
		unsafe {
			block_bytes := 512
			mut old_size := block_bytes
			mut buf := malloc_noscan(block_bytes)
			h_input := C.GetStdHandle(C.STD_INPUT_HANDLE)
			mut bytes_read := 0
			mut offset := 0
			for {
				pos := buf + offset
				res := C.ReadFile(h_input, pos, block_bytes, voidptr(&bytes_read), 0)
				offset += bytes_read
				if !res || bytes_read == 0 {
					break
				}
				new_size := offset + block_bytes + (block_bytes - bytes_read)
				buf = realloc_data(buf, old_size, new_size)
				old_size = new_size
			}
			return array{
				element_size: 1
				data:         voidptr(buf)
				len:          offset
				cap:          offset
			}
		}
	} $else {
		mut result := []u8{}
		mut buf := [4096]u8{}
		for {
			// Use stdio so reads share the buffer used by get_raw_line.
			nread := int(C.fread(&buf[0], 1, buf.len, C.stdin))
			$if race ? {
				// A read that failed does not happen after the writes to stdin.
				if nread > 0 || C.ferror(C.stdin) == 0 {
					race_file_read()
				}
			}
			if nread == 0 {
				break
			}
			result << buf[..nread]
		}
		return result
	}
}

// read_file_array reads an array of `T` values from file `path`.
pub fn read_file_array[T](path string) []T {
	tsize := int(sizeof(T))
	// prepare for reading, get current file size
	mut fp := vfopen(path, 'rb') or { return []T{} }
	C.fseek(fp, 0, C.SEEK_END)
	fsize := C.ftell(fp)
	C.rewind(fp)
	// read the actual data from the file
	len := fsize / tsize
	allocate := int(fsize)
	// On some systems C.ftell can return values in the 64-bit range
	// that, when cast to `int`, can result in values below 0.
	if i64(allocate) < fsize {
		panic_n2('cast to int results in (fsize, int(fsize)):', i64(fsize), i64(int(fsize)))
	}
	buf := unsafe {
		malloc_noscan(allocate)
	}
	nread := C.fread(buf, tsize, len, fp)
	$if race ? {
		// A read that failed does not happen after the writes to the file.
		if nread > 0 || C.ferror(fp) == 0 {
			race_file_read()
		}
	}
	C.fclose(fp)
	return unsafe {
		array{
			element_size: tsize
			data:         buf
			len:          int(nread)
			cap:          int(len)
		}
	}
}

// executable returns the path name of the executable that started the current
// process.
@[manualfree]
pub fn executable() string {
	mut result := [max_path_buffer_size]u8{}
	$if freestanding || syscalls {
		e := bf_executable()
		if e == '' {
			eprintln('os.executable() failed to resolve the running executable path')
			return executable_fallback()
		}
		return e
	}
	$if !freestanding && !syscalls {
		$if windows {
			pu16_result := unsafe { &u16(&result[0]) }
			len := C.GetModuleFileName(0, pu16_result, 512)
			// determine if the file is a windows symlink
			attrs := C.GetFileAttributesW(pu16_result)
			is_set := attrs & 0x400 // FILE_ATTRIBUTE_REPARSE_POINT
			if is_set != 0 { // it's a windows symlink
				// gets handle with GENERIC_READ, FILE_SHARE_READ, 0, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0
				file := C.CreateFile(pu16_result, 0x80000000, 1, 0, 3, 0x80, 0)
				if file != voidptr(-1) {
					defer {
						C.CloseHandle(file)
					}
					final_path := [max_path_buffer_size]u8{}
					// https://docs.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-getfinalpathnamebyhandlew
					final_len := C.GetFinalPathNameByHandleW(file, unsafe { &u16(&final_path[0]) },
						max_path_buffer_size, 0)
					if final_len < u32(max_path_buffer_size) && final_len != 0 {
						sret := unsafe { string_from_wide2(&u16(&final_path[0]), int(final_len)) }
						defer {
							unsafe { sret.free() }
						}
						return normalize_windows_extended_path_prefix(sret)
					} else if final_len != 0 {
						eprintln('os.executable() saw that the executable file path was too long')
					}
				}
			}
			res := unsafe { string_from_wide2(pu16_result, int(len)) }
			return res
		}
		$if macos {
			// The executable is usually image 0, but libraries inserted with
			// DYLD_INSERT_LIBRARIES (a profiler, a sanitizer runtime) can come first.
			mut image := u32(0)
			for i in u32(0) .. C._dyld_image_count() {
				header := C._dyld_get_image_header(i)
				// Reads the `filetype` field of the image's Mach-O header.
				if header != unsafe { nil } && unsafe {
					*(&u32(&u8(header) + macho_header_filetype_offset))
				} == macho_filetype_execute {
					image = i
					break
				}
			}
			self_path := &char(C._dyld_get_image_name(image))
			if self_path == unsafe { nil } {
				return executable_fallback()
			}
			return unsafe { cstring_to_vstring(self_path) }
		}
		$if freebsd {
			bufsize := uint(max_path_buffer_size)
			mib := [sysctl_ctl_kern, freebsd_kern_proc, freebsd_kern_proc_pathname, -1]! // C `int` mib buffer
			unsafe { C.sysctl(&mib[0], mib.len, &result[0], &bufsize, 0, 0) }
			res := unsafe { tos_clone(&result[0]) }
			return res
		}
		$if openbsd {
			// Sadly, unlike on FreeBSD, there is still no reliable way, to get the full path of the
			// current process in OpenBSD. However, we can try our best, by first checking, if the passed
			// argv[0] to the process, contains an absolute path (starting with /), according to the kernel,
			// and only go use the slower PATH scanning fallback method, when it does not.
			// See also https://github.com/gpakosz/whereami/blob/master/src/whereami.c#L591
			// and https://github.com/ziglang/zig/issues/6718#issuecomment-711134120 .
			mut pbuf := unsafe { &&u8(&result[0]) }
			bufsize := uint(max_path_buffer_size)
			pid := C.getpid()
			mib := [sysctl_ctl_kern, openbsd_kern_proc_args, pid, openbsd_kern_proc_argv]! // C `int` mib buffer
			if unsafe { C.sysctl(&mib[0], mib.len, nil, &bufsize, nil, 0) } == 0 {
				if bufsize > max_path_buffer_size {
					pbuf = unsafe { &&u8(malloc(int(bufsize))) }
					defer(fn) {
						unsafe { free(pbuf) }
					}
				}
				if unsafe { C.sysctl(&mib[0], mib.len, pbuf, &bufsize, nil, 0) } == 0 {
					if unsafe { *pbuf[0] } == `/` {
						res := unsafe { tos_clone(pbuf[0]) }
						return res
					}
				}
			}
			return executable_fallback()
		}
		$if netbsd {
			count := C.readlink(c'/proc/curproc/exe', &char(&result[0]), max_path_len)
			if count < 0 {
				eprintln('os.executable() failed at reading /proc/curproc/exe to get exe path')
				return executable_fallback()
			}
			res := unsafe { (&result[0]).vstring_with_len(count).clone() }
			return res
		}
		$if dragonfly {
			count := C.readlink(c'/proc/curproc/file', &char(&result[0]), max_path_len)
			if count < 0 {
				eprintln('os.executable() failed at reading /proc/curproc/file to get exe path')
				return executable_fallback()
			}
			res := unsafe { (&result[0]).vstring_with_len(count).clone() }
			return res
		}
		$if linux {
			$if freestanding || syscalls {
				count, e := fsys_readlink('/proc/self/exe', &result[0], max_path_len)
				if e != 0 {
					eprintln('os.executable() failed at reading /proc/self/exe to get exe path')
					return executable_fallback()
				}
				res := unsafe { (&result[0]).vstring_with_len(count).clone() }
				return res
			}
			$if !freestanding && !syscalls {
				count := C.readlink(c'/proc/self/exe', &char(&result[0]), max_path_len)
				if count < 0 {
					eprintln('os.executable() failed at reading /proc/self/exe to get exe path')
					return executable_fallback()
				}
				res := unsafe { (&result[0]).vstring_with_len(count).clone() }
				return res
			}
		}
	}
	return executable_fallback()
}

struct PathKind {
mut:
	is_file bool
	is_dir  bool
	is_link bool
}

// chdir changes the current working directory to the new directory in `path`.
pub fn chdir(path string) ! {
	$if freestanding || syscalls {
		e := bf_chdir(path)
		if e != 0 {
			return error_with_code('chdir: ' + fsys_errno_message(e), e)
		}
		return
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			e := vlibc_chdir(path)
			if e != .enoerror {
				code := int(e)
				return error_with_code('chdir "${path}": ' + posix_get_error_msg(code), code)
			}
			return
		}
		$if windows {
			// A `defer` in a branch of an `$if` expression does not run, so this is a block.
			w_path := path.to_wide()
			// to_wide allocates a buffer that nothing else holds, so it is freed here.
			defer { unsafe { free(w_path) } }
			if C._wchdir(w_path) == -1 {
				return error_posix()
			}
		} $else {
			if C.chdir(&char(path.str)) == -1 {
				return error_posix()
			}
		}
	}
}

// getwd returns the absolute path of the current directory.
@[manualfree]
pub fn getwd() string {
	$if vlibc ? {
		wd, e := vlibc_getcwd()
		return if e == .enoerror { wd } else { '' }
	}
	unsafe {
		$if freestanding || syscalls {
			mut buf := [4096]u8{}
			_, e := bf_getcwd(&buf[0], 4096)
			if e != 0 {
				return ''
			}
			res := (&buf[0]).vstring().clone()
			return res
		}
		$if !freestanding && !syscalls {
			$if windows {
				buf := [max_path_buffer_size]u8{}
				if C._wgetcwd(&u16(&buf[0]), max_path_len) == 0 {
					return ''
				}
				res := string_from_wide(&u16(&buf[0]))
				return res
			} $else {
				// Use libc-managed buffer to avoid fixed-array address lowering pitfalls in v2.
				cwd_ptr := C.getcwd(0, 4096)
				if cwd_ptr == 0 {
					return ''
				}
				res := tos_clone(byteptr(cwd_ptr))
				C.free(cwd_ptr)
				return res
			}
		}
	}
}

// normalize_windows_extended_path_prefix converts Win32 extended-length paths from
// `GetFinalPathNameByHandleW` back to standard DOS and UNC paths.
@[manualfree]
fn normalize_windows_extended_path_prefix(path string) string {
	$if windows {
		if path.starts_with('\\\\?\\UNC\\') || path.starts_with('\\\\.\\UNC\\') {
			return ('\\\\' + path[8..]).clone()
		}
		if path.starts_with('\\\\?\\') || path.starts_with('\\\\.\\') {
			return path[4..].clone()
		}
	}
	return path.clone()
}

// working_directory_is reports whether `path`, a C string, names the working directory.
// libc decides that the same way before it resolves a relative path from a name: the
// path of a directory that was renamed, or replaced by another, fails the comparison.
fn working_directory_is(path &char) bool {
	mut named := C.stat{}
	mut current := C.stat{}
	// path is a NUL-terminated C string; stat writes into the local structures.
	return unsafe { C.stat(path, &named) } == 0 && unsafe { C.stat(c'.', &current) } == 0
		&& named.st_dev == current.st_dev
		&& named.st_ino == current.st_ino
}

// relative_path_from_cwd writes the working directory, a separator and `fpath` to `buf`,
// as a C string, and returns the length of the directory's path in it. It returns 0 when
// the working directory is not known as an absolute path, when that path no longer names
// it, or when the result does not fit in `size` bytes. Only real_path on macOS needs it.
fn relative_path_from_cwd(fpath string, buf voidptr, size int) int {
	$if !macos {
		return 0
	} $else {
		// Let libc write into the caller's buffer so no libc allocation crosses
		// into the freestanding allocator.
		if C.getcwd(buf, size) == unsafe { nil } {
			return 0
		}
		mut dst := unsafe { &u8(buf) } // buf holds `size` bytes
		cwd_len := int(unsafe { C.strlen(&char(dst)) })
		// getcwd wrote a NUL-terminated string into dst.
		if cwd_len == 0 || unsafe { dst[0] } != `/` || cwd_len + 1 + fpath.len >= size {
			return 0
		}
		if !working_directory_is(&char(dst)) {
			return 0
		}
		// The length check above leaves room for the separator, path and terminator.
		unsafe {
			mut n := cwd_len
			if dst[cwd_len - 1] != `/` {
				dst[n] = `/`
				n++
			}
			C.memcpy(dst + n, fpath.str, uint(fpath.len))
			dst[n + fpath.len] = 0
		}
		return cwd_len
	}
}

// win_final_path returns the name that Windows has for the existing file or directory at `wpath`,
// with every link followed, and whether it could be opened. The name starts with `\\?\`. It is
// empty when Windows has none, as for a device. `buf` is scratch space for `buf_len` UTF-16 units;
// a longer name gets a buffer of its own.
// It and the two functions below are in this file, and not in os_windows.c.v, because the C that V
// writes for `-os cross` has the Windows code of this file only.
@[manualfree]
fn win_final_path(wpath &u16, buf &u16, buf_len int) (string, bool) {
	$if windows {
		// GENERIC_READ, FILE_SHARE_READ, OPEN_EXISTING. FILE_FLAG_BACKUP_SEMANTICS (0x02000000) is
		// needed to open directories and to resolve links to them.
		file := C.CreateFile(wpath, 0x80000000, 1, 0, 3, 0x02000000, 0)
		if file == voidptr(-1) {
			return '', false
		}
		defer { C.CloseHandle(file) }
		// https://docs.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-getfinalpathnamebyhandlew
		len := C.GetFinalPathNameByHandleW(file, buf, u32(buf_len), 0)
		if len < u32(buf_len) {
			return unsafe { string_from_wide2(buf, int(len)) }, true
		}
		// The name did not fit, and `len` is the size that it needs, with its terminator.
		long_buf := unsafe { &u16(malloc_noscan(int(len) * 2)) }
		// Nothing else holds this buffer, so it is freed here.
		defer { unsafe { free(long_buf) } }
		long_len := C.GetFinalPathNameByHandleW(file, long_buf, len, 0)
		if long_len >= len {
			// It was renamed to a longer name in between.
			return '', true
		}
		return unsafe { string_from_wide2(long_buf, int(long_len)) }, true
	}
	return '', false
}

// win_device_full_path returns the one spelling of a `path` with a device prefix that every Windows
// function takes for the same file. Some of them read `//?/` as `\\.\`, and others as `\\?\`. The
// result starts with `\\?\`, unless `path` is too long for win_full_path. Links are not followed.
fn win_device_full_path(path string) string {
	$if windows {
		native_path := path.replace('/', '\\')
		mut clean := ''
		if native_path[2] == `?` {
			// Windows does not resolve `.`, `..` and doubled separators after `\\?\`. No file has
			// such a name, so they are resolved here, as real_path does.
			clean = norm_path(native_path)
			if native_path.ends_with('\\') && !clean.ends_with('\\') {
				clean += '\\'
			}
		} else {
			// After `\\.\` Windows resolves them, and drops dots and spaces at the end. It does not
			// drop them once a separator follows, so that is settled here, and `\\?\` keeps it so.
			clean = win_full_path(native_path)
			if has_device_prefix(clean) {
				clean = '\\\\?\\' + clean[4..]
			}
		}
		// `clean` has no prefix for `\\?\` alone, or for a path too long for win_full_path.
		return if has_device_prefix(clean) { clean } else { native_path }
	}
	return path
}

// win_device_real_path is real_path for a `path` with a device prefix, and its result keeps one.
// The name after `\\?\` can't be written without it when it ends in a dot or a space. A path that
// can't be opened, such as one that does not exist yet, keeps its links.
fn win_device_real_path(path string) string {
	$if windows {
		native_path := win_device_full_path(path)
		wpath := native_path.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wpath) } }
		mut buf := [max_path_len]u16{}
		final_path, _ := win_final_path(wpath, &buf[0], max_path_len)
		return if final_path == '' { native_path } else { final_path }
	}
	return path
}

// win_full_path returns what the Windows functions that take a path make of `path`: an absolute
// path, without the dots and spaces that they drop. It is empty for a path over 4096 characters.
fn win_full_path(path string) string {
	$if windows {
		wpath := path.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wpath) } }
		mut buf := [max_path_len]u16{}
		len := C.GetFullPathName(wpath, max_path_len, &buf[0], 0)
		if len >= u32(max_path_len) {
			return ''
		}
		return unsafe { string_from_wide2(&buf[0], int(len)) }
	}
	return path
}

// real_path returns the full absolute path for fpath, with all relative ../../, symlinks and so on resolved.
// See http://pubs.opengroup.org/onlinepubs/9699919799/functions/realpath.html
// Also https://insanecoding.blogspot.com/2007/11/pathmax-simply-isnt.html
// and https://insanecoding.blogspot.com/2007/11/implementing-realpath-in-c.html
// On Windows, extended-length path prefixes like `\\?\` and `\\?\UNC\` are normalized back
// to standard DOS and UNC paths.
// On POSIX, resolution failures return a copy of fpath.
// Note: this particular rabbit hole is *deep* ...
@[manualfree]
pub fn real_path(fpath string) string {
	$if (freestanding || syscalls) && !(macos && arm64) {
		return fsys_real_path(fpath)
	} $else {
		$if vlibc ? {
			$if !(macos && arm64) {
				return fsys_real_path(fpath)
			}
		}
		mut fullpath := [max_path_buffer_size]u8{}
		mut res := ''
		$if windows {
			pu16_fullpath := unsafe { &u16(&fullpath[0]) }
			fpath_wide := fpath.to_wide()
			defer {
				unsafe { free(voidptr(fpath_wide)) }
			}
			// try to open the file to get symbolic link path
			rt, opened := win_final_path(fpath_wide, pu16_fullpath, max_path_len)
			if opened {
				defer {
					unsafe { rt.free() }
				}
				unsafe { res.free() }
				if rt == '' {
					return fpath.clone()
				}
				res = normalize_windows_extended_path_prefix(rt)
			} else {
				// if it is not a file C.CreateFile doesn't gets a file handle, use GetFullPath instead
				ret := C.GetFullPathName(fpath_wide, max_path_len, pu16_fullpath, 0)
				if ret == 0 {
					// TODO: check errors if path len is not enough
					unsafe { res.free() }
					return fpath.clone()
				}
				unsafe { res.free() }
				res = normalize_windows_extended_path_prefix(unsafe { string_from_wide(pu16_fullpath) })
			}
		} $else {
			mut resolved := false
			$if macos {
				// A path whose first byte is NUL is the empty path to libc, which names
				// nothing. Behind the directory's name it would name the directory.
				if fpath.len > 0 && fpath[0] != `/` && fpath[0] != 0 {
					// A relative path is resolved against the working directory, which libc
					// finds again on every call. The libc of macOS reads the parent directories
					// for that, so the call costs as much as those directories are large.
					// Naming the directory in the path resolves the same file without that
					// lookup. Other libcs ask the kernel, and would only check its answer again.
					mut joined := [max_path_buffer_size]u8{}
					dir_len := relative_path_from_cwd(fpath, voidptr(&joined[0]), max_path_buffer_size)
					if dir_len > 0 {
						resolved = C.realpath(&char(&joined[0]), &char(&fullpath[0])) != unsafe { nil }
						failure := C.errno
						// The directory can be renamed, and its name given to another one, between
						// the check of that name and the resolution through it. The answer stands
						// only if the name is still the working directory's afterwards.
						separator := joined[dir_len]
						joined[dir_len] = 0
						still_named := working_directory_is(&char(&joined[0]))
						joined[dir_len] = separator
						if !still_named {
							resolved = false
						} else if !resolved
							&& failure in [error_code_noent, error_code_notdir, error_code_denied] {
							// What is missing or unreachable under its full name is so by its relative one.
							unsafe { res.free() }
							return fpath.clone()
						}
					}
				}
			}
			if !resolved {
				resolved = C.realpath(&char(fpath.str), &char(&fullpath[0])) != unsafe { nil }
			}
			if !resolved {
				unsafe { res.free() }
				return fpath.clone()
			}
			// Clone the borrowed view so the returned string owns its bytes and the
			// scratch buffer stays on the stack with -autofree.
			unsafe { res.free() }
			res = unsafe { tos2(&fullpath[0]).clone() }
		}
		unsafe { normalize_drive_letter(res) }
		return res
	}
}

@[direct_array_access; manualfree; unsafe]
fn normalize_drive_letter(path string) {
	$if !windows {
		return
	}
	// normalize_drive_letter is needed, because
	// a path like c:\nv\.bin (note the small `c`) in %PATH,
	// is NOT recognized by cmd.exe (and probably other programs too)...
	// Capital drive letters do work fine.
	// vfmt off
	if path.len > 2 && path[0] >= `a` && path[0] <= `z` && path[1] == `:` && path[2] == path_separator[0] {
		unsafe {
			mut x := &u8(path.str)
			x[0] = x[0] - 32
		}
	}
	// vfmt on
}

// fork will fork the current system process and return the pid of the fork.
pub fn fork() int {
	$if windows {
		panic('os.fork not supported in windows') // TODO
	} $else $if freestanding || syscalls {
		return bf_fork()
	} $else {
		// Hosted vlibc builds keep libc's pthreads and allocator, so they must use
		// libc's fork: it runs the pthread_atfork handlers (Boehm GC registers some)
		// and resets libc's internal locks in the child.
		return C.fork()
	}
}

// wait4 blocks until the child process `pid` exits and writes its status to `status`.
// `options` takes the target system's own W* values (for example WNOHANG) in every
// build mode, including -freestanding and -syscalls.
// When `rusage` is not nil, it must point to a `struct rusage`, which receives the
// child's resource usage (on illumos, like its libc, only the approximate user and
// system times are filled).
pub fn wait4(pid int, status &int, options int, rusage voidptr) int {
	$if freestanding || syscalls {
		return bf_wait4(pid, status, options, rusage)
	} $else $if windows {
		panic('os.wait4 not supported on windows')
	} $else {
		mut kernel_status := i32(0)
		kernel_pointer := if status == unsafe { nil } {
			&i32(unsafe { nil })
		} else {
			&kernel_status
		}
		result := C.wait4(pid, kernel_pointer, options, unsafe { &C.rusage(rusage) })
		if result > 0 && status != unsafe { nil } {
			// wait4 writes a C int; preserve the public V int output contract.
			unsafe { *status = int(kernel_status) }
		}
		return result
	}
}

// wait blocks the calling process until one of its child processes exits or a signal is received.
// After child process terminates, parent continues its execution after wait system call instruction.
pub fn wait() int {
	mut pid := -1
	$if !windows {
		$if !emscripten ? {
			pid = C.wait(0)
		}
	}
	$if windows {
		panic('os.wait not supported in windows') // TODO
	}
	return pid
}

// file_last_mod_unix returns the "last modified" time stamp of file in `path`.
pub fn file_last_mod_unix(path string) i64 {
	if attr := stat(path) {
		return attr.mtime
	}
	return 0
}

// flush will flush the stdout buffer.
pub fn flush() {
	$if freestanding || syscalls {
		// builtin's freestanding stdout is unbuffered: every write goes
		// straight to the fd
		return
	}
	$if !freestanding && !syscalls {
		$if v2_native_windows_pe_minimal ? {
			return
		} $else {
			C.fflush(C.stdout)
		}
	}
}

// chmod change file access attributes of `path` to `mode`.
// Octals like `0o600` can be used.
pub fn chmod(path string, mode int) ! {
	$if freestanding || syscalls {
		e := bf_fchmodat(path, u64(mode))
		if e != 0 {
			return error_with_code('chmod failed: ' + fsys_errno_message(e), e)
		}
		return
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			e := vlibc_chmod(path, u64(mode))
			if e != .enoerror {
				return error_with_code('chmod failed: ' + posix_get_error_msg(int(e)), int(e))
			}
		} $else {
			if C.chmod(&char(path.str), mode) != 0 {
				return error_posix(msg: 'chmod failed: ' + posix_get_error_msg(C.errno))
			}
		}
	}
}

// chown changes the owner and group attributes of `path` to `owner` and `group`.
pub fn chown(path string, owner int, group int) ! {
	$if windows {
		return error('os.chown() not implemented for Windows')
	} $else {
		if C.chown(&char(path.str), owner, group) != 0 {
			return error_posix()
		}
	}
}

// open_append tries to open a file from a given path.
// If successful, it and returns a `File` for appending.
pub fn open_append(path string) !File {
	mut file := File{}
	$if windows {
		wpath := path.replace('/', '\\').to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wpath) } }
		mode := 'ab'
		wmode := mode.to_wide()
		// to_wide allocates a buffer that nothing else holds, so it is freed here.
		defer { unsafe { free(wmode) } }
		file = File{
			cfile: C._wfopen(wpath, wmode)
		}
	} $else {
		cpath := path.str
		file = File{
			cfile: C.fopen(&char(cpath), c'ab')
		}
		if !isnil(file.cfile) {
			C.fcntl(C.fileno(file.cfile), C.F_SETFD, C.FD_CLOEXEC)
		}
	}
	if isnil(file.cfile) {
		return error_posix(msg: 'failed to create(append) file "${path}"')
	}
	return File{
		cfile:     file.cfile
		fd:        fileno(file.cfile)
		is_opened: true
	}
}

// execvp - loads and executes a new child process, *in place* of the current process.
// The child process executable is located in `cmdpath`.
// The arguments, that will be passed to it are in `args`.
// Note: this function will NOT return when successful, since
// the child process will take control over execution.
pub fn execvp(cmdpath string, cmdargs []string) ! {
	mut cargs := []&char{}
	cargs << &char(cmdpath.str)
	for i in 0 .. cmdargs.len {
		cargs << &char(cmdargs[i].str)
	}
	cargs << &char(unsafe { nil })
	mut res := int(0)
	$if windows {
		windows_avoid_long_temp_env()
		res = C._execvp(&char(cmdpath.str), cargs.data)
	} $else {
		res = C.execvp(&char(cmdpath.str), cargs.data)
	}
	if res == -1 {
		return error_posix()
	}

	// just in case C._execvp returned ... that happens on windows ...
	exit(res)
}

// execve - loads and executes a new child process, *in place* of the current process.
// The child process executable is located in `cmdpath`.
// The arguments, that will be passed to it are in `args`.
// You can pass environment variables to through `envs`.
// Note: this function will NOT return when successful, since
// the child process will take control over execution.
pub fn execve(cmdpath string, cmdargs []string, envs []string) ! {
	mut cargv := []&char{}
	mut cenvs := []&char{}
	cargv << &char(cmdpath.str)
	for i in 0 .. cmdargs.len {
		cargv << &char(cmdargs[i].str)
	}
	$if windows {
		windows_avoid_long_temp_env()
	}
	child_envs := $if windows {
		windows_temp_env_entries_fix(envs, windows_temp_env_candidates)
	} $else {
		envs
	}
	for i in 0 .. child_envs.len {
		cenvs << &char(child_envs[i].str)
	}
	cargv << &char(unsafe { nil })
	cenvs << &char(unsafe { nil })
	mut res := int(0)
	$if windows {
		res = C._execve(&char(cmdpath.str), cargv.data, cenvs.data)
	} $else $if freestanding || syscalls {
		res = bf_execve(&char(cmdpath.str), cargv.data, cenvs.data)
	} $else $if vlibc ? {
		// argv[0] is the program path, matching the C execve call below.
		mut vargv := []string{cap: cmdargs.len + 1}
		vargv << cmdpath
		for arg in cmdargs {
			vargv << arg
		}
		res = vlibc_execve(cmdpath, vargv, child_envs)
	} $else {
		res = C.execve(&char(cmdpath.str), cargv.data, cenvs.data)
	}
	// Note: normally execve does not return at all.
	// If it returns, then something went wrong...
	$if freestanding || syscalls {
		if res == -1 {
			return last_error()
		}
	} $else $if vlibc ? {
		// vlibc_execve reports the raw negative errno instead of setting errno.
		if res < 0 {
			code := -res
			return error_with_code(posix_get_error_msg(code), code)
		}
	} $else {
		if res == -1 {
			return error_posix()
		}
	}
}

// is_atty returns 1 if the `fd` file descriptor is open and refers to a terminal.
pub fn is_atty(fd int) int {
	$if windows {
		mut mode := u32(0)
		$if v2_native_windows_pe_minimal ? {
			if fd != 0 && fd != 1 && fd != 2 {
				return 0
			}
			handle_id := if fd == 0 {
				C.STD_INPUT_HANDLE
			} else if fd == 2 {
				C.STD_ERROR_HANDLE
			} else {
				C.STD_OUTPUT_HANDLE
			}
			handle := C.GetStdHandle(handle_id)
			if isnil(handle) || handle == invalid_handle_value {
				return 0
			}
			if !C.GetConsoleMode(handle, voidptr(&mode)) {
				return 0
			}
			return int(mode)
		} $else {
			osfh := voidptr(C._get_osfhandle(fd))
			C.GetConsoleMode(osfh, voidptr(&mode))
			return int(mode)
		}
	} $else {
		return C.isatty(fd)
	}
}

// fclose flushes the stream and consumes it even on error. Mark it closed
// first so the deferred close only handles failures during the write.
fn (mut f File) close_after_write() ! {
	$if !freestanding && !syscalls {
		cfile := f.cfile
		f.is_opened = false
		// The stream cannot be used again after fclose.
		f.cfile = unsafe { nil }
		if C.fclose(cfile) != 0 {
			return error_posix()
		}
	}
}

// write_file_array writes the data in `buffer` to a file in `path`.
// The file is closed on both success and write failure. Buffered write errors are returned.
pub fn write_file_array(path string, buffer array) ! {
	mut f := create(path)!
	defer {
		f.close()
	}
	unsafe { f.write_full_buffer(buffer.data, uint(buffer.len * buffer.element_size))! }
	f.close_after_write()!
}

// glob function searches for all the pathnames matching patterns and returns a
// sorted list of found pathnames.
// On Unix, each * matches zero or more characters within a path component;
// literal pieces between multiple stars must occur in order without overlapping.
@[manualfree]
pub fn glob(patterns ...string) ![]string {
	mut matches := []string{}
	for pattern in patterns {
		native_glob_pattern(pattern, mut matches)!
	}
	matches.sort()
	return matches
}

// last_error returns a V error, formed by the last libc error (from
// `GetLastError()` on windows and from `errno` on !windows).
@[manualfree]
pub fn last_error() IError {
	$if windows {
		code := int(C.GetLastError())
		msg := get_error_msg(code)
		return error_with_code(msg, code)
	} $else $if freestanding || syscalls {
		code := bf_last_errno()
		msg := posix_get_error_msg(code)
		return error_with_code(msg, code)
	} $else {
		code := C.errno
		msg := posix_get_error_msg(code)
		return error_with_code(msg, code)
	}
}

// Magic constant because zero is used explicitly at times
pub const error_code_not_set = int(-1)

@[params]
pub struct SystemError {
pub:
	msg  string
	code int = error_code_not_set
}

// error_posix returns a POSIX error:
// Code defaults to last error (from C.errno)
// Message defaults to POSIX error message for the error code
@[inline]
pub fn error_posix(e SystemError) IError {
	code := if e.code == error_code_not_set {
		$if freestanding || syscalls {
			bf_last_errno()
		} $else {
			C.errno
		}
	} else {
		e.code
	}
	message := if e.msg == '' { posix_get_error_msg(code) } else { e.msg }
	return error_with_code(message, code)
}

// error_win32 returns a Win32 API error:
// example:
// ```
//    // save error code immediately, or it will be overwritten by other API
//    // function calls, even by `str_intp`.
//    code := int(C.GetLastError())
//    error_win32(
//       msg : 'some error'
//       code : code
//    )
// ```
// wrong usage:
// ```
//    error_win32(
//        msg : 'some error ${path}'		// this will overwrite error code
//        code : int(C.GetLastError())
//    )
// ```
// Message defaults to Win 32 API error message for the error code
@[inline; manualfree]
pub fn error_win32(e SystemError) IError {
	$if windows {
		if e.code == error_code_not_set {
			panic('before calling `error_win32`, you must set `e.code` first.')
		}
		message := if e.msg == '' { get_error_msg(e.code) } else { e.msg }
		return error_with_code(message, e.code)
	} $else {
		panic('Win32 API not available on this platform.')
	}
}

pub struct DiskUsage {
pub:
	total     u64
	available u64
	used      u64
}

// set_noslices lets `a` free each buffer that it outgrows. Only use it while nothing
// else refers to the buffer of `a`, and call clear_noslices after.
fn set_noslices(mut a []string) {
	// The callers only append to `a` before they return it.
	unsafe { a.flags.set(.noslices) }
}

// clear_noslices undoes set_noslices, so that slices of a returned `a` stay valid.
fn clear_noslices(mut a []string) {
	// `.noslices` is the only flag that changes back.
	unsafe { a.flags.clear(.noslices) }
}
