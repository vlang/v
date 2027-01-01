module os

// low level operations with file descriptors/handles

$if windows {
	#include <winsock2.h>
}

#flag windows -lws2_32

// fd_close closes the file descriptor. It returns 0 on success.
pub fn fd_close(fd int) int {
	if fd == -1 {
		return 0
	}
	$if freestanding || syscalls {
		return bf_close(fd)
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			e := vlibc_close(i64(fd))
			if e != .enoerror {
				// Callers read the failure through os.last_error(), which is C errno.
				C.errno = int(e)
				return -1
			}
			return 0
		} $else {
			return C.close(fd)
		}
	}
}

// fd_write writes the given string to the file descriptor.
// It blocks without a timeout until all the data in the string is written or a
// write error occurs; a stalled pipe or socket can block the caller indefinitely.
pub fn fd_write(fd int, s string) {
	if fd == -1 {
		return
	}
	$if freestanding || syscalls {
		mut sp_fs := s.str
		mut remaining_fs := s.len
		for remaining_fs > 0 {
			written, we := bf_write(fd, sp_fs, remaining_fs)
			if we == 4 { // EINTR
				continue
			}
			if we != 0 || written == 0 {
				$if !i386 && !windows && !openbsd {
					if we != 0 { bf_set_last_errno(we) }
				}
				return
			}
			remaining_fs = remaining_fs - written
			sp_fs = unsafe { voidptr(uint(sp_fs) + uint(written)) }
		}
		return
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			mut sp := s.str
			mut remaining := s.len
			for remaining > 0 {
				written, we := vlibc_sys_write(i64(fd), &u8(sp), u64(remaining))
				if we == .eintr {
					continue
				}
				if we != .enoerror || written <= 0 {
					if we != .enoerror {
						// Callers read the failure through os.last_error(), which is C errno.
						C.errno = int(we)
					}
					return
				}
				remaining = remaining - int(written)
				sp = unsafe { voidptr(uint(sp) + uint(written)) }
			}
		} $else {
			mut sp := s.str
			mut remaining := s.len
			for remaining > 0 {
				written := int(C.write(fd, sp, remaining))
				if written < 0 {
					return
				}
				remaining = remaining - written
				sp = unsafe { voidptr(uint(sp) + uint(written)) }
			}
		}
	}
}

// fd_slurp reads all the remaining data from the file descriptor.
// It calls fd_read in a loop and blocks without a timeout until EOF or a read
// error; a pipe or socket whose peer never closes can block indefinitely.
pub fn fd_slurp(fd int) []string {
	mut res := []string{}
	if fd == -1 {
		return res
	}
	for {
		s, b := fd_read(fd, 4096)
		if b <= 0 {
			break
		}
		res << s
	}
	return res
}

// process_output_read_size is the largest number of bytes that one read asks for when everything
// that a child process writes is collected. On Unix it is also the size of one block of
// `fd_slurp_string`.
const process_output_read_size = 65536

$if !freestanding && !syscalls {
	// fd_read_into reads up to `maxbytes` bytes from the file descriptor into `buf`, which must
	// have room for them, with the `read` of the C library. It returns how many bytes it read,
	// 0 at the end of the data, and a negative number when the read failed. A read that a
	// signal interrupted is retried, as in `fd_read`.
	fn fd_read_into(fd int, buf &u8, maxbytes int) int {
		for {
			nbytes := int(C.read(fd, buf, maxbytes))
			$if !windows {
				if nbytes < 0 && C.errno == C.EINTR {
					continue
				}
			}
			return nbytes
		}
		return -1
	}

	// process_output_block returns room for `process_output_read_size` bytes, from the allocator
	// of the C library. The caller gives it back with `C.free`. It is not from the allocator of
	// V, because a program built with `-prealloc` never gives that memory back.
	fn process_output_block() &u8 {
		block := unsafe { &u8(C.malloc(process_output_read_size)) }
		if block == unsafe { nil } {
			panic('os: no memory for a block of the output of a process')
		}
		return block
	}
}

// fd_slurp_string reads all the remaining data from the file descriptor and returns it as one
// string. It reads straight into blocks of `process_output_read_size` bytes, filling each one
// before it starts the next, and it stops at the end of the data or at the first read error.
// The blocks come from the C library (`process_output_block`), are copied once into the string
// that it returns, and are given back before it returns.
// For the descriptor -1 it returns an empty string and reads nothing.
// A build without the C library joins what `fd_slurp` returns, as before.
fn fd_slurp_string(fd int) string {
	$if freestanding || syscalls {
		return fd_slurp(fd).join('')
	} $else {
		if fd == -1 {
			return ''
		}
		mut blocks := []&u8{}
		// No slice of `blocks` is taken, so when it grows it can free the buffer that it outgrew.
		unsafe { blocks.flags.set(.noslices) }
		// The first `used` bytes of the last block hold data. It starts as a full block, so
		// that the first read gets a new one.
		mut used := process_output_read_size
		mut total := 0
		for {
			if used == process_output_read_size {
				blocks << process_output_block()
				used = 0
			}
			// The last block has room for `process_output_read_size - used` bytes after its data.
			count := fd_read_into(fd, unsafe { blocks[blocks.len - 1] + used }, process_output_read_size - used)
			if count <= 0 {
				break
			}
			used += count
			total += count
		}
		unsafe {
			// One byte more than the data, for the 0 that ends a string.
			buf := malloc_noscan(total + 1)
			mut at := 0
			for i, block in blocks {
				// Every block but the last one is full.
				n := if i == blocks.len - 1 { used } else { process_output_read_size }
				vmemcpy(buf + at, block, n)
				at += n
				C.free(block)
			}
			buf[total] = 0
			blocks.free()
			return tos(buf, total)
		}
	}
}

// fd_read reads up to maxbytes from the file descriptor. It returns the data and byte count,
// zero at EOF or for fd -1, and a negative count on a read error. Use last_error() on Unix.
// It blocks without a timeout until at least one byte is available or EOF, so a pipe,
// FIFO, or socket with no data can block the caller indefinitely.
// On signal interruption (EINTR), the read is retried so callers do not see spurious empty results
// when a signal (for example a Boehm GC stop-the-world signal in a multi-threaded program) interrupts
// a blocking read.
pub fn fd_read(fd int, maxbytes int) (string, int) {
	if fd == -1 {
		return '', 0
	}
	unsafe {
		$if freestanding || syscalls {
			mut buf := malloc_noscan(maxbytes + 1)
			nr, re := bf_read(fd, buf, maxbytes)
			for re == 4 { // EINTR
				nr, re = bf_read(fd, buf, maxbytes)
			}
			if re != 0 || nr < 0 {
				free(buf)
				$if !i386 && !windows && !openbsd {
					bf_set_last_errno(re)
				}
				return '', -1
			}
			if nr == 0 {
				free(buf)
				return '', 0
			}
			buf[nr] = 0
			return tos(buf, nr), nr
		}
		$if !freestanding && !syscalls {
			mut buf := malloc_noscan(maxbytes + 1)
			mut nbytes := 0
			for {
				$if !windows {
					C.errno = 0
				}
				nbytes = int(C.read(fd, buf, maxbytes))
				if nbytes >= 0 {
					break
				}
				$if !windows {
					if C.errno == C.EINTR {
						continue
					}
				}
				break
			}
			if nbytes < 0 {
				$if !windows {
					saved_errno := C.errno
					free(buf)
					C.errno = saved_errno
				} $else {
					free(buf)
				}
				return '', nbytes
			}
			buf[nbytes] = 0
			return tos(buf, nbytes), nbytes
		}
	}
}

// fd_read_into reads up to `buf.len` bytes from the file descriptor `fd` into
// `buf`, returning the number of bytes read or an error on a read failure.
// Unlike fd_read, callers supply a bounds-checked slice and receive a result
// instead of a negative count. It blocks without a timeout until data is
// available or EOF, like fd_read.
pub fn fd_read_into(fd int, mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	s, n := fd_read(fd, buf.len)
	if n < 0 {
		return error('os.fd_read_into: read failed')
	}
	for i in 0 .. n {
		buf[i] = s[i]
	}
	return n
}

@[typedef]
pub struct C.fd_set {}

$if macos || ios {
	// C.timeval uses Darwin's signed time_t and suseconds_t field types.
	pub struct C.timeval {
	pub:
		tv_sec  i64
		tv_usec i32
	}
} $else {
	// C.timeval represents a C time value.
	pub struct C.timeval {
	pub:
		tv_sec  u64
		tv_usec u64
	}
}

fn C.select(ndfs i32, readfds &C.fd_set, writefds &C.fd_set, exceptfds &C.fd_set, timeout &C.timeval) i32

$if !windows {
	fn C.ioctl(fd i32, request u64, args ...voidptr) i32
}

$if windows {
	fn C._get_osfhandle(fd int) voidptr
	fn C.PeekNamedPipe(hNamedPipe voidptr, lpBuffer voidptr, nBufferSize i32, lpBytesRead voidptr, lpTotalBytesAvail voidptr, lpBytesLeftThisMessage voidptr) bool
}

// These are C macros, but from the V's point of view, can be treated as C functions:
fn C.FD_ZERO(fdset &C.fd_set)
fn C.FD_SET(fd i32, fdset &C.fd_set)
fn C.FD_ISSET(fd i32, fdset &C.fd_set) i32

$if !windows && !freestanding && !syscalls {
	#include "@DIR/fd_poll.h"
	fn C.v_os_fd_poll_revents(fd i32, events i16) i16
}

$if !windows && !freestanding && !syscalls {
	fn fd_is_pending_poll(fd int) bool {
		revents := C.v_os_fd_poll_revents(i32(fd), i16(C.POLLIN))
		if (revents & i16(C.POLLNVAL)) != 0 {
			return false
		}
		return (revents & i16(C.POLLIN | C.POLLHUP | C.POLLERR)) != 0
	}
}

// fd_is_pending returns true, when there is pending data, waiting to be read from file descriptor `fd`.
// If the file descriptor is closed, or if reading from it, will block (there is no data), fd_is_pending returns false.
// It polls with FIONREAD/PeekNamedPipe or a zero-timeout poll/select and does not block.
pub fn fd_is_pending(fd int) bool {
	if fd < 0 {
		return false
	}
	mut bytes_avail := int(0)
	$if freestanding || syscalls {
		// FIONREAD answers directly; there is no select-based fallback for
		// fds that dislike the ioctl. The request code is per OS: linux
		// 0x541B, BSD/Darwin 0x4004667f.
		request := $if linux { u64(0x541B) } $else { u64(0x4004667f) }
		ic := fsys_ioctl(fd, request, &bytes_avail)
		return ic == 0 && bytes_avail > 0
	}
	$if !freestanding && !syscalls {
		$if windows {
			handle := voidptr(C._get_osfhandle(fd))
			if handle != voidptr(-1) {
				if C.PeekNamedPipe(handle, unsafe { nil }, int(0), unsafe { nil },
					voidptr(&bytes_avail), unsafe { nil })
				{
					return bytes_avail > 0
				}
			}
			read_set := C.fd_set{}
			C.FD_ZERO(&read_set)
			C.FD_SET(fd, &read_set)
			mut ts := C.timeval{
				tv_sec:  0
				tv_usec: 0
			}
			res := C.select(fd + 1, &read_set, unsafe { nil }, unsafe { nil }, &ts)
			if res > 0 && C.FD_ISSET(fd, &read_set) != 0 {
				return true
			}
			return false
		} $else {
			if C.ioctl(fd, u64(C.FIONREAD), &bytes_avail) == 0 {
				return bytes_avail > 0
			}
			// poll avoids FD_SETSIZE and needs no sys/select.h include in
			// headerless cross-generated C on Darwin.
			return fd_is_pending_poll(fd)
		}
	}
}
