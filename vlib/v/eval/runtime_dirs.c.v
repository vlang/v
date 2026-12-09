module eval

$if !windows {
	#include <dirent.h>
	#include <errno.h>
}

fn runtime_directory_open(path string) (voidptr, int) {
	$if windows {
		return unsafe { nil }, 0
	} $else {
		// Only the owned registry retains this host pointer; interpreted code gets
		// an unrelated synthetic allocation as its opaque stream identity.
		stream := unsafe { C.opendir(&char(path.str)) }
		return stream, if isnil(stream) { int(C.errno) } else { 0 }
	}
}

fn runtime_directory_read(stream voidptr) !RuntimeDirectoryRead {
	$if windows {
		return error('v.eval: POSIX directory streams are unavailable on Windows')
	} $else {
		C.errno = 0
		entry := unsafe { C.readdir(stream) }
		if isnil(entry) { return RuntimeDirectoryRead{ error_code: int(C.errno) } }
		mut bytes := []u8{cap: 256}
		mut terminated := false
		// The host dirent declaration exposes this bounded name array. Copy only
		// the live NUL-terminated name, never a host pointer or padding bytes.
		for index in 0 .. 256 {
			byte := unsafe { u8(entry.d_name[index]) }
			if byte == 0 {
				terminated = true
				break
			}
			bytes << byte
		}
		if !terminated { return error('v.eval: native directory entry name exceeds its buffer') }
		mut kind := u8(0)
		$if linux || android || termux || macos || darwin || ios || freebsd || openbsd || netbsd || dragonfly {
			kind = entry.d_type
		}
		mut offset := i64(0)
		$if linux || android || termux {
			offset = entry.d_off
		} $else $if macos || darwin || ios {
			offset = i64(entry.d_seekoff)
		}
		return RuntimeDirectoryRead{
			found: true
			entry: RuntimeDirectoryEntry{
				name:       bytes.bytestr()
				kind:       kind
				inode:      entry.d_ino
				offset:     offset
				record_len: entry.d_reclen
			}
		}
	}
}

fn runtime_directory_close(stream voidptr) (int, int) {
	$if windows {
		return -1, 0
	} $else {
		status := unsafe { C.closedir(&C.DIR(stream)) }
		return int(status), if status == 0 { 0 } else { int(C.errno) }
	}
}
