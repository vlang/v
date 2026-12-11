module os

#include <sys/mman.h>

@[unsafe]
fn C.msync(addr voidptr, len uint, flags i32) i32

// mmap_map_nix opens path, maps the opened file and closes the fd again.
// With create it creates/truncates the file to len first; otherwise the
// mapping length comes from that fd, rather than a separate pathname lookup.
@[manualfree]
fn mmap_map_nix(path string, len u64, write bool, create bool) !(voidptr, u64) {
	flags := if write { C.O_RDWR } else { C.O_RDONLY }
	mut open_flags := flags
	if create {
		open_flags |= C.O_CREAT | C.O_TRUNC
	}
	fd := C.open(&char(path.str), open_flags | C.O_CLOEXEC, 0o644)
	if fd == -1 {
		return error_posix()
	}
	defer {
		C.close(fd)
	}
	mut size := len
	if create {
		if C.ftruncate(fd, size) != 0 {
			return error_posix()
		}
	} else {
		// Own this C output buffer explicitly: taking a local struct's address
		// can promote its storage, which also needs releasing under -gc none.
		st := &C.stat{}
		stat_result := C.fstat(fd, st)
		stat_error := int(C.errno)
		size = u64(st.st_size)
		unsafe { free(st) }
		if stat_result != 0 {
			return error_with_code('os: cannot determine size of `${path}` for mapping', stat_error)
		}
		if size == 0 {
			return error('os.mmap_open: cannot map empty file `${path}`')
		}
		mmap_check_length(size)!
	}
	prot := if write { C.PROT_READ | C.PROT_WRITE } else { C.PROT_READ }
	// The mapping is managed by Mmap, which retains its address and length.
	addr := unsafe { C.mmap(nil, uint(size), prot, C.MAP_SHARED, fd, 0) }
	if addr == voidptr(C.MAP_FAILED) {
		return error_posix()
	}
	return addr, size
}

// mmap_map_platform maps path and wraps the mapping (nix side). With create, the
// file is created or truncated to len bytes; otherwise len is ignored.
fn mmap_map_platform(path string, len u64, mode MmapMode, create bool) !&Mmap {
	addr, size := mmap_map_nix(path, len, mode == .read_write, create)!
	return &Mmap{
		data: unsafe { addr.vbytes(int(size)) }
		mode: mode
	}
}

// mmap_unmap_nix releases a mapping.
fn mmap_unmap_nix(addr voidptr, len u64) {
	// The caller supplies the original mapping's address and length.
	unsafe { C.munmap(addr, uint(len)) }
}

// mmap_sync_nix flushes a mapping to the file.
fn mmap_sync_nix(addr voidptr, len u64) ! {
	if C.msync(addr, uint(len), C.MS_SYNC) != 0 {
		return error('os: msync failed')
	}
}

// mmap_sync_platform flushes a mapping (nix side).
fn mmap_sync_platform(addr voidptr, len u64, file_handle voidptr) ! {
	_ = file_handle
	return mmap_sync_nix(addr, len)
}

// mmap_unmap_platform releases a mapping (nix side; mapping handle unused).
fn mmap_unmap_platform(addr voidptr, len u64, mapping voidptr, file_handle voidptr) {
	_ = file_handle
	_ = mapping
	mmap_unmap_nix(addr, len)
}
