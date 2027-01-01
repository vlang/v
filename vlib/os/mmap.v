module os

// MmapMode selects the protection of a memory mapping.
pub enum MmapMode {
	read_only
	read_write
}

// Mmap is a memory-mapped file region: the file (or its prefix) is visible
// as bytes, backed by the OS page cache. Writes through a read_write mapping
// reach the file after sync (or OS page-out). The bytes() view must not be
// used after close.
@[heap]
pub struct Mmap {
mut:
	data        []u8
	mode        MmapMode
	mapping     voidptr // Windows file-mapping handle; nil elsewhere
	file_handle voidptr // Windows file handle retained for durable sync
}

// mmap_open maps the whole file at path. Missing and empty files are errors
// (use mmap_create for those). The length is read from the opened file.
pub fn mmap_open(path string, mode MmapMode) !&Mmap {
	// The platform files own the mapping calls: a portable `-cross` build keeps
	// both branches of a `$if windows`, but compiles only the host's platform file.
	return mmap_map_platform(path, 0, mode, false)!
}

// mmap_create creates (or truncates) path to len bytes and maps it read-write,
// zero-filled. len must be positive.
pub fn mmap_create(path string, len u64) !&Mmap {
	mmap_check_length(len)!
	return mmap_map_platform(path, len, .read_write, true)!
}

// bytes returns the mapped region as a zero-copy byte view.
// The caller must keep the mapping open while using the view, must not resize or
// free the view, and must not mutate a read_only view. The file must not be truncated
// while the mapping is in use.
@[unsafe]
pub fn (m &Mmap) bytes() []u8 {
	// Reconstruct the borrowed view instead of returning a field that autofree clones.
	return unsafe { voidptr(m.data.data).vbytes(m.data.len) }
}

// bytes_range returns an owned copy of `n` bytes starting at `start` in the
// mapping. It returns an error for a closed mapping or an out-of-range slice.
// Unlike the borrowed view from bytes(), the result remains valid after close.
pub fn (m &Mmap) bytes_range(start int, n int) ![]u8 {
	if m.data.len == 0 {
		return error('os.Mmap.bytes_range: mapping is closed')
	}
	if start < 0 || n < 0 || start > m.data.len - n {
		return error('os.Mmap.bytes_range: range out of bounds')
	}
	// Bounds are checked against the live mapping; clone only the requested
	// subrange so the caller owns the returned storage.
	return unsafe { m.bytes() }[start..start + n].clone()
}

// len returns the mapped length in bytes.
pub fn (m &Mmap) len() u64 {
	return u64(m.data.len)
}

// sync flushes writes through a read_write mapping to the file.
// It returns an error for read-only or closed mappings.
pub fn (mut m Mmap) sync() ! {
	if m.data.len == 0 { return error('os.Mmap.sync: mapping is closed') }
	if m.mode != .read_write { return error('os.Mmap.sync: mapping is read-only') }
	mmap_sync_platform(voidptr(m.data.data), u64(m.data.len), m.file_handle)!
}

// close unmaps the region and releases all handles. The bytes() view must
// not be used afterwards. Closing twice is a no-op.
@[manualfree]
pub fn (mut m Mmap) close() {
	if m.data.len == 0 {
		return
	}
	mmap_unmap_platform(voidptr(m.data.data), u64(m.data.len), m.mapping, m.file_handle)
	// The mapped bytes are not allocator-owned; reset the view without allocating.
	m.data = unsafe { voidptr(0).vbytes(0) }
	m.mapping = nil
	m.file_handle = nil
}

// release closes a mapping returned by mmap_open or mmap_create and frees its wrapper.
// Call it once when manually managing memory. Neither m nor any bytes() view
// may be used afterwards, including for another close() or release().
// Do not call release on a separately constructed Mmap value or a copy of one.
@[unsafe]
pub fn (mut m Mmap) release() {
	m.close()
	// mmap_open and mmap_create allocate the wrapper independently of its view.
	unsafe { free(m) }
}

// mmap_check_length rejects lengths that cannot be represented as V array lengths.
fn mmap_check_length(len u64) ! {
	if len == 0 { return error('os.mmap_create: length must be positive') }
	if len > u64(max_int) || len > u64(max_i64) || u64(uint(len)) != len {
		return error('os.mmap: length exceeds the supported array size')
	}
}
