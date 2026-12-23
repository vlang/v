module szip

import compress.deflate
import hash.crc32
import io

// StreamEntry is one entry returned by a streaming scan of a zip archive.
pub struct StreamEntry {
pub:
	name string
	data []u8
}

// StreamScanner walks the local entries of a zip stream forward, without
// seeking: this is what a non-seekable source (a pipe, a socket, an Android
// AssetManager stream) can support, and it keeps at most one entry in memory.
struct StreamScanner {
mut:
	r      io.Reader
	limits Limits
	total  u64
	done   bool
}

// stream_read_exact fills buf from r and returns how many bytes were read
// before the end of the stream. Only a real read failure is an error.
fn stream_read_exact(mut r io.Reader, mut buf []u8) !int {
	mut done := 0
	for done < buf.len {
		mut chunk := unsafe { buf[done..] }
		n := r.read(mut chunk) or {
			if err is io.Eof {
				break
			}
			return err
		}
		if n <= 0 {
			break
		}
		done += n
	}
	return done
}

// next returns the next entry of the stream, or an empty StreamEntry with
// `done` set once the central directory (or end record) is reached. The whole
// entry is read and checked, so the next local header is aligned.
fn (mut s StreamScanner) next() !StreamEntry {
	mut head := []u8{len: 30}
	got := stream_read_exact(mut s.r, mut head)!
	if got == 0 {
		return error('szip: missing end record in the stream')
	}
	if got != 30 {
		return error('szip: truncated local header')
	}
	sig := read_u32(head, 0)
	if sig == sig_central_header || sig == sig_eocd {
		s.done = true
		return StreamEntry{}
	}
	if sig != sig_local_header {
		return error('szip: invalid local header')
	}
	flags := read_u16(head, 6)
	if flags & 1 != 0 {
		return error('szip: encrypted entries are unsupported')
	}
	if flags & 8 != 0 {
		return error('szip: entries written with a data descriptor are unsupported when streaming')
	}
	method := read_u16(head, 8)
	if method !in [u16(0), 8] {
		return error('szip: unsupported compression method')
	}
	name_len := int(read_u16(head, 26))
	extra_len := int(read_u16(head, 28))
	if name_len == 0 {
		return error('szip: invalid local header metadata')
	}
	s.limits.check_header_sizes(name_len, extra_len, 0)!
	mut name_extra := []u8{len: name_len + extra_len}
	if stream_read_exact(mut s.r, mut name_extra)! != name_extra.len {
		return error('szip: truncated local header')
	}
	raw_name := name_extra[..name_len]
	extra := name_extra[name_len..]
	mut size := u64(read_u32(head, 22))
	mut csize := u64(read_u32(head, 18))
	if size == u64(sentinel_u32) || csize == u64(sentinel_u32) {
		zip64_size, zip64_csize := parse_local_zip64_sizes(extra)!
		if size == u64(sentinel_u32) {
			size = zip64_size
		}
		if csize == u64(sentinel_u32) {
			csize = zip64_csize
		}
	}
	name := decode_name(raw_name, flags)
	s.limits.check_entry(name, csize, size, s.total)!
	if csize > u64(max_int) {
		return error('szip: entry too large')
	}
	mut compressed := []u8{len: int(csize)}
	if stream_read_exact(mut s.r, mut compressed)! != compressed.len {
		return error('szip: truncated entry data')
	}
	mut decoded := []u8{}
	if method == 0 {
		if csize != size {
			return error('szip: stored entry sizes differ')
		}
		decoded = unsafe { compressed }
	} else {
		res := deflate.decompress_raw_bounded(compressed, int(size)) or {
			return error('szip: deflate failed: ${err.msg()}')
		}
		if res.consumed != compressed.len {
			return error('szip: compressed size mismatch')
		}
		decoded = res.decoded
	}
	if u64(decoded.len) != size || crc32.sum(decoded) != read_u32(head, 14) {
		return error('szip: entry size or checksum mismatch')
	}
	if name.ends_with('/') && decoded.len != 0 {
		return error('szip: directory entry contains data')
	}
	s.total += size
	return StreamEntry{
		name: name
		data: decoded
	}
}

// stream_entries scans the zip archive streamed through `r` in archive order,
// calling `handle` with each entry's name and decompressed bytes. Returning
// false from `handle` stops the scan successfully with the rest of the stream
// left unread. It reads forward only, so it works on non-seekable sources that
// `open` cannot use (pipes, sockets, Android AssetManager streams), and it
// holds at most one entry in memory. Entries written with a data descriptor
// are unsupported; use `open_random_reader` when the source can seek.
pub fn stream_entries(r io.Reader, handle fn (name string, data []u8) !bool) ! {
	return stream_entries_with_limits(r, Limits{}, handle)
}

// stream_entries_with_limits is `stream_entries` with explicit `Limits`.
pub fn stream_entries_with_limits(r io.Reader, limits Limits, handle fn (name string, data []u8) !bool) ! {
	mut s := StreamScanner{
		r:      r
		limits: limits
	}
	for {
		e := s.next()!
		if s.done {
			return
		}
		if !handle(e.name, e.data)! {
			return
		}
	}
}

// find_entry scans the zip archive streamed through `r` and returns the
// decompressed bytes of the first entry named `name`, matched
// case-insensitively like `open_entry`. It reads forward only, so it works on
// non-seekable sources and holds at most one entry at a time.
pub fn find_entry(r io.Reader, name string) ![]u8 {
	mut s := StreamScanner{
		r: r
	}
	for {
		e := s.next()!
		if s.done {
			break
		}
		if e.name.to_lower() == name.to_lower() {
			return e.data
		}
	}
	return error('szip: cannot find archive entry `${name}`')
}
