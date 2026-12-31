module http1

import time

// The static file cache: static_file_at keeps the files it serves inline (up to
// file_inline_max) in memory, one copy per worker, so no lock is taken. Each request
// is checked by a stat made after it arrived, its own or a shared one (share_stats),
// and a copy is used only while stat says what it said when
// the copy was read (size, mtime, inode, ctime): a file rewritten or replaced on disk
// is read again by the next request that asks for it. A hit costs one stat instead
// of open, fstat, read and close. Over HTTP/2 files up to file_cache_big are kept too.

// file_cache_max is what a worker's copies may hold in all; past it, files are read
// from disk on each request as before.
// shortcut: no eviction, so a tree larger than this keeps serving its first files from
// memory and the rest from disk; add LRU if real trees outgrow it.
pub const file_cache_max = 4 * 1024 * 1024

// file_cache_big is the largest file kept for HTTP/2, which has no sendfile and would read
// the file again, a frame at a time, for every response. Files past file_inline_max may
// take half of file_cache_max, so that they do not keep the small ones out.
pub const file_cache_big = 256 * 1024

// file_settle_ns is how long a file must have been left alone before a copy is kept: two
// writes within one tick of the filesystem's clock (up to 10 ms) leave the same times, so
// a copy read between them would pass for the finished file until it changed again.
const file_settle_ns = i64(20_000_000)

struct CachedFile {
mut:
	info C.viltrum_file_info
	data []u8
}

// PathStat is what stat said of path, a file or not, in one turn.
struct PathStat {
mut:
	info C.viltrum_file_info
	turn u64
	n    int
	path [stat_path_max]u8
}

const stat_path_max = 116 // a longer path is stat'ed by every request
const stat_slots = 256 // one path each, by hash: another that lands there takes it over

// share_stats lets the request being served use a stat made for another one of the same
// turn. A turn holds only requests read before its first stat, so whoever changes a file
// and then asks for it gets a stat made after the change. App.static_files calls this
// first; it does nothing behind middleware, which may change files itself, nor outside
// HTTP/2, where one read seldom holds more than one request.
pub fn (mut c Context) share_stats() {
	c.stat_share = c.proto == 2 && c.chain.len == 1
}

// stat_pbuf describes the path in pbuf in info without opening it.
fn (mut c Context) stat_pbuf(info &C.viltrum_file_info) {
	n := c.pbuf.len
	mut e := unsafe { &PathStat(nil) }
	if c.stat_share && n <= stat_path_max {
		e = c.stat_slot()
		if e.turn == c.stat_turn && e.n == n && unsafe { vmemcmp(&e.path[0], c.pbuf.data, n) } == 0 {
			unsafe { C.memcpy(info, &e.info, sizeof(C.viltrum_file_info)) }
			return
		}
	}
	c.pbuf << 0
	C.viltrum_file_stat(c.pbuf.data, info)
	c.pbuf.len--
	if !isnil(e) {
		e.turn = c.stat_turn
		e.n = n
		unsafe {
			C.memcpy(&e.path[0], c.pbuf.data, n)
			C.memcpy(&e.info, info, sizeof(C.viltrum_file_info))
		}
	}
}

// stat_slot is where the path in pbuf is remembered (FNV-1a).
fn (mut c Context) stat_slot() &PathStat {
	if c.stats.len == 0 {
		c.stats = []PathStat{len: stat_slots} // cold: once per worker that serves files over HTTP/2
	}
	p := unsafe { &u8(c.pbuf.data) }
	mut h := u32(2166136261)
	for i in 0 .. c.pbuf.len {
		h = (h ^ unsafe { p[i] }) * 16777619
	}
	return &c.stats[(h ^ (h >> 15)) % stat_slots]
}

// load_pbuf is the regular file in pbuf, which stat_pbuf described in info: an fcache
// slot holding its bytes (fd -1), or an open fd (slot -1) for one not cached. info
// ends up describing what is served. -1, -1 when it can no longer be opened.
fn (mut c Context) load_pbuf(info &C.viltrum_file_info) (int, int) {
	key := str_view(c.pbuf, 0, c.pbuf.len)
	slot := c.fcache_idx[key] - 1 // slots are kept +1: `or {}` on a miss would allocate its error
	most := if c.proto == 2 { file_cache_big } else { file_inline_max }
	if slot >= 0 && info.ino >= 0 && info.size <= most && same_file(&c.fcache[slot].info, info) {
		return -1, slot
	}
	fd := c.open_pbuf(info)
	if fd >= 0 && info.kind != 1 {
		C.viltrum_file_close(fd) // no longer a regular file since the stat
		return -1, -1
	}
	if fd < 0 || info.ino < 0 || info.size > most || !settled(info, time.utc().unix_nano()) {
		return fd, -1
	}
	s := c.cache_fd(fd, info, slot)
	return if s >= 0 { -1 } else { fd }, s
}

// cache_fd reads the file at fd into slot (a new one for -1) and closes it: the slot,
// or -1 with fd left open when the budget is spent or the read comes up short.
fn (mut c Context) cache_fd(fd int, info &C.viltrum_file_info, slot int) int {
	n := int(info.size)
	old := if slot >= 0 { c.fcache[slot].data.cap } else { 0 }
	budget := if n > file_inline_max { file_cache_max / 2 } else { file_cache_max }
	if n > old && c.fcache_bytes + n - old > budget {
		return -1
	}
	mut s := slot
	if s < 0 {
		c.fcache << CachedFile{} // cold: once per file
		s = c.fcache.len - 1
		c.fcache_idx[str_view(c.pbuf, 0, c.pbuf.len).clone()] = s + 1 // cold: once per file
	}
	mut e := &c.fcache[s]
	// never into the old copy: an HTTP/2 stream may still be sending from it
	c.fcache_bytes += n - old
	e.data = []u8{len: n} // cold: a new or changed file
	if read_at(fd, e.data.data, n, 0) != n {
		e.info.kind = 0 // never matches: read again next time
		return -1
	}
	C.viltrum_file_close(fd)
	e.info = *info
	return s
}

// settled reports whether info's file last changed long enough before now for a copy of it
// to be kept. By its ctime, which every write moves and no program can set back.
fn settled(info &C.viltrum_file_info, now i64) bool {
	wait := if info.ctime_ns == 0 { i64(2_000_000_000) } else { file_settle_ns } // some filesystems keep whole seconds
	return now - (info.ctime * 1_000_000_000 + info.ctime_ns) >= wait
}

// same_file reports whether a and b describe the same bytes on disk.
fn same_file(a &C.viltrum_file_info, b &C.viltrum_file_info) bool {
	return a.kind == 1 && a.size == b.size && a.mtime == b.mtime && a.mtime_ns == b.mtime_ns
		&& a.ino == b.ino && a.ctime == b.ctime && a.ctime_ns == b.ctime_ns
}
